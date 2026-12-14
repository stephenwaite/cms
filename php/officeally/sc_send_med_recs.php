<?php
/**
 * Office Ally Service Center attachment uploader.
 *   php sc_send_med_recs.php [wcompin]          # dry run: show each match, send nothing
 *   php sc_send_med_recs.php --send [wcompin]   # upload
 *   --again   also send to a claim that already has an attachment
 *
 * A row fails, and nothing is sent for it, when its PDF is not a PDF, is
 * older than PDF_MAX_AGE_HOURS (a file left from an earlier batch), or its
 * claim already has an attachment (unless --again).
 *
 * Reads the same wcompin rows as send_med_recs.php (which stays for the
 * classic API): PCN = first 8 bytes of the charcur key, PDF =
 * /home/rri/<charcur key>.pdf, DOS = YYYYMMDD at byte 136. Claims come from
 * one Service Center search over the last SC_DAYS_BACK days, matched on
 * PCN and then DOS.
 */

require_once(__DIR__ . '/sc_lib.php');

use GuzzleHttp\Exception\RequestException;

const PDF_DIR      = '/home/rri/';
const SC_DAYS_BACK = 90;
// a PDF older than this is taken as left over from an earlier batch
const PDF_MAX_AGE_HOURS = 12;

$colorOk   = "\033[32m";
$colorFail = "\033[31;1m";
$colorEnd  = "\033[0m";

$args = array_slice($argv, 1);
$send  = in_array('--send', $args, true);
$again = in_array('--again', $args, true);
$args  = array_values(array_diff($args, ['--send', '--again']));
$inputFile = $args[0] ?? '/home/rri/wcompin';

$lines = @file($inputFile, FILE_IGNORE_NEW_LINES | FILE_SKIP_EMPTY_LINES);
if ($lines === false) {
    fwrite(STDERR, "Cannot open input file: {$inputFile}\n");
    exit(1);
}

$client = sc_client($send ? 3 : 1);
$rows   = sc_search($client, SC_DAYS_BACK);
if (!$rows) {
    fwrite(STDERR, "Search returned no claims for the last " . SC_DAYS_BACK . " days.\n");
    exit(1);
}
sc_require_fields($rows[0], ['claimId', 'formType', 'payerMemberId', 'accountNo', 'dos', 'statusId', 'attachmentCount']);

$byPcn = [];
foreach ($rows as $r) {
    $byPcn[trim((string) sc_field($r, 'accountNo'))][] = $r;
}

/**
 * The one claim for a PCN, narrowed by DOS when the PCN has several.
 */
function sc_match(array $byPcn, string $pcn, string $dos): array
{
    $matches = $byPcn[$pcn] ?? [];
    if (count($matches) === 0) {
        throw new RuntimeException("No claim for PCN '{$pcn}' in the last " . SC_DAYS_BACK . " days");
    }
    if (count($matches) > 1) {
        if ($dos === '') {
            $ids = implode(', ', array_map(fn($c) => sc_field($c, 'claimId'), $matches));
            throw new RuntimeException("Several claims for PCN '{$pcn}' ({$ids}) and no DOS in the input row");
        }
        $byDos = array_values(array_filter($matches,
            fn($c) => substr((string) sc_field($c, 'dos'), 0, 10) === $dos));
        if (count($byDos) !== 1) {
            $list = implode(', ', array_map(
                fn($c) => sc_field($c, 'claimId') . '@' . substr((string) sc_field($c, 'dos'), 0, 10), $matches));
            throw new RuntimeException(count($byDos) === 0
                ? "Several claims for PCN '{$pcn}', none on DOS {$dos}: {$list}"
                : "Several claims for PCN '{$pcn}' on DOS {$dos}: {$list}");
        }
        $matches = $byDos;
    }
    $claim = $matches[0];
    if ((int) sc_field($claim, 'statusId') !== SC_STATUS_ACCEPTED) {
        throw new RuntimeException("Claim " . sc_field($claim, 'claimId') . " for PCN '{$pcn}' is not accepted "
            . "(statusId=" . json_encode(sc_field($claim, 'statusId')) . ")");
    }
    if (sc_field($claim, 'acceptsAttachments') === false) {
        throw new RuntimeException("Claim " . sc_field($claim, 'claimId') . " for PCN '{$pcn}' does not accept attachments");
    }
    return $claim;
}

$cntr = $ok = $failed = 0;
$sent = [];   // claimId => [pcn, count before]
$logFile = '/home/rri/oa_sc_attachments_log_' . date('Ymd_His') . '.jsonl';
$logFh   = $send ? fopen($logFile, 'w') : null;

foreach ($lines as $row) {
    $cntr++;
    $charcurKey = substr($row, 0, 11);
    $pcn        = trim(substr($charcurKey, 0, 8));
    $pdfPath    = PDF_DIR . trim($charcurKey) . '.pdf';
    $dosRaw     = trim(substr($row, 136, 8));
    $dos        = strlen($dosRaw) === 8
        ? substr($dosRaw, 0, 4) . '-' . substr($dosRaw, 4, 2) . '-' . substr($dosRaw, 6, 2)
        : '';

    $result = ['pcn' => $pcn, 'file_name' => basename($pdfPath), 'submitted_at' => date('c')];
    try {
        $claim    = sc_match($byPcn, $pcn, $dos);
        $claimId  = (string) sc_field($claim, 'claimId');
        $before   = (int) sc_field($claim, 'attachmentCount');
        $payer    = (string) sc_field($claim, 'payerName');
        if (!is_readable($pdfPath)) {
            throw new RuntimeException("Cannot read file: {$pdfPath}");
        }
        clearstatcache(true, $pdfPath);
        $pdfSize  = filesize($pdfPath);
        $pdfMtime = filemtime($pdfPath);
        $pdfAgeH  = (time() - $pdfMtime) / 3600;
        $pdfWhen  = date('m-d H:i', $pdfMtime);
        if ($pdfSize === 0 || file_get_contents($pdfPath, false, null, 0, 5) !== '%PDF-') {
            throw new RuntimeException(basename($pdfPath) . " is not a PDF ({$pdfSize} bytes)");
        }
        if ($pdfAgeH > PDF_MAX_AGE_HOURS) {
            throw new RuntimeException(basename($pdfPath) . " is from {$pdfWhen}, older than "
                . PDF_MAX_AGE_HOURS . " hours: left from an earlier batch? Make it again or move it away");
        }
        if ($before > 0 && !$again) {
            throw new RuntimeException("Claim {$claimId} already has {$before} attachment(s); "
                . "run with --again to send another");
        }
        if (isset($sent[$claimId])) {
            throw new RuntimeException("Claim {$claimId} already matched by PCN '{$sent[$claimId][0]}' in this run");
        }

        if (!$send) {
            $ok++;
            echo "[{$cntr}] {$colorOk}MATCH{$colorEnd} {$pcn} -> claim {$claimId} ({$payer}) "
               . "form " . sc_field($claim, 'formType') . ", {$before} attachment(s), " . basename($pdfPath)
               . " ({$pdfSize} bytes, {$pdfWhen})\n";
            $sent[$claimId] = [$pcn, $before];
            continue;
        }

        $resp = sc_upload($client, $claim, $pdfPath);
        $sent[$claimId] = [$pcn, $before];
        $ok++;
        $result += ['status' => 'uploaded', 'oa_claim_id' => $claimId, 'payer_name' => $payer,
                    'count_before' => $before, 'upload_response' => substr($resp, 0, 500)];
        echo "[{$cntr}] {$colorOk}SENT{$colorEnd}  {$pcn} -> claim {$claimId} ({$payer})\n";
    } catch (RequestException $e) {
        $status = $e->getResponse() ? $e->getResponse()->getStatusCode() : 0;
        $body   = $e->getResponse() ? substr((string) $e->getResponse()->getBody(), 0, 500) : '';
        $failed++;
        $result += ['status' => 'error', 'error_type' => 'http', 'http_status' => $status,
                    'error_message' => $e->getMessage(), 'response_body' => $body];
        fwrite(STDERR, "[{$cntr}] {$colorFail}FAIL{$colorEnd} {$pcn} HTTP {$status}: {$body}\n");
        if ($status === 401) {
            fwrite(STDERR, "JWT rejected (401). Stopping; copy a fresh OA_JWT from sc.officeally.com.\n");
            $logFh && fwrite($logFh, json_encode($result) . "\n");
            break;
        }
    } catch (Throwable $e) {
        $failed++;
        $result += ['status' => 'error', 'error_type' => 'app', 'error_message' => $e->getMessage()];
        fwrite(STDERR, "[{$cntr}] {$colorFail}FAIL{$colorEnd} {$pcn}: {$e->getMessage()}\n");
    }
    $logFh && fwrite($logFh, json_encode($result) . "\n");
}

// One search after the uploads: each claim sent should have one more attachment.
$unverified = 0;
if ($send && $sent) {
    $after = [];
    foreach (sc_search($client, SC_DAYS_BACK) as $r) {
        $after[(string) sc_field($r, 'claimId')] = (int) sc_field($r, 'attachmentCount');
    }
    foreach ($sent as $claimId => [$pcn, $before]) {
        $now = $after[$claimId] ?? null;
        $good = $now !== null && $now > $before;
        $good || $unverified++;
        fwrite($logFh, json_encode(['status' => $good ? 'verified' : 'unverified', 'pcn' => $pcn,
            'oa_claim_id' => $claimId, 'count_before' => $before, 'count_after' => $now]) . "\n");
        if (!$good) {
            fwrite(STDERR, "{$colorFail}UNVERIFIED{$colorEnd} {$pcn} claim {$claimId}: attachments "
                . "{$before} -> " . ($now ?? 'claim not found') . "\n");
        }
    }
}
$logFh && fclose($logFh);

echo "\n";
echo "Rows:       {$cntr}\n";
echo ($send ? "Sent:       " : "Matched:    ") . "{$ok}\n";
echo "Failed:     {$failed}\n";
if ($send) {
    echo "Verified:   " . (count($sent) - $unverified) . " of " . count($sent) . "\n";
    echo "Log:        {$logFile}\n";
} else {
    echo "Dry run, nothing sent. Run with --send to upload.\n";
}

exit($failed === 0 && $unverified === 0 ? 0 : 1);
