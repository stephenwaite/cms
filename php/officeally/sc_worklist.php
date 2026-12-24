<?php
/**
 * Office Ally Service Center worklist: accepted claims without attachments.
 *   php sc_worklist.php           # last 30 days (default)
 *   php sc_worklist.php 60        # last N days
 *   php sc_worklist.php --keys    # show the search response layout, no patient data
 *
 * Same output as oa_worklist.php, which stays for the classic API.
 */

require_once(__DIR__ . '/sc_lib.php');

$client = sc_client();

if (($argv[1] ?? '') === '--keys') {
    try {
        $decoded = sc_search_raw($client, 30);
        sc_print_keys($decoded);
        // what the attachment dialog fetches first, for the first claim
        $first = sc_rows($decoded)[0] ?? null;
        if ($first) {
            $id = sc_field($first, 'claimId');
            echo "attachment-types for claim {$id}:\n";
            echo substr((string) $client->get("v1/professional-claims/{$id}/attachment-types")->getBody(), 0, 1500) . "\n";
        }
    } catch (\GuzzleHttp\Exception\RequestException $e) {
        sc_http_exit($e);
    }
    exit(0);
}

$daysBack = (int) ($argv[1] ?? 30) ?: 30;

$rows = sc_search($client, $daysBack);

if ($rows) {
    sc_require_fields($rows[0], ['claimId', 'accountNo', 'dos', 'statusId', 'attachmentCount']);
}

$worklist = array_values(array_filter($rows, fn($c) =>
    (int) sc_field($c, 'statusId') === SC_STATUS_ACCEPTED
    && (int) sc_field($c, 'attachmentCount') === 0
    && sc_field($c, 'acceptsAttachments') !== false));

usort($worklist, fn($a, $b) =>
    strcmp((string) sc_field($b, 'received'), (string) sc_field($a, 'received')));

if (count($worklist) === 0) {
    echo "No claims without attachments in the last {$daysBack} days ("
        . count($rows) . " total in window).\n";
    exit(0);
}

printf("%-4s %-12s %-12s %-12s %-25s %-20s %-10s %10s\n",
    '#', 'Received', 'OA ClaimID', 'PCN', 'Patient', 'Payer', 'DOS', 'Amount');
echo str_repeat('-', 115) . "\n";

foreach ($worklist as $i => $c) {
    $patient = trim(sc_field($c, 'patientLast') . ', ' . sc_field($c, 'patientFirst'), ', ');
    printf("%-4d %-12s %-12s %-12s %-25s %-20s %-10s %10s\n",
        $i + 1,
        substr((string) sc_field($c, 'received'), 0, 10),
        sc_field($c, 'claimId'),
        sc_field($c, 'accountNo'),
        substr($patient, 0, 25),
        substr((string) sc_field($c, 'payerName'), 0, 20),
        substr((string) sc_field($c, 'dos'), 0, 10),
        '$' . (sc_field($c, 'totalCharge') ?? '0.00')
    );
}

echo "\n" . count($worklist) . " claim(s) without attachments (of " . count($rows) . " total in window)\n";
