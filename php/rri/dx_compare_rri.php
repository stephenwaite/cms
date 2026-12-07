<?php

/**
 * Score the diagnoses read from the report against the diagnoses the coders gave, on Rutland
 * charges already coded (charcur): what rri-dx-autocode would have coded without a coder,
 * and how that sits against the coder's codes.
 *
 * Runs on the billing server (it reads patient data and fetches the reports); only the summary
 * it writes is free of identifiers.
 *
 *   php dx_compare_rri.php run CHARCUR GARFILE --from YYYYMMDD --to YYYYMMDD
 *           --lists gifford-dx-lists.json [--valid icd10_valid.txt] [--sample N [--seed S]]
 *           [--limit N] [--model M] [--effort E] [--workers 4] [--dry-run]
 *   php dx_compare_rri.php run CHARCUR GARFILE (same selection) --resume rri-dx-run-<time>
 *
 * CHARCUR and GARFILE are the unloads (one fixed-width record per line, the copybooks'
 * layouts; `vutil -unl -t`). The charges taken are the ones dxa001 would list from charnew:
 * read by a radiologist (CC-DOCP not 00 or 02), not one of the exams xxx003c codes by its own
 * rules, no accident date, and not carrying a quality measure (by CPT, age and payer, as
 * mea003 flags them: those stay with the coder for the measure questions). The coder's codes
 * are CC-DIAG, CC-DX2, CC-DX3 and CC-DX4. A charge that shares its visit, date of service and
 * CPT with another charcur record is taken and counted as left to a coder, unread, as the
 * load leaves it: its report cannot be told from the other's without an accession.
 *   --from, --to   dates of service to take, inclusive
 *   --sample N     N of the selected charges at random (--seed picks which)
 *   --limit N      only the first N charges after the selection
 *   --dry-run      select and count, fetch and send nothing
 *   --resume B     finish a run that stopped: same files and selection, B the run's name
 * Each charge is read and decided by the code rri-dx-autocode uses (dx_rri.php), with one
 * difference: charcur keeps no clinical line or admitting diagnosis, so the second step asks
 * with "none sent" where the load has them. It writes, in the current directory:
 *
 *   rri-dx-run-<time>.results.jsonl  each answer as it came (PATIENT DATA)
 *   rri-dx-run-<time>.detail.csv     one line per charge (PATIENT DATA)
 *   rri-dx-run-<time>.summary.txt    counts only: the file to copy out
 *
 * Needs ANTHROPIC_API_KEY and reads.php's environment (BASE_OEMR_URL, OEMR_RRI_SITE_ID,
 * OEMR_TEST_CLIENT_ID, OEMR_RRI_USERNAME, OEMR_RRI_PASSWORD).
 */

declare(strict_types=1);

require_once __DIR__ . '/dx_rri.php';

/** Columns of the unloads (start, length), from copylib/rri/charcur.cpy and garfile.cpy. */
const DXR_CHARCUR = [
    'key' => [0, 11], 'garno' => [0, 8], 'dx1' => [26, 7], 'proc0' => [33, 4], 'cpt' => [37, 5], 'mod' => [42, 2],
    'mod2' => [44, 2], 'docp' => [59, 2], 'paycode' => [61, 3], 'accident' => [67, 8], 'dos' => [83, 8],
    'dx2' => [108, 7], 'dx3' => [115, 7], 'dx4' => [133, 7], 'visit' => [144, 7],
];
const DXR_GARFILE = ['garno' => [0, 8], 'dob' => [119, 8], 'acct' => [277, 8]];

/** The exams xxx003c codes or changes by its own rules: dxa001 leaves them out (same list). */
const DXR_RULE_EXAMS = [
    '1091', '1092', '1093', '1094', '1095', '1097', '1098', '1099', '1441', '1442', '1446', '1447', '1448', '1449',
    '1450', '1456', '2098', '2190', '2191', '2192', '5232', '5233', '5270',
];
const DXR_RULE_EXAMS_BILATERAL = ['1204', '1284', '1285', '3082'];

/**
 * @param array<string, array{int, int}> $layout
 * @return array<string, string>
 */
function dxrFields(string $line, array $layout): array
{
    $fields = [];
    foreach ($layout as $name => [$start, $length]) {
        $fields[$name] = trim(substr($line, $start, $length));
    }

    return $fields;
}

/**
 * Account number (MRN) and date of birth by guarantor number.
 *
 * @return array<string, array{acct: string, dob: string}>
 */
function dxrGuarantors(string $path): array
{
    $handle = fopen($path, 'r');
    if ($handle === false) {
        dxFail("cannot read $path");
    }
    $found = [];
    $lines = 0;
    $bad = 0;
    while (($line = fgets($handle)) !== false) {
        $lines++;
        $g = dxrFields(rtrim($line, "\r\n"), DXR_GARFILE);
        if ($g['garno'] === '' || $g['acct'] === '' || preg_match('/^\d{8}$/', $g['dob']) !== 1) {
            $bad++;
            continue;
        }
        $found[$g['garno']] = ['acct' => $g['acct'], 'dob' => $g['dob']];
    }
    fclose($handle);
    fwrite(STDERR, sprintf("garfile: %d records, %d without an account number or a date of birth\n", $lines, $bad));
    if ($lines === 0 || $bad > $lines / 2) {
        dxFail('that does not look like a garfile unload (see the layout at the top of this script)');
    }

    return $found;
}

/**
 * The charges of the unload dxa001 would have listed, in the date range, with the coder's codes.
 *
 * @param array<string, array{acct: string, dob: string}> $guarantors
 * @return array{list<array<string, mixed>>, array<string, int>} the charges, and counts of what was left out
 */
function dxrCharges(string $path, array $guarantors, string $from, string $to): array
{
    $handle = fopen($path, 'r');
    if ($handle === false) {
        dxFail("cannot read $path");
    }
    $charges = [];
    $sameExam = [];
    $left = [
        'records' => 0, 'in the dates' => 0, 'not read (docp 00 or 02)' => 0, 'an exam xxx003c codes by rule' => 0,
        'accident date' => 0, 'no garfile record' => 0, 'carried a quality measure' => 0, 'no visit number' => 0,
        'no diagnosis from the coder' => 0,
    ];
    while (($line = fgets($handle)) !== false) {
        $left['records']++;
        $c = dxrFields(rtrim($line, "\r\n"), DXR_CHARCUR);
        if (preg_match('/^\d{8}$/', $c['dos']) !== 1 || $c['dos'] < $from || $c['dos'] > $to) {
            continue;
        }
        $left['in the dates']++;
        $exam = rriExamKey($c['visit'], $c['dos'], $c['cpt']);
        $sameExam[$exam] = ($sameExam[$exam] ?? 0) + 1;
        if ($c['docp'] === '00' || $c['docp'] === '02') {
            $left['not read (docp 00 or 02)']++;
            continue;
        }
        if (
            in_array($c['proc0'], DXR_RULE_EXAMS, true)
            || (in_array($c['proc0'], DXR_RULE_EXAMS_BILATERAL, true) && $c['mod2'] === '50')
            || ($c['cpt'] === '77067' && $c['mod'] === '26')
            || $c['cpt'] === 'G1004'
        ) {
            $left['an exam xxx003c codes by rule']++;
            continue;
        }
        if ($c['accident'] !== '' && $c['accident'] !== '00000000') {
            $left['accident date']++;
            continue;
        }
        $g = $guarantors[$c['garno']] ?? null;
        if ($g === null) {
            $left['no garfile record']++;
            continue;
        }
        $born = \DateTimeImmutable::createFromFormat('!Ymd', $g['dob']);
        $on = \DateTimeImmutable::createFromFormat('!Ymd', $c['dos']);
        $age = $born === false || $on === false || $born > $on ? null : $born->diff($on)->y;
        if (measFor([$c['cpt']], $age, $c['paycode'] === '003') !== []) {
            $left['carried a quality measure']++;
            continue;
        }
        if ($c['visit'] === '') {
            $left['no visit number']++;
            continue;
        }
        $coder = [];
        foreach ([$c['dx1'], $c['dx2'], $c['dx3'], $c['dx4']] as $dx) {
            $dx = $dx === '0000000' ? '' : dxNorm($dx);
            if ($dx !== '' && !in_array($dx, $coder, true)) {
                $coder[] = $dx;
            }
        }
        if ($coder === []) {
            $left['no diagnosis from the coder']++;
            continue;
        }
        $charges[] = [
            'key' => $c['key'], 'acct' => $g['acct'], 'visit' => $c['visit'], 'dos' => $c['dos'], 'cpt' => $c['cpt'],
            'paycode' => $c['paycode'], 'clinical' => '', 'admit' => '', 'coder' => $coder,
        ];
    }
    fclose($handle);
    foreach ($charges as $i => $c) {
        $charges[$i]['same_exam'] = $sameExam[rriExamKey($c['visit'], $c['dos'], $c['cpt'])];
    }
    if ($left['records'] > 0 && $left['in the dates'] === 0) {
        fwrite(STDERR, "no charge in those dates: check the dates and that this is a charcur unload\n");
    }

    return [$charges, $left];
}

/**
 * @param list<array<string, mixed>> $charges
 * @param array<int, array<string, mixed>> $decided
 * @param array<string, int> $left
 * @param array<string, string> $meta
 */
function dxrWriteOutputs(string $base, array $charges, array $decided, array $left, array $meta): void
{
    $rows = [];
    foreach ($charges as $i => $c) {
        $d = $decided[$i];
        // What would post for a charge coded from the report; all the model gave otherwise.
        $suggested = array_column($d['decision'] === 'autocode' ? ($d['posts'] ?? $d['codes']) : $d['codes'], 0);
        $rows[] = $c + $d + [
            'class' => in_array($d['decision'], ['autocode', 'coder'], true) ? dxClassify($c['coder'], $suggested) : '',
            'payer' => rriPayerClass($c['paycode']),
        ];
    }
    $detail = dxOpenPrivate($base . '.detail.csv', 'w');
    fputcsv($detail, ['charge', 'dos', 'cpt', 'paycode', 'coder_dx', 'suggested', 'decision', 'why', 'against_coder'], ',', '"', '');
    foreach ($rows as $r) {
        fputcsv($detail, [
            $r['key'], $r['dos'], $r['cpt'], $r['paycode'], implode(' ', $r['coder']),
            implode(' ', array_map(static fn (array $code): string => $code[0] . ':' . $code[1], $r['codes'])),
            $r['decision'], implode('; ', $r['why']), $r['class'],
        ], ',', '"', '');
    }
    fclose($detail);

    $usage = [];
    foreach (dxLoadResults($base . '.results.jsonl') as $result) {
        foreach ($result['usage'] ?? [] as $name => $n) {
            $usage[$name] = ($usage[$name] ?? 0) + (int) $n;
        }
    }
    $pct = static fn (int $n, int $of): string => $of > 0 ? sprintf('%5d  %5.1f%%', $n, 100 * $n / $of) : sprintf('%5d', $n);
    $of = static fn (string $decision): array => array_values(array_filter($rows, static fn (array $r): bool => $r['decision'] === $decision));
    $classes = static function (array $set) use ($pct): array {
        $lines = [];
        $count = static fn (array $names): int => count(array_filter($set, static fn (array $r): bool => in_array($r['class'], $names, true)));
        foreach (['primary exact', 'other exact', 'primary same category', 'other same category', 'no overlap', 'no suggestion'] as $class) {
            $lines[] = sprintf('    %-24s %s', $class, $pct($count([$class]), count($set)));
        }
        $lines[] = sprintf('    %-24s %s', 'any exact match', $pct($count(['primary exact', 'other exact']), count($set)));

        return $lines;
    };
    $auto = $of('autocode');
    $coder = $of('coder');
    $decidedCount = count($auto) + count($coder);

    $out = [
        sprintf('Rutland diagnoses from the report against the coders, %s; model %s, effort %s', $meta['created'], $meta['model'], $meta['effort']),
        sprintf('dates of service %s to %s; %s', $meta['from'], $meta['to'], $meta['selection']),
        '',
        'charcur: ' . implode(', ', array_map(static fn (string $k, int $v): string => "$k $v", array_keys($left), $left)),
        sprintf(
            'charges taken: %d; no report to use: %d (%s); requests failed: %d',
            count($rows),
            count($of('no report')),
            implode(', ', array_map(
                static fn (array $p): string => "$p[0] $p[1]",
                dxrCount(array_map(static fn (array $r): string => $r['why'][0], $of('no report')))
            )) ?: '-',
            count($of('failed'))
        ),
        '',
        sprintf(
            'Coded from the report, no coder: %d of the %d charges decided%s',
            count($auto),
            $decidedCount,
            $decidedCount > 0 ? sprintf(' (%.1f%%)', 100 * count($auto) / $decidedCount) : ''
        ),
        "  against the coder's codes (primary = the first code read is among the coder's):",
        ...$classes($auto),
        '',
        'Left to a coder: ' . count($coder),
        '  why (a charge can have more than one reason):',
    ];
    foreach (dxrCount(array_merge([], ...array_map(static fn (array $r): array => $r['why'], $coder))) as [$why, $n]) {
        $out[] = sprintf('    %-52s %5d', $why, $n);
    }
    $out[] = "  against the coder's codes, had they been coded anyway:";
    array_push($out, ...$classes($coder));
    $out[] = '';
    $out[] = 'Coded from the report, by payer (any exact match / same category / no overlap / charges):';
    foreach (dxrCount(array_column($auto, 'payer')) as [$payer, $n]) {
        $set = array_values(array_filter($auto, static fn (array $r): bool => $r['payer'] === $payer));
        $count = static fn (array $names): int => count(array_filter($set, static fn (array $r): bool => in_array($r['class'], $names, true)));
        $out[] = sprintf(
            '    %-20s %5d %5d %5d %5d',
            $payer,
            $count(['primary exact', 'other exact']),
            $count(['primary same category', 'other same category']),
            $count(['no overlap']),
            $n
        );
    }
    $out[] = '';
    $out[] = "Coded from the report with no overlap: first code read vs the coder's first, by category (2 or more):";
    $pairs = dxrCount(array_map(
        static fn (array $r): string => substr($r['codes'][0][0], 0, 3) . ' vs ' . substr($r['coder'][0], 0, 3),
        array_filter($auto, static fn (array $r): bool => $r['class'] === 'no overlap')
    ));
    foreach (array_slice($pairs, 0, 25) as [$pair, $n]) {
        if ($n >= 2) {
            $out[] = "    read $pair  x$n";
        }
    }
    $out[] = '';
    $out[] = 'Tokens: ' . implode(', ', array_map(static fn (string $k, int $v): string => $k . ' ' . number_format($v), array_keys($usage), $usage));
    $summary = implode("\n", $out) . "\n";
    file_put_contents($base . '.summary.txt', $summary);
    echo $summary;
    fwrite(STDERR, "wrote $base.detail.csv (PATIENT DATA) and $base.summary.txt (counts only)\n");
}

/**
 * Counts of each value, most common first.
 *
 * @param array<array-key, string> $values
 * @return list<array{string, int}>
 */
function dxrCount(array $values): array
{
    $counts = array_count_values($values);
    arsort($counts);

    return array_map(static fn ($value, int $n): array => [(string) $value, $n], array_keys($counts), array_values($counts));
}

[$positional, $options] = dxArgs(array_slice($argv, 1), ['dry-run']);
if (count($positional) !== 3 || $positional[0] !== 'run' || !isset($options['from'], $options['to'], $options['lists'])) {
    dxFail('usage: php dx_compare_rri.php run CHARCUR GARFILE --from YYYYMMDD --to YYYYMMDD --lists gifford-dx-lists.json [options]; see the top of this script');
}
foreach (['from', 'to'] as $name) {
    if (preg_match('/^\d{8}$/', $options[$name]) !== 1) {
        dxFail("--$name is a date, YYYYMMDD");
    }
}
$lists = dxLoadLists($options['lists']);
if ($lists['quick_pick'] === []) {
    dxFail('that lists file has no quick-pick list: make it again with gifford-dx-lists.py');
}
$valid = isset($options['valid']) ? rriLoadValid($options['valid']) : null;
$model = $options['model'] ?? 'claude-opus-5-5';
$effort = $options['effort'] ?? 'high';
if (!in_array($effort, ['low', 'medium', 'high', 'xhigh', 'max'], true)) {
    dxFail('--effort is low, medium, high, xhigh or max');
}

[$charges, $left] = dxrCharges($positional[1], dxrGuarantors($positional[2]), $options['from'], $options['to']);
$selection = 'every charge selected';
if (isset($options['sample']) && (int) $options['sample'] < count($charges)) {
    $seed = (int) ($options['seed'] ?? 20261202);
    mt_srand($seed);
    $picked = (array) array_rand($charges, max(1, (int) $options['sample']));
    sort($picked);
    $charges = array_values(array_intersect_key($charges, array_flip($picked)));
    $selection = sprintf('a sample of %d (seed %d)', count($charges), $seed);
}
if (isset($options['limit'])) {
    $charges = array_slice($charges, 0, max(0, (int) $options['limit']));
    $selection .= sprintf(', the first %d', count($charges));
}
fwrite(STDERR, 'charcur: ' . implode(', ', array_map(static fn (string $k, int $v): string => "$k $v", array_keys($left), $left)) . "\n");
fwrite(STDERR, sprintf("%d charges taken (%s)\n", count($charges), $selection));
if (isset($options['dry-run']) || $charges === []) {
    fwrite(STDERR, "nothing fetched or sent\n");
    exit(0);
}

$base = $options['resume'] ?? 'rri-dx-run-' . date('Ymd-His');
$base = preg_replace('/\.(results\.jsonl|summary\.txt|detail\.csv)$/', '', $base);
if (isset($options['resume']) && !is_file($base . '.results.jsonl')) {
    dxFail("no $base.results.jsonl to finish");
}
$decided = rriDxDecideAll($charges, $lists, $valid, $model, $effort, max(1, (int) ($options['workers'] ?? 4)), $base . '.results.jsonl');
dxrWriteOutputs($base, $charges, $decided, $left, [
    'created' => date('Y-m-d H:i'), 'model' => $model, 'effort' => $effort, 'from' => $options['from'], 'to' => $options['to'],
    'selection' => $selection,
]);
