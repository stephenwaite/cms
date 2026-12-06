<?php

/**
 * Check the diagnoses already on Rutland charges against the coders' workbook lists: what
 * the workbook check would have stopped, had the codes a coder typed in xxx003c gone through
 * it. Reads no reports and sends nothing; runs on the billing server, where the unload is.
 *   php dx_check_coded.php UNLOAD --lists gifford-dx-lists.json [--layout charcur|charfile]
 *           [--from YYYYMMDD --to YYYYMMDD] [--valid icd10_valid.txt] [--out NAME]
 * UNLOAD is a `vutil -unl -t` unload of charcur (the default) or, with --layout charfile, of
 * the day's charfile before it is billed (rri-dx-check, from RRI-254). Without --from and
 * --to every record is taken. Quality-data G-code lines (measure 364/405 and the like) are
 * left out: their diagnosis only rides along. Every other charge in the dates with a
 * diagnosis is checked, as it is billed:
 *   - Medicare, Railroad Medicare and Medicare Advantage primary (rriPayerClass()): when the
 *     workbook has the CPT, at least one of the charge's codes is on the exam's list (a code
 *     limited to some of the exam's CPT codes counts only for those), and the exam's rules
 *     hold (every code of "requires", one of "requires_one_of");
 *   - any payer: the first code is not on the cannot-be-primary list;
 *   - Vermont Medicaid primary: the first code is not on the unspecified list;
 *   - with --valid: every code is in the valid-code list.
 * The once-per-lifetime rule needs the patient's history and is not checked.
 * It writes, in the current directory (--out names the files, default rri-dx-check-<time>):
 *   NAME.detail.csv    one line per charge that fails (PATIENT DATA: record key, visit, date)
 *   NAME.summary.txt   counts by exam, CPT, reason and code: codes only, the file to copy out
 */

declare(strict_types=1);

require_once __DIR__ . '/dx_rri.php';

/** Columns of the unloads (start, length), from copylib/rri/charcur.cpy and charfile.cpy. */
const DXC_LAYOUTS = [
    'charcur' => [
        'key' => [0, 11], 'dx1' => [26, 7], 'cpt' => [37, 5], 'paycode' => [61, 3], 'dos' => [83, 8],
        'dx2' => [108, 7], 'dx3' => [115, 7], 'dx4' => [133, 7], 'visit' => [144, 7],
    ],
    'charfile' => [
        'key' => [0, 11], 'dx1' => [26, 7], 'cpt' => [37, 5], 'paycode' => [61, 3], 'dos' => [107, 8],
        'dx2' => [129, 7], 'dx3' => [136, 7], 'dx4' => [162, 7], 'visit' => [175, 7],
    ],
];

/**
 * The lists file with the parts dxLoadLists() leaves out: each exam's per-CPT limits and rules.
 *
 * @return array<string, array{name: string, set: array<string, true>, ranges: list<array{string, string}>, only: array<string, list<string>>, requires: list<string>, requires_one_of: list<string>}>
 */
function dxcExamsByCpt(string $path): array
{
    $data = json_decode((string) file_get_contents($path), true);
    if (!is_array($data) || !is_array($data['exams'] ?? null)) {
        dxFail("$path is not a lists file");
    }
    $strings = static fn ($v): array => is_array($v) ? array_values(array_map('strval', $v)) : [];
    $byCpt = [];
    foreach ($data['exams'] as $exam) {
        if (!is_array($exam)) {
            continue;
        }
        $only = [];
        foreach (is_array($exam['only'] ?? null) ? $exam['only'] : [] as $key => $cpts) {
            $only[(string) $key] = $strings($cpts);
        }
        $ranges = [];
        foreach (is_array($exam['ranges'] ?? null) ? $exam['ranges'] : [] as $r) {
            if (is_array($r) && count($r) === 2) {
                $ranges[] = [(string) $r[0], (string) $r[1]];
            }
        }
        $entry = [
            'name' => (string) ($exam['name'] ?? ''),
            'set' => array_fill_keys($strings($exam['codes'] ?? []), true),
            'ranges' => $ranges,
            'only' => $only,
            'requires' => $strings($exam['requires'] ?? []),
            'requires_one_of' => $strings($exam['requires_one_of'] ?? []),
        ];
        foreach ($strings($exam['cpts'] ?? []) as $cpt) {
            $byCpt[$cpt] ??= $entry; // a CPT code belongs to one exam: the first list wins
        }
    }

    return $byCpt;
}

/**
 * Whether the exam's list has the code for this CPT code. A range "E24.2 - E24.4" takes every
 * code from the first through any code under the last; an entry limited to some of the
 * exam's CPT codes counts only for those.
 *
 * @param array{set: array<string, true>, ranges: list<array{string, string}>, only: array<string, list<string>>} $exam
 */
function dxcSupports(array $exam, string $code, string $cpt): bool
{
    $c = str_replace('.', '', $code);
    $allowed = static fn (string $key): bool => !isset($exam['only'][$key]) || in_array($cpt, $exam['only'][$key], true);
    if (isset($exam['set'][$c]) && $allowed($c)) {
        return true;
    }
    foreach ($exam['ranges'] as [$lo, $hi]) {
        if (strcmp($lo, $c) <= 0 && (strcmp($c, $hi) <= 0 || str_starts_with($c, $hi)) && $allowed("$lo-$hi")) {
            return true;
        }
    }

    return false;
}

/**
 * What the workbook check finds wrong with a charge's codes; [] when nothing is.
 *
 * @param list<string> $codes without the dot, in claim order, not empty
 * @param array<string, mixed> $lists from dxLoadLists()
 * @param array<string, array<string, mixed>> $exams from dxcExamsByCpt()
 * @param ?array<string, true> $valid
 * @return list<string>
 */
function dxcProblems(array $codes, string $cpt, string $payerClass, array $lists, array $exams, ?array $valid): array
{
    $why = [];
    if ($valid !== null && array_filter($codes, static fn (string $c): bool => !isset($valid[$c])) !== []) {
        $why[] = 'a code is not in the valid-code list';
    }
    if (isset($lists['not_primary'][$codes[0]])) {
        $why[] = 'first code cannot be primary';
    }
    if ($payerClass === 'medicaid' && isset($lists['unspecified'][$codes[0]])) {
        $why[] = 'first code is unspecified (Medicaid primary)';
    }
    $exam = $exams[$cpt] ?? null;
    if ($exam !== null && str_starts_with($payerClass, 'medicare')) {
        if (array_filter($codes, static fn (string $c): bool => dxcSupports($exam, $c, $cpt)) === []) {
            $why[] = 'no code on the Medicare exam list';
        }
        $missing = array_diff($exam['requires'], $codes);
        if ($missing !== []) {
            $why[] = 'missing a required code (' . implode(' ', $missing) . ')';
        }
        if ($exam['requires_one_of'] !== [] && array_intersect($exam['requires_one_of'], $codes) === []) {
            $why[] = 'none of the codes one of which is required';
        }
    }

    return $why;
}

[$positional, $options] = dxArgs(array_slice($argv, 1), []);
if (count($positional) !== 1 || !isset($options['lists'])) {
    dxFail('usage: php dx_check_coded.php UNLOAD --lists gifford-dx-lists.json [--layout charcur|charfile] [--from YYYYMMDD --to YYYYMMDD] [--valid F] [--out NAME]');
}
$options['layout'] ??= 'charcur';
if (!isset(DXC_LAYOUTS[$options['layout']])) {
    dxFail('--layout is charcur or charfile');
}
$layout = DXC_LAYOUTS[$options['layout']];
$options['from'] ??= '00000000';
$options['to'] ??= '99999999';
foreach (['from', 'to'] as $name) {
    if (preg_match('/^\d{8}$/', $options[$name]) !== 1) {
        dxFail("--$name is a date, YYYYMMDD");
    }
}
$lists = dxLoadLists($options['lists']);
$exams = dxcExamsByCpt($options['lists']);
$valid = isset($options['valid']) ? rriLoadValid($options['valid']) : null;

$handle = fopen($positional[0], 'r');
if ($handle === false) {
    dxFail("cannot read {$positional[0]}");
}
$base = $options['out'] ?? 'rri-dx-check-' . date('Ymd-His');
$detail = fopen($base . '.detail.csv', 'x');
if ($detail === false) {
    dxFail("cannot write $base.detail.csv (it may exist already)");
}
chmod($base . '.detail.csv', 0600);
fputcsv($detail, ['key', 'visit', 'dos', 'cpt', 'paycode', 'payer class', 'exam', 'codes', 'problems'], ',', '"', '');

$n = ['records' => 0, 'in the dates' => 0, 'quality G-code line' => 0, 'no diagnosis' => 0, 'checked' => 0, 'medicare class' => 0, 'medicare class on an exam list' => 0, 'fail' => 0];
$byReason = [];
$byExam = [];
$byCptCode = [];
while (($line = fgets($handle)) !== false) {
    $n['records']++;
    $f = [];
    foreach ($layout as $name => [$start, $length]) {
        $f[$name] = trim(substr(rtrim($line, "\r\n"), $start, $length));
    }
    if (preg_match('/^\d{8}$/', $f['dos']) !== 1 || $f['dos'] < $options['from'] || $f['dos'] > $options['to']) {
        continue;
    }
    $n['in the dates']++;
    if (preg_match('/^G\d{4}$/', $f['cpt']) === 1) {
        $n['quality G-code line']++;
        continue;
    }
    $codes = [];
    foreach ([$f['dx1'], $f['dx2'], $f['dx3'], $f['dx4']] as $dx) {
        $dx = $dx === '0000000' ? '' : str_replace('.', '', dxNorm($dx));
        if ($dx !== '' && !in_array($dx, $codes, true)) {
            $codes[] = $dx;
        }
    }
    if ($codes === []) {
        $n['no diagnosis']++;
        continue;
    }
    $n['checked']++;
    $class = rriPayerClass($f['paycode']);
    $exam = $exams[$f['cpt']] ?? null;
    if (str_starts_with($class, 'medicare')) {
        $n['medicare class']++;
        if ($exam !== null) {
            $n['medicare class on an exam list']++;
            $byExam[$exam['name']]['checked'] = ($byExam[$exam['name']]['checked'] ?? 0) + 1;
        }
    }
    $why = dxcProblems($codes, $f['cpt'], $class, $lists, $exams, $valid);
    if ($why === []) {
        continue;
    }
    $n['fail']++;
    foreach ($why as $w) {
        $reason = preg_replace('/ \(.*\)$/', '', $w);
        $byReason[$reason] = ($byReason[$reason] ?? 0) + 1;
    }
    if ($exam !== null && in_array('no code on the Medicare exam list', $why, true)) {
        $byExam[$exam['name']]['failed'] = ($byExam[$exam['name']]['failed'] ?? 0) + 1;
        $key = $f['cpt'] . ' ' . implode('+', $codes);
        $byCptCode[$key] = ($byCptCode[$key] ?? 0) + 1;
    }
    fputcsv($detail, [$f['key'], $f['visit'], $f['dos'], $f['cpt'], $f['paycode'], $class, $exam['name'] ?? '', implode(' ', $codes), implode('; ', $why)], ',', '"', '');
}
fclose($handle);
fclose($detail);

arsort($byReason);
arsort($byCptCode);
ksort($byExam);
$out = [
    sprintf('dx_check_coded %s: %s %s, dates %s-%s, lists made %s%s', date('Y-m-d H:i'), $options['layout'], basename($positional[0]), $options['from'], $options['to'], $lists['made'], $valid === null ? '' : ', valid-code list on'),
    '',
    'charges: ' . implode(', ', array_map(static fn (string $k, int $v): string => "$k $v", array_keys($n), $n)),
    '',
    'failed, by reason (a charge can have more than one):',
];
foreach ($byReason as $reason => $count) {
    $out[] = sprintf('  %6d  %s', $count, $reason);
}
$out[] = '';
$out[] = 'Medicare-class charges on an exam list: checked / no code on the list';
foreach ($byExam as $name => $c) {
    $out[] = sprintf('  %-16s %6d / %d', $name, $c['checked'] ?? 0, $c['failed'] ?? 0);
}
$out[] = '';
$out[] = 'no code on the Medicare exam list, by CPT and codes (most first):';
foreach ($byCptCode as $key => $count) {
    $out[] = sprintf('  %6d  %s', $count, $key);
}
file_put_contents($base . '.summary.txt', implode("\n", $out) . "\n");
fwrite(STDERR, sprintf("%d charges checked, %d fail; wrote %s.summary.txt (codes only) and %s.detail.csv (patient data)\n", $n['checked'], $n['fail'], $base, $base));
