<?php

/**
 * Check the diagnoses already on Rutland charges against the coders' workbook lists: what
 * the workbook check would have stopped, had the codes a coder typed in xxx003c gone through
 * it. Reads no reports and sends nothing; runs on the billing server, where the unload is.
 *   php dx_check_coded.php UNLOAD --lists gifford-dx-lists.json [--layout charcur|charfile]
 *           [--from YYYYMMDD --to YYYYMMDD] [--valid icd10_valid.txt] [--remits A,B]
 *           [--medicare-remits C] [--out NAME]
 * UNLOAD is a `vutil -unl -t` unload of charcur (the default) or, with --layout charfile, of
 * the day's charfile before it is billed (rri-dx-check, from RRI-254). Without --from and
 * --to every record is taken. Quality-data G-code lines (measure 364/405 and the like) are
 * left out: their diagnosis only rides along. Every other charge in the dates with a
 * diagnosis is checked, as it is billed:
 *   - Medicare, Railroad Medicare and Medicare Advantage primary (rriPayerClass()): when the
 *     workbook has the CPT and the exam is not marked not enforced (Medicare pays without
 *     its list), at least one of the charge's codes is on the exam's list (a code limited to
 *     some of the exam's CPT codes counts only for those), and the exam's rules hold (every
 *     code of "requires", one of "requires_one_of");
 *   - any payer: the first code is not on the cannot-be-primary list;
 *   - Vermont Medicaid primary: the first code is not on the unspecified list;
 *   - with --valid: every code is in the valid-code list.
 * The once-per-lifetime rule needs the patient's history and is not checked. A charge billed
 * with GA, GY or GZ (the denial is expected: Medicare's 75571s go out with GY) is not held to
 * the exam list or its rules.
 * --remits takes unloads of the 835 detail files iedidetl writes (copylib/rri/caredetl.cpy,
 * 278 bytes: /home/rri/caredetl for Medicare, /home/rri/iedidetl for the others), comma
 * separated, and says for each failing charge what came back for its account, date of
 * service and CPT: paid (the sum of the remit lines, takebacks included), taken back (paid
 * once, then recouped to nothing), denied (remit lines that never paid, with their
 * adjustment reason codes), deductible (nothing paid, the allowed amount went to the
 * deductible: PR-1) or no remit; with the modifiers the payer processed the line with.
 * --medicare-remits takes the unload of caredetl, Medicare's own 835 detail: it is read as one
 * of the remit files, and a charge it has a line for counts as Medicare's for the exam list
 * whatever its paycode says now. charcur's paycode is the payer billed now, not the primary:
 * once the primary pays, posting (rrr005, ster005) moves the charge to the secondary, or to
 * 001 when nothing is left to bill, so a paid Medicare charge carries its supplement's code.
 * charfile, before it bills, still has the primary's.
 * It writes, in the current directory (--out names the files, default rri-dx-check-<time>):
 *   NAME.detail.csv    one line per charge that fails (PATIENT DATA: record key, visit, date)
 *   NAME.summary.txt   counts by exam, CPT, reason and code: codes only, the file to copy out
 */

declare(strict_types=1);

require_once __DIR__ . '/dx_rri.php';

/** Columns of the unloads (start, length), from copylib/rri/charcur.cpy and charfile.cpy. */
const DXC_LAYOUTS = [
    'charcur' => [
        'key' => [0, 11], 'dx1' => [26, 7], 'cpt' => [37, 5], 'mods' => [42, 8], 'paycode' => [61, 3], 'dos' => [83, 8],
        'dx2' => [108, 7], 'dx3' => [115, 7], 'dx4' => [133, 7], 'visit' => [144, 7],
    ],
    'charfile' => [
        'key' => [0, 11], 'dx1' => [26, 7], 'cpt' => [37, 5], 'mods' => [42, 8], 'paycode' => [61, 3], 'dos' => [107, 8],
        'dx2' => [129, 7], 'dx3' => [136, 7], 'dx4' => [162, 7], 'visit' => [175, 7],
    ],
];

/** Columns of an iedidetl / caredetl unload (start, length), from copylib/rri/caredetl.cpy. */
const DXC_REMIT = ['garno' => [0, 8], 'dos' => [8, 8], 'cpt' => [16, 5], 'mods' => [21, 4], 'paydate' => [25, 8], 'paid' => [88, 6]];
/** The six adjustments: group (CO, PR, OA, PI) and reason code, 13 bytes each from byte 145. */
const DXC_REMIT_ADJ = [145, 13];

/**
 * A signed display number as the files keep it, two decimals implied: the sign rides on the
 * last digit (ACUCOBOL p-y for minus; the IBM convention {, A-I plus and }, J-R minus too).
 */
function dxcAmount(string $zoned): float
{
    $zoned = trim($zoned);
    if ($zoned === '') {
        return 0.0;
    }
    $last = substr($zoned, -1);
    $sign = 1;
    if (str_contains('pqrstuvwxy', $last)) {
        $last = (string) (ord($last) - ord('p'));
        $sign = -1;
    } elseif (str_contains('}JKLMNOPQR', $last)) {
        $last = $last === '}' ? '0' : (string) (ord($last) - ord('J') + 1);
        $sign = -1;
    } elseif (str_contains('{ABCDEFGHI', $last)) {
        $last = $last === '{' ? '0' : (string) (ord($last) - ord('A') + 1);
    }
    $digits = substr($zoned, 0, -1) . $last;

    return ctype_digit($digits) ? $sign * ((int) $digits) / 100 : 0.0;
}

/**
 * What came back on the remits, by account, date of service and CPT.
 *
 * @param list<string> $paths
 * @param list<string> $medicarePaths Medicare's own 835 detail (caredetl): its lines also mark the charge as Medicare's
 * @return array<string, array{lines: int, paid: float, ever: bool, carcs: array<string, true>, mods: array<string, true>, last: string}>
 */
function dxcLoadRemits(array $paths, array $medicarePaths = []): array
{
    $remits = [];
    foreach ([...$paths, ...$medicarePaths] as $i => $path) {
        $medicare = $i >= count($paths);
        $handle = fopen($path, 'r');
        if ($handle === false) {
            dxFail("cannot read $path");
        }
        $lines = 0;
        while (($line = fgets($handle)) !== false) {
            $line = rtrim($line, "\r\n");
            $f = [];
            foreach (DXC_REMIT as $name => [$start, $length]) {
                $f[$name] = substr($line, $start, $length);
            }
            if (preg_match('/^\d{8}$/', $f['dos']) !== 1) {
                continue;
            }
            $lines++;
            $key = trim($f['garno']) . '|' . $f['dos'] . '|' . trim($f['cpt']);
            $r = $remits[$key] ?? ['lines' => 0, 'paid' => 0.0, 'ever' => false, 'carcs' => [], 'mods' => [], 'last' => ''];
            foreach (str_split($f['mods'], 2) as $mod) {
                if (trim($mod) !== '') {
                    $r['mods'][trim($mod)] = true;
                }
            }
            $r['lines']++;
            $amount = dxcAmount($f['paid']);
            $r['paid'] += $amount;
            $r['ever'] = $r['ever'] || $amount > 0.004;
            $r['last'] = max($r['last'], $f['paydate']);
            [$at, $width] = DXC_REMIT_ADJ;
            for ($i = 0; $i < 6; $i++) {
                $group = trim(substr($line, $at + $i * $width, 2));
                $reason = trim(substr($line, $at + $i * $width + 2, 5));
                if ($group !== '' && $reason !== '') {
                    $r['carcs'][$group . '-' . $reason] = true;
                }
            }
            $remits[$key] = $r;
            if ($medicare) {
                $remits['mcr|' . $key] = ['lines' => 0, 'paid' => 0.0, 'ever' => false, 'carcs' => [], 'mods' => [], 'last' => ''];
            }
            $remits['day|' . trim($f['garno']) . '|' . $f['dos']] ??= ['lines' => 0, 'paid' => 0.0, 'ever' => false, 'carcs' => [], 'mods' => [], 'last' => ''];
            $remits['cpt|' . trim($f['garno']) . '|' . trim($f['cpt'])] ??= ['lines' => 0, 'paid' => 0.0, 'ever' => false, 'carcs' => [], 'mods' => [], 'last' => ''];
        }
        fclose($handle);
        fwrite(STDERR, sprintf("%s: %d remit lines\n", basename($path), $lines));
    }

    return $remits;
}

/**
 * paid, denied or no remit, and the detail for the file.
 *
 * @param ?array<string, array{lines: int, paid: float, ever: bool, carcs: array<string, true>, mods: array<string, true>, last: string}> $remits
 * @return array{string, string, string, string}
 */
function dxcRemitStatus(?array $remits, string $garno, string $dos, string $cpt): array
{
    if ($remits === null) {
        return ['', '', '', ''];
    }
    $r = $remits[$garno . '|' . $dos . '|' . $cpt] ?? null;
    if ($r === null) {
        $near = match (true) {
            isset($remits['day|' . $garno . '|' . $dos]) => 'no remit (other CPT that day)',
            isset($remits['cpt|' . $garno . '|' . $cpt]) => 'no remit (this CPT, other date)',
            default => 'no remit',
        };

        return [$near, '', '', ''];
    }

    $status = match (true) {
        $r['paid'] > 0.004 => 'paid',
        $r['ever'] => 'taken back',
        isset($r['carcs']['PR-1']) => 'deductible',
        default => 'denied',
    };

    return [$status, sprintf('%.2f', $r['paid']), implode(' ', array_keys($r['carcs'])), implode(' ', array_keys($r['mods']))];
}

/**
 * The lists file with the parts dxLoadLists() leaves out: each exam's per-CPT limits and rules.
 *
 * @return array<string, array{name: string, set: array<string, true>, ranges: list<array{string, string}>, only: array<string, list<string>>, requires: list<string>, requires_one_of: list<string>, not_enforced: bool}>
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
            'not_enforced' => ($exam['not_enforced'] ?? false) === true,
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
 * @param bool $denialExpected billed with GA, GY or GZ: the exam list and its rules are not checked
 * @return list<string>
 */
function dxcProblems(array $codes, string $cpt, string $payerClass, array $lists, array $exams, ?array $valid, bool $denialExpected = false): array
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
    if ($exam !== null && str_starts_with($payerClass, 'medicare') && !$denialExpected && !$exam['not_enforced']) {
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
    dxFail('usage: php dx_check_coded.php UNLOAD --lists gifford-dx-lists.json [--layout charcur|charfile] [--from YYYYMMDD --to YYYYMMDD] [--valid F] [--remits A,B] [--out NAME]');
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
$split = static fn (string $o): array => array_values(array_filter(explode(',', $options[$o] ?? '')));
$remits = isset($options['remits']) || isset($options['medicare-remits']) ? dxcLoadRemits($split('remits'), $split('medicare-remits')) : null;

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
fputcsv($detail, ['key', 'visit', 'dos', 'cpt', 'paycode', 'payer class', 'exam', 'codes', 'problems', 'remit', 'paid', 'adjustments', 'remit modifiers'], ',', '"', '');

$n = ['records' => 0, 'in the dates' => 0, 'quality G-code line' => 0, 'no diagnosis' => 0, 'checked' => 0, 'GA/GY/GZ (denial expected)' => 0, 'medicare by its remit' => 0, 'medicare class' => 0, 'medicare class on an exam list' => 0, 'fail' => 0];
$byReason = [];
$byExam = [];
$byCptCode = [];
$byReasonStatus = [];
$byOther = [];
$coverage = [];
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
    if (!str_starts_with($class, 'medicare') && isset($remits['mcr|' . substr($f['key'], 0, 8) . '|' . $f['dos'] . '|' . $f['cpt']])) {
        $class = 'medicare';
        $n['medicare by its remit']++;
    }
    $exam = $exams[$f['cpt']] ?? null;
    if (str_starts_with($class, 'medicare')) {
        $n['medicare class']++;
        if ($exam !== null) {
            $n['medicare class on an exam list']++;
            $label = $exam['name'] . ($exam['not_enforced'] ? ' (not enforced)' : '');
            $byExam[$label]['checked'] = ($byExam[$label]['checked'] ?? 0) + 1;
        }
    }
    if ($remits !== null) {
        $found = dxcRemitStatus($remits, substr($f['key'], 0, 8), $f['dos'], $f['cpt'])[0];
        $coverage[$class][str_starts_with($found, 'no remit') ? $found : 'found']
            = ($coverage[$class][str_starts_with($found, 'no remit') ? $found : 'found'] ?? 0) + 1;
    }
    $expected = array_intersect(str_split(str_pad($f['mods'], 8), 2), ['GA', 'GY', 'GZ']) !== [];
    if ($expected) {
        $n['GA/GY/GZ (denial expected)']++;
    }
    $why = dxcProblems($codes, $f['cpt'], $class, $lists, $exams, $valid, $expected);
    if ($why === []) {
        continue;
    }
    $n['fail']++;
    [$status, $paid, $carcs, $remitMods] = dxcRemitStatus($remits, substr($f['key'], 0, 8), $f['dos'], $f['cpt']);
    foreach ($why as $w) {
        $reason = preg_replace('/ \(.*\)$/', '', $w);
        $byReason[$reason] = ($byReason[$reason] ?? 0) + 1;
        if ($status !== '') {
            $folded = str_starts_with($status, 'no remit') ? 'no remit' : $status;
            $byReasonStatus[$reason][$folded] = ($byReasonStatus[$reason][$folded] ?? 0) + 1;
        }
    }
    if ($exam !== null && in_array('no code on the Medicare exam list', $why, true)) {
        $byExam[$exam['name']]['failed'] = ($byExam[$exam['name']]['failed'] ?? 0) + 1;
        $key = $f['cpt'] . ' ' . implode('+', $codes) . ($status === '' ? '' : " [$status" . ($carcs === '' ? '' : " $carcs") . ']');
        $byCptCode[$key] = ($byCptCode[$key] ?? 0) + 1;
    }
    $other = array_values(array_filter($why, static fn (string $w): bool => $w !== 'no code on the Medicare exam list'));
    if ($other !== []) {
        $key = $f['cpt'] . ' ' . implode('+', $codes) . ': ' . implode('; ', $other) . ($status === '' ? '' : " [$status" . ($carcs === '' ? '' : " $carcs") . ']');
        $byOther[$key] = ($byOther[$key] ?? 0) + 1;
    }
    fputcsv($detail, [$f['key'], $f['visit'], $f['dos'], $f['cpt'], $f['paycode'], $class, $exam['name'] ?? '', implode(' ', $codes), implode('; ', $why), $status, $paid, $carcs, $remitMods], ',', '"', '');
}
fclose($handle);
fclose($detail);

arsort($byReason);
arsort($byCptCode);
arsort($byOther);
ksort($byExam);
$out = [
    sprintf('dx_check_coded %s: %s %s, dates %s-%s, lists made %s%s', date('Y-m-d H:i'), $options['layout'], basename($positional[0]), $options['from'], $options['to'], $lists['made'], $valid === null ? '' : ', valid-code list on'),
    '',
    'charges: ' . implode(', ', array_map(static fn (string $k, int $v): string => "$k $v", array_keys($n), $n)),
    '',
    'failed, by reason (a charge can have more than one):',
];
foreach ($byReason as $reason => $count) {
    $s = $byReasonStatus[$reason] ?? [];
    $out[] = sprintf('  %6d  %s', $count, $reason) . ($remits === null ? '' : sprintf('  (paid %d, taken back %d, deductible %d, denied %d, no remit %d)', $s['paid'] ?? 0, $s['taken back'] ?? 0, $s['deductible'] ?? 0, $s['denied'] ?? 0, $s['no remit'] ?? 0));
}
if ($remits !== null) {
    $out[] = '';
    $out[] = 'remits found for every checked charge, by payer class:';
    ksort($coverage);
    foreach ($coverage as $class => $c) {
        $all = array_sum($c);
        $out[] = sprintf('  %-20s %6d of %6d found (%.1f%%); not found: %d other CPT that day, %d this CPT other date, %d nothing',
            $class, $c['found'] ?? 0, $all, 100 * ($c['found'] ?? 0) / max(1, $all),
            $c['no remit (other CPT that day)'] ?? 0, $c['no remit (this CPT, other date)'] ?? 0, $c['no remit'] ?? 0);
    }
}
$out[] = '';
$out[] = 'Medicare-class charges on an exam list: checked / no code on the list';
foreach ($byExam as $name => $c) {
    $out[] = sprintf('  %-30s %6d / %d', $name, $c['checked'] ?? 0, $c['failed'] ?? 0);
}
$out[] = '';
$out[] = 'no code on the Medicare exam list, by CPT and codes (most first)' . ($remits === null ? ':' : ', [what the remits say]:');
foreach ($byCptCode as $key => $count) {
    $out[] = sprintf('  %6d  %s', $count, $key);
}
$out[] = '';
$out[] = 'the other reasons, by CPT and codes (most first)' . ($remits === null ? ':' : ', [what the remits say]:');
foreach ($byOther as $key => $count) {
    $out[] = sprintf('  %6d  %s', $count, $key);
}
file_put_contents($base . '.summary.txt', implode("\n", $out) . "\n");
fwrite(STDERR, sprintf("%d charges checked, %d fail; wrote %s.summary.txt (codes only) and %s.detail.csv (patient data)\n", $n['checked'], $n['fail'], $base, $base));
