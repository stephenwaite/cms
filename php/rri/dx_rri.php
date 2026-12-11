<?php

/**
 * The diagnoses of a Rutland charge read from its report, and whether they can go on the
 * charge without a coder: what dx_charnew.php (the charges waiting in charnew) and
 * dx_compare_rri.php (charges the coders already coded) share, so the comparison scores the
 * rule that codes.
 *
 * A charge is coded without a coder when it has exactly one report, the answer's first code
 * is high confidence and the codes pass the checks of the coders' workbook (dxDecide() with
 * no codes from the facility to fall back on: Rutland sends none). Everything else is left to
 * a coder, with the reason.
 *
 * The report is found by the visit, the date of service and the CPT: the charge carries no
 * accession. So the report is the charge's only when the visit has one such exam that day:
 * one charge with those three (same_exam, counted by the caller over every charge it knows)
 * and one report with them. The same exam twice on a visit in a day is left to a coder, also
 * when only one of the two reports is there yet.
 */

declare(strict_types=1);

require_once __DIR__ . '/dx_run.php';
require_once __DIR__ . '/rri_reports.php';

/**
 * The primary payer's code as the class the workbook's checks go by: medicare, medicare
 * advantage, va ccn, medicaid or other. 003 is Medicare and 004 Vermont Medicaid; Railroad
 * Medicare and the Medicare Advantage plans are the other codes of xxx003c's call back
 * mammogram rule. 225 is VA Community Care (Optum VA CCN): not a Medicare plan, but it follows
 * Medicare's rules (Stephen, 2026-12-07). All but medicaid and other get the Medicare exam
 * lists (dxMedicareRules()). The lists can be set (comma separated) in RRI_MEDICARE_PAYCODES,
 * RRI_MEDICARE_ADV_PAYCODES, RRI_VA_CCN_PAYCODES and RRI_MEDICAID_PAYCODES.
 */
function rriPayerClass(string $paycode): string
{
    static $classes = null;
    if ($classes === null) {
        $classes = [];
        foreach (
            [
                'medicare advantage' => ['RRI_MEDICARE_ADV_PAYCODES', '028,074,079,141,200,245,270,409,663,697,868,912,998'],
                'va ccn' => ['RRI_VA_CCN_PAYCODES', '225'],
                'medicaid' => ['RRI_MEDICAID_PAYCODES', '004'],
                'medicare' => ['RRI_MEDICARE_PAYCODES', '003'],
            ] as $class => [$name, $default]
        ) {
            $set = getenv($name);
            foreach (explode(',', $set === false || trim($set) === '' ? $default : $set) as $code) {
                if (trim($code) !== '') {
                    $classes[trim($code)] = $class;
                }
            }
        }
    }

    return $classes[trim($paycode)] ?? 'other';
}

/**
 * The report of a charge when the visit has exactly one for its CPT on its date of service.
 * Two different reports (the exam done twice that day) cannot be told apart by the charge,
 * so neither is used.
 *
 * @return array{string, string} the report and '', or '' and why there is none to use
 */
function rriOneReport(RriReports $reports, string $acct, string $visit, string $dos, string $cpt): array
{
    $texts = [];
    foreach ($reports->visit($acct, $visit) as $observation) {
        $text = trim($observation['text']);
        if ($observation['date'] === $dos && str_contains($observation['display'], $cpt) && $text !== '') {
            $texts[$text] = true;
        }
    }
    if ($texts === []) {
        return ['', 'no report yet'];
    }
    if (count($texts) > 1) {
        return ['', 'more than one report for this exam on the visit'];
    }

    return [(string) array_key_first($texts), ''];
}

/**
 * What an exam is known by without an accession: the visit, the date of service and the CPT.
 */
function rriExamKey(string $visit, string $dos, string $cpt): string
{
    return trim($visit) . '|' . trim($dos) . '|' . trim($cpt);
}

/**
 * What identifies a charge across runs: the charnew key changes with every load.
 *
 * @param array<string, string> $c
 */
function rriChargeId(array $c): string
{
    return implode('|', [$c['acct'], $c['visit'], $c['dos'], $c['cpt']]);
}

/**
 * A code as charnew keeps it: no dot, seven characters.
 */
function rriCharnewDx(string $code): string
{
    return str_pad(str_replace('.', '', $code), 7);
}

/**
 * Whether these codes go on the charge without a coder.
 *
 * @param list<array{string, string}> $suggested [code with its dot, confidence], in claim order
 * @param ?array<string, true> $valid codes without the dot; null skips the check
 * @param array<string, mixed> $lists
 * @return list<string> why a coder has to code it; [] when the codes can go on the charge
 */
function rriDxWhyCoder(array $suggested, string $cpt, string $paycode, ?array $valid, array $lists): array
{
    [$posts, $why] = dxDecide($suggested, [], [$cpt], rriPayerClass($paycode), '', $valid, $lists);
    if ($posts === 'suggestion') {
        return [];
    }

    // dxDecide adds that the facility sent no diagnosis to fall back on: always so here.
    return array_values(array_filter($why, static fn (string $w): bool => $w !== 'Gifford sent no diagnosis'));
}

/**
 * The codes an auto-coded charge posts with: the first code (dxDecide() wants it high
 * confidence), then the others the model was also sure of, high confidence, at most two in all
 * (charnew keeps CD-DIAG and CD-DX2). A medium or low second code is left off the claim
 * (Stephen, 2026-12-07: a low R91.8 behind a high R06.02 on a 71045); the saved answer keeps
 * it. A symptom (R00-R69) is left off as well when the first code is a diagnosis, any code
 * but an R or a Z one: the finding answers the symptom the study was ordered for, and the
 * coders took the symptom off in the review (2026-12-11: R10.11 behind K76.0; ICD-10-CM
 * outpatient guideline IV.K). An abnormal-finding code (R70-R99) still follows a diagnosis,
 * and a symptom still follows another R code or a screening code. Chosen before the checks,
 * so they check what posts.
 *
 * @param list<array{string, string}> $codes [code, confidence], in the model's order
 * @return list<array{string, string}>
 */
function rriDxPosting(array $codes): array
{
    $posting = array_slice($codes, 0, 1);
    $diagnosisFirst = $posting !== [] && preg_match('/^[A-QS-Y]/', $posting[0][0]) === 1;
    foreach (array_slice($codes, 1) as $code) {
        if ($diagnosisFirst && preg_match('/^R[0-6]\d/', $code[0]) === 1) {
            continue;
        }
        if (count($posting) < 2 && $code[1] === 'high') {
            $posting[] = $code;
        }
    }

    return $posting;
}

/**
 * Read the report of each charge and decide.
 *
 * @param list<array<string, mixed>> $charges each with acct, visit, dos, cpt, paycode,
 *        clinical and admit (the last two may be '') and same_exam: how many charges share its
 *        visit, date of service and CPT, itself included (rriSameExam())
 * @param array<string, mixed> $lists dxLoadLists()
 * @param ?array<string, true> $valid
 * @param array<string, list<array{string, string}>> $saved answers kept from earlier runs, by
 *        rriChargeId(): those charges are decided from them and nothing is fetched or sent
 * @return array<int, array{decision: string, why: list<string>, codes: list<array{string, string}>, posts?: list<array{string, string}>, asked: bool}>
 *         by the charge's index. decision is autocode, coder, no report (none yet, or more
 *         than one) or failed (the request did; asked again by the next run). codes are all
 *         the model gave; posts (when it answered) are the ones a charge coded from the report
 *         posts with (rriDxPosting()). asked is true when the answer came from a request of
 *         this run.
 */
function rriDxDecideAll(
    array $charges,
    array $lists,
    ?array $valid,
    string $model,
    string $effort,
    int $workers,
    string $resultsPath,
    array $saved = []
): array {
    $additions = icd10CoderAdditions($lists['quick_pick']);
    $reports = null;
    $requests = [];
    $second = [];
    $decided = [];
    $codes = [];
    foreach ($charges as $i => $c) {
        if ((int) $c['same_exam'] !== 1) {
            $decided[$i] = ['decision' => 'coder', 'why' => ['more than one charge for this exam on the visit'], 'codes' => [], 'asked' => false];
            continue;
        }
        $before = $saved[rriChargeId($c)] ?? null;
        if ($before !== null) {
            $codes[$i] = $before;
            continue;
        }
        $reports ??= new RriReports();
        [$report, $why] = rriOneReport($reports, $c['acct'], $c['visit'], $c['dos'], $c['cpt']);
        if ($report === '') {
            $decided[$i] = ['decision' => 'no report', 'why' => [$why], 'codes' => [], 'asked' => false];
            continue;
        }
        $id = sprintf('c%05d', $i);
        $notes = dxExamFor($lists, [$c['cpt']])['notes'] ?? [];
        $indication = trim($c['clinical'] . ($c['admit'] === '' ? '' : '; admitting diagnosis: ' . $c['admit']), '; ');
        $requests[$id] = icd10Request($model, $effort, [$c['cpt']], $report, $additions, '', $notes);
        $second[$id] = icd10Request($model, $effort, [$c['cpt']], $report, $additions, $indication === '' ? DX_NO_INDICATION : $indication, $notes);
    }
    $twice = count(array_filter($decided, static fn (array $d): bool => $d['decision'] === 'coder'));
    fwrite(STDERR, sprintf(
        "%d charges: %d answered by an earlier run (nothing sent), %d reports to read, %d with no report to use, %d the same exam twice on the visit (not read)\n",
        count($charges),
        count($codes),
        count($requests),
        count($decided) - $twice,
        $twice
    ));
    // A results file that is already there is a run being finished: what it answered is kept.
    $results = dxLoadResults($resultsPath);
    $todo = array_values(array_filter(
        array_map('strval', array_keys($requests)),
        static fn (string $id): bool => ($results[$id]['outcome'] ?? '') !== 'succeeded'
    ));
    if ($todo !== []) {
        dxSendAll($requests, $second, $todo, $resultsPath, $workers, DX_MAX_CODES);
        $results = dxLoadResults($resultsPath);
    }
    foreach ($charges as $i => $c) {
        if (isset($decided[$i])) {
            continue;
        }
        $asked = !isset($codes[$i]);
        if ($asked) {
            $r = $results[sprintf('c%05d', $i)] ?? null;
            if ($r === null || ($r['outcome'] ?? '') !== 'succeeded') {
                $decided[$i] = ['decision' => 'failed', 'why' => [(string) ($r['note'] ?? $r['outcome'] ?? 'no answer')], 'codes' => [], 'asked' => true];
                continue;
            }
            $codes[$i] = [];
            foreach ($r['codes'] as $code) {
                $norm = dxNorm((string) $code['code']);
                $codes[$i][] = [$norm !== '' ? $norm : (string) $code['code'], (string) $code['confidence']];
            }
        }
        if (array_filter($codes[$i], static fn (array $code): bool => dxNorm($code[0]) !== $code[0]) !== []) {
            // Not dropped and the rest used: the order of the codes is part of the answer.
            $decided[$i] = ['decision' => 'coder', 'why' => ['a code is not shaped like ICD-10-CM'], 'codes' => $codes[$i], 'asked' => $asked];
            continue;
        }
        $posting = rriDxPosting($codes[$i]);
        $why = rriDxWhyCoder($posting, $c['cpt'], $c['paycode'], $valid, $lists);
        $decided[$i] = ['decision' => $why === [] ? 'autocode' : 'coder', 'why' => $why, 'codes' => $codes[$i], 'posts' => $posting, 'asked' => $asked];
    }
    ksort($decided);

    return $decided;
}

/**
 * The valid-code list (one code a line, with or without its dot), for the check.
 *
 * @return array<string, true> codes without the dot
 */
function rriLoadValid(string $path): array
{
    $lines = is_readable($path) ? file($path, FILE_IGNORE_NEW_LINES | FILE_SKIP_EMPTY_LINES) : false;
    if ($lines === false || $lines === []) {
        dxFail("cannot read the valid-code list $path");
    }
    $valid = [];
    foreach ($lines as $line) {
        $code = str_replace('.', '', strtoupper(trim(explode("\t", $line)[0])));
        if ($code !== '') {
            $valid[$code] = true;
        }
    }

    return $valid;
}
