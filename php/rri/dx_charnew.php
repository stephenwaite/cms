<?php

/**
 * Read the diagnoses of the charnew charges waiting to be coded from their reports and list
 * the ones that can be coded without a coder (rri-dx-autocode runs it between dxa001 and
 * dxa002).
 *
 *   php dx_charnew.php <dxa001 extract> <answers out> --charges <dxa001 charge list>
 *           --lists gifford-dx-lists.json [--valid icd10_valid.txt] [--model M] [--effort E]
 *           [--workers 4] [--saved dx-suggested.jsonl] [--refresh]
 *
 * in:  dxa001 lines - key(11) acct(8) visitno(7) dos(8) cpt(5) paycode(3) dob(8)
 *      clinical(40) admit diag(23) docr(3)
 *      --charges: dxa001's list of every charnew charge - visitno(7) dos(8) cpt(5). The report
 *      is found by those three, so a charge that shares them with another one (the exam done
 *      twice on the visit that day, or billed on two lines) is left to the coder unread.
 * out: one line per charge to code, for dxa002 - key(11) dx1(7) dx2(7), the codes as charnew
 *      keeps them (no dot); dx2 is spaces when there is one code.
 *
 * The report comes from the RRI site as reads.php gets it; then one request per charge
 * through the Messages API, in the coders' two steps (the report and the CPT; once more with
 * the clinical line and admitting diagnosis when the report alone gave no codeable reason).
 * No names, numbers or dates are sent. A charge is written out when it has exactly one
 * report, the first code is high confidence and the codes pass the checks of the coders'
 * workbook (--lists; --valid adds the valid-code list). It is written with the first code and
 * a second only when that one is high confidence too and is not a symptom behind a diagnosis
 * (rriDxPosting()). Any other charge is left out and
 * stays with the coder in xxx003c; one with no report yet, or whose request failed, is tried
 * again by the next run.
 *
 * Every answer is saved, by charge, in dx-suggested.jsonl in the current directory (--saved
 * names another file; PATIENT DATA): the charnew key, account, visit, date of service, CPT,
 * the codes with their confidence and rationale, what was decided and why. A charge found
 * there is not fetched or sent again: its saved codes are decided on again with today's
 * lists (--refresh asks again anyway). That file is also the record of why a charge was
 * coded as it was, which charnew does not keep. The answers as they came are in
 * dx-charnew-<time>.results.jsonl (PATIENT DATA). Counts go to stdout. Needs
 * ANTHROPIC_API_KEY and reads.php's environment.
 */

declare(strict_types=1);

require_once __DIR__ . '/dx_rri.php';

[$positional, $options] = dxArgs(array_slice($argv, 1), ['refresh']);
if (count($positional) !== 2 || !isset($options['lists'], $options['charges'])) {
    dxFail('usage: php dx_charnew.php <dxa001 extract> <answers out> --charges <dxa001 charge list> --lists gifford-dx-lists.json [--valid F] [--model M] [--effort E] [--workers 4] [--saved FILE] [--refresh]');
}
[$extractPath, $answersPath] = $positional;
$lines = file($extractPath, FILE_IGNORE_NEW_LINES);
if ($lines === false) {
    dxFail("cannot read $extractPath");
}
$every = is_readable($options['charges']) ? file($options['charges'], FILE_IGNORE_NEW_LINES) : false;
if ($every === false) {
    dxFail("cannot read {$options['charges']}");
}
$sameExam = array_count_values(array_map(
    static fn (string $l): string => rriExamKey(substr(str_pad($l, 20), 0, 7), substr(str_pad($l, 20), 7, 8), substr(str_pad($l, 20), 15, 5)),
    array_values(array_filter($every, static fn (string $l): bool => trim($l) !== ''))
));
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

$charges = [];
$bad = 0;
foreach ($lines as $line) {
    if (trim($line) === '') {
        continue;
    }
    $line = str_pad($line, 116);
    $c = [
        'key' => substr($line, 0, 11), 'acct' => trim(substr($line, 11, 8)), 'visit' => trim(substr($line, 19, 7)),
        'dos' => substr($line, 26, 8), 'cpt' => trim(substr($line, 34, 5)), 'paycode' => substr($line, 39, 3),
        'clinical' => trim(substr($line, 50, 40)), 'admit' => trim(substr($line, 90, 23)),
    ];
    if ($c['acct'] === '' || $c['visit'] === '' || $c['cpt'] === '' || preg_match('/^\d{8}$/', $c['dos']) !== 1) {
        $bad++;
        continue;
    }
    // A charge missing from the list of all of them cannot be shown to be the only one.
    $c['same_exam'] = $sameExam[rriExamKey($c['visit'], $c['dos'], $c['cpt'])] ?? 0;
    $charges[] = $c;
}
echo sprintf("dx_charnew: %d charges to read, %d lines not usable\n", count($charges), $bad);
if ($charges === []) {
    file_put_contents($answersPath, '');
    exit(0);
}

// What was answered before, by charge: asked once, not sent again.
$savedPath = $options['saved'] ?? 'dx-suggested.jsonl';
$saved = [];
if (!isset($options['refresh'])) {
    foreach (is_file($savedPath) ? (file($savedPath, FILE_IGNORE_NEW_LINES | FILE_SKIP_EMPTY_LINES) ?: []) : [] as $line) {
        $r = json_decode($line, true);
        if (is_array($r) && isset($r['charge']) && is_array($r['codes'] ?? null)) {
            $saved[(string) $r['charge']] = array_map(static fn (array $c): array => [(string) $c['code'], (string) $c['confidence']], $r['codes']);
        }
    }
}

$resultsPath = 'dx-charnew-' . date('Ymd-His') . '.results.jsonl';
$decided = rriDxDecideAll($charges, $lists, $valid, $model, $effort, max(1, (int) ($options['workers'] ?? 4)), $resultsPath, $saved);
$results = dxLoadResults($resultsPath);

$out = '';
$tally = [];
$reasons = [];
$keep = null;
foreach ($charges as $i => $c) {
    $d = $decided[$i];
    $tally[$d['decision']] = ($tally[$d['decision']] ?? 0) + 1;
    foreach ($d['decision'] === 'coder' ? $d['why'] : [] as $why) {
        $reasons[$why] = ($reasons[$why] ?? 0) + 1;
    }
    if ($d['asked'] && $d['decision'] !== 'failed') {
        $keep ??= measOpenPrivate($savedPath, 'a');
        fwrite($keep, json_encode([
            'charge' => rriChargeId($c), 'asked' => date('Y-m-d H:i:s'), 'key' => $c['key'], 'acct' => $c['acct'],
            'visit' => $c['visit'], 'dos' => $c['dos'], 'cpt' => $c['cpt'], 'paycode' => $c['paycode'],
            'codes' => array_map(
                static fn (array $code, array $kept): array => [
                    'code' => $kept[0], 'confidence' => $kept[1], 'rationale' => (string) ($code['rationale'] ?? ''),
                ],
                $results[sprintf('c%05d', $i)]['codes'],
                $d['codes']
            ),
            'posts' => array_column($d['posts'] ?? [], 0),
            'decision' => $d['decision'], 'why' => $d['why'],
        ], JSON_UNESCAPED_SLASHES | JSON_UNESCAPED_UNICODE) . "\n");
    }
    if ($d['decision'] === 'autocode') {
        $posts = $d['posts'] ?? [];
        $out .= $c['key'] . rriCharnewDx($posts[0][0]) . (isset($posts[1]) ? rriCharnewDx($posts[1][0]) : str_repeat(' ', 7)) . "\n";
    }
}
if ($keep !== null) {
    fclose($keep);
}
file_put_contents($answersPath, $out);
echo sprintf(
    "dx_charnew: %d to code from the report, %d left to the coder, %d with no report to use, %d requests failed (tried again next run)\n",
    $tally['autocode'] ?? 0,
    $tally['coder'] ?? 0,
    $tally['no report'] ?? 0,
    $tally['failed'] ?? 0
);
arsort($reasons);
foreach ($reasons as $why => $n) {
    echo sprintf("  left to the coder: %s %d\n", $why, $n);
}
if (($tally['failed'] ?? 0) > 0 && ($tally['autocode'] ?? 0) + ($tally['coder'] ?? 0) === 0) {
    exit(1);
}
