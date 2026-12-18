<?php

/**
 * visitno-load - qqq runs it on the RRMC charge file before the load:
 *   visitno-load hosprri
 * lists every patient (MRN) with two visits in the file that came with
 * different RRMC insurance codes: the charges of one person should not go
 * out to two insurances, so those visits need a look before they bill.
 * when there are any, they are also kept as filevisitno-MMDDYY-HHMMSS in the
 * current folder (patient data, like the other tracking files), and the
 * coder is asked whether to go on: n exits 1, so qqq stops. with no
 * terminal to ask on, it goes on. reads only: the charge file is not changed.
 */

if ($argc < 2 || !is_readable($argv[1])) {
    fwrite(STDERR, "visitno-load: cannot read " . ($argv[1] ?? '(no file given)') . "\n");
    exit(1);
}

$lines = file($argv[1]);
if ($lines === false) {
    fwrite(STDERR, "visitno-load: cannot read {$argv[1]}\n");
    exit(1);
}

// $visits[mrn][visitno] = rrmc ins code of that visit
$visits = [];
// each mismatch once: mrn, earlier visit, its ins code, later visit, its ins code
$mismatches = [];
$seen = [];
$visitno = '';
$rrmc_ins_code = '';
foreach ($lines as $line) {
    if (substr($line, 0, 2) == '##') {
        $visitno = substr($line, 2, 8);
        $rrmc_ins_code = trim(substr($line, 296, 5));
    }

    if (substr($line, 0, 2) == '++') {
        $mrn = substr($line, 849, 8);
        foreach ($visits[$mrn] ?? [] as $other_visitno => $other_ins_code) {
            $key = "$mrn|$other_visitno|$visitno";
            if ($other_visitno != $visitno && $other_ins_code != $rrmc_ins_code && !isset($seen[$key])) {
                $seen[$key] = true;
                $mismatches[] = [$mrn, $other_visitno, $other_ins_code, $visitno, $rrmc_ins_code];
            }
        }
        $visits[$mrn][$visitno] = $rrmc_ins_code;
    }
}

if ($mismatches === []) {
    exit(0);
}

echo "\n";
foreach ($mismatches as [$mrn, $first_visit, $first_ins, $later_visit, $later_ins]) {
    echo "*** uh oh, mrn $mrn: visit $later_visit has rrmc ins code $later_ins, visit $first_visit has $first_ins\n";
}
echo "*** which means we were given different insurances for distinct charges for the same person and should be remedied.\n";

$out = 'filevisitno-' . date('mdy-His');
$fh = fopen($out, 'w');
if ($fh === false) {
    echo "*** could not write $out\n";
} else {
    fputcsv($fh, ['mrn', 'visit', 'rrmc ins code', 'other visit', 'other rrmc ins code'], ',', '"', '');
    foreach ($mismatches as [$mrn, $first_visit, $first_ins, $later_visit, $later_ins]) {
        fputcsv($fh, [$mrn, $later_visit, $later_ins, $first_visit, $first_ins], ',', '"', '');
    }
    fclose($fh);
    echo "*** " . count($mismatches) . " listed in $out\n";
}

$tty = @fopen('/dev/tty', 'r+');
if ($tty === false) {
    echo "*** no terminal to ask on, going on with the load\n";
    exit(0);
}
fwrite($tty, "\nEnter = go on with the load, n = stop here: ");
$answer = strtolower(trim((string) fgets($tty)));
fclose($tty);
if ($answer === 'n') {
    echo "stopped at visitno-load, as asked\n";
    exit(1);
}
exit(0);
