<?php
/**
 * Logs the Service Center scripts in to Office Ally: prints a login link,
 * takes the address the browser is sent back to, and saves a refresh token
 * for sc_worklist.php and sc_send_med_recs.php.
 *   php sc_login.php
 *
 * The page does not know this login and shows an error or logs in again, so
 * the address has to come from the browser's Network tab.
 */

require_once(__DIR__ . '/sc_lib.php');

$state    = sc_base64url(random_bytes(16));
$verifier = sc_base64url(random_bytes(32));

echo "1. Open a private window, press F12, choose Network, tick Preserve log.\n"
   . "2. Open this link there and log in:\n\n" . sc_login_url($state, $verifier) . "\n\n"
   . "3. Filter the Network list on  code=  and right-click the first row for\n"
   . "   sc.officeally.com, then Copy > Copy URL.\n"
   . "4. Paste it here and press Enter (within a few minutes): ";

try {
    $code = sc_code_from_redirect((string) fgets(STDIN), $state);
    sc_login_save($code, $verifier, sc_refresh_file());
} catch (Throwable $e) {
    fwrite(STDERR, "\n" . $e->getMessage() . "\nNothing saved. Run sc_login.php again.\n");
    exit(1);
}
echo "\nLogged in; refresh token saved to " . sc_refresh_file() . ".\n"
   . "Close the private window without logging out.\n";
