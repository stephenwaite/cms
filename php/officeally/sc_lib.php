<?php
/**
 * Office Ally Service Center (sc.officeally.com) API helpers, shared by
 * sc_worklist.php and sc_send_med_recs.php.
 *
 * The Service Center replaced the classic attachment pages; its API lives on
 * x01.officeally.com/clearinghouse-manager and takes a Bearer token from
 * Office Ally's Auth0 login (auth.officeally.com). Tokens last 15 minutes.
 * Either:
 *   - OA_JWT holds a token copied from a logged-in browser session, or
 *   - the file in OA_SC_REFRESH_FILE (default ~/.oa_sc_refresh_token) holds a
 *     refresh token, which is traded for a new access token on each run, the
 *     way the Service Center page renews its own. Auth0 rotates refresh
 *     tokens, so the new one is written back to the file every time.
 *     sc_login.php gets the first one. A refresh token copied from the web
 *     page is usually for its general login, which this API refuses (401).
 */

require_once(__DIR__ . '/../../vendor/autoload.php');

use GuzzleHttp\Client;

const SC_API_BASE = 'https://x01.officeally.com/clearinghouse-manager/';
const SC_ORIGIN   = 'https://sc.officeally.com';

// Auth0 token endpoint and the Service Center's public client id (the azp
// claim of its access tokens)
const SC_AUTH_TOKEN_URL = 'https://auth.officeally.com/oauth/token';
const SC_AUTH_CLIENT_ID = '9M1PLVJJHSDYW7pu1bQd45xOACrrjeLi';

// What the Service Center page asks for when it calls this API, from its
// main script (2026-12-24)
const SC_AUTH_AUTHORIZE_URL = 'https://auth.officeally.com/authorize';
const SC_AUTH_REDIRECT_URI  = SC_ORIGIN . '/';
const SC_AUTH_AUDIENCE      = 'rt_clearinghouse_manager';
const SC_AUTH_SCOPE         = 'openid profile email send:realtime read:transactions send:claim '
    . 'send:realtime-queue offline_access';

// X12 PWK01 "OZ" (support data for claim), same code as the classic API
const SC_ATTACH_TYPE_OZ = '164';

// statusId of an accepted claim ("Passed"), same as the classic API
const SC_STATUS_ACCEPTED = 110;

/**
 * Field names on a Transaction/claim/search row (an unpaged JSON list),
 * from a --keys run on 2026-12-14. The first name present wins. The upload's
 * claimFormType is the row's claimType (3 = professional here), and its
 * payerMemberId is the row's memberId (OA's payer id, not the patient's;
 * the patient's is insuredId).
 */
const SC_FIELDS = [
    'claimId'            => ['claimId'],
    'formType'           => ['claimType'],
    'payerMemberId'      => ['memberId'],
    'payerName'          => ['payerName', 'payerId'],
    'accountNo'          => ['patientAccountNumber'],
    'dos'                => ['fromDate'],
    'received'           => ['dateReceived'],
    'statusId'           => ['statusId'],
    'attachmentCount'    => ['attachmentsCount'],
    'acceptsAttachments' => ['acceptsAttachments'],
    'totalCharge'        => ['totalCharges'],
    'patientLast'        => ['patientLastName'],
    'patientFirst'       => ['patientFirstName'],
];

/**
 * Minutes until the token's exp claim, or null when it has none.
 */
function sc_token_minutes_left(string $jwt): ?float
{
    $parts = explode('.', $jwt);
    $payload = json_decode((string) base64_decode(strtr($parts[1] ?? '', '-_', '+/')), true);
    if (!is_array($payload) || !isset($payload['exp'])) {
        return null;
    }
    return ($payload['exp'] - time()) / 60;
}

function sc_refresh_file(): string
{
    return getenv('OA_SC_REFRESH_FILE') ?: (getenv('HOME') . '/.oa_sc_refresh_token');
}

/**
 * Trades the refresh token in $file for an access token, and writes the
 * rotated refresh token back to $file (in place, so the file keeps its mode).
 */
function sc_refresh_access_token(string $file, ?Client $http = null): string
{
    $refresh = trim((string) @file_get_contents($file));
    if ($refresh === '') {
        throw new RuntimeException("No refresh token in {$file}");
    }

    $http ??= new Client(['timeout' => 30]);
    try {
        $res = $http->post(SC_AUTH_TOKEN_URL, [
            'json' => [
                'grant_type'    => 'refresh_token',
                'client_id'     => SC_AUTH_CLIENT_ID,
                'refresh_token' => $refresh,
            ],
            'headers' => ['Origin' => SC_ORIGIN, 'Referer' => SC_ORIGIN . '/'],
        ]);
    } catch (\GuzzleHttp\Exception\RequestException $e) {
        $body = $e->getResponse() ? json_decode((string) $e->getResponse()->getBody(), true) : null;
        $why  = is_array($body) ? trim(($body['error'] ?? '') . ': ' . ($body['error_description'] ?? ''), ': ') : $e->getMessage();
        throw new RuntimeException("Token refresh refused ({$why}). Run sc_login.php for a new one.");
    }

    $tokens = json_decode((string) $res->getBody(), true);
    if (empty($tokens['access_token'])) {
        throw new RuntimeException("Token refresh returned no access_token");
    }
    if (!empty($tokens['refresh_token']) && $tokens['refresh_token'] !== $refresh) {
        if (file_put_contents($file, $tokens['refresh_token'] . "\n", LOCK_EX) === false) {
            throw new RuntimeException("Could not save the rotated refresh token to {$file}; "
                . "the old one no longer works. Run sc_login.php for a new one.");
        }
    }
    sc_require_api_token($tokens['access_token']);
    return $tokens['access_token'];
}

/**
 * Refuses an access token that is not for this API. Without an audience Auth0
 * hands out an encrypted one (5 parts), which the API answers with a bare 401.
 */
function sc_require_api_token(string $jwt): void
{
    $parts  = explode('.', $jwt);
    $claims = count($parts) === 3
        ? json_decode((string) base64_decode(strtr($parts[1], '-_', '+/')), true) : null;
    if (!in_array(SC_AUTH_AUDIENCE, (array) ($claims['aud'] ?? []), true)) {
        throw new RuntimeException("Office Ally's token is not for the claims API ("
            . SC_AUTH_AUDIENCE . "). Run sc_login.php for a new refresh token.");
    }
}

function sc_base64url(string $bytes): string
{
    return rtrim(strtr(base64_encode($bytes), '+/', '-_'), '=');
}

/**
 * Login link for a refresh token of the script's own (authorization code
 * with PKCE, the way the page logs in).
 */
function sc_login_url(string $state, string $verifier): string
{
    return SC_AUTH_AUTHORIZE_URL . '?' . http_build_query([
        'client_id'             => SC_AUTH_CLIENT_ID,
        'response_type'         => 'code',
        'redirect_uri'          => SC_AUTH_REDIRECT_URI,
        'audience'              => SC_AUTH_AUDIENCE,
        'scope'                 => SC_AUTH_SCOPE,
        'state'                 => $state,
        'code_challenge'        => sc_base64url(hash('sha256', $verifier, true)),
        'code_challenge_method' => 'S256',
    ], '', '&', PHP_QUERY_RFC3986);
}

/**
 * The login code in the address Office Ally sent the browser back to.
 */
function sc_code_from_redirect(string $url, string $state): string
{
    parse_str((string) parse_url(trim($url), PHP_URL_QUERY), $q);
    if (isset($q['error'])) {
        throw new RuntimeException("Login refused: {$q['error']}: " . ($q['error_description'] ?? ''));
    }
    if (empty($q['code'])) {
        throw new RuntimeException("No code= in that address");
    }
    if (($q['state'] ?? '') !== $state) {
        throw new RuntimeException("That address is from another login, not this run's link");
    }
    return $q['code'];
}

/**
 * Trades a login code for tokens and saves the refresh token to $file. The
 * file is left alone unless the access token is for this API.
 */
function sc_login_save(string $code, string $verifier, string $file, ?Client $http = null): string
{
    $http ??= new Client(['timeout' => 30]);
    $res = $http->post(SC_AUTH_TOKEN_URL, [
        'http_errors' => false,
        'json' => [
            'grant_type'    => 'authorization_code',
            'client_id'     => SC_AUTH_CLIENT_ID,
            'code'          => $code,
            'code_verifier' => $verifier,
            'redirect_uri'  => SC_AUTH_REDIRECT_URI,
        ],
        'headers' => ['Origin' => SC_ORIGIN, 'Referer' => SC_ORIGIN . '/'],
    ]);
    $tokens = json_decode((string) $res->getBody(), true);
    if (empty($tokens['access_token'])) {
        throw new RuntimeException("Login code refused (HTTP " . $res->getStatusCode() . ' '
            . ($tokens['error'] ?? '') . ': ' . ($tokens['error_description'] ?? '') . ')');
    }
    sc_require_api_token($tokens['access_token']);
    if (empty($tokens['refresh_token'])) {
        throw new RuntimeException("Login gave no refresh token");
    }
    if (file_put_contents($file, $tokens['refresh_token'] . "\n", LOCK_EX) === false) {
        throw new RuntimeException("Could not save the refresh token to {$file}");
    }
    return $tokens['access_token'];
}

/**
 * HTTP client with a Bearer token: OA_JWT when it has at least $needMinutes
 * left, else a fresh one from the refresh token file. Stops when neither
 * works, so a batch does not fail halfway on a 401.
 */
function sc_client(float $needMinutes = 1): Client
{
    $jwt  = getenv('OA_JWT') ?: '';
    $left = $jwt !== '' ? sc_token_minutes_left($jwt) : null;
    $file = sc_refresh_file();

    if ($jwt === '' || ($left !== null && $left < $needMinutes)) {
        if (is_readable($file)) {
            try {
                $jwt = sc_refresh_access_token($file);
            } catch (RuntimeException $e) {
                fwrite(STDERR, $e->getMessage() . "\n");
                exit(1);
            }
        } else {
            fwrite(STDERR, $jwt === '' ? "OA_JWT is not set" : ($left <= 0
                ? sprintf("OA_JWT expired %.0f minute(s) ago", -$left)
                : sprintf("OA_JWT has only %.1f minute(s) left", $left)));
            fwrite(STDERR, " and there is no refresh token in {$file}.\n"
                . "Copy a fresh OA_JWT from sc.officeally.com.\n");
            exit(1);
        }
    }

    return new Client([
        'base_uri' => SC_API_BASE,
        'timeout'  => 60,
        'headers'  => [
            'Authorization' => 'Bearer ' . $jwt,
            'Accept'        => 'application/json, text/plain, */*',
            'Origin'        => SC_ORIGIN,
            'Referer'       => SC_ORIGIN . '/',
        ],
    ]);
}

/**
 * Value of a logical field (a key of SC_FIELDS), or null when the row has
 * none of its names.
 */
function sc_field(array $row, string $field): mixed
{
    foreach (SC_FIELDS[$field] as $name) {
        if (array_key_exists($name, $row)) {
            return $row[$name];
        }
    }
    return null;
}

/**
 * Stops with the row's key list when a field the caller needs is missing,
 * so a renamed field fails loudly instead of matching nothing.
 *
 * @param string[] $fields
 */
function sc_require_fields(array $row, array $fields): void
{
    $missing = array_values(array_filter(
        $fields,
        fn($f) => !array_intersect(SC_FIELDS[$f], array_keys($row))
    ));
    if ($missing) {
        fwrite(STDERR, "Search rows have no field for: " . implode(', ', $missing) . "\n");
        fwrite(STDERR, "Row keys: " . implode(', ', array_keys($row)) . "\n");
        fwrite(STDERR, "Add the right name to SC_FIELDS in sc_lib.php.\n");
        exit(1);
    }
}

/**
 * The raw decoded search response for claims received in the last $daysBack
 * days, with the same date window the Service Center sends.
 */
function sc_search_raw(Client $client, int $daysBack): mixed
{
    $utc  = new DateTimeZone('UTC');
    $to   = new DateTimeImmutable('today', $utc);
    $from = $to->modify("-{$daysBack} days");

    $res = $client->post('Transaction/claim/search', [
        'json' => [
            'fromDate' => $from->format('Y-m-d') . 'T00:00:00.000Z',
            'toDate'   => $to->format('Y-m-d') . 'T23:59:59.999Z',
            'dateType' => 0,
        ],
    ]);

    return json_decode((string) $res->getBody(), true);
}

/**
 * The claim rows in a search response: the response itself when it is a
 * list, else its first list-valued member.
 */
function sc_rows(mixed $decoded): array
{
    if (!is_array($decoded)) {
        return [];
    }
    if (array_is_list($decoded)) {
        return $decoded;
    }
    foreach (['results', 'items', 'data', 'claims'] as $k) {
        if (isset($decoded[$k]) && is_array($decoded[$k]) && array_is_list($decoded[$k])) {
            return $decoded[$k];
        }
    }
    foreach ($decoded as $v) {
        if (is_array($v) && array_is_list($v)) {
            return $v;
        }
    }
    return [];
}

/**
 * Warns when the response reports more claims than it returned (a paged
 * response would hide claims from the worklist and the PCN match).
 */
function sc_warn_if_paged(mixed $decoded, int $rowCount): void
{
    if (!is_array($decoded) || array_is_list($decoded)) {
        return;
    }
    foreach (['totalCount', 'total', 'totalRecords', 'count'] as $k) {
        if (isset($decoded[$k]) && is_numeric($decoded[$k]) && (int) $decoded[$k] > $rowCount) {
            fwrite(STDERR, "Warning: search says {$k}={$decoded[$k]} but returned {$rowCount} rows; "
                . "results look paged.\n");
            return;
        }
    }
}

/**
 * Search claims and return the rows, exiting with a message on HTTP errors.
 */
function sc_search(Client $client, int $daysBack): array
{
    try {
        $decoded = sc_search_raw($client, $daysBack);
    } catch (\GuzzleHttp\Exception\RequestException $e) {
        sc_http_exit($e);
    }
    $rows = sc_rows($decoded);
    sc_warn_if_paged($decoded, count($rows));
    return $rows;
}

function sc_http_exit(\GuzzleHttp\Exception\RequestException $e): never
{
    $status = $e->getResponse() ? $e->getResponse()->getStatusCode() : 0;
    if ($status === 401) {
        fwrite(STDERR, "OA JWT rejected (401). Copy a fresh OA_JWT from sc.officeally.com.\n");
    } else {
        fwrite(STDERR, "OA API error HTTP {$status}: " . $e->getMessage() . "\n");
    }
    exit(1);
}

/**
 * Prints the layout of a search response (keys, row count, and the
 * non-identifying fields of the first row) without patient data.
 */
function sc_print_keys(mixed $decoded): void
{
    $rows = sc_rows($decoded);
    echo "Top level: " . (is_array($decoded) && array_is_list($decoded)
        ? 'list' : implode(', ', array_keys((array) $decoded))) . "\n";
    echo "Rows: " . count($rows) . "\n";
    if (!$rows) {
        return;
    }
    echo "Row keys: " . implode(', ', array_keys($rows[0])) . "\n";
    $safe = array_filter(
        $rows[0],
        fn($k) => preg_match('/status|attach|form|payer|claimid|claimtype|received|dos|service/i', $k)
            && !preg_match('/dob|birth|member|name/i', $k)
            || in_array($k, ['payerName', 'payerMemberId'], true),
        ARRAY_FILTER_USE_KEY
    );
    echo "First row (non-patient fields):\n";
    foreach ($safe as $k => $v) {
        echo "  {$k} = " . json_encode($v) . "\n";
    }
}

/**
 * Uploads one file to a claim. The metaData shape is the one the Service
 * Center sends; the file part is named "files".
 */
function sc_upload(Client $client, array $claim, string $filePath): string
{
    if (!is_readable($filePath)) {
        throw new RuntimeException("Cannot read file: {$filePath}");
    }

    $mimeType = mime_content_type($filePath) ?: 'application/pdf';

    $metaData = [
        'claimId'       => (int) sc_field($claim, 'claimId'),
        'claimFormType' => (int) sc_field($claim, 'formType'),
        'payerMemberId' => (int) sc_field($claim, 'payerMemberId'),
        'status'        => 2,
        'id'            => 0,
        'data' => [
            'attachmentType' => SC_ATTACH_TYPE_OZ,
            'fileType'       => $mimeType,
        ],
    ];

    $res = $client->post('Transaction/attachments/upload', [
        'multipart' => [
            [
                'name'     => 'metaData',
                'contents' => json_encode($metaData, JSON_UNESCAPED_SLASHES),
            ],
            [
                'name'     => 'files',
                'filename' => basename($filePath),
                'contents' => GuzzleHttp\Psr7\Utils::tryFopen($filePath, 'r'),
                'headers'  => ['Content-Type' => $mimeType],
            ],
        ],
    ]);

    return (string) $res->getBody();
}
