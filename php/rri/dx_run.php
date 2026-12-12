<?php

/**
 * What the scripts that ask for diagnoses from a report share: arguments, the files they write,
 * sending the requests with retries and saving each answer as it arrives. dx_compare.php
 * (Gifford's charge file), dx_charnew.php and dx_compare_rri.php (Rutland's charges) use it.
 */

declare(strict_types=1);

require_once __DIR__ . '/../../vendor/autoload.php';
require_once __DIR__ . '/dx_suggest.php';

use GuzzleHttp\Client;
use GuzzleHttp\Exception\ConnectException;
use GuzzleHttp\Pool;
use GuzzleHttp\Promise\PromiseInterface;
use Psr\Http\Message\ResponseInterface;

const DX_MAX_RETRIES = 5;
const DX_RETRY_STATUS = [429, 500, 502, 503, 504, 529];
const DX_FATAL_STATUS = [400, 401, 403, 404];

/**
 * Says why on stderr and stops. (No `never` return type: this also has to run on PHP 8.0.)
 */
function dxFail(string $message): void
{
    fwrite(STDERR, $message . "\n");
    exit(1);
}

/**
 * @param list<string> $argv after the command
 * @param list<string> $flags options that take no value
 * @return array{list<string>, array<string, string>} positional arguments and --options
 */
function dxArgs(array $argv, array $flags): array
{
    $positional = [];
    $options = [];
    for ($i = 0; $i < count($argv); $i++) {
        $arg = $argv[$i];
        if (!str_starts_with($arg, '--')) {
            $positional[] = $arg;
            continue;
        }
        $name = substr($arg, 2);
        if (in_array($name, $flags, true)) {
            $options[$name] = '1';
            continue;
        }
        if (!isset($argv[$i + 1]) || str_starts_with($argv[$i + 1], '--')) {
            // An unset shell variable (--file $F) leaves the option with nothing after it.
            dxFail("--$name needs a value");
        }
        $options[$name] = $argv[++$i];
    }

    return [$positional, $options];
}

/**
 * The last result recorded for each request id.
 *
 * @return array<string, array<string, mixed>>
 */
function dxLoadResults(string $path): array
{
    $results = [];
    foreach (is_file($path) ? (file($path, FILE_IGNORE_NEW_LINES | FILE_SKIP_EMPTY_LINES) ?: []) : [] as $line) {
        $r = json_decode($line, true);
        if (is_array($r) && isset($r['id'])) {
            $results[(string) $r['id']] = $r;
        }
    }

    return $results;
}

/**
 * Open a run, results or detail file for writing, or stop. The file takes the umask of
 * whoever runs it (0002 on whiterocks: the rri group can read and write it), like the other
 * tracking files of the load. It used to be made 0600, which kept the next coder, and the
 * next run under another login, out of it.
 *
 * @return resource
 */
function dxOpenWrite(string $path, string $mode)
{
    $handle = fopen($path, $mode);
    if ($handle === false) {
        dxFail("cannot write $path");
    }

    return $handle;
}

/**
 * One accession's request, retried on rate limits, overloads and failed connections. Resolves to
 * the plain record kept for it; it never rejects.
 *
 * @param array<string, mixed> $request
 */
function dxAsk(Client $client, string $apiKey, array $request, int $attempt = 0, int $delayMs = 0, int $maxCodes = 0): PromiseInterface
{
    $retry = static fn (int $seconds): PromiseInterface => dxAsk($client, $apiKey, $request, $attempt + 1, $seconds * 1000, $maxCodes);

    return $client->postAsync('/v1/messages', [
        'headers' => ['x-api-key' => $apiKey, 'anthropic-version' => DX_API_VERSION, 'content-type' => 'application/json'],
        'json' => $request,
        'delay' => $delayMs,
    ])->then(
        static function (ResponseInterface $response) use ($retry, $attempt, $maxCodes) {
            $status = $response->getStatusCode();
            $body = json_decode((string) $response->getBody(), true);
            if ($status === 200) {
                return is_array($body) ? icd10ParseResponse($body, $maxCodes) : ['outcome' => 'errored', 'note' => 'the response was not JSON'];
            }
            if (in_array($status, DX_RETRY_STATUS, true)) {
                if ($attempt < DX_MAX_RETRIES) {
                    $after = (int) $response->getHeaderLine('retry-after');

                    return $retry($after > 0 ? min($after, 120) : 2 ** ($attempt + 1));
                }

                return ['outcome' => 'errored', 'note' => $status === 429 ? 'rate limited after retries' : "HTTP $status after retries"];
            }

            return [
                'outcome' => 'errored', 'note' => "HTTP $status", 'fatal' => in_array($status, DX_FATAL_STATUS, true),
                'message' => substr(is_array($body) ? (string) ($body['error']['message'] ?? '') : '', 0, 300),
            ];
        },
        static function (\Throwable $e) use ($retry, $attempt) {
            if ($e instanceof ConnectException && $attempt < DX_MAX_RETRIES) {
                return $retry(2 ** ($attempt + 1));
            }

            return ['outcome' => 'errored', 'note' => $e instanceof ConnectException ? 'connection failed after retries' : 'request failed'];
        }
    );
}

/**
 * The coders' two steps: the request without the facility's indication, and, when that answer
 * shows the report gave no codeable reason, the one with it. The second answer is kept (the
 * first one's codes go along as first_codes); a second request that fails keeps the first.
 *
 * @param array<string, mixed> $request
 * @param ?array<string, mixed> $withIndication null under reads.php's prompt, which has one step
 * @param int $maxCodes the most codes kept from an answer (0: all)
 */
function dxAskTwoSteps(Client $client, string $apiKey, array $request, ?array $withIndication, int $maxCodes = 0): PromiseInterface
{
    return dxAsk($client, $apiKey, $request, 0, 0, $maxCodes)->then(
        static function (array $first) use ($client, $apiKey, $withIndication, $maxCodes) {
            if ($withIndication === null || $first['outcome'] !== 'succeeded' || !icd10NeedsIndication($first['codes'])) {
                return $first;
            }

            return dxAsk($client, $apiKey, $withIndication, 0, 0, $maxCodes)->then(static function (array $second) use ($first): array {
                $usage = $first['usage'];
                foreach ($second['usage'] ?? [] as $name => $n) {
                    $usage[$name] = ($usage[$name] ?? 0) + $n;
                }
                $kept = $second['outcome'] === 'succeeded' ? $second : $first;

                return ['usage' => $usage, 'asked_again' => $second['outcome'], 'first_codes' => $first['codes']] + $kept;
            });
        }
    );
}

/**
 * Ask every request of $todo, appending each answer to the results file as it arrives. The
 * first one is sent alone: a refused key, model or setting stops there, not 1,300 times.
 *
 * @param array<string, array<string, mixed>> $requests by id
 * @param array<string, ?array<string, mixed>> $second by id: the second step's request
 *        (dxAskTwoSteps), or null for one step
 * @param list<string> $todo the ids to ask, in order
 * @param int $cap the most codes kept from an answer (0: all)
 */
function dxSendAll(array $requests, array $second, array $todo, string $resultsPath, int $workers, int $cap): void
{
    $apiKey = (string) getenv('ANTHROPIC_API_KEY');
    if ($apiKey === '' && $todo !== []) {
        dxFail('ANTHROPIC_API_KEY is not set');
    }
    $client = new Client([
        'base_uri' => getenv('ANTHROPIC_BASE_URL') ?: 'https://api.anthropic.com',
        'http_errors' => false, 'timeout' => 600, 'connect_timeout' => 10,
    ]);
    $results = dxOpenWrite($resultsPath, 'a');
    $record = static function (string $id, array $result) use ($results): void {
        fwrite($results, json_encode($result + ['id' => $id], JSON_THROW_ON_ERROR) . "\n");
        fflush($results);
    };

    if ($todo !== []) {
        $first = dxAskTwoSteps($client, $apiKey, $requests[$todo[0]], $second[$todo[0]] ?? null, $cap)->wait();
        $record($todo[0], $first);
        if ($first['fatal'] ?? false) {
            fclose($results);
            dxFail("stopped at the first request: {$first['note']}: " . ($first['message'] ?? ''));
        }
        $rest = array_slice($todo, 1);
        $asked = 1;
        $pool = new Pool($client, (static function () use ($client, $apiKey, $requests, $second, $rest, $cap) {
            foreach ($rest as $id) {
                yield $id => static fn (): PromiseInterface => dxAskTwoSteps($client, $apiKey, $requests[$id], $second[$id] ?? null, $cap);
            }
        })(), [
            'concurrency' => max(1, $workers),
            'fulfilled' => static function (array $result, string $id) use ($record, &$asked, $todo): void {
                $record($id, $result);
                if (++$asked % 50 === 0) {
                    fwrite(STDERR, "$asked of " . count($todo) . " asked\n");
                }
            },
        ]);
        $pool->promise()->wait();
    }
    fclose($results);
}
