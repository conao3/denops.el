# Stage 2 independent review

Reviewed b4cd7d31d7112b5675dcf32a8777d6b8d0b286a2. Of the four numbered findings in audit.json, three survived and one was vetoed. The two separate lead files are assessed below, outside that count.

I ran the source suite with Emacs 30.1 and the five dependency revisions in baseline.json. All 25 Cort cases passed, including MessagePack. I checked the public inventory against the definitions, feature declarations, autoloads and README. All six features, the group, both commands, three other public functions and seven options remain unchanged.

## 1. Private notification wrapper survived

The only tracked code reference to denops--send-notify is its definition at denops.el:207-214. History shows a former registration caller. Current startup sends void directly through denops-rpc--notify before readiness, then uses denops-rpc--request for load (denops.el:167-173). The wrapper requires readiness, so it cannot serve that handshake. The startup tests assert both wire formats. Incoming calls use explicit method matching in denops-method--call, with no symbol lookup that could reach the wrapper.

The dead code finding covers only the internal wrapper. Its one-way behavior differs from denops-request, which waits for a reply. Keep the lower-level notifier and both protocol branches. Out-of-tree use of private symbols cannot be excluded by repository search.

## 2. Encoder removal vetoed

The RPC sender at denops-rpc.el:77-86 uses json-encode. That explains the lack of internal callers but says nothing about clients loading the separate feature. Loading denops-json directly exposes denops-json-encode, including special empty array and object handling. Both are in the API inventory. Preserve the feature, function and sentinel behavior.

## 3. Invalid object keys survived

In a clean Emacs 30.1 session with denops-json loaded, I passed each encoded string to json-parse-string.

| Input | Encoded text | Parse |
| --- | --- | --- |
| `:json-false` | `false` | OK |
| `(:a :json-false)` | `{"a":false}` | OK |
| `(:json-false 1)` | `{false:1}` | json-parse-error |
| `(:a 1 :json-false 2)` | `{"a":1,false:2}` | json-parse-error |

The last case rules out ambiguity about whether a leading sentinel denotes an array. The first ordinary keyword already selected plist handling. Line 42 encodes each key as a value. Object names must be strings. Preserve boolean values and ordinary plist keys. The evidence does not establish a new list representation or an RPC transport bug.

## 4. Repeated recovery fixtures survived

The five comparisons at denops-tests.el:252-262 run timeout three times and quit and send twice each. Every call creates a new pipe, resets the ID and pending table, and injects the same stale and duplicate replies. I ran each mode separately. The first results were the timeout message, quit symbol and write error respectively. Each remaining tuple had zero pending requests, :json-false, zero pending requests, a ready connection and the same two dispatch frames with IDs 1 and 2, empty arguments then the Japanese argument.

Compare each full result against explicit expectations once. That reduces seven pipes to three and fourteen requests to six while checking every field in the same execution. This is a deterministic work reduction. No suite wall-time ratio is inferred.

The fixture already sets denops-timeout to zero. Preserve the separate 50 ms handshake failure, managed cat process, shutdown grace period and RPC deadlines. No victim sleep is eligible for shortening.

## Supplementary leads

**Large JSON frames survived as a measurement only.** I repeated the 10wh.md benchmark with one warmup and twelve pairs, alternating the order starting with native first after warmup. Both paths retained scan-sexps and passed vector and end-of-buffer checks. Median old/native time was 7.819x, minimum 4.244x. Individual ratios are in disproof.json. This measures one 50,000-integer reply on Emacs 30.1.

I also compared duplicate keys (last value won), escaped NUL in keys and values, a 30-digit integer, adjacent arrays, false/null and an incomplete array. These agreed. For `[1,]`, json-read returned `[1]` while json-parse-buffer signaled json-parse-error. The filter at denops-rpc.el:153-169 closes the connection on parse errors. A drop-in substitution therefore changes observable behavior. Preserve compatibility with Emacs 26 and builds without native JSON. The timing alone cannot justify a general replacement.

**CI speedup disproved as a verified win.** The workflow has six matrix entries. The snapshot include changes failure policy. Each job invokes make check once, with one build prerequisite and one test invocation. Superseded PR cancellation can save work only during overlap. With no overlap it saves zero. Multiplying a local source-suite median by six estimates aggregate runner time, without measuring overlap or CI latency. There is no measured case for changing concurrency, caching or timeouts. All four action tags match actions.lock.
