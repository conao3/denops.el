# Stage 1 audit

Full review of .dir-locals.el, Keg, Makefile, denops{,-json,-method,-rpc,-subr,-tests,-var}.el. All four findings require independent verification before edits.

## 1. Unused wrapper (denops.el:207-214)

denops--send-notify accepts only invoke and repeats the readiness guard in denops-request. No tracked caller uses it. Startup calls denops-rpc--notify directly with nil method. Preserve the startup path.

## 2. Legacy encoder (denops-json.el:29-58)

Only this module references denops-json-encode. RPC sends through json-encode at denops-rpc.el:83. The separate denops-json feature exports a public function, so repository reachability alone cannot establish safe removal.

## 3. Invalid JSON (denops-json.el:37-50)

With denops-json loaded, (denops-json-encode '(:json-false 1)) returns {false:1} on Emacs 30.1. A leading sentinel triggers plist handling and the key is unquoted. JSON object keys must be strings. Confirm sentinel and plist semantics with a regression case. The active RPC sender bypasses this code.

## 4. Repeated test setup (denops-tests.el:252-262)

Five assertions run denops-tests--wait-and-recover seven times for three cases. Timeout runs three times, quit and send twice each. Each allocates a pipe and submits two calls. Compare each complete outcome to explicit expectations once while retaining all checks on recovery, wire data and pending state.

## Checks with no findings

All 25 Cort cases compare observable outcomes. The conditional MessagePack case runs with the dependencies in baseline.json. No redundant explanatory comments or fixed sleeps found. The 50 ms handshake timeout exercises failure. Shutdown and RPC waits use process output and deadlines. No child timing is a removal candidate.
