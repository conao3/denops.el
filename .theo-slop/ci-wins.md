# CI execution audit

## One conditional win for superseded PRs

The six jobs in .github/workflows/test.yml have no concurrency group. Group pull requests by workflow and PR number with cancel-in-progress enabled for PRs only. Keep master pushes independent. Cancellation before all six test invocations avoids an estimated 6 x 0.588072185 = 3.52843311 runner-seconds per obsolete run using the local median in baseline.json. One remaining invocation saves about 0.59 seconds. With no overlap the saving is zero.

This estimate covers test execution including process startup. It excludes queue time, setup, compilation, lint and cancellation overhead. Parallel job seconds are cumulative. GitHub runner timing and Keg bytecode performance may differ.

## Other checks

No explicit job timeout. A timeout limits hangs and saves zero seconds on normal runs. Size it from successful slow matrix runs. No explicit dependency cache. Measure cold Keg installs before proposing a cache keyed by Emacs and dependency versions. No direct Nix or Cargo build, single-job flag or tool source build in the workflow. Each version runs make check once. Make resolves test's build prerequisite once. The snapshot include sets failure policy on an existing entry.

All four action references use release tags matching actions.lock. Workflow and lock remain unchanged.
