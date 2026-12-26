# CI execution budget

The single ci.yml matrix runs six Emacs versions with bundled Org. Each leg builds once via make test. Only 31.1 lints. No Nix or Cargo jobs, forced serial builds, duplicate build steps or explicit tool compilation appear. Both actions use release tags matching actions.lock.

Each leg clones Keg without a workflow dependency cache. Six sequential fresh-directory runs of the workflow's shallow clone in Cloud take 0.600882, 0.644845, 0.642604, 0.359444, 0.364964 and 0.343422 seconds. Total clone execution is 2.956161 runner-seconds, excluding queue time. This is the ceiling for eliminating those clones in this sample. Cache restore cost and freshness of the moving Keg branch make net savings uncertain.

## One conditional saving

Use PR-number concurrency with cancellation for superseded PRs and unique groups for master pushes. Cancelling a stale matrix before Keg setup avoids the measured 2.956161 runner-seconds of clone work alone under equivalent conditions. Actual savings depend on overlap and cancellation latency. A single uninterrupted run saves 0 seconds. No hosted timing is assumed.

No timeout-minutes is set. A job timeout limits hangs but offers 0 seconds on healthy runs. Workflow and lock remain unchanged.
