# CI execution time

One recommendation for .github/workflows/test.yml. Group pull request runs by workflow and PR number and cancel superseded runs. Give master pushes unique run IDs and keep them independent.

For seven active jobs canceled before testing, the local median implies 7 x 0.671707001 = 4.701949007 aggregate runner seconds saved on compilation and tests alone. For a single remaining job the estimate is 0.672 seconds. A run without overlap saves zero. These are scenario estimates from baseline.json, excluding queue time, setup, dependency installation and lint. Hosted runner timing and cancellation frequency are unknown.

Each matrix entry tests a different Emacs version. Only 31.1 runs lint, which reuses the .cask target. No duplicate build, Nix or Cargo workload, explicit source build of tooling, or forced single-job flag appears. No explicit dependency cache exists. Measure Cask install versus restore before caching version-specific dependencies. No job timeout is set. A timeout bounds stalls but contributes no measured normal-run saving.

All four uses entries match release tags in actions.lock. Workflow and lock remain unchanged.
