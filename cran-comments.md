## R CMD check results

0 errors | 0 warnings | 0 notes

## Summary

This is a feature and bug-fix release (1.2.4 -> 1.3.11). Main changes:

- New reference-corrected VPC (rcVPC) via the `sim_ref` argument to `vpc()`,
  and additive (log-transform-both-sides) prediction-correction.
- Consistent handling of censored (below/above the limit of quantification)
  and missing data for observed and simulated data, also with prediction-
  and reference-correction. Failed prediction-corrections are excluded with
  a warning.
- Bins can be determined per stratum (`bin_by_strata`, per-stratum `bins`).
  Binning without observed data is much faster.
- `ci_sim` argument to `vpc_tte()`, and several fixes for repeated
  time-to-event VPCs, stratification order, and non-numeric ID columns.
- Visual regression tests (vdiffr, in Suggests; skipped on CRAN).

See NEWS.md for details.

## Test environments

- local macOS (aarch64-apple-darwin20), R 4.5.3
- GitHub Actions: ubuntu-latest (devel, release, oldrel-1), windows-latest
  (release), macos-latest (release)

## Downstream dependencies

We checked all 5 reverse dependencies (nlmixr2autoinit, nlmixr2plot, tidyvpc,
xpose, xpose.nlmixr2) with R CMD check against this version: all OK, no new
problems. The structure of the returned `vpcdb` object is compatible with
the previous CRAN version (1.2.4).
