# Roadmap

## v0.1.0 (Current — CI-pending)
- Zero-dependency base-R core functions, Rd docs, `testthat` suite, GitHub Actions CI.

## v0.2.0 (Planned)
- Verify full `R CMD check --as-cran` pass across Linux, macOS, and Windows in CI.
- Add `wilson_diff_ci()` standalone Newcombe interval helper.
- Add `audit_pvalues()` support for correlation tests (`r`, `df`) and optional Holm/BH multiple-testing adjustment columns.
- Add CSV/JSON CLI audit wrapper script in `inst/scripts/`.

## v0.3.0 (Planned)
- Add optional vignette demonstrating end-to-end ML benchmark table auditing.
- Add multi-seed variance / cluster-adjusted noise-floor helper.
