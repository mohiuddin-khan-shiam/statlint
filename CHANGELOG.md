# Changelog

All notable changes to `statlint` will be documented in this file.

The format follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [0.1.0] - 2026-12-27

### Added
- Initial pure base-R release (`stats`, `utils` only; zero mandatory external imports).
- `wilson_ci()` vectorized Wilson (1927) score confidence intervals.
- `compare_proportions()` Fisher exact test wrapper with Newcombe (1998) Wilson-score risk-difference CI, risk ratio, and Cohen's $h$.
- `mcnemar_audit()` paired discordant-pair audit with Edwards-corrected $\chi^2$ (clamped for ties), exact two-sided binomial p-value, and exact conditional paired OR CI.
- `cohens_d()` independent/paired Cohen's $d$ and exact Hedges (1981) $g$ bias correction.
- `smd_balance()` Austin (2009) continuous/binary covariate balance table with optional observation weights.
- `audit_pvalues()` statistical consistency, rounding-interval, decision-error, and `p = 0.000` formatting auditor.
- `noise_floor()` benchmark Wilson half-width and independent/paired MDE helper.
- `format_report()` Markdown, LaTeX (`booktabs`), and APA 7th table exporter.
- `testthat` edition 3 unit test suite, `.Rd` documentation, examples, and GitHub Actions CI workflows.
- Local verification note: `NOT EXECUTED LOCALLY (SDK unavailable — CI-pending)`.
