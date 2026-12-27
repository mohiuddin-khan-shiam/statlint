# statlint

Zero-dependency R package for reproducible statistical reporting and manuscript/benchmark table auditing. Built strictly on base R (`stats` and `utils`) with no mandatory external imports.

## Verification Status

> **Status:** `NOT EXECUTED LOCALLY (SDK unavailable — CI-pending)`
>
> R is not installed on the authoring machine, so `R CMD check` and `testthat` were **not** executed locally. Source code, mathematical formulas, `NAMESPACE` exports, `.Rd` signatures, and unit tests were carefully hand-audited. Before running strict CRAN/`R CMD check` in CI, add the maintainer's contact email to `Authors@R` in `DESCRIPTION` (left unset rather than fabricating an address). Execution is configured in [`.github/workflows/ci.yml`](.github/workflows/ci.yml).

## Features

- **`wilson_ci(x, n, conf.level = 0.95)`** — Vectorized Wilson (1927) score confidence intervals bounded strictly within `[0, 1]`, safe at `x = 0` and `x = n`.
- **`compare_proportions(x1, n1, x2, n2, ...)`** — Fisher's exact test wrapper reporting conditional odds ratio & CI, risk difference with Newcombe (1998) Wilson-score CI, risk ratio, and Cohen's $h$.
- **`mcnemar_audit(b, c, n = NULL, ...)`** — Paired binary benchmark comparison from discordant counts `(b, c)`. Reports Edwards continuity-corrected $\chi^2$ (clamped so `b == c` gives `0` and `p = 1`), exact two-sided binomial p-value, paired OR `b / c` with exact conditional CI, net gain, and discordant rate.
- **`cohens_d(x, y, paired = FALSE, hedges = TRUE, ...)`** — Independent or paired Cohen's $d$ / exact Hedges (1981) $g$ with log-gamma correction factor $J(\nu)$ and approximate Hedges-Olkin CIs.
- **`smd_balance(data, treat, covariates, ...)`** — Two-group covariate balance table using Austin (2009) continuous and binary standardized mean differences (supports optional observation weights).
- **`audit_pvalues(df, ...)`** — Recomputes exact p-values for `t`, `z`, `chi2`/`chisq`/`x2`, and `F` tests, respects reported decimal rounding intervals and `<` / `>` bounds, detects decision errors across `alpha`, and flags formatting errors such as `p = 0.000` or out-of-range values.
- **`noise_floor(n, p = 0.5, ...)`** — Leaderboard noise-floor estimator reporting Wilson half-width, independent two-sample MDE, optional paired McNemar MDE, and approximate sample size for a 1 percentage-point independent MDE.
- **`format_report(x, format = c("markdown", "latex", "apa"), ...)`** — Exports data frames or `statlint` objects to Markdown, LaTeX (`booktabs`, single-pass special-character escaping), or APA 7th tables.

## Installation (Once Published or Local)

```r
# From a local checkout:
install.packages(".", repos = NULL, type = "source")

# Run tests (requires testthat >= 3.0.0):
testthat::test_local()
```

## Quick Start

```r
library(statlint)

# Wilson 95% score intervals
w <- wilson_ci(x = c(0, 42, 84, 100), n = c(20, 50, 100, 100))
format_report(w, format = "markdown", caption = "Model Accuracy")

# Paired benchmark comparison (McNemar)
mc <- mcnemar_audit(b = 18, c = 6, n = 200)
print(mc)

# Audit a manuscript results table
tbl <- read.csv("examples/benchmark_table.csv", stringsAsFactors = FALSE)
audit_pvalues(tbl)

# Leaderboard noise floor
noise_floor(n = c(100, 500, 1000, 5000), p = 0.75, discordance = 0.10)
```

## Package Layout

```text
statlint/
├── DESCRIPTION
├── NAMESPACE
├── LICENSE / LICENSE.md
├── R/
│   ├── wilson.R
│   ├── tests.R
│   ├── balance.R
│   ├── audit.R
│   └── format.R
├── man/
│   └── *.Rd
├── tests/
│   ├── testthat.R
│   └── testthat/test-{wilson,tests,balance,audit,format}.R
├── examples/
│   ├── benchmark_table.csv
│   └── demo.R
└── .github/
    └── workflows/{ci.yml,maintenance.yml}
```

## License

MIT License — Copyright (c) 2026 S. M. Mohiuddin Khan Shiam. Note: `LICENSE` follows the CRAN/R `MIT + file LICENSE` template; full MIT license prose is provided in `LICENSE.md`.
