# Contributing to statlint

Thank you for your interest in contributing to `statlint`!

## Guidelines

1. **Zero mandatory external imports:** Keep core package functionality strictly on base R (`stats`, `utils`).
2. **Mathematical transparency:** Cite primary statistical references in function docs and verify boundary cases (`x = 0`, `x = n`, `b == c`, zero variance, missing values).
3. **Documentation parity:** Keep `NAMESPACE`, `R/*.R` signatures, and `man/*.Rd` `\usage` / `\arguments` strictly synchronized.
4. **Tests:** Add focused `testthat` edition 3 unit tests under `tests/testthat/`.
5. **Local checks (where R is installed):**
   ```r
   R CMD check --no-manual --as-cran .
   testthat::test_local()
   ```
   Never fabricate check or test outputs when reporting PR verification.
