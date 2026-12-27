# PROJECT_IDENTITY.md

- **Project Name:** `statlint`
- **Language / Runtime:** R (>= 4.0.0)
- **Category:** Reproducible statistical reporting & benchmark/manuscript table auditing
- **Author & Maintainer:** S. M. Mohiuddin Khan Shiam
- **License:** MIT (`2026 S. M. Mohiuddin Khan Shiam`)
- **Runtime Dependencies:** None beyond base R (`stats`, `utils`)
- **Test Dependencies:** `testthat (>= 3.0.0)`
- **Version:** `0.1.0`
- **Local Verification Status:** `NOT EXECUTED LOCALLY (SDK unavailable — CI-pending)`
  - Neither R nor `Rscript` is installed on the authoring Windows machine.
  - All formulas, Rd documentation signatures, namespace exports, and test assertions were carefully hand-audited.
  - Before running strict CRAN / `R CMD check` in CI, add the maintainer's email address to `Authors@R` in `DESCRIPTION` (omitted here rather than fabricating an address).
  - GitHub Actions workflow `.github/workflows/ci.yml` is configured to run `R CMD check` and `testthat` once pushed.
- **Git Status Policy:** Independent local repository (no remotes configured, not pushed).
