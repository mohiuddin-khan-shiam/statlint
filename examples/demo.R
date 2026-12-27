library(statlint)

cat("=== 1. Wilson Score CIs ===\n")
w <- wilson_ci(x = c(0, 42, 84, 100), n = c(20, 50, 100, 100))
print(format_report(w, format = "markdown", caption = "Wilson 95% Score Intervals"))

cat("\n=== 2. Independent & Paired Benchmark Tests ===\n")
print(compare_proportions(x1 = 42, n1 = 50, x2 = 30, n2 = 50))
print(mcnemar_audit(b = 18, c = 6, n = 200))

cat("\n=== 3. Effect Size & Covariate Balance ===\n")
print(cohens_d(c(82, 84, 85, 87, 83), c(76, 79, 77, 80, 78)))
bal_df <- data.frame(
  treat = c(0, 0, 0, 0, 1, 1, 1, 1),
  age = c(40, 42, 39, 41, 41, 43, 40, 42),
  smoker = c(0, 1, 0, 0, 0, 1, 1, 0)
)
print(smd_balance(bal_df, treat = "treat", covariates = c("age", "smoker")))

cat("\n=== 4. Manuscript Table P-value Audit ===\n")
tbl <- utils::read.csv("examples/benchmark_table.csv", stringsAsFactors = FALSE)
aud <- audit_pvalues(tbl)
print(aud)

cat("\n=== 5. Benchmark Noise Floor ===\n")
nf <- noise_floor(n = c(100, 500, 1000, 5000), p = 0.75, discordance = 0.10)
print(format_report(nf, format = "apa", caption = "Minimum Detectable Effects"))
