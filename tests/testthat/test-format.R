test_that("format_report generates Markdown, LaTeX booktabs, and APA tables", {
  df <- data.frame(
    model_name = c("base_v1", "model_a%"),
    accuracy = c(0.81234, 0.87654),
    p_value = c(0.0421, 0.0002),
    stringsAsFactors = FALSE
  )

  md <- format_report(df, format = "markdown", caption = "Results", note = "Demo note.")
  expect_s3_class(md, "statlint_report")
  expect_true(grepl("\\*\\*Results\\*\\*", md))
  expect_true(grepl("\\| model_name \\|", md))
  expect_true(grepl("< 0.001", md))

  tex <- format_report(df, format = "latex", caption = "Model Table", label = "tab:models")
  expect_true(grepl("\\toprule", tex, fixed = TRUE))
  expect_true(grepl("\\midrule", tex, fixed = TRUE))
  expect_true(grepl("\\bottomrule", tex, fixed = TRUE))
  expect_true(grepl("model\\_name", tex, fixed = TRUE))
  expect_true(grepl("model\\_a\\%", tex, fixed = TRUE))
  expect_true(grepl("\\label{tab:models}", tex, fixed = TRUE))

  apa <- format_report(df, format = "apa", caption = "Summary Table", note = "Two-sided.")
  expect_true(grepl("\\.042", apa))
  expect_true(grepl("< \\.001", apa))
  expect_true(grepl("Note\\. Two-sided\\.", apa))
})

test_that("format_report accepts statlint test result objects directly", {
  pt <- compare_proportions(42, 50, 30, 50)
  mc <- mcnemar_audit(18, 6, n = 200)
  expect_true(grepl("odds_ratio", format_report(pt, format = "markdown")))
  expect_true(grepl("chi2", format_report(mc, format = "markdown")))
})
