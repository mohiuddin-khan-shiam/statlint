#' Format a single p-value following APA 7th or standard decimal style
#' @keywords internal
#' @noRd
.format_pvalue <- function(p, digits = 3L, apa = FALSE) {
  if (is.na(p)) return("")
  if (!is.finite(p)) return(as.character(p))
  cutoff <- 10^(-digits)
  if (p < cutoff) {
    if (apa) {
      return(paste0("< ", sub("^0\\.", ".", sprintf(paste0("%.", digits, "f"), cutoff))))
    }
    return(paste0("< ", sprintf(paste0("%.", digits, "f"), cutoff)))
  }
  if (p > 1 - 0.5 * cutoff) {
    if (apa) {
      return(paste0("> ", sub("^0\\.", ".", sprintf(paste0("%.", digits, "f"), 1 - cutoff))))
    }
    return(sprintf(paste0("%.", digits, "f"), 1))
  }
  s <- sprintf(paste0("%.", digits, "f"), p)
  if (apa) s <- sub("^0\\.", ".", s)
  s
}

#' Escape LaTeX special characters
#' @keywords internal
#' @noRd
.escape_latex <- function(text) {
  repl <- c(
    "\\" = "\\textbackslash{}",
    "&"  = "\\&",
    "%"  = "\\%",
    "$"  = "\\$",
    "#"  = "\\#",
    "_"  = "\\_",
    "{"  = "\\{",
    "}"  = "\\}",
    "~"  = "\\textasciitilde{}",
    "^"  = "\\textasciicircum{}"
  )
  vapply(as.character(text), function(s) {
    if (is.na(s) || !nzchar(s)) return(s)
    chars <- strsplit(s, "", fixed = TRUE)[[1L]]
    idx <- match(chars, names(repl))
    chars[!is.na(idx)] <- unname(repl[idx[!is.na(idx)]])
    paste0(chars, collapse = "")
  }, character(1), USE.NAMES = FALSE)
}

#' Convert supported statlint objects into a printable data frame
#' @keywords internal
#' @noRd
.as_report_df <- function(x) {
  if (is.data.frame(x)) {
    return(as.data.frame(x, stringsAsFactors = FALSE))
  }
  if (inherits(x, "statlint_prop_test")) {
    return(data.frame(
      group1 = sprintf("%g/%g (%.3f)", x$x1, x$n1, x$prop1),
      group2 = sprintf("%g/%g (%.3f)", x$x2, x$n2, x$prop2),
      risk_diff = x$risk_diff,
      ci_lower = x$diff_ci_lower,
      ci_upper = x$diff_ci_upper,
      odds_ratio = x$odds_ratio,
      cohens_h = x$cohens_h,
      p_value = x$p_value,
      stringsAsFactors = FALSE
    ))
  }
  if (inherits(x, "statlint_mcnemar")) {
    return(data.frame(
      b = x$b,
      c = x$c,
      discordant = x$discordant,
      chi2 = x$statistic,
      odds_ratio = x$odds_ratio,
      asymp_p = x$asymp_p_value,
      exact_p = x$exact_p_value,
      stringsAsFactors = FALSE
    ))
  }
  stop("Unsupported object class for format_report(). Pass a data.frame or statlint result.",
       call. = FALSE)
}

#' Export Statistical Tables to Markdown, LaTeX (booktabs), or APA 7th Format
#'
#' Converts a data frame or \pkg{statlint} output object (\code{wilson_ci},
#' \code{compare_proportions}, \code{mcnemar_audit}, \code{smd_balance},
#' \code{audit_pvalues}, \code{noise_floor}) into a publication-ready Markdown,
#' LaTeX (\code{booktabs}), or APA 7th-style table string.
#'
#' @param x A data frame or supported \pkg{statlint} result object.
#' @param format Output format: \code{"markdown"}, \code{"latex"}, or
#'   \code{"apa"}.
#' @param caption Optional table title/caption.
#' @param label Optional LaTeX label (used when \code{format = "latex"}).
#' @param digits Number of decimal places for general numeric columns.
#' @param p_digits Number of decimal places for detected p-value columns.
#' @param booktabs Logical; emit \code{\\toprule}, \code{\\midrule}, and
#'   \code{\\bottomrule} in LaTeX mode. Defaults to \code{TRUE}.
#' @param note Optional table note appended beneath the table.
#'
#' @return A character scalar of class \code{c("statlint_report", "character")}.
#'
#' @examples
#' res <- wilson_ci(x = c(18, 42), n = c(25, 50))
#' format_report(res, format = "markdown", caption = "Model Accuracy")
#' format_report(res, format = "latex", label = "tab:acc")
#'
#' @export
format_report <- function(x,
                          format = c("markdown", "latex", "apa"),
                          caption = NULL,
                          label = NULL,
                          digits = 3L,
                          p_digits = 3L,
                          booktabs = TRUE,
                          note = NULL) {
  format <- match.arg(format)
  df <- .as_report_df(x)
  digits <- as.integer(digits)
  p_digits <- as.integer(p_digits)

  col_names <- names(df)
  is_p_col <- grepl("(^p$|p_value|reported_p|computed_p|exact_p|asymp_p)",
                    tolower(col_names))
  is_num_col <- vapply(df, is.numeric, logical(1))

  formatted <- matrix("", nrow = nrow(df), ncol = ncol(df))
  for (j in seq_len(ncol(df))) {
    col <- df[[j]]
    if (is_num_col[j]) {
      if (is_p_col[j]) {
        formatted[, j] <- vapply(
          col,
          .format_pvalue,
          character(1),
          digits = p_digits,
          apa = (format == "apa")
        )
      } else {
        formatted[, j] <- vapply(col, function(v) {
          if (is.na(v)) return("")
          if (!is.finite(v)) return(as.character(v))
          if (abs(v - round(v)) < 1e-12 && abs(v) >= 1 &&
              tolower(col_names[j]) %in% c("x", "n", "b", "c", "row", "discordant",
                                           "n_ref", "n_cmp", "n_for_1pp_mde")) {
            return(sprintf("%.0f", v))
          }
          sprintf(paste0("%.", digits, "f"), v)
        }, character(1))
      }
    } else {
      formatted[, j] <- ifelse(is.na(col), "", as.character(col))
    }
  }

  lines <- character(0)
  if (format == "markdown") {
    esc_md <- function(s) gsub("|", "\\|", s, fixed = TRUE)
    hdr <- esc_md(col_names)
    if (!is.null(caption) && nzchar(caption)) {
      lines <- c(lines, paste0("**", caption, "**"), "")
    }
    aligns <- ifelse(is_num_col, "---:", ":---")
    lines <- c(
      lines,
      paste0("| ", paste(hdr, collapse = " | "), " |"),
      paste0("| ", paste(aligns, collapse = " | "), " |")
    )
    for (i in seq_len(nrow(formatted))) {
      lines <- c(lines, paste0("| ", paste(esc_md(formatted[i, ]), collapse = " | "), " |"))
    }
    if (!is.null(note) && nzchar(note)) {
      lines <- c(lines, "", paste0("*Note.* ", note))
    }
  } else if (format == "latex") {
    col_spec <- paste(ifelse(is_num_col, "r", "l"), collapse = "")
    top_rule <- if (booktabs) "\\toprule" else "\\hline"
    mid_rule <- if (booktabs) "\\midrule" else "\\hline"
    bot_rule <- if (booktabs) "\\bottomrule" else "\\hline"

    lines <- c(lines, "\\begin{table}[htbp]", "\\centering")
    if (!is.null(caption) && nzchar(caption)) {
      lines <- c(lines, paste0("\\caption{", .escape_latex(caption), "}"))
    }
    if (!is.null(label) && nzchar(label)) {
      lines <- c(lines, paste0("\\label{", label, "}"))
    }
    lines <- c(
      lines,
      paste0("\\begin{tabular}{", col_spec, "}"),
      top_rule,
      paste0(paste(.escape_latex(col_names), collapse = " & "), " \\\\"),
      mid_rule
    )
    for (i in seq_len(nrow(formatted))) {
      lines <- c(
        lines,
        paste0(paste(.escape_latex(formatted[i, ]), collapse = " & "), " \\\\")
      )
    }
    lines <- c(lines, bot_rule, "\\end{tabular}")
    if (!is.null(note) && nzchar(note)) {
      lines <- c(lines, paste0("\\par\\smallskip\\footnotesize\\emph{Note.} ",
                               .escape_latex(note)))
    }
    lines <- c(lines, "\\end{table}")
  } else {
    # APA 7th style plain-text/Markdown representation
    title_line <- if (!is.null(caption) && nzchar(caption)) {
      paste0("*", caption, "*")
    } else {
      "*Statistical Summary*"
    }
    lines <- c(lines, "Table", title_line, "")
    hdr_line <- paste(col_names, collapse = "  ")
    rule_line <- paste(rep("-", max(nchar(hdr_line), 20L)), collapse = "")
    lines <- c(lines, rule_line, hdr_line, rule_line)
    for (i in seq_len(nrow(formatted))) {
      lines <- c(lines, paste(formatted[i, ], collapse = "  "))
    }
    lines <- c(lines, rule_line)
    if (!is.null(note) && nzchar(note)) {
      lines <- c(lines, paste0("Note. ", note))
    }
  }

  out <- paste(lines, collapse = "\n")
  class(out) <- c("statlint_report", "character")
  out
}

#' @export
print.statlint_report <- function(x, ...) {
  cat(x, "\n", sep = "")
  invisible(x)
}
