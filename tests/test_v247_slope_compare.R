# ============================================================================
# v2.47.0: the whole-curve slopes compared with the control (Statistics > Slopes)
#   - slope_compare(): Welch's t or Mann-Whitney on the per-replicate slopes, Holm across the samples (the numbers are
#     t.test()'s, wilcox.test()'s and p.adjust()'s)
#   - the change in % is of the steepness, also when both slopes fall; empty when the signs differ
#   - the result in words: "falls faster", never a bare "lower"
#   - the app: the control and the test of the Treatment comparison, the time window and scale of the Slopes section, the
#     table, the CSV, the statistics archive and the methods sentence; the curve itself is not cut by the window
# Run from the repository root:  Rscript tests/test_v247_slope_compare.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v247_slope_compare.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
near <- function(a, b, tol = 1e-9) length(a) == length(b) && all(is.finite(a) == is.finite(b)) && all(abs(a[is.finite(a)] - b[is.finite(b)]) < tol)
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
check("APP_VERSION is 2.47.0 or later", package_version(env$APP_VERSION) >= "2.47.0")

cat("\n--- the comparison ---\n")
sl <- function(...) { l <- list(...); data.frame(sample = rep(names(l), lengths(l)), slope = unlist(l, use.names = FALSE), stringsAsFactors = FALSE) }
ctl <- c(-0.010, -0.011, -0.012); fast <- c(-0.021, -0.022, -0.024); slow <- c(-0.0050, -0.0061, -0.0055); up <- c(0.020, 0.021, 0.0225)
d <- sl(Control = ctl, Fast = fast, Slow = slow, Up = up)
w <- env$slope_compare(d, "Control"); t <- w$table
tt <- lapply(list(fast, slow, up), function(x) t.test(x, ctl))
check("one row per sample, against the control, in the order given", identical(t$sample, c("Fast", "Slow", "Up")) && all(t$control == "Control") && all(t$n == 3) && all(t$n_control == 3))
check("Welch: the p-values are t.test()'s", near(t$p, vapply(tt, function(z) z$p.value, 0)))
check("p (Holm) is p.adjust()'s across the samples", near(t$p_adj, p.adjust(t$p, "holm")))
check("the difference and its 95 % CI are t.test()'s", near(t$difference, vapply(list(fast, slow, up), mean, 0) - mean(ctl)) &&
      near(t$ci_low, vapply(tt, function(z) z$conf.int[1], 0)) && near(t$ci_high, vapply(tt, function(z) z$conf.int[2], 0)))
check("in words: falls faster, falls more slowly, rises where the control falls", identical(t$result, c("falls faster", "falls more slowly", "rises, the control falls")))
check("both fall: the change in % of the steepness (+103 %, -50 %), with a CI around it",
      near(t$pct_change[1:2], (c(mean(fast), mean(slow)) / mean(ctl) - 1) * 100) && all(t$pct_low[1:2] < t$pct_change[1:2]) && all(t$pct_high[1:2] > t$pct_change[1:2]))
check("opposite signs: no % change", is.na(t$pct_change[3]) && is.na(t$pct_low[3]))
g <- env$slope_compare(sl(Control = up, A = up * 1.5, B = up * 0.5), "Control")$table
check("both rise: rises faster / more slowly, +50 % and -50 %", identical(g$result, c("rises faster", "rises more slowly")) && near(g$pct_change, c(50, -50)))
ns <- env$slope_compare(sl(Control = c(-1, -2, -3), A = c(-1.1, -2.2, -2.9)), "Control")$table
check("no significant difference is said as that", identical(ns$result, "no significant difference") && ns$p_adj > 0.05)
m <- env$slope_compare(d, "Control", "nonparametric")
check("Mann-Whitney: wilcox.test()'s exact p, no CI of the mean difference, and the smallest p 3 vs 3 allows (0.1)",
      near(m$table$p, rep(wilcox.test(fast, ctl)$p.value, 3)) && all(is.na(m$table$ci_low)) && near(m$p_min, rep(0.1, 3)) && all(m$table$test == "Mann-Whitney"))
check("a control that is not there: no table, a reason", is.null(env$slope_compare(d, "Nobody")$table) && nzchar(env$slope_compare(d, "Nobody")$warnings[1]))
check("nothing to compare: no table, not an error", is.null(env$slope_compare(NULL, "Control")$table) && is.null(env$slope_compare(sl(Control = NA_real_, A = NA_real_), "Control")$table))
one <- env$slope_compare(sl(Control = ctl, Single = -0.03), "Control")$table
check("a sample with one replicate is listed and not tested", nrow(one) == 1 && is.na(one$p) && identical(one$result, "not tested"))
same <- env$slope_compare(sl(Control = c(1, 1, 1), A = c(2, 2, 2)), "Control")$table
check("no spread within the samples: a permutation test, not an error", nrow(same) == 1 && is.finite(same$p))

cat("\n--- the app ---\n")
r <- list()
suppressWarnings(testServer(app, {
  S <- session$setInputs
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; S(selected_samples = v, metrics_ref_sample = "")
  r$no_ctl <- list(s22_slope_compare_current()); r$none_csv <- s22_slope_compare_csv(); r$none_note <- as.character(output$s22_slope_compare_note$html)
  S(metrics_ref_sample = v[2], slope_scale = "linear", slope_from = "60", slope_to = "105")
  before <- prepare_plot_data()
  r$tab <- s22_slope_compare_current()$table; r$rep <- s22_slope_current()$replicates; r$v <- v
  r$uncut <- identical(range(before$time), range(prepare_replicate_data()$time)) && max(before$time) > 105
  r$show <- s22_slope_compare_display(); r$html <- output$s22_slope_compare_table
  f <- output$downloadSlopeCompareCSV; r$csv <- read.csv(f, check.names = FALSE)
  r$files <- vapply(stats22_tables_current(force = TRUE), function(e) e$file, ""); r$sent <- s22_slope_methods_sentence()
  S(tcmp_method = "nonparametric"); r$mw <- s22_slope_compare_current()$table; r$mw_note <- as.character(output$s22_slope_compare_note$html); r$mw_sent <- s22_slope_methods_sentence()
  S(tcmp_method = "welch", slope_from = "", slope_to = ""); r$whole <- s22_slope_compare_current()$table
  S(slope_from = "500", slope_to = "600"); r$win_empty <- s22_slope_compare_current(); r$empty_csv <- s22_slope_compare_csv()
  r <<- r
}))
check("no control chosen: no table, and the note says where to choose it", is.null(r$no_ctl[[1]]) && is.null(r$none_csv) && grepl("Treatment comparison", r$none_note, fixed = TRUE))
x <- r$rep$slope[r$rep$sample == r$v[1]]; y <- r$rep$slope[r$rep$sample == r$v[2]]
check("the table is the test on the section's own per-replicate slopes, against the app's control",
      setequal(r$tab$sample, setdiff(r$v, r$v[2])) && near(r$tab$p[r$tab$sample == r$v[1]], t.test(x, y)$p.value))
check("only the readings of the window are used; the curve itself is not cut", all(r$rep$t_start == 60) && all(r$rep$t_end == 105) && isTRUE(r$uncut))
check("the window changes the comparison", !near(r$tab$difference, r$whole$difference))
check("the table drawn has the result in words", all(c("Sample", "Difference (95 % CI)", "Steepness vs control, % (95 % CI)", "p (Holm)", "Result") %in% names(r$show)) && grepl("<table", r$html, fixed = TRUE))
check("the CSV has every number, unrounded", nrow(r$csv) == nrow(r$tab) && near(r$csv$p, r$tab$p, 1e-12) && all(c("difference", "ci_low", "pct_change", "p_adj", "result") %in% names(r$csv)))
check("in the statistics archive and the methods sentence", "slope_comparison.csv" %in% r$files && grepl("Welch's t test with Holm", r$sent, fixed = TRUE))
check("the test follows Treatment comparison: Mann-Whitney, with a word on what 3 vs 3 can show",
      all(r$mw$test == "Mann-Whitney") && grepl("cannot give p below 0.1", r$mw_note, fixed = TRUE) && grepl("Mann-Whitney", r$mw_sent, fixed = TRUE))
check("a window with no readings: no table, not an error", is.null(r$win_empty$table) && is.null(r$empty_csv))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0) quit(status = 1)
