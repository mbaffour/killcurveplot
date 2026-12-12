# ============================================================================
# v2.31.0: the limits of the treatment comparison, and annotation tools.
#  - lysis minimum depth: a drop must reach min_drop x the (3-point median) peak to be lysis; the onset time is unchanged
#  - events some replicates never reach: the run-end test (one-sample t) when one group all reached and the other none,
#    the smallest-p note of the exact log-rank test, times with no spread floored at the reading grid, time of peak of a
#    curve that never falls = not reached
#  - AUC: a short curve that had fallen is carried at its last reading to the end of the run (one that had not is not)
#  - figures: stars vs the control from the Treatment comparison (metric summary, AUC), "n.r." for an event never
#    reached, event marks on the curves (in the legend text), arrows from extra labels
# Run from the repository root:  Rscript tests/test_v231_stats_annotations.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v231_stats_annotations.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value

cat("\n--- defaults ---\n")
check("APP_VERSION is 2.31.0 or later", package_version(env$APP_VERSION) >= "2.31.0")
check("the new settings are the last entries of APP_DEFAULTS, in order, with their defaults",
      { nm <- names(env$APP_DEFAULTS); i <- match("lysis_min_drop_pct", nm); identical(nm[i + 0:3], c("lysis_min_drop_pct", "tcmp_censor", "auc_extend_last", "event_marks")) &&
        all(nm[-seq_len(i + 3)] %in% c("legend_background", "float_with_key", "legend_ncol", "figure_background")) } &&
        identical(env$APP_DEFAULTS$lysis_min_drop_pct, 20) && identical(env$APP_DEFAULTS$tcmp_censor, "logrank") &&
        identical(env$APP_DEFAULTS$auc_extend_last, FALSE) && identical(env$APP_DEFAULTS$event_marks, character(0)))

cat("\n--- lysis minimum depth ---\n")
tt <- seq(0, 360, 10)
plateau <- pmin(0.2 * exp(0.025 * tt), 2.8); plateau[30] <- 3.25   # one high reading, then the plateau 14 % below it
lyse <- c(0.2 * exp(0.025 * tt[tt <= 120]), 0.2 * exp(0.025 * 120) * exp(-0.03 * (tt[tt > 120] - 120)))
m_off <- env$compute_one_curve_metrics(tt, plateau, "plateau")
m_on  <- env$compute_one_curve_metrics(tt, plateau, "plateau", min_drop = 0.20)
check("engine default (min_drop 0): a spike over a plateau is scored as lysis, as before", is.finite(m_off$lysis_time))
check("with min_drop 0.20 the same plateau is not lysis (onset NA, no OD drop)", is.na(m_on$lysis_time) && is.na(m_on$od_drop))
l_off <- env$compute_one_curve_metrics(tt, lyse, "lyse"); l_on <- env$compute_one_curve_metrics(tt, lyse, "lyse", min_drop = 0.20)
check("a real lysis keeps exactly the same onset time with the depth rule on", is.finite(l_on$lysis_time) && isTRUE(all.equal(l_off$lysis_time, l_on$lysis_time)))
thr <- structure(0.05, min_drop = 0.20)
check("the app carries the depth on lysis_threshold (attr min_drop), like the lysis-complete OD",
      is.na(env$compute_one_curve_metrics(tt, plateau, "plateau", lysis_threshold = thr)$lysis_time))

cat("\n--- events never reached: run-end test, smallest p, reading grid, time of peak ---\n")
mk <- function(s, lt, tmax = lt, tend = 360) data.frame(sample = s, replicate = as.character(seq_along(lt)), lysis_time = lt,
                                                        time_max_od = tmax, t_end = tend, auc = 1, stringsAsFactors = FALSE)
rm1 <- rbind(mk("Ctrl", c(NA, NA, NA), tmax = c(250, 300, 330)), mk("Phage", c(31, 35, 40), tmax = c(30, 30, 30)))
lr <- env$treatment_comparison(rm1, "Ctrl", metrics = "lysis_time", tunit = "min")
check("log-rank (default): 3 vs 3 cannot go below 0.1, and the sentence says so",
      grepl("^exact log-rank", lr$table$test) && lr$table$p >= 0.1 - 1e-9 && grepl("p cannot go below 0.10", lr$findings) &&
        any(grepl("Compare with the end of the run when the control never gets there", lr$warnings)))
re <- env$treatment_comparison(rm1, "Ctrl", metrics = "lysis_time", tunit = "min", censor = "runend")
check("run-end test: one-sample t of the treated times against the run end, significant, a lower bound on the difference",
      grepl("^one-sample t vs the run end", re$table$test) && re$table$p < 0.01 && re$table$direction == "earlier" &&
        isTRUE(all.equal(re$table$difference, mean(c(31, 35, 40)) - 360)))
check("its sentence says what was compared and that the difference is a minimum",
      grepl("by the end of the run \\(360 min\\)", re$findings) && grepl("Ctrl never did; by at least 325 min", re$findings) &&
        any(grepl("The difference is a minimum", re$warnings)))
check("the methods sentence describes the run-end test", grepl("compared with the end of the run by a one-sample t test", env$treatment_methods_sentence(re$table, "Ctrl")))
ra <- rbind(mk("Ctrl", c(NA, NA, NA)), mk("Phage", c(31, 35, 40))); ra$auc <- c(800, 830, 850, 40, 38, 36)
mw <- env$treatment_comparison(ra, "Ctrl", metrics = "auc", method = "nonparametric")
wt <- env$treatment_comparison(ra, "Ctrl", metrics = "auc")
check("Mann-Whitney 3 vs 3: p cannot go below 0.1; the sentence and a warning say so, and point to Welch; Welch has no such warning",
      mw$table$test == "Mann-Whitney" && isTRUE(all.equal(mw$table$p, 0.1)) && grepl("p cannot go below 0.10", mw$findings) &&
        any(grepl("Mann-Whitney test cannot reach p < 0.05", mw$warnings)) && !any(grepl("log-rank test cannot", mw$warnings)) &&
        !any(grepl("Mann-Whitney test cannot", wt$warnings)) && wt$table$p < 0.05)
rm2 <- rbind(mk("Ctrl", c(NA, NA, 300)), mk("Phage", c(31, 35, 40)))
pc <- env$treatment_comparison(rm2, "Ctrl", metrics = "lysis_time", censor = "runend")
check("replicates on both sides of the line: the log-rank test is kept, and the test says why",
      grepl("^exact log-rank \\(replicates on both sides", pc$table$test))
z0 <- env$treatment_comparison(rbind(mk("Ctrl", c(NA, NA, NA)), mk("Phage", c(30, 30, 30))), "Ctrl", metrics = "lysis_time", censor = "runend")
check("no spread and no reading grid: the run-end test is not possible (log-rank, said)", grepl("no spread: run-end test not possible", z0$table$test))
zg <- env$treatment_comparison(rbind(mk("Ctrl", c(NA, NA, NA)), mk("Phage", c(30, 30, 30))), "Ctrl", metrics = "lysis_time", censor = "runend", grid = 10)
check("no spread on a 10-min grid: the spread is floored at grid / sqrt(12) and the test runs (and says so)",
      grepl("spread floored at the reading interval", zg$table$test) && zg$table$p < 0.001 && grepl("p \\(Holm\\) < 0.0001", zg$findings))
rw <- rbind(mk("Ctrl", c(100, 100, 100), tmax = c(90, 90, 90)), mk("Phage", c(60, 60, 60), tmax = c(50, 50, 50)))
w0 <- env$treatment_comparison(rw, "Ctrl", metrics = "lysis_time")
wg <- env$treatment_comparison(rw, "Ctrl", metrics = "lysis_time", grid = 10)
check("Welch on times with no spread: a permutation test without the grid (p >= 0.1), Welch with the floored spread on the grid",
      grepl("exact permutation", w0$table$test) && w0$table$p >= 0.1 - 1e-9 && grepl("^Welch t \\(spread floored", wg$table$test) && wg$table$p < 0.001 &&
        is.finite(wg$table$ci_low) && wg$table$ci_high < 0)
tp <- env$treatment_comparison(rm1, "Ctrl", metrics = "time_max_od", censor = "runend", grid = 10)
check("time of peak of a curve that never falls is not reached (the plateau's top is not a fall)",
      identical(tp$table$reached_control, "0 of 3") && identical(tp$table$reached, "3 of 3") && grepl("run end", tp$table$test) &&
        grepl("treated as not reached", env$treatment_methods_sentence(tp$table, "Ctrl")))

cat("\n--- AUC: carry a fallen short curve to the end of the run ---\n")
cv <- rbind(data.frame(time = tt, variable = "Long", replicate = "1", value = 0.2 + tt / 360),
            data.frame(time = tt[tt <= 40], variable = "Lysed", replicate = "1", value = c(0.2, 0.3, 0.35, 0.36, 0.09)),
            data.frame(time = tt[tt <= 60], variable = "Cut", replicate = "1", value = 0.2 + tt[tt <= 60] / 100))
ex <- env$auc_extend_curves(cv)
check("a curve that had fallen to half its peak is carried at its last reading to the end; one cut off while growing is not",
      identical(ex$extended$sample, "Lysed") && ex$extended$from == 40 && ex$extended$value == 0.09 && identical(ex$cut, "Cut") && ex$end == 360)
st <- env$auc_settings_resolved(env$auc_settings_from_inputs("none", 0, "", ""), cv, extend = TRUE)
check("the settings with the box ticked: active, they name the carried and the not-carried curves, and the AUC text says it",
      isTRUE(st$active) && grepl("Lysed \\(last readings 0.09 at 40\\)", env$auc_extend_text(st)) && grepl("Not carried.*Cut", env$auc_extend_text(st)) &&
        grepl("carried at their last reading to 360", env$auc_settings_text(st)))
a_ext <- env$auc_table(ex$curves)$replicates
check("the carried curve's AUC covers 0 to 360 (the readings plus 0.09 x 320)",
      isTRUE(all.equal(a_ext$auc[a_ext$sample == "Lysed"], env$auc_table(cv)$replicates$auc[env$auc_table(cv)$replicates$sample == "Lysed"] + 0.09 * 320)))

cat("\n--- extra labels with arrows ---\n")
p1 <- env$figure_label_parts("phage added -> 60, 0.5"); p2 <- env$figure_label_parts("*lysis* -> 120 on Phage MOI 10")
p3 <- env$figure_label_parts("a -> b"); p4 <- env$figure_label_parts("plain")
check("'text -> t, OD' and 'text -> t on sample' are arrows; anything else is plain text",
      identical(p1$text, "phage added") && p1$t == 60 && p1$y == 0.5 && identical(p2$text, "*lysis*") && p2$t == 120 && identical(p2$on, "Phage MOI 10") &&
        is.na(p3$t) && identical(p3$text, "a -> b") && is.na(p4$t))

cat("\n--- the app ---\n")
rt <- htmltools::renderTags(env$ui); h <- paste(rt$head, rt$html)
check("the controls are on the page (depth, events never reached, carry, event marks)",
      all(vapply(c('id="lysis_min_drop_pct"', 'id="tcmp_censor"', 'id="auc_extend_last"', 'id="event_marks"', 'id="lysis_depth_note"'), function(x) grepl(x, h, fixed = TRUE), NA)))
d <- env$make_demo_data("lysis")
R <- new.env()
testServer(app, {
  S <- session$setInputs
  ingest_data(d, "demo.csv"); do.call(S, env$APP_DEFAULTS); S(selected_samples = rv$od_vars, export_format = "svg")
  S(metrics_ref_sample = "Uninfected"); session$flushReact()
  R$thr <- lysis_threshold_current(); S(transform_mode = "ln"); session$flushReact(); R$thr_ln <- lysis_threshold_current(); S(transform_mode = "none"); session$flushReact()
  R$p0 <- generate_plot()
  S(event_marks = c("peak", "onset", "complete"), figure_labels = "phage added -> 30, 0.15\nlysis -> 100 on Phage MOI 0.1"); session$flushReact()
  R$em <- event_marks_now(sel_samples(), prepare_plot_data()); R$rm <- replicate_metric_rows_current()
  R$p1 <- generate_plot(); R$leg <- figure_legend_string(); R$lay <- label_layout_now()
  q <- generate_analysis_plot("auc"); R$auc_layers <- vapply(q$layers, function(l) class(l$geom)[1], ""); R$auc_note <- attr(q, "figure_note")
  S(analysis_metrics = c("lysis_time", "auc"), tcmp_censor = "runend"); session$flushReact()
  q2 <- generate_analysis_plot("metric_summary"); R$ms_note <- attr(q2, "figure_note"); R$ms_txt <- unlist(lapply(q2$layers, function(l) if (is.data.frame(l$data) && "stars" %in% names(l$data)) l$data$stars))
  R$ms_nr <- any(vapply(q2$layers, function(l) inherits(l$geom, "GeomText") && identical(tryCatch(rlang::as_label(l$mapping$label), error = function(e) ""), "\"n.r.\""), NA))
  R$tcmp <- tcmp_current()$table
  S(analysis_metrics = c("time_max_od", "auc")); session$flushReact()
  q3 <- generate_analysis_plot("metric_summary"); R$tp_note <- attr(q3, "figure_note"); b3 <- ggplot2::ggplot_build(q3)$data[[1]]
  R$tp_x <- sort(unique(b3$x[b3$PANEL == 1]))
  S(stats_mark = FALSE); session$flushReact()
  b4 <- ggplot2::ggplot_build(generate_analysis_plot("metric_summary"))$data[[1]]; R$tp_x_off <- sort(unique(b4$x[b4$PANEL == 1]))
})
check("the app passes the depth (0.20) on the lysis threshold, and none on the ln scale", isTRUE(all.equal(attr(R$thr, "min_drop"), 0.2)) && identical(attr(R$thr_ln, "min_drop"), 0))
lyt <- function(p) vapply(p$layers, function(l) class(l$geom)[1], "")
check("event marks: one per sample and event that has a time, at the mean of the replicates (the tables' number)",
      nrow(R$em) == 6 && all(R$em$variable != "Uninfected") &&
        isTRUE(all.equal(R$em$time[R$em$event == "onset" & R$em$variable == "Phage MOI 10"], mean(R$rm$lysis_time[R$rm$sample == "Phage MOI 10"]))))
check("the figure gets the marks as extra point layers and the arrows as their own layers; nothing without them",
      sum(lyt(R$p1) == "GeomPoint") == sum(lyt(R$p0) == "GeomPoint") + 3L && sum(lyt(R$p1) == "GeomNpcArrow") == 2L && !any(lyt(R$p0) == "GeomNpcArrow"))
check("the legend text says what the marks are", grepl("open down-triangles mark the time of peak", R$leg) && grepl("filled down-triangles mark lysis onset", R$leg) &&
        grepl("and filled up-triangles below the curve mark lysis complete", R$leg))
check("the label's text is without the arrow part (what the page drags)", identical(vapply(R$lay$notes, function(n) n$text, ""), c("phage added", "lysis")))
check("AUC figure: stars vs the control from the Treatment comparison, and the note says so",
      "GeomText" %in% R$auc_layers && any(grepl("^Stars: AUC vs the control 'Uninfected', Treatment comparison", R$auc_note)))
check("metric summary: the stars follow the comparison (run-end: lysis onset is starred), the control is 'n.r.', and the note names it",
      sum(R$ms_txt %in% c("*", "**", "***")) >= 4 && R$ms_nr && any(grepl("Not reached in the run.*Lysis onset.*Uninfected \\(0 of 3\\)", R$ms_note)) &&
        all(R$tcmp$test[R$tcmp$metric == "lysis_time"] != "") && any(grepl("run end", R$tcmp$test)))
check("metric summary with stars: the time of peak of a curve that never lyses is not drawn (as the comparison tests it), and the note says so; without stars it is drawn",
      length(R$tp_x) == length(R$tp_x_off) - 1L && any(grepl("^Time of peak: drawn only for curves that lyse", R$tp_note)) &&
        any(grepl("Not reached in the run.*Time of peak.*Uninfected \\(0 of 3\\)", R$tp_note)))

cat("\n--- Compare: the second data typed or pasted ---\n")
P <- new.env()
testServer(app, {
  ingest_data(env$make_demo_data("lysis"), "demo.csv"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars)
  session$setInputs(compare_paste_text = "Time\tUninfected\tUninfected\n0\t0.05\t0.06\n30\t0.10\t0.11\n60\t0.20\t0.21\n", compare_paste_apply = 1)
  P$ok <- rv_cmp$ds; P$status <- paste(unlist(output$compare_status$html), collapse = " ")
  P$fig <- tryCatch({ compare_plot_obj(); TRUE }, error = function(e) FALSE)
  P$saved <- names(settings_json_list()$global_settings)
  P$doc <- tryCatch(project_doc()$compare$source, error = function(e) "n/a")
  session$setInputs(compare_paste_text = "just words", compare_paste_apply = 2); P$err <- rv_cmp$error
  session$setInputs(compare_paste_clear = 1)
})
check("pasted second data: loaded like a second file (its samples, replicates counted), named 'Pasted second data', drawn, and kept in a project file",
      !is.null(P$ok) && identical(P$ok$od_vars, "Uninfected") && grepl("Pasted second data", P$status) && isTRUE(P$fig) && identical(P$doc, "Pasted second data"))
check("text that is not a table says what is needed; the pasted text is not saved with the settings",
      grepl("^Nothing to use: paste or type a header row", P$err) && !any(c("compare_paste_text", "compare_paste_apply") %in% P$saved))

cat("\n", pass, "passed,", fail, "failed\n")
if (fail > 0) quit(status = 1)
