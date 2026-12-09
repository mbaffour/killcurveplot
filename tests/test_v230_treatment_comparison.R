# ============================================================================
# v2.30.0: Treatment comparison (each treatment vs the control) and one AUC everywhere.
#  - treatment_comparison(): means, difference and % change with CIs, Welch / Mann-Whitney, Holm within a metric (or
#    across all), a sentence per comparison; an event a replicate never reached is censored (exact log-rank), never
#    dropped, and the control is never swapped for another sample.
#  - the AUC of Statistics > Area under the curve (baseline, window, the time range all curves share) is the AUC of
#    every table, figure and test.
#  - the figure "Treatment effects vs the control" with its legend key and legend text starter.
# Run from the repository root:  Rscript tests/test_v230_treatment_comparison.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v230_treatment_comparison.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
check("APP_VERSION is 2.30.0 or later", package_version(env$APP_VERSION) >= "2.30.0")
check("the new settings are appended at the end of APP_DEFAULTS, in order, with their defaults",
      { nm <- names(env$APP_DEFAULTS); i <- match("auc_common_window", nm); identical(nm[i:(i + 3L)], c("auc_common_window", "tcmp_metrics", "tcmp_method", "tcmp_adjust_across")) } &&
        identical(env$APP_DEFAULTS$auc_common_window, FALSE) && identical(env$APP_DEFAULTS$tcmp_metrics, env$TCMP_DEFAULT_METRICS) &&
        identical(env$APP_DEFAULTS$tcmp_method, "welch") && identical(env$APP_DEFAULTS$tcmp_adjust_across, FALSE))
check("the lab's questions map onto the metrics (overall growth = AUC, highest growth = peak OD, first drop = lysis onset, time to lysis = lysis complete)",
      all(c("auc", "max_od", "time_max_od", "lysis_time", "lysis_complete_time", "mu_max") %in% env$TCMP_METRIC_CHOICES) &&
        all(env$TCMP_METRIC_CHOICES %in% names(env$ANALYSIS_METRIC_LABELS)))

# demo data: Uninfected never lyses; two phage MOIs lyse
d <- env$make_demo_data("lysis"); nm <- names(d)[-1]
rp <- do.call(rbind, lapply(seq_along(nm), function(i) data.frame(time = d[[1]], variable = nm[i], replicate = as.character(sum(nm[seq_len(i)] == nm[i])),
                                                                     value = d[[i + 1]], stringsAsFactors = FALSE)))
rm <- env$compute_replicate_metric_rows(rp, ref_sample = "Uninfected", lysis_threshold = structure(0.05, complete_od = 0.1))

cat("\n--- log-rank ---\n")
library(survival)
ta <- c(61.2, 61.3, 61.25, 70); ea <- c(TRUE, TRUE, TRUE, FALSE); tb <- c(100, 180, 180, 180); eb <- c(TRUE, FALSE, FALSE, FALSE)
sv <- survdiff(Surv(c(ta, tb), c(ea, eb)) ~ rep(c("a", "b"), each = 4))
check("the log-rank statistic equals survival::survdiff's chi-square (z^2), with censoring",
      isTRUE(all.equal(env$logrank_z(c(ta, tb), c(ea, eb), rep(c(TRUE, FALSE), each = 4))^2, unname(sv$chisq), tolerance = 1e-8)))
lr3 <- env$logrank_test(c(60, 61, 62), c(TRUE, TRUE, TRUE), c(180, 180, 180), c(FALSE, FALSE, FALSE))
check("3 that lysed vs 3 that never did: exact permutation p = 0.1 (the smallest 3 vs 3 can give), z > 0 = earlier",
      identical(lr3$method, "exact log-rank") && isTRUE(all.equal(lr3$p, 0.1)) && lr3$z > 0)
lr4 <- env$logrank_test(c(60, 61, 62, 63), rep(TRUE, 4), rep(180, 4), rep(FALSE, 4))
check("4 vs 4 can reach p < 0.05 (2/70)", isTRUE(all.equal(lr4$p, 2 / 70)))

cat("\n--- treatment_comparison ---\n")
tc <- env$treatment_comparison(rm, "Uninfected", tunit = "min")
tb_ <- tc$table
check("every metric x treatment row; the control is never compared with itself or swapped",
      nrow(tb_) == 12 && all(tb_$control == "Uninfected") && !any(tb_$sample == "Uninfected") &&
        setequal(unique(tb_$metric), env$TCMP_DEFAULT_METRICS))
a1 <- tb_[tb_$metric == "auc" & tb_$sample == "Phage MOI 10", ]
au <- rm$auc[rm$sample == "Phage MOI 10"]; ac <- rm$auc[rm$sample == "Uninfected"]; tt <- t.test(au, ac)
check("AUC row = Welch t on the per-replicate AUCs: means, difference, CI, p as t.test gives",
      isTRUE(all.equal(c(a1$mean, a1$mean_control, a1$difference, a1$ci_low, a1$ci_high, a1$p),
                       c(mean(au), mean(ac), mean(au) - mean(ac), tt$conf.int[1], tt$conf.int[2], tt$p.value))) && identical(a1$test, "Welch t"))
check("% change = (mean / control mean - 1) x 100 with the CI around it", isTRUE(all.equal(a1$pct_change, (mean(au) / mean(ac) - 1) * 100)) &&
        a1$pct_low < a1$pct_change && a1$pct_high > a1$pct_change)
pa <- tb_$p[tb_$metric == "auc"]
check("p is Holm-adjusted across the treatments of each metric", isTRUE(all.equal(tb_$p_adj[tb_$metric == "auc"], p.adjust(pa, "holm"))))
check("direction words: lower AUC / peak; (v2.31.0) time of peak vs a control that never falls is not reached, so log-rank",
      identical(a1$direction, "lower") && identical(tb_$reached_control[tb_$metric == "time_max_od" & tb_$sample == "Phage MOI 10"], "0 of 3") &&
        grepl("^exact log-rank", tb_$test[tb_$metric == "time_max_od" & tb_$sample == "Phage MOI 10"]))
lo <- tb_[tb_$metric == "lysis_time", ]
check("lysis onset vs a control that never lysed: kept, 'reached 3 of 3 / 0 of 3', exact log-rank, no mean difference",
      nrow(lo) == 2 && all(lo$reached == "3 of 3") && all(lo$reached_control == "0 of 3") && all(lo$test == "exact log-rank") &&
        all(is.na(lo$difference)) && all(is.na(lo$pct_change)) && all(abs(lo$p - 0.1) < 1e-12))
check("a warning says the censored rows are not dropped and that 3 vs 3 cannot reach p < 0.1", any(grepl("smallest possible p is 0.1", tc$warnings)))
check("one sentence per row naming the treatment, the control, the size and the test",
      length(tc$findings) == nrow(tb_) && grepl("^AUC: Phage MOI 10 lower than Uninfected by 86 % \\[Welch t, p \\(Holm\\) = ", tc$findings[2]) &&
        any(grepl("^Time of peak: Phage MOI 10 reached it in 3 of 3 replicates \\(mean 60.0 min\\), Uninfected in 0 of 3", tc$findings)) &&
        any(grepl("^Lysis onset: Phage MOI 10 reached it in 3 of 3 replicates \\(mean 61.2 min\\), Uninfected in 0 of 3; not significant \\[exact log-rank", tc$findings)))
tcl <- env$treatment_comparison(rm, "Uninfected", labels = c(Uninfected = "Ctrl", `Phage MOI 10` = "P10", `Phage MOI 0.1` = "P0.1"))
check("display names in the sentences", grepl("^AUC: P0.1 lower than Ctrl", tcl$findings[1]))
tca <- env$treatment_comparison(rm, "Uninfected", adjust_across = TRUE)
check("adjust across all metrics: one Holm family over the table", isTRUE(all.equal(tca$table$p_adj, p.adjust(tca$table$p, "holm"))))
tcm <- env$treatment_comparison(rm, "Phage MOI 0.1", metrics = c("auc", "lysis_time"), method = "nonparametric")
mw <- tcm$table[tcm$table$metric == "lysis_time" & tcm$table$sample == "Phage MOI 10", ]
check("Mann-Whitney (exact) when every replicate reached the event; log-rank against the never-lysing sample",
      identical(mw$test, "Mann-Whitney") && isTRUE(all.equal(mw$p, 0.1)) &&
        identical(tcm$table$test[tcm$table$metric == "lysis_time" & tcm$table$sample == "Uninfected"], "exact log-rank"))
check("no control: a message, no table", nrow(env$treatment_comparison(rm, "")$table) == 0 && any(grepl("control", env$treatment_comparison(rm, "")$warnings)))
s1 <- env$treatment_comparison(rm[rm$replicate == "1", ], "Uninfected", tunit = "min")
check("one curve per sample: the differences in words, no p, and a note saying why",
      all(!is.finite(s1$table$p)) && grepl("^AUC: Phage MOI 0.1 lower than Uninfected by [0-9]+ %; not tested \\(fewer than 2 values\\)\\.$", s1$findings[1]) &&
        any(grepl("single curve", s1$warnings)))
check("Mann-Whitney rows carry no CI beside the mean difference (its interval is for a location shift and cannot reach 95 % at 3 vs 3)",
      all(is.na(tcm$table$ci_low[tcm$table$test == "Mann-Whitney"])) && all(is.finite(tcm$table$difference[tcm$table$test == "Mann-Whitney"])))
rz <- rm; rz$time_max_od[rz$sample == "Phage MOI 10"] <- 60; rz$time_max_od[rz$sample == "Uninfected"] <- 165
rn <- rm; rn$auc[rn$sample == "Phage MOI 10"] <- NA_real_
fn <- env$treatment_comparison(rn, "Uninfected", metrics = "auc")$findings
check("a sample with no value at all says why it was not tested",
      any(grepl("^AUC: Phage MOI 10 not tested against Uninfected \\(no value in any replicate of Phage MOI 10\\)\\.$", fn)))
rz$lysis_time[rz$sample == "Uninfected"] <- 170   # v2.31.0: time of peak counts only on a curve that falls
z1 <- env$treatment_comparison(rz, "Uninfected", metrics = "time_max_od", tunit = "min")$table
check("no spread within either group (time of peak on the reading grid): exact permutation test, not 'not possible'",
      identical(z1$test[z1$sample == "Phage MOI 10"], "exact permutation (no spread within the groups)") && isTRUE(all.equal(z1$p[z1$sample == "Phage MOI 10"], 0.1)) &&
        identical(z1$direction[z1$sample == "Phage MOI 10"], "no significant difference"))
# one replicate of a treatment did not lyse: 2 of 3 reached -> log-rank, not a t test on 2 values
rm2 <- rm; rm2$lysis_time[rm2$sample == "Phage MOI 10" & rm2$replicate == "3"] <- NA
r2 <- env$treatment_comparison(rm2, "Phage MOI 0.1", metrics = "lysis_time")$table
check("2 of 3 replicates reached: compared by log-rank with the third censored at its last reading",
      identical(r2$reached[r2$sample == "Phage MOI 10"], "2 of 3") && identical(r2$test[r2$sample == "Phage MOI 10"], "exact log-rank"))

cat("\n--- one AUC everywhere ---\n")
s0 <- env$auc_settings_resolved(list(baseline = "none", baseline_value = 0, t_from = NULL, t_to = NULL), rp)
check("defaults on curves of equal length: not active, the metric table is returned untouched", !isTRUE(s0$active) && identical(env$apply_auc_settings(rm, rp, s0, "Uninfected"), rm))
rpr <- rp[!(rp$variable == "Phage MOI 10" & rp$time > 150), ]
sr <- env$auc_settings_resolved(list(baseline = "none", baseline_value = 0, t_from = NULL, t_to = NULL), rpr, common = TRUE)
check("'same time range' ticked, samples read over different times: the shared range (0 to 150) is used", isTRUE(sr$active) && isTRUE(sr$trimmed) && sr$t_from == 0 && sr$t_to == 150)
rpw <- rp[!(rp$variable == "Phage MOI 10" & rp$replicate == "2" & rp$time == max(rp$time)), ]
check("one well missing its last reading does not shorten every sample's window (the range is per sample)",
      !isTRUE(env$auc_settings_resolved(list(baseline = "none", baseline_value = 0, t_from = NULL, t_to = NULL), rpw, common = TRUE)$active))
sw <- env$auc_settings_resolved(list(baseline = "none", baseline_value = 0, t_from = NULL, t_to = NULL), rpr)
check("by default (a sample whose readings stop when it lyses must not cut every AUC): not applied; a note names the short sample and says each AUC is over its own readings (v2.32.0: a fact, not a warning)",
      !isTRUE(sw$active) && isTRUE(sw$differ) && grepl("Phage MOI 10: 0 to 150", env$auc_span_warning(sw)) && grepl("the others to 180", env$auc_span_warning(sw)) &&
        grepl("each AUC is the area over that sample's own readings", env$auc_span_warning(sw), fixed = TRUE) && is.na(env$auc_span_warning(sr)) && is.na(env$auc_span_warning(s0)))
rmr <- env$compute_replicate_metric_rows(rpr, ref_sample = "Uninfected")
rma <- env$apply_auc_settings(rmr, rpr, sr, "Uninfected")
at <- env$auc_table(rpr, t_from = 0, t_to = 150)$replicates
check("the per-replicate AUC is auc_table()'s over that window; infection strength and relative growth follow it",
      isTRUE(all.equal(rma$auc, at$auc[match(paste(rma$sample, rma$replicate), paste(at$sample, at$replicate))])) &&
        isTRUE(all.equal(rma$infection_strength, 1 - rma$auc / mean(rma$auc[rma$sample == "Uninfected"]))) &&
        isTRUE(all.equal(rma$relative_growth, rma$auc / mean(rma$auc[rma$sample == "Uninfected"]))))
sb <- env$auc_settings_resolved(list(baseline = "first", baseline_value = 0, t_from = 30, t_to = NULL), rp)
check("a baseline / typed window: active, described in words", isTRUE(sb$active) && grepl("from 30 to the end, above the first reading", env$auc_settings_text(sb)))
pd <- aggregate(value ~ time + variable, rp, mean); names(pd)[3] <- "mean_value"
mm <- env$compute_curve_metrics(pd, ref_sample = "Uninfected"); mma <- env$apply_auc_settings(mm, pd, sb, "Uninfected")
check("the mean-curve metrics take the same AUC (one row per sample)", isTRUE(all.equal(mma$auc, env$auc_table(transform(pd, value = mean_value), baseline = "first", t_from = 30)$replicates$auc[match(mma$sample, unique(pd$variable))])))

cat("\n--- the app ---\n")
rt <- htmltools::renderTags(env$ui); h <- paste(rt$head, rt$html)
check("Statistics tab: the Treatment comparison section first, open, with its controls and downloads",
      grepl('<details class="stats-section" open id="tcmp_section">', h, fixed = TRUE) || grepl('<details open class="stats-section" id="tcmp_section">', h, fixed = TRUE) ||
        grepl('id="tcmp_section"', h, fixed = TRUE) && regexpr('id="tcmp_section"', h) < regexpr("Summary statistics", h) &&
        all(vapply(c('id="tcmp_metrics"', 'id="tcmp_method"', 'id="tcmp_adjust_across"', 'id="downloadTreatmentCSV"', 'id="downloadTreatmentFindings"', 'id="auc_common_window"'),
                   function(x) grepl(x, h, fixed = TRUE), NA)))
check("the figure is offered under Analysis figures (and so in the composer and the bundle)", "treatment_effects" %in% env$ANALYSIS_FIGURE_CHOICES &&
        "treatment_effects" %in% env$COMPOSE_PANEL_CHOICES)
R <- new.env(); R$upd <- list()
env$updateSelectInput <- function(session, inputId, ...) {   # record the updates the server sends (the mock session does not apply them)
  R$upd[[length(R$upd) + 1L]] <- c(list(id = inputId), list(...)); shiny::updateSelectInput(session, inputId, ...) }
testServer(app, {
  S <- session$setInputs
  ingest_data(d, "demo.csv"); do.call(S, env$APP_DEFAULTS); S(selected_samples = rv$od_vars, export_format = "svg")
  S(metrics_ref_sample = "Uninfected"); session$flushReact()
  R$tab <- tcmp_current()$table
  R$disp <- tcmp_display(R$tab)
  R$csv <- tcmp_display(R$tab, csv = TRUE)
  R$note <- as.character(output$tcmp_note$html); R$find <- as.character(output$tcmp_findings$html)
  R$rm_def <- replicate_metric_rows_current()
  S(tcmp_control = "Phage MOI 0.1"); session$flushReact()
  R$ref_after <- Filter(function(u) identical(u$id, "metrics_ref_sample"), R$upd); R$ref_after <- if (length(R$ref_after)) R$ref_after[[length(R$ref_after)]]$selected else NULL
  S(metrics_ref_sample = "Uninfected"); session$flushReact()
  p <- build_analysis_plot("treatment_effects"); R$p <- p
  R$key <- tryCatch(legend_key_for(p), error = function(e) NULL)
  R$legtxt <- tryCatch(figure_legend_text_for(p), error = function(e) "")
  S(auc_from = "30", auc_to = "120"); session$flushReact()
  R$rm_win <- replicate_metric_rows_current(); R$cm_win <- curve_metrics_current(); R$s22 <- s22_auc_current()$replicates
  R$tab_win <- tcmp_current()$table
  R$auc_note <- as.character(output$s22_auc_note$html)
  S(auc_from = "", auc_to = "", analysis_type = "treatment_effects"); session$flushReact()
})
# a sample whose readings stop early (as a well that lysed and was no longer read): the span warning travels with the result
d3 <- d; for (j in which(names(d3) == "Phage MOI 10")) d3[d3$Time > 60, j] <- NA   # the replicate columns share the name: by position
testServer(app, {
  S <- session$setInputs
  ingest_data(d3, "short.csv"); do.call(S, env$APP_DEFAULTS); S(selected_samples = rv$od_vars, export_format = "svg")
  S(metrics_ref_sample = "Uninfected", analysis_type = "treatment_effects"); session$flushReact()
  R$sw <- tcmp_current()$warnings
  f <- tempfile(fileext = ".txt"); writeLines(c(tcmp_current()$findings, "", tcmp_current()$warnings), f); R$sw_txt <- readLines(f)
  R$sw_note <- attr(build_analysis_plot("treatment_effects"), "figure_note")
  R$sw_screen <- as.character(output$tcmp_note$html)
})
check("short-span sample: the comparison's warnings, the findings text and the figure note all name it (once on screen)",
      any(grepl("not read over the same times \\(Phage MOI 10: 0 to 60", R$sw)) && any(grepl("Phage MOI 10: 0 to 60", R$sw_txt)) &&
        any(grepl("Phage MOI 10: 0 to 60", R$sw_note)) && lengths(regmatches(R$sw_screen, gregexpr("not read over the same times", R$sw_screen))) == 1)
check("server: the comparison is against the reference sample, in the sample order", nrow(R$tab) == 12 && all(R$tab$control == "Uninfected"))
check("the screen table: mean +/- SD, reached, difference and % change with CIs, p and Holm p",
      all(c("Treatment mean ± SD", "Reached (treatment / control)", "Difference (95 % CI)", "Change vs control, % (95 % CI)", "p (Holm)") %in% names(R$disp)) &&
        any(grepl("^-?[0-9.]+ \\(-?[0-9.]+ to -?[0-9.]+\\)$", R$disp$`Change vs control, % (95 % CI)`)))
check("the CSV keeps the numbers and the raw sample names", all(c("pct_change", "pct_low", "p_adj", "sample_raw", "control_raw") %in% names(R$csv)))
check("the note names the control and the test; the findings list bolds the significant results",
      grepl("compared with the control 'Uninfected'", R$note) && grepl("Welch", R$note) && grepl("<b>AUC: Phage", R$find, fixed = TRUE))
check("picking the control in the section sets the reference sample (one setting)", identical(R$ref_after, "Phage MOI 0.1"))
check("at the default AUC settings the metrics keep the engine's whole-curve AUC", isTRUE(all.equal(R$rm_def$auc, rm$auc[match(paste(R$rm_def$sample, R$rm_def$replicate), paste(rm$sample, rm$replicate))])))
check("a typed AUC window reaches the per-replicate metrics, the mean-curve metrics, the AUC section and the comparison alike",
      { k <- match(paste(R$rm_win$sample, R$rm_win$replicate), paste(R$s22$sample, R$s22$replicate)); isTRUE(all.equal(R$rm_win$auc, R$s22$auc[k])) } &&
        all(R$rm_win$auc < R$rm_def$auc) && all(R$cm_win$auc < tapply(R$rm_def$auc, R$rm_def$sample, mean)[R$cm_win$sample] * 1.05) &&
        isTRUE(all.equal(R$tab_win$mean[R$tab_win$metric == "auc"][1], mean(R$rm_win$auc[R$rm_win$sample == R$tab_win$sample[R$tab_win$metric == "auc"][1]]))))
check("the AUC note says the window and that it applies everywhere", grepl("from 30 to 120", R$auc_note) && grepl("give the AUC everywhere", R$auc_note))
b <- ggplot2::ggplot_build(R$p)
check("figure: one point per treatment and drawable metric, the control not drawn, a dashed line at 0",
      { pts <- b$data[[which(vapply(R$p$layers, function(l) inherits(l$geom, "GeomPoint"), NA))[1]]]; nrow(pts) == sum(is.finite(R$tab$pct_change)) } &&
        inherits(R$p$layers[[1]]$geom, "GeomVline"))
check("figure note says which rows are not drawn (the never-lysing control)", any(grepl("Not drawn", attr(R$p, "figure_note"))) && any(grepl("Lysis onset", attr(R$p, "figure_note"))))
check("the figure has a legend key and a legend text starter naming the treatments, not the control",
      !is.null(R$key) && grepl("Phage MOI 10", R$legtxt) && grepl("Phage MOI 0.1", R$legtxt) && !grepl("Uninfected (", R$legtxt, fixed = TRUE))

cat("\n", pass, "passed,", fail, "failed\n")
if (fail > 0) quit(status = 1)
