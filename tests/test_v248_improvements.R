# ============================================================================
# v2.48.0: an improvement round on the interface, the figures and the metrics
#   - lysis rate, duration and rate constant over 10-90 % of the drop (the fall itself, whatever the length of the tail)
#   - the Slope fit figure: the lines of Statistics > Slopes drawn on the curves, with its key and legend text
#   - a flat slope is called flat; a warning when the lines were not fitted over the same readings
#   - the metric summary keeps the control in its place when it never reaches an event
#   - the page: the analysis figure above its options, start buttons, the dashboard rows in the figure's order,
#     Statistics > Find a section
# Built-in demo data and synthetic curves only.
# Run from the repository root:  Rscript tests/test_v248_improvements.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v248_improvements.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
near <- function(a, b, tol = 1e-9) length(a) == length(b) && all(is.finite(a) & is.finite(b)) && all(abs(a - b) < tol)
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
src <- paste(readLines("Lysis_Curve_App_v28.R", warn = FALSE), collapse = "\n")
check("APP_VERSION is 2.48.0 or later", package_version(env$APP_VERSION) >= "2.48.0")

cat("\n--- lysis speed over 10-90 % of the drop ---\n")
M <- env$compute_one_curve_metrics
# logistic growth, then from t_lys an exponential fall to a floor with rate constant k
curve <- function(t, k = 0.05, t_lys = 150, peak = 1, floor = 0.03) {
  g <- function(x) peak / (1 + (peak / 0.05 - 1) * exp(-0.05 * x))
  ifelse(t <= t_lys, g(t), floor + (g(t_lys) - floor) * exp(-k * (t - t_lys)))
}
h <- M(c(0, 10, 20, 30, 40, 50, 60), c(0.5, 1, 0.95, 0.5, 0.05, 0, 0), "x")   # peak 1 at t = 10, drop 1: levels 0.9 and 0.1
t10 <- 20 + 10 * 0.05 / 0.45; t90 <- 30 + 10 * 0.4 / 0.45
check("a hand-computed curve: duration = t90 - t10, rate = 0.8 x drop / duration, constant = ln 9 / duration",
      near(h$lysis_duration_10_90, t90 - t10) && near(h$lysis_rate_10_90, 0.8 / (t90 - t10)) && near(h$lysis_rate_constant, log(9) / (t90 - t10)))
runs <- lapply(c(300, 480, 720), function(end) { t <- seq(0, end, 5); M(t, curve(t), "x") })
check("the same lysis read for 300, 480 or 720 min: the 10-90 % rate does not move (the peak-to-trough rate falls 4-fold)",
      diff(range(vapply(runs, function(m) m$lysis_rate_10_90, 0))) < 1e-4 && abs(runs[[1]]$lysis_rate / runs[[3]]$lysis_rate) > 4)
check("the duration is ln 9 / k and the rate constant is k (k = 0.05 and 0.1, 5-min readings)",
      abs(runs[[2]]$lysis_duration_10_90 - log(9) / 0.05) < 0.5 && abs(runs[[2]]$lysis_rate_constant - 0.05) < 0.001 &&
        abs({ t <- seq(0, 480, 5); M(t, curve(t, k = 0.1), "x")$lysis_rate_constant } - 0.1) < 0.002)
t <- seq(0, 480, 5); full <- M(t, curve(t), "x"); half <- M(t, curve(t) / 2, "x")
check("half the culture density: half the rate, the same duration and rate constant",
      near(half$lysis_rate_10_90, full$lysis_rate_10_90 / 2, 1e-6) && near(half$lysis_duration_10_90, full$lysis_duration_10_90, 1e-6) && near(half$lysis_rate_constant, full$lysis_rate_constant, 1e-6))
t15 <- seq(0, 480, 15)
check("15-min readings: within 2 % of the 5-min value", abs(M(t15, curve(t15), "x")$lysis_rate_constant / full$lysis_rate_constant - 1) < 0.02)
none <- M(t, curve(t, t_lys = 1e9), "x")
check("a curve that does not lyse: all three NA", is.na(none$lysis_rate_10_90) && is.na(none$lysis_duration_10_90) && is.na(none$lysis_rate_constant))
check("the columns are appended: every earlier column keeps its place",
      identical(tail(names(full), 4), c("lysis_complete_time", "lysis_rate_10_90", "lysis_duration_10_90", "lysis_rate_constant")))
nw <- c("lysis_rate_10_90", "lysis_duration_10_90", "lysis_rate_constant")
check("named, defined and offered in the treatment comparison", all(nw %in% names(env$ANALYSIS_METRIC_LABELS)) && all(nw %in% names(env$METRIC_DEFINITIONS)) && all(nw %in% env$TCMP_METRIC_CHOICES))
check("units on the value axis: OD per time, time, per time",
      grepl("(A550 per min)", env$metric_axis_label("lysis_rate_10_90", "min", "A550"), fixed = TRUE) && grepl("(min)", env$metric_axis_label("lysis_duration_10_90", "min", "A550"), fixed = TRUE) &&
        grepl("(min\u207b\u00b9)", env$metric_axis_label("lysis_rate_constant", "min", "A550"), fixed = TRUE))
check("the old lysis rate says what it depends on", grepl("how long the curve was read", env$METRIC_DEFINITIONS[["lysis_rate"]], fixed = TRUE))

cat("\n--- slopes: flat, and fitted over the same readings ---\n")
sl <- function(...) { l <- list(...); data.frame(sample = rep(names(l), lengths(l)), slope = unlist(l, use.names = FALSE), stringsAsFactors = FALSE) }
fl <- env$slope_compare(sl(Control = c(-0.010, -0.011, -0.012), Flat = c(-2e-5, 3e-5, 1e-5), Falls = c(-0.021, -0.022, -0.024)), "Control")$table
check("a slope whose CI includes 0 is flat, with no % of it; the others as before",
      identical(fl$result, c("flat, the control falls", "falls faster")) && is.na(fl$pct_change[1]) && is.finite(fl$pct_change[2]))
fc <- env$slope_compare(sl(Control = c(-2e-5, 3e-5, 1e-5), Falls = c(-0.021, -0.022, -0.024)), "Control")$table
check("a flat control is said to be flat", identical(fc$result, "falls, the control is flat") && is.na(fc$pct_change))
un <- sl(Control = c(-0.010, -0.011, -0.012), A = c(-0.021, -0.022, -0.024)); un$n_points <- c(13, 13, 13, 9, 9, 9); un$t_start <- 0; un$t_end <- c(180, 180, 180, 120, 120, 120)
ev <- un; ev$n_points <- 13; ev$t_end <- 180
check("lines not fitted over the same readings: a warning; over the same readings: none",
      any(grepl("not fitted over the same readings", env$slope_compare(un, "Control")$warnings)) && !any(grepl("not fitted over the same readings", env$slope_compare(ev, "Control")$warnings)))

cat("\n--- an event some replicates never reached ---\n")
ev <- data.frame(sample = rep(c("WT", "Mutant"), each = 3), lysis_complete_time = c(203.1, 204.7, 205.4, 223.2, 224.0, NA), max_od = c(1, 1.1, 0.9, 1, 1.05, 0.95))
w1 <- env$compare_replicate_metric(ev, "lysis_complete_time", "WT")$warnings; w2 <- env$compare_replicate_metric(ev, "max_od", "WT")$warnings
check("the replicate test says when replicates that never reached the event are left out (Mutant: 2 of 3), and only then",
      any(grepl("Mutant: 2 of 3", w1, fixed = TRUE) & grepl("Treatment comparison", w1, fixed = TRUE)) && !any(grepl("Not every replicate reached", w2, fixed = TRUE)) &&
        !any(grepl("Not every replicate reached", env$compare_replicate_metric(ev[-6, ], "lysis_complete_time", "WT")$warnings, fixed = TRUE)))

cat("\n--- the app ---\n")
r <- list()
suppressWarnings(testServer(app, {
  S <- session$setInputs
  r$hint <- as.character(output$plot_container$html)
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; S(selected_samples = v, metrics_ref_sample = v[1], slope_scale = "linear", slope_from = "60", slope_to = "105", analysis_type = "slope_fit")
  p <- generate_analysis_plot("slope_fit"); r$v <- v
  r$note <- paste(attr(p, "figure_note"), collapse = " "); r$sum <- s22_slope_current()$summary; r$ylab_lin <- env$label_plain_text(p$labels$y)
  b <- ggplot_build(p); r$layers <- vapply(p$layers, function(l) class(l$geom)[1], "")
  seg <- b$data[[which(r$layers == "GeomSegment")[1]]]; r$seg <- seg[order(seg$x, seg$y), c("x", "xend", "y", "yend")]
  r$rep <- s22_slope_current()$replicates
  r$key <- legend_key_for(p); r$ent <- figure_key_entries(p); r$txt <- figure_legend_text_for(p)
  S(slope_scale = "ln"); r$ylab_ln <- env$label_plain_text(generate_analysis_plot("slope_fit")$labels$y)
  S(slope_from = "", slope_to = ""); pw <- generate_analysis_plot("slope_fit"); r$note_whole <- paste(attr(pw, "figure_note"), collapse = " ")
  r$layers_whole <- vapply(pw$layers, function(l) class(l$geom)[1], "")
  S(slope_from = "900", slope_to = "950"); pe <- generate_analysis_plot("slope_fit"); r$empty <- gsub("\\s+", " ", paste(unlist(lapply(pe$layers, function(l) l$aes_params$label)), collapse = " "))
  S(slope_from = "", slope_to = "", analysis_type = "metric_summary", analysis_metrics = c("lysis_time", "od_drop"))
  pm <- generate_analysis_plot("metric_summary"); r$x_order <- ggplot_build(pm)$layout$panel_params[[1]]$x$get_labels()
  S(analysis_metrics = nw); pn <- generate_analysis_plot("metric_summary"); r$facets <- levels(pn$data$metric)
  r$dash <- as.character(output$dash_metrics_table)
  r$rm <- replicate_metric_rows_current()
  r <<- r
}))
check("before any data: the two ways to start are buttons", grepl("Choose a file", r$hint, fixed = TRUE) && grepl("Load demo data", r$hint, fixed = TRUE) && grepl("kc-start-actions", r$hint, fixed = TRUE) && grepl("load_demo", r$hint, fixed = TRUE))
check("Slope fit is an analysis figure, a curve figure with its own x and y range", "slope_fit" %in% env$ANALYSIS_FIGURE_CHOICES && all(c("xmin", "ymin", "curve_pt") %in% env$afig_caps("slope_fit")))
check("it draws points, a line per sample and the typed window", all(c("GeomPoint", "GeomSegment", "GeomVline") %in% r$layers) && nrow(r$seg) == 3)
mn <- function(s, col) mean(r$rep[[col]][r$rep$sample == s])
exp_y <- sort(vapply(r$v, function(s) mn(s, "intercept") + mn(s, "slope") * 60, 0))
check("each line is the mean of its replicates' fitted lines, over the window", all(r$seg$x == 60) && all(r$seg$xend == 105) && near(sort(r$seg$y), exp_y, 1e-9))
check("the note gives each sample's slope as the Slopes table has it, with the unit",
      all(vapply(r$sum$mean, function(m) grepl(formatC(signif(m, 3), format = "g"), r$note, fixed = TRUE), TRUE)) && grepl("A550 per min", r$note, fixed = TRUE) && grepl("from 60 to 105 min", r$note, fixed = TRUE))
check("the value axis names what is drawn: the y label, or its logarithm", !grepl("^ln", r$ylab_lin) && grepl("^ln", r$ylab_ln))
check("it has a legend key with every sample (colour, marker, line) and a legend text",
      inherits(r$key, "gtable") && nrow(r$ent) == 3 && all(nzchar(r$ent$colour)) && all(r$ent$linetype == "solid") && grepl("Slope fit", r$txt, fixed = TRUE) && all(vapply(r$v, grepl, TRUE, x = r$txt, fixed = TRUE)))
check("the whole curve: no window lines, and the note says so", !"GeomVline" %in% r$layers_whole && grepl("of the whole curve", r$note_whole, fixed = TRUE))
check("a window with no readings: the figure area says why (no slope to draw)", grepl("Figure not available: No slope to draw", r$empty, fixed = TRUE))
check("metric summary: a control that never lyses keeps its place (first), not the right-hand end", identical(r$x_order[1], r$v[1]) && length(r$x_order) == 3)
check("the new metrics are facets of the metric summary, with units", length(r$facets) == 3 && grepl("per min", r$facets[1], fixed = TRUE))
ctl <- regexpr(r$v[1], r$dash, fixed = TRUE); trt <- regexpr(r$v[2], r$dash, fixed = TRUE)
check("dashboard key metrics: the rows in the figure's sample order (the control first)", ctl > 0 && trt > 0 && ctl < trt)
a <- tapply(r$rm$lysis_rate_constant, r$rm$sample, mean)
check("the demo: both phage samples have a lysis rate constant, the uninfected control none", all(is.finite(a[r$v[2:3]])) && is.na(a[[r$v[1]]]))

cat("\n--- the page ---\n")
ui <- as.character(app$ui %||% "")
if (!nzchar(ui)) ui <- paste(as.character(tryCatch(env$ui, error = function(e) "")), collapse = "")
html <- if (nzchar(ui)) ui else src
pos <- function(x) regexpr(x, html, fixed = TRUE)[1]
check("Analysis figures: the figure is above its options, in a box that can stay in view",
      pos("kc_afig_stick") > 0 && pos("kc_afig_stick") < pos("afig_settings_ui") && grepl("kcAfigStick", src, fixed = TRUE))
check("Statistics: a find-a-section box that is not a Shiny input (no type attribute), Open all and Close all",
      grepl('tags$input(id = "kc_stats_find"', src, fixed = TRUE) && grepl("kcStatsFind", src, fixed = TRUE) && grepl("Open all", src, fixed = TRUE))
check("the Mann-Whitney floor is said of the unadjusted p", grepl("the unadjusted p cannot go below", src, fixed = TRUE))

cat("\n--- the legend key and legend text of every analysis figure ---\n")
klabs <- function(k) if (is.null(k)) character(0) else env$legend_key_labels(k)
fig_legend <- function(p) {   # the labels of the legend ON the figure; character(0) for none
  g <- env$kc_with_scratch_device(function() ggplot2::ggplotGrob(p)); i <- which(grepl("guide-box", g$layout$name, fixed = TRUE) & !vapply(g$grobs, inherits, NA, "zeroGrob"))
  unlist(lapply(g$grobs[i], env$legend_key_labels)) }
K <- list(); X <- list()
suppressWarnings(testServer(app, {
  S <- session$setInputs
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; S(selected_samples = v, metrics_ref_sample = v[1], export_format = "svg"); session$flushReact()
  for (ty in unname(env$ANALYSIS_FIGURE_CHOICES)) {
    S(analysis_type = ty, analysis_key_on_axis_figure = TRUE, analysis_key_on_figure = TRUE, fit_key_on_figure = TRUE); p1 <- generate_analysis_plot(ty)
    on <- fig_legend(p1); key <- klabs(legend_key_for(p1)); txt <- figure_legend_text_for(p1)
    S(analysis_key_on_axis_figure = FALSE, analysis_key_on_figure = FALSE, fit_key_on_figure = FALSE); p0 <- generate_analysis_plot(ty)
    K[[ty]] <- list(ph = is_placeholder_plot(p1), on = on, key = key, off = fig_legend(p0), key_off = klabs(legend_key_for(p0)), txt = txt)
  }
  S(analysis_key_on_axis_figure = TRUE, analysis_key_on_figure = TRUE, fit_key_on_figure = TRUE, analysis_type = "auc")
  pa <- generate_analysis_plot("auc")
  X$auc_pos <- as.character(ggplot2::calc_element("legend.position", ggplot2::theme_get() + pa$theme))[1]
  X$auc_xy  <- as.numeric(ggplot2::calc_element("legend.position.inside", ggplot2::theme_get() + pa$theme))
  X$corner  <- slot_key_corner(pa, flip = FALSE, n_entries = 3, kind = "auc")
  S(analysis_type = "metric_summary", analysis_metrics = "od_drop"); X$ms_note <- paste(attr(generate_analysis_plot("metric_summary"), "figure_note"), collapse = " ")
  S(analysis_type = "od_at_times", extract_times = ""); X$odt <- figure_legend_text_for(generate_analysis_plot("od_at_times"))
  X$odt_note <- paste(attr(generate_analysis_plot("od_at_times"), "figure_note"), collapse = " ")
  ingest_data(env$make_demo_data("moi_series"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; S(selected_samples = v, metrics_ref_sample = v[1], analysis_type = "dose_response", analysis_key_on_axis_figure = FALSE); session$flushReact()
  pdr <- generate_analysis_plot("dose_response"); li <- which(vapply(pdr$layers, function(l) inherits(l$geom, "GeomLine"), NA))
  X$dose_line <- unique(unlist(lapply(li, function(i) pdr$layers[[i]]$aes_params$colour)))
  X$dose_pts  <- length(unique(ggplot_build(pdr)$data[[length(pdr$layers)]]$colour))
  K <<- K; X <<- X
}))
ok_on  <- vapply(K, function(a) !isTRUE(a$ph) && length(a$on) >= 2L && identical(a$on, a$key), NA)
ok_off <- vapply(K, function(a) length(a$off) == 0L && identical(a$key_off, a$key), NA)
check(paste0("all ", length(K), " analysis figures: with its key switch on, the figure carries the key, entry for entry the same as the downloaded key",
             if (!all(ok_on)) paste0(" [not: ", paste(names(K)[!ok_on], collapse = ", "), "]")), length(K) >= 21L && all(ok_on))
check(paste0("and with the switch off none carries a key, while the downloaded key stays the same", if (!all(ok_off)) paste0(" [not: ", paste(names(K)[!ok_off], collapse = ", "), "]")), all(ok_off))
check("the dose-response and small-multiples figures are in the group whose key is off the figure until asked for",
      all(c("dose_response", "replicate_facets") %in% env$AXIS_NAMED_FIGURES) && length(K$dose_response$on) == 2L && length(K$replicate_facets$on) == 3L)
check("every analysis figure has a legend text that names what it shows", all(vapply(K, function(a) is.character(a$txt) && nchar(a$txt) > 30, NA)))
check("AUC with its key on the figure: the key is in a corner that holds none of the figure's marks (top left holds the control's)",
      identical(X$auc_pos, "inside") && X$corner$hits == 0 && X$corner$all[["top-left"]] > 0 && !identical(X$corner$corner, "top-left") && X$auc_xy[1] > 0.5)
check("legend text: an axis name keeps its spaces", grepl("A550 relative to Uninfected", K$normalized$txt, fixed = TRUE) && grepl("A550 minus Uninfected", K$difference$txt, fixed = TRUE) &&
        identical(env$label_plain_text(env$label_with_subscripts("A550 relative to OD600 of X")), "A550 relative to OD600 of X"))
check("legend text: the asterisks of the difference figure are explained", grepl("Asterisks: the sample differs from 'Uninfected' at that time", K$difference$txt, fixed = TRUE))
check("legend text: the landmark figure names each marker, and gives its samples as lines only",
      grepl("open circles, lag end", K$landmarks$txt, fixed = TRUE) && grepl("filled squares, trough", K$landmarks$txt, fixed = TRUE) && grepl("Uninfected (black);", K$landmarks$txt, fixed = TRUE))
check("legend text: the phase figure names each phase's colour", grepl("lag (grey)", K$phases$txt, fixed = TRUE) && grepl("lysis (orange)", K$phases$txt, fixed = TRUE))
check("legend text: a sample the figure draws no marker for is given none (lysed fraction: the control never reaches one half)",
      grepl("Uninfected (black);", K$lysed_fraction$txt, fixed = TRUE) && grepl("Phage MOI 10 (orange, filled squares)", K$lysed_fraction$txt, fixed = TRUE))
check("legend text: notes that point into the app stay on the page (OD at chosen times with no times typed)",
      grepl("Statistics > OD at chosen times", X$odt_note, fixed = TRUE) && !grepl(" > ", X$odt, fixed = TRUE))
check("legend text: one n when every heatmap cell has the same; the AUC baseline only when one is set; the correction by its name",
      grepl("mean of n = 3.", K$heatmap$txt, fixed = TRUE) && grepl("Trapezoidal integration.", K$auc$txt, fixed = TRUE) && !grepl("above the baseline", K$auc$txt, fixed = TRUE) &&
        grepl("by \u0160id\u00e1k", K$per_time$txt, fixed = TRUE))
check("metric summary: a sample with no value for a metric that is not an event is named in the note", grepl("No value (no point drawn): OD drop", X$ms_note, fixed = TRUE) && grepl("Uninfected", X$ms_note, fixed = TRUE))
check("dose-response: the line that joins samples of different colours is grey", identical(X$dose_line, "grey40") && X$dose_pts >= 4L)
sk <- list(grid::rectGrob(), grid::rectGrob()); for (i in 1:2) { attr(sk[[i]], "width_in") <- 0.6; attr(sk[[i]], "height_in") <- 0.3 }
st <- env$stack_legend_keys(sk, c("a Main", "b Specific growth rate vs time, a long panel name"), size = 7)
hw <- env$kc_with_scratch_device(function() grid::convertWidth(grid::grobWidth(grid::textGrob("b Specific growth rate vs time, a long panel name", gp = grid::gpar(fontsize = 7, fontface = "bold"))), "in", valueOnly = TRUE))
check("a stacked key (composed figure, panels) is as wide as its widest panel heading", attr(st, "width_in") >= hw && attr(st, "width_in") > 0.6)
check("Analysis tab: the fitted-curves figure says which switch its key follows", grepl("follows the switch on the Curve fitting tab", src, fixed = TRUE))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0) quit(status = 1)
