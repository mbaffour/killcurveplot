# ============================================================================
# v2.37.0: a see-through legend background; floating labels drawn with their line and marker (the legend moved one entry
# at a time); time point marker lines down to 0.05. Demo data only.
# Run from the repository root:  Rscript tests/test_v237_legend_entries.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v237_legend_entries.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
check("APP_VERSION is 2.37.0 or later", package_version(env$APP_VERSION) >= "2.37.0")
check("defaults: a transparent legend, plain floating names", identical(env$APP_DEFAULTS$legend_background, "transparent") && identical(env$APP_DEFAULTS$float_with_key, FALSE))

entries <- function(p) Filter(Negate(is.null), lapply(p$layers, function(l) { g <- l$geom_params$npc_grob %||% l$aes_params$npc_grob %||% l$computed_geom_params$npc_grob
  if (is.null(g)) g <- tryCatch(l$params$npc_grob, error = function(e) NULL)
  if (inherits(g, "gTree") && grepl("^float_entry_", g$name)) g else NULL }))
# the line and marker grobs of the ordinary legend of the same figure (legend on the right)
key_gps <- function(p) {
  gt <- env$kc_with_scratch_device(function() ggplot2::ggplotGrob(p + ggplot2::theme(legend.position = "right")))
  out <- list(lines = list(), points = list())
  walk <- function(x) {
    if (inherits(x, "gtable")) { for (g in x$grobs) walk(g); return(invisible()) }
    if (inherits(x, c("segments", "polyline"))) out$lines[[length(out$lines) + 1]] <<- x$gp
    if (inherits(x, "points")) out$points[[length(out$points) + 1]] <<- list(gp = x$gp, pch = x$pch)
    if (inherits(x, "gTree")) for (ch in x$children) walk(ch)
  }
  walk(gt$grobs[[which(grepl("guide-box", gt$layout$name))[1]]]); out
}

r <- new.env()
suppressWarnings(testServer(app, {
  S <- session$setInputs
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; S(selected_samples = v, export_format = "svg", legend_background="white", legend_position = "inside-top-left")
  r$bg_white <- ggplot2::calc_element("legend.background", ggplot2::theme_get() + generate_plot()$theme)$fill
  r$key_bg_white <- attr(main_legend_key(), "kc_bg")
  S(legend_background = "transparent")
  r$bg_none <- ggplot2::calc_element("legend.background", ggplot2::theme_get() + generate_plot()$theme)$fill
  r$key_bg_none <- attr(main_legend_key(), "kc_bg")
  r$key_svg <- tryCatch(readLines(output$downloadLegendKey, warn = FALSE), error = function(e) "")
  r$fig_ok <- tryCatch(file.exists(output$downloadPlot), error = function(e) FALSE)
  S(legend_position = "matrix"); r$mat_ok <- tryCatch(file.exists(output$downloadPlot), error = function(e) FALSE)
  S(legend_background = "white")
  # floating names with their line and marker
  S(legend_position = "floating", float_with_key = FALSE); p0 <- generate_plot(); r$n_plain <- length(entries(p0))
  S(float_with_key = TRUE); p1 <- generate_plot(); e <- entries(p1); r$n_entries <- length(e); r$n_vars <- length(v)
  r$e1 <- e[[1]]; r$key <- key_gps(p1); r$kw_theme <- float_key_mm_of(p1); r$kw_est <- r$lay_kmm <- NA
  r$lay <- label_layout_now(); r$kw_est <- r$lay$samples[[1]]$kmm - 1
  r$kw_real <- { gt <- env$kc_with_scratch_device(function() ggplot2::ggplotGrob(p1 + ggplot2::theme(legend.position = "right")))
    gb <- gt$grobs[[which(grepl("^guide-box", gt$layout$name))[1]]]; lg <- if (any(gb$layout$name == "guides")) gb$grobs[[which(gb$layout$name == "guides")[1]]] else gb
    k <- lg$layout[grepl("^key-", lg$layout$name), ]; env$kc_with_scratch_device(function() grid::convertWidth(lg$widths[k$l[1]], "mm", valueOnly = TRUE)) }
  r$fig_float <- tryCatch(file.exists(output$downloadPlot), error = function(e) FALSE)
  # a dashed sample: the key is 9 mm, as in the ordinary legend
  do.call(S, setNames(list("dashed"), paste0("line_type_", env$safe_id(v[1])))); p2 <- generate_plot(); r$kw_dash <- float_key_mm_of(p2); r$kw_dash_est <- label_layout_now()$samples[[1]]$kmm - 1
  r$lt_dash <- vapply(entries(p2), function(g) { l <- g$children[[grep("^float_line_", names(g$children))[1]]]; as.character(l$gp$lty) }, "")
  # saved and loaded
  S(legend_background = "transparent"); doc <- settings_json_list(); r$saved <- doc$global_settings[c("legend_background", "float_with_key")]
  # time point marker lines thinner
  S(legend_position = "right", enable_time_markers = TRUE, marker_count = 1)
  r$mk_ui <- as.character(output$time_marker_settings$html)
  S(marker_time_1 = 60, marker_line_type_1 = "solid", marker_color_1 = "#000000", marker_size_1 = 0.05, marker_label_1 = FALSE)
  vl <- Filter(function(l) inherits(l$geom, "GeomVline"), generate_plot()$layers); r$mk_lw <- if (length(vl)) vl[[1]]$aes_params$linewidth else NA
}))

cat("\n--- a see-through legend ---\n")
check("White (explicit): the legend is filled white", identical(r$bg_white, "white") && identical(r$key_bg_white, "white"))
check("Transparent: no fill behind the legend", identical(r$bg_none, "#FFFFFF00") && identical(r$key_bg_none, "transparent"))
check("the downloaded key has no white page behind it", length(r$key_svg) > 1 && !any(grepl("fill: *#FFFFFF;? *stroke: *none", r$key_svg[1:6], ignore.case = TRUE)))
check("the figure exports, with the ordinary and the matrix legend", isTRUE(r$fig_ok) && isTRUE(r$mat_ok))

cat("\n--- each legend entry on its own ---\n")
check("plain floating names: no line or marker drawn with them (as before)", r$n_plain == 0L)
check("with the switch: one entry per sample, each with a line, a marker and its name", r$n_entries == r$n_vars &&
      all(c("float_line_1", "float_point_1", "float_label_1") %in% names(r$e1$children)))
ln <- r$e1$children$float_line_1$gp; pt <- r$e1$children$float_point_1
check("its line is drawn as the legend key draws it (width, end)", any(vapply(r$key$lines, function(g) isTRUE(all.equal(g$lwd, ln$lwd)), NA)) && identical(ln$lineend, "butt"))
check("its marker is the legend key's marker (shape, size, stroke)", any(vapply(r$key$points, function(k) identical(as.integer(k$pch[1]), as.integer(pt$pch)) &&
      isTRUE(all.equal(k$gp$fontsize[1], pt$gp$fontsize)) && isTRUE(all.equal(k$gp$lwd[1], pt$gp$lwd)), NA)))
check("the key is as wide as the ordinary legend's key; the page uses the same width", is.finite(r$kw_theme) && abs(r$kw_theme - r$kw_real) < 0.01 && abs(r$kw_theme - r$kw_est) < 0.01)
# v2.40.0: the key is as long as the dash pattern needs at the line width (9 mm at least); the page uses the same width
check("a dashed sample: a key of 9 mm or more, the same on the page, the entry's line dashed", r$kw_dash >= 9 - 0.01 && abs(r$kw_dash - r$kw_dash_est) < 0.01 && "dashed" %in% r$lt_dash)
check("the page is told how far left the line and marker reach (to drag the whole entry)", length(r$lay$samples) == r$n_vars && all(vapply(r$lay$samples, function(s) s$kmm > 0, NA)))
check("the figure exports", isTRUE(r$fig_float))
check("both switches saved in settings", identical(unlist(r$saved$legend_background), "transparent") && isTRUE(unlist(r$saved$float_with_key)))

cat("\n--- time point markers ---\n")
check("the marker width goes down to 0.05", grepl('data-min="0.05"', r$mk_ui, fixed = TRUE) && grepl('data-step="0.05"', r$mk_ui, fixed = TRUE))
check("a 0.05 marker is drawn at 0.05", isTRUE(all.equal(r$mk_lw, 0.05)))

has_alpha <- function(f) !is.na(f) && file.exists(f) && any(grepl("hasAlpha: yes", system2("sips", c("-g", "hasAlpha", shQuote(f)), stdout = TRUE)))
r3 <- new.env()
suppressWarnings(testServer(app, {
  S <- session$setInputs
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; S(selected_samples = v, export_format = "svg", analysis_type = "auc")
  r3$under_ui <- as.character(output$analysis_dl_under$html)
  r3$under <- tryCatch(output$downloadAnalysisPlotUnder, error = function(e) NA); r3$under_txt <- if (!is.na(r3$under)) readLines(r3$under, warn = FALSE) else ""
  r3$main_dl <- tryCatch(readLines(output$downloadAnalysisPlot, warn = FALSE), error = function(e) "")
  S(compose_panels = c("main", "metric_summary", "auc"))
  r3$one_ui <- as.character(output$compose_one_ui$html)
  S(compose_one_panel = "3")
  r3$one <- tryCatch(output$downloadComposedPanel, error = function(e) NA)
  r3$one_txt <- if (!is.na(r3$one)) readLines(r3$one, warn = FALSE) else ""
  r3$auc_alone <- tryCatch(readLines(output$downloadAnalysisPlot, warn = FALSE), error = function(e) "")
  r3$comp <- tryCatch(readLines(output$downloadComposedFigure, warn = FALSE), error = function(e) "")
  # the AUC figure from the Statistics tab, whatever the Analysis tab shows
  S(analysis_type = "metric_summary"); r3$auc_stats <- tryCatch(output$downloadAUCFigure, error = function(e) NA)
  r3$auc_stats_txt <- if (!is.na(r3$auc_stats)) readLines(r3$auc_stats, warn = FALSE) else ""
  # the panel alone in the other size mode (fit the export size)
  S(panel_size_mode = "fit"); r3$one_fit <- tryCatch(output$downloadComposedPanel, error = function(e) NA)
  r3$one_fit_ok <- !is.na(r3$one_fit) && any(grepl("AUC", readLines(r3$one_fit, warn = FALSE)))
  S(panel_size_mode = "fixed")
  # a see-through legend: the stacked keys (a legend in each panel, the composed figure) are see-through too
  S(legend_background = "transparent", facet_by_group = TRUE, facet_source = "pick", facet_legends = "each", facet_n_panels = 2,
    panelpick_1_name = "Panel 1", panelpick_1_samples = v[1:2], panelpick_2_name = "Panel 2", panelpick_2_samples = v[c(1, 3)])
  r3$panel_key_bg <- attr(main_legend_key(), "kc_bg")
  S(compose_panels = c("main", "auc")); r3$comp_key_bg <- attr(compose_legend_key(), "kc_bg")
  S(export_format = "png"); r3$key_png <- has_alpha(tryCatch(output$downloadLegendKey, error = function(e) NA))   # checked here: the files go with the session
  r3$comp_png <- has_alpha(tryCatch(output$downloadComposeLegendKey, error = function(e) NA))
  r3$saved_pick <- "compose_one_panel" %in% names(settings_json_list()$global_settings)
}))
cat("\n--- a figure on its own ---\n")
check("under the analysis figure: a button naming it", grepl("Download this figure alone: AUC per sample", r3$under_ui, fixed = TRUE))
check("it downloads the same file as the settings button", basename(r3$under) == "auc_78x76mm.svg" || identical(r3$under_txt, r3$main_dl))
check("the composer lists its panels by letter", grepl("c. AUC per sample", r3$one_ui, fixed = TRUE) && grepl("a. Lysis curve (main)", r3$one_ui, fixed = TRUE))
check("one panel downloads alone: the AUC panel, named for it", grepl("panel_c_auc_per_sample\\.svg$", r3$one) && any(grepl("AUC", r3$one_txt)))
check("the panel alone is smaller than the composed figure and has no panel letter",
      length(r3$one_txt) < length(r3$comp) && !any(grepl(">c<", r3$one_txt, fixed = TRUE)))

check("the Statistics tab downloads the AUC figure while the Analysis tab shows another", grepl("^auc", basename(r3$auc_stats)) && any(grepl("AUC", r3$auc_stats_txt)))
check("the panel alone also with 'Fit the export size'", isTRUE(r3$one_fit_ok))
check("the panel pick is not saved in settings (a passing choice)", !isTRUE(r3$saved_pick))
cat("\n--- see-through keys everywhere ---\n")
check("a legend in each panel: the stacked key is see-through", identical(r3$panel_key_bg, "transparent"))
check("the composed figure's key is see-through", identical(r3$comp_key_bg, "transparent"))
check("the PNG keys really have no white behind them (alpha)", isTRUE(r3$key_png) && isTRUE(r3$comp_png))

cat(sprintf("\n============ SUMMARY: %d passed / %d failed / 0 skipped ============\n", pass, fail))
if (fail > 0) quit(status = 1)
