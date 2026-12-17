# ============================================================================
# v2.34.0: each analysis figure has its own settings (Analysis figures > This figure's own settings): title, axis titles,
# axis ranges and tick spacing, legend place and title, panel / figure size, point size, bar and cap width, sample order.
# Blank = the figure as before. Stored per figure type, saved in projects and settings files, used by Download all and
# the composed figure. Demo data only.
# Run from the repository root:  Rscript tests/test_v234_figure_settings.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v234_figure_settings.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
check("APP_VERSION is 2.34.0 or later", package_version(env$APP_VERSION) >= "2.34.0")

cat("\n--- what each figure can take ---\n")
caps_ok <- all(vapply(unname(env$ANALYSIS_FIGURE_CHOICES), function(t) all(c("title", "xlab", "ylab", "legend") %in% env$afig_caps(t)), NA))
check("every analysis figure takes a title, axis titles and a legend place", caps_ok)
check("time axes take x ranges; sample axes do not", "xmin" %in% env$afig_caps("growth_rate") && !("xmin" %in% env$afig_caps("auc")))
check("heatmaps take no axis ranges or point size", !any(c("ymin", "xmin", "point_size") %in% env$afig_caps("heatmap")))
check("the metric summary (one free y per metric) takes no y range", !("ymin" %in% env$afig_caps("metric_summary")))
check("bar figures take bar and cap widths; AUC and time to threshold take a sample order",
      all(c("bar_width", "cap_width") %in% env$afig_caps("auc")) && "sort" %in% env$afig_caps("auc") && "sort" %in% env$afig_caps("time_to_threshold"))
check("afig_clean keeps known, non-blank fields only (numbers as numbers)",
      identical(env$afig_clean(list(title = " T ", ymax = "5", xmin = NA, junk = 1, legend = "")), list(title = "T", ymax = 5)))
br <- env$afig_step_breaks(20)
check("tick spacing: every 20 units from the first multiple inside the range", identical(br(c(-5, 95)), c(0, 20, 40, 60, 80)))
check("tick spacing: more than 200 ticks falls back to the automatic ones", length(env$afig_step_breaks(0.001)(c(0, 100))) < 20)

cat("\n--- the figures, demo data ---\n")
svg_size <- function(f) { l <- readLines(f, n = 3, warn = FALSE); m <- regmatches(l[2], regexec("width='([0-9.]+)pt' height='([0-9.]+)pt'", l[2]))[[1]]; as.numeric(m[2:3]) * 25.4 / 72 }
r <- new.env()   # (an environment: the test server writes into it)
suppressWarnings(testServer(app, {
  S <- session$setInputs; priv <- environment(S)$private
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(S, env$APP_DEFAULTS)
  S(selected_samples = rv$od_vars, metrics_ref_sample = rv$od_vars[1], export_format = "svg", auc_style="bar", auc_lock_size=FALSE, auc_orientation="below")
  priv$.input$set("analysis_type", "auc")
  p0 <- generate_analysis_plot("auc")
  r$auc_levels0 <- levels(ggplot2::layer_data(p0, 1)$x %>% factor())
  r$auc_order0 <- as.character(unique(p0$data$sample))
  r$auc_size0 <- svg_size(output$downloadAnalysisPlot)
  # the AUC figure's own settings, as the boxes would set them
  S(afig_auc__title = "Area under the curve", afig_auc__ylab = "AUC (A~550~ x min)", afig_auc__ymin = 0, afig_auc__ymax = 120,
    afig_auc__ystep = 20, afig_auc__bar_width = 0.3, afig_auc__cap_width = 0.15, afig_auc__sort = "asc",
    afig_auc__point_size = 3.5, afig_auc__legend = "top", afig_auc__legend_title = "Sample")
  p1 <- generate_analysis_plot("auc")
  b1 <- ggplot2::ggplot_build(p1)
  r$title <- p1$labels$title; r$ylab <- p1$labels$y
  r$ylim <- b1$layout$panel_params[[1]]$y.range
  r$ybreaks <- b1$layout$panel_params[[1]]$y$breaks
  cols <- Filter(function(l) inherits(l$geom, "GeomCol"), p1$layers)
  r$barw <- if (length(cols)) { d <- ggplot2::layer_data(p1, which(vapply(p1$layers, function(l) inherits(l$geom, "GeomCol"), NA))[1]); unique(round(d$xmax - d$xmin, 4)) } else NA
  ebi <- which(vapply(p1$layers, function(l) inherits(l$geom, "GeomErrorbar"), NA))[1]
  r$capw <- if (is.finite(ebi)) { d <- ggplot2::layer_data(p1, ebi); unique(round(d$xmax - d$xmin, 4)) } else NA
  pti <- which(vapply(p1$layers, function(l) inherits(l$geom, "GeomPoint"), NA))
  r$ptsz <- unique(unlist(lapply(pti, function(i) p1$layers[[i]]$aes_params$size)))
  r$order1 <- levels(p1$data$sample)
  r$means1 <- tapply(p1$data$value, p1$data$sample, mean)[r$order1]
  r$legpos <- as.character(ggplot2::calc_element("legend.position", ggplot2::theme_get() + p1$theme))[1]
  r$coord_clip <- p1$coordinates$clip
  # another figure keeps its own (blank) settings
  r$growth_title <- generate_analysis_plot("growth_rate")$labels$title
  # growth rate: x range and ticks, its own panel size (fixed panel mode, the journal default)
  S(afig_growth_rate__xmin = 30, afig_growth_rate__xmax = 150, afig_growth_rate__xstep = 30, afig_growth_rate__panel_w = 50)
  pg <- generate_analysis_plot("growth_rate"); bg <- ggplot2::ggplot_build(pg)
  r$gx <- bg$layout$panel_params[[1]]$x.range; r$gxb <- bg$layout$panel_params[[1]]$x$breaks
  r$g_panel <- attr(fixed_figure(pg, "growth_rate"), "panel_mm")
  r$auc_panel <- attr(fixed_figure(generate_analysis_plot("auc"), "auc"), "panel_mm")
  # a dragged key: inside its panel, at the dropped place
  S(kc_afig_legend_drop = list(inside = TRUE, fx = 0.25, fy = 0.75, n = 1))
  r$drag <- rv$afig_cfg$auc[c("legend", "legend_x", "legend_y")]
  S(afig_auc__legend = "inside-custom", afig_auc__legend_x = 0.25, afig_auc__legend_y = 0.75)
  r$drag_pos <- ggplot2::calc_element("legend.position.inside", ggplot2::theme_get() + generate_analysis_plot("auc")$theme)
  # saved in the settings / project document; a file brings them back
  doc <- settings_json_list()
  r$saved <- doc$figure_settings
  r$no_boxes_saved <- !any(startsWith(names(doc$global_settings %||% list()), "afig_"))
  # a bound of 0 on a log axis is left automatic (it cannot be drawn) and the figure still builds
  S(explorer_logx = TRUE, afig_metric_explorer__xmin = 0, afig_metric_explorer__xmax = 500)
  r$logx_ok <- tryCatch({ b <- ggplot2::ggplot_build(generate_analysis_plot("metric_explorer")); all(is.finite(b$layout$panel_params[[1]]$x.range)) }, error = function(e) FALSE)
  S(explorer_logx = FALSE)
  # the legend-key rule: the downloadable key follows the figure's own legend title
  S(afig_growth_rate__legend_title = "Infection")
  priv$.input$set("analysis_type", "growth_rate")
  fk <- tryCatch(output$downloadAnalysisLegendKey, error = function(e) NULL)
  r$key_has_title <- !is.null(fk) && file.exists(fk) && any(grepl("Infection", readLines(fk, warn = FALSE), fixed = TRUE))
  fg <- tryCatch(output$downloadAnalysisPlot, error = function(e) NULL)
  r$fig_has_title <- !is.null(fg) && file.exists(fg) && any(grepl("Infection", readLines(fg, warn = FALSE), fixed = TRUE))
  priv$.input$set("analysis_type", "auc")
  # the composed figure draws each panel with its own settings
  S(compose_panels = c("main", "auc"))
  fc <- tryCatch(output$downloadComposedFigure, error = function(e) NULL)
  r$comp_has_title <- !is.null(fc) && file.exists(fc) && any(grepl("Area under the curve", readLines(fc, warn = FALSE), fixed = TRUE))
  # the fit size mode: the figure's own size
  S(panel_size_mode = "fit", afig_auc__export_w = 120, afig_auc__export_h = 90)
  r$fit_size <- analysis_size_in() * 25.4
  r$fit_svg <- svg_size(output$downloadAnalysisPlot)
  # reset this figure
  S(afig_reset = 1)
  r$after_reset <- rv$afig_cfg$auc
}))
# v2.45.0: 3.1 mm less tall than the golden 75.6 mm: the sample names are on one row (they were staggered on two)
check("Legacy bar and unlocked panel: the AUC figure at its own size (77.9 x 72.5 mm, the names on one row)", length(r$auc_size0) == 2L && all(abs(r$auc_size0 - c(77.9, 72.5)) < 0.2))
check("title on the figure", identical(as.character(r$title), "Area under the curve"))
check("its own y-axis title (with the subscript markup)", !is.null(r$ylab) && grepl("AUC", paste(deparse(r$ylab), collapse = "")))
check("its own y range (0 to 120)", isTRUE(all.equal(r$ylim, c(0, 120))))
check("its own y ticks every 20", identical(as.numeric(r$ybreaks[is.finite(r$ybreaks)]), c(0, 20, 40, 60, 80, 100, 120)))
check("bar width 0.3 (half the default 0.6)", isTRUE(all.equal(r$barw, 0.3)))
check("cap width 0.15", isTRUE(all.equal(r$capw, 0.15)))
check("point size 3.5 for its replicate circles", 3.5 %in% r$ptsz)
check("samples ordered by value, low to high", !is.unsorted(r$means1))
check("legend at the top", identical(r$legpos, "top"))
check("a range set: the panel clips", identical(r$coord_clip, "on"))
check("another figure keeps its own blank settings (no title on the growth rate figure)", is.null(r$growth_title))
check("growth rate: its own x range 30-150", isTRUE(all.equal(r$gx, c(30, 150))))
check("growth rate: x ticks every 30", identical(as.numeric(r$gxb[is.finite(r$gxb)]), c(30, 60, 90, 120, 150)))
check("growth rate: its own 50 mm panel (square, as curve figures are)", isTRUE(all.equal(unname(r$g_panel), c(50, 50))))
check("AUC keeps the 65 mm panel", isTRUE(all.equal(unname(r$auc_panel)[1], 65)))
check("dragging the key sets 'where dragged' and the place", identical(r$drag$legend, "inside-custom") && isTRUE(all.equal(c(r$drag$legend_x, r$drag$legend_y), c(0.25, 0.75))))
check("... and the figure puts its key there", isTRUE(all.equal(as.numeric(r$drag_pos), c(0.25, 0.75))))
check("saved: the document holds figure_settings for the AUC and growth rate figures",
      is.list(r$saved) && identical(r$saved$auc$title, "Area under the curve") && isTRUE(all.equal(r$saved$growth_rate$xstep, 30)))
check("the boxes themselves are not saved as global settings", isTRUE(r$no_boxes_saved))
check("fit size mode: the figure's own 120 x 90 mm", isTRUE(all.equal(as.numeric(r$fit_size), c(120, 90), tolerance = 1e-3)) && all(abs(r$fit_svg - c(120, 90)) < 0.2))
check("the composed figure draws the AUC panel with its own title", isTRUE(r$comp_has_title))
check("a bound of 0 on a log x axis is ignored and the figure still draws", isTRUE(r$logx_ok))
check("legend-key rule: the figure and its downloaded key both carry the figure's own legend title", isTRUE(r$fig_has_title) && isTRUE(r$key_has_title))
check("Reset this figure clears its store", length(r$after_reset) == 0L)

cat("\n--- a settings file brings the per-figure settings back ---\n")
r2 <- new.env()
suppressWarnings(testServer(app, {
  S <- session$setInputs
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(S, env$APP_DEFAULTS)
  S(selected_samples = rv$od_vars, metrics_ref_sample = rv$od_vars[1])
  f <- tempfile(fileext = ".json")
  writeLines(jsonlite::toJSON(list(global_settings = list(), figure_settings = list(auc = list(title = "From the file", ymax = 150, junk = "x"),
                                                                                    not_a_figure = list(title = "no"))), auto_unbox = TRUE), f)
  S(loadSettings = list(datapath = f, name = "s.json"))
  r2$cfg <- rv$afig_cfg
  r2$title <- generate_analysis_plot("auc")$labels$title
}))
check("loaded: the AUC figure's title and range come back, unknown fields and figures are dropped",
      identical(r2$cfg$auc$title, "From the file") && isTRUE(all.equal(r2$cfg$auc$ymax, 150)) && is.null(r2$cfg$auc$junk) && is.null(r2$cfg$not_a_figure))
check("loaded: the figure draws it", identical(as.character(r2$title), "From the file"))

cat(sprintf("\n %d passed, %d failed\n", pass, fail))
if (fail > 0) quit(status = 1)
