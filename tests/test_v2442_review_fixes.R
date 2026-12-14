# ============================================================================
# v2.44.2: fixes from the review of v2.35-v2.40 (GIF frames, panel legends and keys, markers per panel, floating names,
# Compare, transparent composed figure, per-panel downloads, the Save-as box). Demo data only.
# Run from the repository root:  Rscript tests/test_v2442_review_fixes.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v2442_review_fixes.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
src <- paste(readLines("Lysis_Curve_App_v28.R", warn = FALSE), collapse = "\n")
check("APP_VERSION is 2.44.2 or later", package_version(env$APP_VERSION) >= "2.44.2")
has_gif <- requireNamespace("gifski", quietly = TRUE)

cat("\n--- pure helpers ---\n")
obs <- data.frame(u = rep(seq(0.7, 0.95, by = 0.01), each = 5), v = rep(seq(0.8, 0.9, length.out = 5), 26))
bx <- list(A = c(0.05, 0.05, 0.02), B = c(0.05, 0.05, 0.02))
pl <- env$float_clear_places(obs, bx, list(A = c(0.8, 0.85), B = c(0.8, 0.85)), fixed = "A")
check("a dragged name over a curve stays where it was put", isTRUE(all.equal(pl$A, c(0.8, 0.85))))
check("and the next name avoids where it really is", !isTRUE(all.equal(pl$B, c(0.8, 0.85))))

r <- new.env()
suppressWarnings(testServer(app, {
  S <- session$setInputs; S1 <- function(id, val) do.call(S, setNames(list(val), id))
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; S(selected_samples = v, export_format = "svg"); r$v <- v
  # --- the GIF controls keep their values when they redraw
  r$ui0 <- as.character(output$gif_controls_ui$html)
  S(gif_hold = 3, gif_order = c(v[3], v[2], v[1])); S(selected_samples = v[c(1, 3)])
  r$ui_hold <- as.character(output$gif_controls_ui$html)
  # --- Compare (and other figures than the main one) keep out of the main figure's remembered places
  S(selected_samples = v, legend_position = "inside-clear")
  invisible(generate_plot()); r$clear_main <- legend_clear_seen[[".main"]]
  pd <- prepare_plot_data(); av <- resolve_aesthetics(v)
  invisible(build_plot(pd[pd$variable %in% v[1], , drop = FALSE], v[1], lapply(av, function(x) if (length(names(x))) x[v[1]] else x),
                       rep_fn = function(s, w) prepare_replicate_data(samples = s, which = w)))
  r$clear_after <- legend_clear_seen[[".main"]]; r$clear_scratch <- legend_clear_seen[[".x.main"]]
  # --- Inside: a clear spot with 4 columns set: fewer columns inside rather than the legend outside
  S(legend_ncol = 4); p4 <- generate_plot()
  r$pos4 <- as.character(ggplot2::calc_element("legend.position", ggplot2::theme_get() + p4$theme))[1]
  S(legend_ncol = 1, legend_position = "right")
  # --- the Save-as name, when the download ran before the name's observer (a busy app)
  S(kc_dl_name = list(id = "downloadPlot", name = "my figure", n = 101))
  if (exists("downloadPlot", envir = dl_pending, inherits = FALSE)) rm(list = "downloadPlot", envir = dl_pending)
  r$dl1 <- dl_filename_for("downloadPlot", "lysis_curve.svg"); r$dl2 <- dl_filename_for("downloadPlot", "lysis_curve.svg")
  # --- split into panels, a legend in each
  S(facet_by_group = TRUE, facet_source = "pick", facet_legends = "each", facet_n_panels = 2,
    panelpick_1_name = "Panel 1", panelpick_1_samples = v[1:2], panelpick_2_name = "Panel 2", panelpick_2_samples = v[c(1, 3)])
  # a panel with its lines hidden and markers off keeps a legend (the error bars' point)
  S(show_points = FALSE, hide_lines = FALSE, error_type = "sem", error_display_mode = "bars")
  S1(panel_cfg_id("Panel 2", "hide_lines"), TRUE)
  pls <- main_group_plots(min_panels = 2L)
  r$key_p2 <- tryCatch(env$legend_key_grob(pls[["main_by_group:Panel 2"]]), error = function(e) NULL)
  S1(panel_cfg_id("Panel 2", "hide_lines"), FALSE); S(show_points = TRUE)
  # a panel's own legend columns: the key is the panels' keys, with those columns
  S1(panel_cfg_id("Panel 1", "legend_ncol"), 2)
  r$key_cols <- tryCatch(env$legend_key_labels(main_legend_key()), error = function(e) character(0))
  r$key_w2 <- attr(main_legend_key(), "width_in"); r$key_p1_w <- attr(env$legend_key_grob(main_group_plots(min_panels = 2L)[["main_by_group:Panel 1"]]), "width_in")
  S1(panel_cfg_id("Panel 1", "legend_ncol"), NA)
  # every panel taking the figure's "Inside: a clear spot": the key is the panels' own keys too
  S(legend_position = "inside-clear"); r$key_clear <- tryCatch(env$legend_key_labels(main_legend_key()), error = function(e) character(0))
  S(legend_position = "right")
  # a long name in a narrow panel ("fit the export size"): kept inside that panel, not the whole page
  S(panel_size_mode = "fit"); r$fit_main <- float_fit_x(0.95, strrep("W", 20)); r$fit_panel <- float_fit_x(0.95, strrep("W", 20), panel = "Panel 1")
  S(panel_size_mode = "fixed")
  # a name given in one panel only reaches the page, so it can be clicked
  S1(panel_smp_id("Panel 2", v[3], "name"), "Only here")
  r$pll <- panel_legend_layout()
  S1(panel_smp_id("Panel 2", v[3], "name"), "")
  # the panel's own legend key and text; the ZIP holds them for every panel
  S(panel_one_pick = "Panel 2")
  r$one_key <- tryCatch(file.size(output$downloadPanelOneKey), error = function(e) conditionMessage(e))
  r$one_text <- as.character(output$panel_one_text_ui$html)
  # a marker shown in Panel 2 follows the panel's new name
  S(enable_time_markers = TRUE, marker_count = 1, marker_time_1 = 60); invisible(output$time_marker_settings)
  S(marker_panels_1 = "Panel 2"); S(panelpick_2_name = "Infected")
  r$want_renamed <- marker_want()[["marker_panels_1"]]
  S(panelpick_2_name = "Panel 2"); r$want_back <- marker_want()[["marker_panels_1"]]
  S(enable_time_markers = FALSE)
  # drawn along time: the replicate lines are cut where the mean line is
  S(error_display_mode = "spaghetti", gif_draw = "time", gif_panel_mode = "together", gif_what = ".figure", gif_order = v)
  g <- gif_plan(v); fr <- g$spec[[1]]
  f1 <- main_group_plots(min_panels = 2L, frame = fr)
  reps <- unlist(lapply(f1, function(p) unlist(lapply(p$layers, function(l) if (is.data.frame(l$data) && "replicate" %in% names(l$data))
    l$data$time[as.character(l$data$variable) == fr$grow$sample] else NULL))))
  r$rep_tmax <- if (length(reps)) max(reps) else NA; r$grow_tmax <- fr$grow$tmax
  S(error_display_mode = "bars", gif_draw = "whole")
  # a panel that hides its error bars: the frame's axis is the mean's
  S1(panel_cfg_id("Panel 1", "hide_errors"), TRUE)
  pd1 <- pd[pd$variable %in% v[1:2], , drop = FALSE]
  r$yr_hide <- frame_y_range(pd1, "Panel 1"); r$yr_mean <- range(pd1$mean_value[is.finite(pd1$mean_value)])
  S1(panel_cfg_id("Panel 1", "hide_errors"), FALSE)
  # the GIF canvas is the largest frame (a panel's legend on the right, filled panel by panel)
  if (has_gif) {
    S(gif_panel_mode = "panels", gif_order = v, legend_position = "right")
    g <- gif_plan(v); sz <- t(vapply(g$spec, function(fr) { sm <- attr(panel_composite(main_group_plots(min_panels = 2L, frame = fr)), "size_mm"); sm }, numeric(2)))
    r$want_h <- as.integer(round(max(sz[, 2]) * 800 / max(sz[, 1]))); r$first_wider <- max(sz[, 1]) > sz[1, 1] + 1
    gf <- tryCatch(output$downloadGIF, error = function(e) NULL)
    if (!is.null(gf) && file.exists(gf)) { b <- readBin(gf, "raw", 10); r$gif_wh <- c(as.integer(b[7]) + 256L * as.integer(b[8]), as.integer(b[9]) + 256L * as.integer(b[10])) }
  }
  # one panel only: the floating names can still be dragged
  S(legend_position = "floating", facet_n_panels = 1)
  r$lay1 <- label_layout_now()
  S(facet_n_panels = 2)
  # the composed figure, see-through in "fit the export size"
  S(legend_position = "right", facet_by_group = FALSE, panel_size_mode = "fit", figure_background = "transparent",
    compose_panels = c("main", "phenotype_heatmap"))
  cf <- tryCatch(readLines(output$downloadComposedFigure, warn = FALSE), error = function(e) character(0))
  # the page patchwork draws: a rect as tall as the figure, filled white
  page_white <- function(x) { h <- sub(".*height='([0-9.]+)'.*", "\\1", grep("<rect x='0.00' y='0.00'", x, value = TRUE)[1])
    sum(grepl(paste0("height='", h, "' style='[^']*fill: #FFFFFF"), x)) }
  r$compose_white <- page_white(cf)
  S(figure_background = "white")
  cw <- tryCatch(readLines(output$downloadComposedFigure, warn = FALSE), error = function(e) character(0))
  r$compose_white_on <- page_white(cw)
  # a white legend gives a white key, also for figures whose legend has no box (landmarks)
  S(legend_background = "white", panel_size_mode = "fixed")
  k <- tryCatch(legend_key_for(generate_analysis_plot("landmarks")), error = function(e) NULL)
  r$lm_bg <- if (is.null(k)) NA else attr(k, "kc_bg")
  # names with their line and marker: a see-through colour is drawn opaque, as in the key
  S(legend_position = "floating", float_with_key = TRUE)
  rv$qe_colors[[v[1]]] <- "#D55E0080"
  p <- generate_plot(); cols <- character(0)
  for (l in p$layers) { gr <- tryCatch(l$geom_params$npc_grob, error = function(e) NULL)
    if (inherits(gr, "gTree") && identical(gr$name, "float_entry_1")) cols <- vapply(gr$children, function(ch) as.character(ch$gp$col %||% "")[1], "") }
  r$entry_cols <- cols
}))

r3 <- new.env()
suppressWarnings(testServer(app, {
  S <- session$setInputs
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; S(selected_samples = v); r3$v3 <- v[3]; r3$v1 <- v[1]
  # a file with a marker in Panel 2 and GIF settings, opened while the figure is one panel and the GIF section never drawn
  f <- tempfile(fileext = ".json")
  writeLines(jsonlite::toJSON(list(global_settings = list(enable_time_markers = TRUE, marker_count = 2, marker_time_1 = 45, marker_panels_1 = list("Panel 2"),
                                                          marker_panels_2 = list(), gif_hold = 2, gif_draw = "time", gif_order = list(v[3], v[1]))), auto_unbox = TRUE), f)
  S(loadSettings = list(datapath = f, name = "s.json"))
  r3$status <- paste(unlist(rv$settings_status %||% rv$load_status %||% ""), collapse = " ")
  r3$want <- marker_want()
  S(enable_time_markers = TRUE, marker_count = 2)
  S(facet_by_group = TRUE, facet_source = "pick", facet_legends = "each", facet_n_panels = 2,
    panelpick_1_name = "Panel 1", panelpick_1_samples = v[1:2], panelpick_2_name = "Panel 2", panelpick_2_samples = v[c(1, 3)])
  r3$ui <- as.character(output$time_marker_settings$html)
  r3$gif_ui <- as.character(output$gif_controls_ui$html)
  r3$saved <- settings_json_list()$global_settings
  r3$labels <- compose_one_labels(list(panels = list(`main_by_group:Panel 1` = 1, `main_by_group:Panel 2` = 2)))
  # a file whose panels come in another order is not a rename: its marker keeps the panel the file names
  f2 <- tempfile(fileext = ".json")
  writeLines(jsonlite::toJSON(list(global_settings = list(enable_time_markers = TRUE, marker_count = 1, marker_panels_1 = list("Panel 1")),
                                   panel_picks = list(list(name = "Panel 2", samples = list(v[1], v[3])), list(name = "Panel 1", samples = list(v[1], v[2])))),
                              auto_unbox = TRUE), f2)
  S(loadSettings = list(datapath = f2, name = "s2.json"))
  S(panelpick_1_name = "Panel 2", panelpick_2_name = "Panel 1")   # the boxes showing the file's names (the browser's echo)
  r3$want_swapped <- marker_want()[["marker_panels_1"]]
}))

cat("\n--- GIF ---\n")
check("the hold time stays when the controls redraw", grepl("value=\"3\"", r$ui_hold, fixed = TRUE))
check("unticking one sample keeps the rest of the chosen order", grepl(sprintf("<option value=\"%s\" selected>", r$v[3]), r$ui_hold, fixed = TRUE) &&
      !grepl(sprintf("<option value=\"%s\" selected>", r$v[2]), r$ui_hold, fixed = TRUE))
check("drawn along time: the replicate lines stop where the mean line does", is.finite(r$rep_tmax) && r$rep_tmax <= r$grow_tmax + 1e-9)
check("a panel hiding its error bars: the frame's axis is the mean's", isTRUE(all.equal(r$yr_hide, r$yr_mean)))
if (has_gif) {
  check("(setup) a later frame is wider than the first", isTRUE(r$first_wider))
  check("the GIF is as tall as the largest frame needs (nothing cut off)", identical(r$gif_wh, c(800L, r$want_h)))
}
check("GIF settings in a file opened before the GIF section was shown are kept", grepl("value=\"2\"", r3$gif_ui, fixed = TRUE) &&
      grepl("value=\"time\" checked", r3$gif_ui, fixed = TRUE))
check("including the order of two samples", grepl(sprintf("<option value=\"%s\" selected>", r3$v3), r3$gif_ui, fixed = TRUE) &&
      grepl(sprintf("<option value=\"%s\" selected>", r3$v1), r3$gif_ui, fixed = TRUE))
check("and are written again when the file is saved", identical(as.numeric(unlist(r3$saved$gif_hold)), 2))

cat("\n--- markers in some panels ---\n")
check("a marker's panels from a file opened before the figure was split are kept", identical(r3$want$marker_panels_1, "Panel 2"))
check("its box shows them once the figure is split", grepl("<option value=\"Panel 2\" selected>", r3$ui, fixed = TRUE))
check("a blank panel box in the file is no 'wrong type' warning", !grepl("marker_panels_2", r3$status, fixed = TRUE))
check("a marker follows its panel when the panel is renamed", identical(r$want_renamed, "Infected") && identical(r$want_back, "Panel 2"))
check("a file with its panels in another order is not a rename", identical(r3$want_swapped, "Panel 1"))
check("saved from what it is meant for", identical(as.character(unlist(r3$saved$marker_panels_1)), "Panel 2") && is.null(r3$saved$marker_panels_2))

cat("\n--- legends and keys ---\n")
check("a panel with its lines hidden and markers off keeps its legend", !is.null(r$key_p2))
check("a panel's own legend columns: the key is the panels' own keys", any(grepl("Panel 1", r$key_cols, fixed = TRUE)))
check("with that panel's two columns (the key is at least as wide as its two-column legend)", is.numeric(r$key_w2) && is.numeric(r$key_p1_w) && r$key_w2 >= r$key_p1_w - 1e-6)
check("panels taking the figure's clear spot: the key is the panels' own keys", any(grepl("Panel 1", r$key_clear, fixed = TRUE)))
check("a long floating name in a narrow fit-mode panel is kept further in than on the whole page", is.numeric(r$fit_panel) && r$fit_panel < r$fit_main)
check("a name given in one panel only is sent to the page with its sample", any(vapply(r$pll$panels[[2]]$names, function(q) identical(q$name, "Only here"), NA)))
check("the panel's own legend key downloads", is.numeric(r$one_key) && r$one_key > 500)
check("and its legend text starter is shown", grepl("Legend text starter", r$one_text, fixed = TRUE))
check("a white legend gives the landmarks figure a white key", identical(r$lm_bg, "white"))
check("names with their line and marker: a see-through colour is drawn opaque (the name keeps its colour)", length(r$entry_cols) >= 2 &&
      all(toupper(utils::head(r$entry_cols, -1L)) == "#D55E00") && toupper(utils::tail(r$entry_cols, 1L)) == "#D55E0080")
check("the composed panel list names each panel of the split lysis curve", all(grepl("Panel 1", r3$labels[1], fixed = TRUE), grepl("Panel 2", r3$labels[2], fixed = TRUE)))

cat("\n--- floating names, clear spot, Compare ---\n")
check("Inside: a clear spot with 4 columns set keeps the legend inside", identical(r$pos4, "inside"))
check("a figure other than the main one leaves the main figure's clear spot alone", !is.null(r$clear_main) && identical(r$clear_after, r$clear_main))
check("(it keeps its own)", !is.null(r$clear_scratch))
check("one panel only: the floating names can be dragged", !is.null(r$lay1) && length(r$lay1$samples) >= 1L)

cat("\n--- composed figure, Save as ---\n")
check("composed figure in fit mode with Transparent: no white page behind it", r$compose_white == 0L && r$compose_white_on >= 1L)
check("a busy app: the typed name still names the download", identical(r$dl1, "my figure.svg"))
check("and only that one", identical(r$dl2, "lysis_curve.svg"))

cat("\n--- page scripts ---\n")
check("the corner grip counts the columns drawn", grepl("function kcDrawnCols(texts)", src, fixed = TRUE) && grepl("kcLegGrip(host, ov, n, ncur, onSet, maxW, texts)", src, fixed = TRUE))
check("a late name reply fills the open box, never a second one", grepl("cur.getAttribute('data-kc-id') === m.id", src, fixed = TRUE))
check("a dragged name moves with its line and marker", grepl("kels.forEach(function(e) { e.setAttribute('transform'", src, fixed = TRUE))
check("new data clears the project name; a browser's ' (1)' name counts as automatic",
      grepl("updateTextInput(session, \"project_file_name\", value = \"\")", src, fixed = TRUE) && grepl("[0-9]{6}( ?[(][0-9]+[)])?$", src, fixed = TRUE))
check("a file saved before v2.37 has plain floating names", grepl("\"auc_lock_size\", \"float_with_key\"), names(global))", src, fixed = TRUE))

cat(sprintf("\n============ SUMMARY: %d passed / %d failed / 0 skipped ============\n", pass, fail))
if (fail > 0) quit(status = 1)
