# ============================================================================
# v2.36.0: each time point marker can be drawn in some panels only (Time Point Markers > Marker n > Show in panels).
# Blank = every panel, as before. Works with a legend in each panel (each panel its own figure) and with one legend for
# all panels (one figure of facets). Saved in settings and projects. Demo data only.
# Run from the repository root:  Rscript tests/test_v236_marker_panels.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v236_marker_panels.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
check("APP_VERSION is 2.36.0 or later", package_version(env$APP_VERSION) >= "2.36.0")

has_vline <- function(p) any(vapply(p$layers, function(l) inherits(l$geom, "GeomVline"), NA))
has_text  <- function(p, lab) any(vapply(p$layers, function(l) inherits(l$geom, "GeomText") &&
                                         (identical(as.character(l$aes_params$label), lab) || (is.data.frame(l$data) && lab %in% as.character(l$data$lab))), NA))
vline_panels <- function(p) {   # the facets a built figure draws a vertical line in
  b <- env$kc_with_scratch_device(function() ggplot2::ggplot_build(p))
  i <- which(vapply(p$layers, function(l) inherits(l$geom, "GeomVline"), NA)); if (!length(i)) return(character(0))
  lay <- b$layout$layout; pn <- unique(as.integer(b$data[[i[1]]]$PANEL))
  as.character(lay$group[match(pn, as.integer(lay$PANEL))])
}

r <- new.env()
suppressWarnings(testServer(app, {
  S <- session$setInputs
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; S(selected_samples = v, export_format = "svg")
  S(enable_time_markers = TRUE, marker_count = 1, marker_time_1 = 60, marker_line_type_1 = "dashed", marker_color_1 = "#000000",
    marker_size_1 = 0.5, marker_label_1 = TRUE, marker_text_1 = "t60", marker_label_size_1 = 3, marker_label_position_1 = "top", marker_label_hjust_1 = 0)
  r$ui_off <- as.character(output$time_marker_settings$html)
  S(facet_by_group = TRUE, facet_source = "pick", facet_legends = "each", facet_n_panels = 2,
    panelpick_1_name = "Panel 1", panelpick_1_samples = v[1:2], panelpick_2_name = "Panel 2", panelpick_2_samples = v[c(1, 3)])
  r$levels <- isolate(marker_panel_levels())
  r$ui_on <- as.character(output$time_marker_settings$html)
  # blank: every panel
  pl <- main_group_plots(min_panels = 2L); r$all <- vapply(pl, has_vline, NA)
  # Panel 2 only, a legend in each panel
  S(marker_panels_1 = "Panel 2")
  pl <- main_group_plots(min_panels = 2L); r$each <- vapply(pl, has_vline, NA); r$each_lab <- vapply(pl, has_text, NA, lab = "t60")
  r$fig_each <- tryCatch(file.exists(output$downloadPlot), error = function(e) FALSE)
  # one legend for all panels: one figure of facets
  S(facet_legends = "shared")
  p <- generate_plot(); r$shared <- vline_panels(p); r$shared_lab <- has_text(p, "t60")
  r$fig_shared <- tryCatch(file.exists(output$downloadPlot), error = function(e) FALSE)
  S(marker_panels_1 = character(0)); r$shared_all <- vline_panels(generate_plot())
  # saved and brought back
  S(marker_panels_1 = c("Panel 1")); doc <- settings_json_list(); r$saved <- unlist(doc$global_settings$marker_panels_1)
  # panels off: the marker is drawn as before, whatever was chosen
  S(facet_by_group = FALSE); r$off <- has_vline(generate_plot()); r$ui_off2 <- as.character(output$time_marker_settings$html)
}))
r2 <- new.env()
suppressWarnings(testServer(app, {
  S <- session$setInputs
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; S(selected_samples = v)
  S(facet_by_group = TRUE, facet_source = "pick", facet_legends = "each", facet_n_panels = 2,
    panelpick_1_name = "Panel 1", panelpick_1_samples = v[1:2], panelpick_2_name = "Panel 2", panelpick_2_samples = v[c(1, 3)])
  f <- tempfile(fileext = ".json")
  writeLines(jsonlite::toJSON(list(global_settings = list(enable_time_markers = TRUE, marker_count = 1, marker_time_1 = 45, marker_panels_1 = list("Panel 2"))),
                              auto_unbox = TRUE), f)
  S(loadSettings = list(datapath = f, name = "s.json"))
  S(enable_time_markers = TRUE, marker_count = 1)
  r2$ui <- as.character(output$time_marker_settings$html)
}))

cat("\n--- the box ---\n")
check("no 'Show in panels' box while the figure is one panel", !grepl("marker_panels_1", r$ui_off, fixed = TRUE))
check("with two panels each marker gets a 'Show in panels' box listing them", grepl("marker_panels_1", r$ui_on, fixed = TRUE) &&
      identical(unname(r$levels), c("Panel 1", "Panel 2")) && grepl("Every panel", r$ui_on, fixed = TRUE))
check("panels off with panels chosen: a note says the choice comes back with the panels",
      !grepl("id=\"marker_panels_1\"", r$ui_off2, fixed = TRUE) && grepl("shown again when the figure is split into panels", r$ui_off2, fixed = TRUE))

cat("\n--- a legend in each panel ---\n")
check("blank: the marker in every panel, as before", identical(unname(r$all), c(TRUE, TRUE)))
check("Panel 2 chosen: the line and its label in panel 2 only", identical(unname(r$each), c(FALSE, TRUE)) && identical(unname(r$each_lab), c(FALSE, TRUE)))
check("the figure still exports", isTRUE(r$fig_each))

cat("\n--- one legend for all panels ---\n")
check("Panel 2 chosen: the line in that facet only", identical(r$shared, "Panel 2"))
check("its label is drawn (in the chosen facet)", isTRUE(r$shared_lab))
check("the figure still exports", isTRUE(r$fig_shared))
check("blank again: every facet", setequal(r$shared_all, c("Panel 1", "Panel 2")))

cat("\n--- saved, loaded, panels off ---\n")
check("saved in the settings document", identical(r$saved, "Panel 1"))
check("a settings file brings the choice back into the box", grepl("<option value=\"Panel 2\" selected>", r2$ui, fixed = TRUE))
check("panels off: the marker is drawn on the figure as before", isTRUE(r$off))

cat(sprintf("\n============ SUMMARY: %d passed / %d failed / 0 skipped ============\n", pass, fail))
if (fail > 0) quit(status = 1)
