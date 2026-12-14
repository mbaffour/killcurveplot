# ============================================================================
# v2.39.0: each panel of a figure split into panels downloaded on its own; the animated GIF in a chosen order, line by
# line or drawn along time, of the figure as exported (split into panels: the whole figure or one panel; all at once
# or panel by panel). Demo data only.
# Run from the repository root:  Rscript tests/test_v239_gif_panels.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v239_gif_panels.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
check("APP_VERSION is 2.39.0 or later", package_version(env$APP_VERSION) >= "2.39.0")
has_gif <- requireNamespace("gifski", quietly = TRUE)

cat("\n--- the frames (pure) ---\n")
sp <- env$gif_frame_spec(c("B", "A", "C"))
check("one figure, order B, A, C: three frames adding B, then A, then C", length(sp) == 3L &&
      identical(sp[[1]]$vis$.all, "B") && identical(sp[[2]]$vis$.all, c("B", "A")) && identical(sp[[3]]$vis$.all, c("B", "A", "C")))
P <- list(P1 = c("U", "X"), P2 = c("U", "Y"))
tg <- env$gif_frame_spec(c("U", "X", "Y"), P, "together")
check("panels, all at once: a sample appears in every panel it is in", length(tg) == 3L && identical(tg[[1]]$vis, list(P1 = "U", P2 = "U")) &&
      identical(tg[[3]]$vis, list(P1 = c("U", "X"), P2 = c("U", "Y"))))
pp <- env$gif_frame_spec(c("Y", "U", "X"), P, "panels")
check("panel by panel: Panel 1 fills (in the chosen order), then Panel 2", length(pp) == 4L &&
      identical(pp[[1]]$vis, list(P1 = "U", P2 = character(0))) && identical(pp[[2]]$vis, list(P1 = c("U", "X"), P2 = character(0))) &&
      identical(pp[[3]]$vis, list(P1 = c("U", "X"), P2 = "Y")) && identical(pp[[4]]$vis$P2, c("Y", "U")))
tm <- env$gif_frame_spec(c("A", "B"), NULL, "together", "time", times = list(A = 0:12 * 15, B = 0:12 * 15), steps = 5)
check("drawn along time: each line in 5 steps, the last one whole", length(tm) == 10L && identical(tm[[1]]$grow$sample, "A") &&
      tm[[1]]$grow$tmax < tm[[2]]$grow$tmax && is.null(tm[[5]]$grow) && identical(tm[[6]]$vis$.all, c("A", "B")) && identical(tm[[6]]$grow$sample, "B"))
pt <- env$gif_frame_spec(c("U"), P, "panels", "time", times = list(U = 0:12 * 15), steps = 3)
check("panel by panel and drawn along time: the line is cut in its own panel only", identical(pt[[1]]$grow$panel, "P1") && identical(pt[[4]]$grow$panel, "P2"))

r <- new.env()
suppressWarnings(testServer(app, {
  S <- session$setInputs
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; S(selected_samples = v, export_format = "svg"); r$v <- v
  r$plan_default <- gif_plan(v)
  S(gif_order = c(v[3], v[1])); r$order <- gif_order_now(v); r$plan_single <- gif_plan(v)
  if (has_gif) r$gif_single <- tryCatch(file.size(output$downloadGIF), error = function(e) conditionMessage(e))
  r$no_panel_ui <- is.null(output$panel_one_ui) || !nzchar(as.character(output$panel_one_ui$html %||% ""))
  S(facet_by_group = TRUE, facet_source = "pick", facet_legends = "each", facet_n_panels = 2,
    panelpick_1_name = "Panel 1", panelpick_1_samples = v[1:2], panelpick_2_name = "Panel 2", panelpick_2_samples = v[c(1, 3)])
  r$panel_ui <- as.character(output$panel_one_ui$html); r$gif_ui <- as.character(output$gif_controls_ui$html)
  # one panel alone
  S(panel_one_pick = "Panel 2"); f <- output$downloadPanelOne; r$one_name <- basename(f); r$one <- readLines(f, warn = FALSE)
  r$full <- readLines(output$downloadPlot, warn = FALSE)
  z <- output$downloadPanelsZip; r$zip <- utils::unzip(z, list = TRUE)$Name
  # GIF frames, panel by panel
  S(gif_panel_mode = "panels", gif_order = c(v[3], v[1], v[2]), gif_what = ".figure")
  g <- gif_plan(v); r$plan_panels <- g
  f1 <- main_group_plots(min_panels = 2L, frame = g$spec[[1]]); r$f1_layers <- vapply(f1, function(p) sum(vapply(p$layers, function(l) inherits(l$geom, c("GeomLine", "GeomPoint", "GeomPath")), NA)), 1L)
  r$f1_vars <- lapply(f1, function(p) unique(as.character(p$data$variable)))
  full <- main_group_plots(min_panels = 2L); fl <- main_group_plots(min_panels = 2L, frame = g$spec[[length(g$spec)]])
  inside <- function(p) ggplot2::calc_element("legend.position.inside", ggplot2::theme_get() + p$theme)
  r$f1_leg <- list(inside(f1[[1]]), inside(full[[1]]))
  r$last_vars <- lapply(fl, function(p) sort(unique(as.character(p$data$variable)))); r$full_vars <- lapply(full, function(p) sort(unique(as.character(p$data$variable))))
  rng <- function(p) env$kc_with_scratch_device(function() ggplot2::layer_scales(p)$y$range$range)
  r$rng <- list(rng(f1[[1]]), rng(full[[1]]))
  if (has_gif) {
    r$gif_fig <- tryCatch(output$downloadGIF, error = function(e) conditionMessage(e)); r$gif_fig_ok <- file.exists(r$gif_fig)
    if (r$gif_fig_ok) { b <- readBin(r$gif_fig, "raw", 10); r$gif_wh <- c(as.integer(b[7]) + 256L * as.integer(b[8]), as.integer(b[9]) + 256L * as.integer(b[10])) }
    S(gif_what = "Panel 2", gif_draw = "time", gif_hold = 1)
    r$plan_one <- gif_plan(v)
    r$gif_one <- tryCatch(file.exists(output$downloadGIF), error = function(e) conditionMessage(e))
  }
  r$saved_pick <- "panel_one_pick" %in% names(settings_json_list()$global_settings)
}))

cat("\n--- the GIF of one figure ---\n")
check("with nothing changed the GIF is made as before (no frame plan)", is.null(r$plan_default$spec) && is.null(r$plan_default$panels))
check("the chosen order: the samples clicked first, the rest after in legend order", identical(r$order, r$v[c(3, 1, 2)]) && length(r$plan_single$spec) == 3L &&
      identical(r$plan_single$spec[[1]]$vis$.all, r$v[3]))
if (has_gif) check("the GIF in that order is written", is.numeric(r$gif_single) && r$gif_single > 1000)

cat("\n--- one panel on its own ---\n")
check("no per-panel download while the figure is one panel", isTRUE(r$no_panel_ui))
check("split into panels: a panel can be picked and downloaded, or all as a ZIP", grepl("panel_one_pick", r$panel_ui) && grepl("downloadPanelsZip", r$panel_ui))
check("Panel 2 alone: its own file, with its samples only", r$one_name == "panel_Panel_2.svg" && any(grepl("Phage MOI 0.1", r$one)) && !any(grepl("Phage MOI 10<", r$one, fixed = TRUE)) &&
      length(r$one) < length(r$full))
# v2.44.2: and, for the legend-key rule, each panel's legend key and legend text
check("the ZIP holds every panel as its own file, with its legend key and legend text",
      setequal(r$zip, c("panel_Panel_1.svg", "panel_Panel_2.svg", "panel_Panel_1_legend_key.svg", "panel_Panel_2_legend_key.svg",
                        "panel_Panel_1_legend.txt", "panel_Panel_2_legend.txt")))
check("the panel pick is not saved in settings", !isTRUE(r$saved_pick))

cat("\n--- the GIF of a figure split into panels ---\n")
check("the GIF controls offer the whole figure or one panel, and how the panels fill", grepl("gif_what", r$gif_ui) && grepl("Panel: Panel 2", r$gif_ui, fixed = TRUE) && grepl("gif_panel_mode", r$gif_ui))
check("panel by panel in the chosen order: Panel 1 fills, then Panel 2 (4 frames)", length(r$plan_panels$spec) == 4L)
check("first frame: Panel 1 shows its first sample in the order, Panel 2 is empty axes", identical(r$f1_vars[[1]], r$v[1]) && r$f1_layers[[2]] == 0L)
check("a frame keeps the finished panel's legend place and y axis", isTRUE(all.equal(r$f1_leg[[1]], r$f1_leg[[2]])) && isTRUE(all.equal(r$rng[[1]], r$rng[[2]])))
check("the last frame is the finished figure", identical(r$last_vars, r$full_vars))
if (has_gif) {
  check("the GIF of the whole figure is written, 800 px wide, its height following the figure", isTRUE(r$gif_fig_ok) && r$gif_wh[1] == 800L && r$gif_wh[2] < 600L && r$gif_wh[2] > 200L)
  check("one panel, drawn along time, held at the end: its frames are of Panel 2 only", identical(names(r$plan_one$panels), "Panel 2") &&
        length(r$plan_one$spec) > 2L && isTRUE(r$gif_one))
}

cat(sprintf("\n============ SUMMARY: %d passed / %d failed / 0 skipped ============\n", pass, fail))
if (fail > 0) quit(status = 1)
