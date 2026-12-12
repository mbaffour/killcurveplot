# ============================================================================
# v2.44.1: review fixes on top of v2.41-v2.44. A fit-mode cell keeps its outside key unless taking it away frees the
# side that is short of room, and a narrow cell keeps its minor ticks; one replicate that stops early no longer hides
# AUC note that says "check the common time window" when none was set; the legend text starter leaves out where things are in the
# app; presets that fill a page (Legacy, N4 paper look, Slide, PDF vector) keep filling it; the page scripts send the
# Edit text dialog the analysis figure's flip and read the figure background's radio buttons.
# Demo data only.  Run from the repository root:  Rscript tests/test_v2441_polish.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v2441_polish.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
src <- paste(readLines("Lysis_Curve_App_v28.R", warn = FALSE, encoding = "UTF-8"), collapse = "\n")

cat("\n--- presets ---\n")
check("new sessions keep square plotting boxes", isTRUE(env$APP_DEFAULTS$panel_square))
check("the Legacy look fills its page", identical(env$LEGACY_BASE$panel_square, FALSE))
check("the N4 paper look fills its page", identical(env$n4_preset_settings()$panel_square, FALSE))
check("the Slide look fills the slide", identical(env$slide_style_settings()$panel_square, FALSE))
check("the PDF vector look fills its page", identical(env$pdf_vector_style_settings()$panel_square, FALSE))

cat("\n--- page scripts ---\n")
check("the Edit text dialog reads the flip the server sends when no inline SVG is on the page",
      grepl("addCustomMessageHandler('kcAfigFlip'", src, fixed = TRUE) && grepl("window.kcAfigFlipNow", src, fixed = TRUE))
check("a radio group's value is its checked button", grepl("shiny-input-radiogroup')) { var c = e.querySelector('input:checked')", src, fixed = TRUE))
check("a legend name belongs to the panel where it starts", grepl("var cx = b.x + Math.min(b.width / 2, 2 * b.height)", src, fixed = TRUE))
check("the handles are not refreshed while a dropped legend waits for its redraw", grepl("contains('kc-nosel') || kcGhostSvg) return;", src, fixed = TRUE))

r <- new.env()
suppressWarnings(testServer(app, {
  S <- session$setInputs
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; S(selected_samples = v, export_format = "svg")
  # two panels stacked in an 84 x 65 mm fit page, key on the right: the cells are short of height, which the key does
  # not take: it stays on the figure
  S(panel_size_mode = "fit", panel_square = FALSE, export_units = "mm", export_width = 84, export_height = 65,
    legend_position = "right", facet_by_group = TRUE, facet_source = "each", facet_legends = "each", facet_ncol = 1)
  session$flushReact()
  pl <- main_group_plots(min_panels = 2L)
  r$stack_strip <- vapply(pl, function(pg) isTRUE(attr(fit_cell(pg, c(84, 65 / length(pl))), "kc_separate_key")), NA)
  # three narrow cells side by side: width is short, the key on the right takes width: it goes, and the minor ticks stay
  pg <- pl[[1]]
  out <- fit_cell(pg, c(40, 65))
  r$narrow_strip <- isTRUE(attr(out, "kc_separate_key"))
  r$narrow_guide <- class(tryCatch(out$guides$guides$x, error = function(e) NULL) %||% out$guides$x)
  r$orig_guide <- class(tryCatch(pg$scales$get_scales("x")$guide, error = function(e) NULL))
  S(facet_by_group = FALSE, panel_size_mode = "fixed"); session$flushReact()

  # AUC: one replicate stops a reading early
  d <- env$make_demo_data("lysis"); d[nrow(d), 3] <- NA
  ingest_data(d, "Demo short"); do.call(S, env$APP_DEFAULTS); S(selected_samples = rv$od_vars, stats_mark = TRUE)
  session$flushReact()
  p0 <- generate_analysis_plot("auc")
  r$note_whole <- paste(attr(p0, "figure_note"), collapse = " | ")
  r$cap_whole <- p0$labels$caption %||% ""
  r$text_whole <- figure_legend_text_for(p0)
  S(auc_to = "500"); session$flushReact()
  p1 <- generate_analysis_plot("auc")
  r$note_win <- paste(attr(p1, "figure_note"), collapse = " | ")
  r$cap_win <- p1$labels$caption %||% ""
}))

cat("\n--- a fit-mode cell's outside key ---\n")
check("stacked cells short of height keep their key on the right", length(r$stack_strip) >= 2L && !any(r$stack_strip)); cat("  cells:", length(r$stack_strip), "stripped:", r$stack_strip, "\n")
check("a cell short of width with the key on the right loses the key", isTRUE(r$narrow_strip))
check("... and keeps its minor-tick axis", !("prism_minor" %in% r$orig_guide) || "prism_minor" %in% r$narrow_guide)

cat("\n--- AUC stars ---\n")
check("one replicate that stops early: the note says so (not 'check the common time window', which was never set)",
      grepl("stops before the end of the run", r$note_whole) && !grepl("common time window", r$note_whole))
check("... and the stars stay hidden, as v2.42 decided for clipped windows", grepl("AUC stars are hidden", r$note_whole) && nzchar(r$cap_whole))
check("a window the user set that runs past the readings: the common-window advice and hidden stars", grepl("common time window", r$note_win) && grepl("AUC stars are hidden", r$note_win) && nzchar(r$cap_win))
check("the legend text starter does not say where things are in the app", !grepl(">", r$text_whole, fixed = TRUE) && !grepl("Statistics >", r$text_whole, fixed = TRUE))
check("... and still says what the figure shows", grepl("Trapezoidal", r$text_whole) && grepl("replicate", r$text_whole))


cat("\n--- Quick save: the key as on the figure; the replicate count in the caption ---\n")
nm <- paste0("Strain_", LETTERS[1:10], "_with_long_name")
dl <- data.frame(Time = 0:12)
for (i in 1:10) for (j in 1:3) dl[[ncol(dl) + 1]] <- 0.2 + i / 20 + sin((0:12 + i) / 2) / 8 + c(-0.04, 0, 0.08)[j]
names(dl)[-1] <- rep(nm, each = 3)
q <- new.env()
suppressWarnings(testServer(app, {
  S <- session$setInputs
  ingest_data(dl, "Ten"); do.call(S, env$APP_DEFAULTS)
  S(selected_samples = rv$od_vars, legend_position = "bottom", analysis_type = "growth_rate"); session$flushReact()
  kc <- canvas_snapshot("analysis", part = "key")$key
  ke <- legend_key_for(legend_as_on_figure(generate_analysis_plot("growth_rate"), "growth_rate"))
  q$kc <- c(attr(kc, "width_in"), attr(kc, "height_in")); q$ke <- c(attr(ke, "width_in"), attr(ke, "height_in"))
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(S, env$APP_DEFAULTS); S(selected_samples = rv$od_vars); session$flushReact()
  q$ttt <- figure_legend_text_for(generate_analysis_plot("time_to_threshold"))
}))
check("a wrapped bottom legend: the Quick-save key is the sidebar key (laid out as on the figure)",
      length(q$kc) == 2L && isTRUE(all.equal(q$kc, q$ke, tolerance = 1e-6)))
check("time to threshold: a sample that never crosses does not make the caption say n = 0", !grepl("n = 0", q$ttt, fixed = TRUE))

cat(sprintf("\n============ SUMMARY: %d passed / %d failed / 0 skipped ============\n", pass, fail))
if (fail > 0L) quit(status = 1L)
