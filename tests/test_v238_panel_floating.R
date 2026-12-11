# ============================================================================
# v2.38.0: floating labels (and "each name with its line and marker") in a figure split into panels with a legend in
# each: every name has its own place in each panel and is dragged in its panel. Demo data only.
# Run from the repository root:  Rscript tests/test_v238_panel_floating.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v238_panel_floating.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
check("APP_VERSION is 2.38.0 or later", package_version(env$APP_VERSION) >= "2.38.0")

npc_grobs <- function(p) Filter(Negate(is.null), lapply(p$layers, function(l) { g <- tryCatch(l$geom_params$npc_grob %||% l$params$npc_grob, error = function(e) NULL)
  if (!is.null(g) && grepl("^float_(label|entry)_", g$name)) g else NULL }))
# the x, y (npc) of the floating name of label text `lab` in a panel figure
name_xy <- function(p, lab) {
  for (g in npc_grobs(p)) {
    tg <- if (inherits(g, "text")) g else g$children[[grep("^float_label_", names(g$children))[1]]]
    if (identical(env$float_label_plain(paste(as.character(tg$label), collapse = "")), lab) || grepl(lab, paste(deparse(tg$label), collapse = ""), fixed = TRUE))
      return(c(as.numeric(tg$x), as.numeric(tg$y)))
  }
  NULL
}

r <- new.env()
suppressWarnings(testServer(app, {
  S <- session$setInputs
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; S(selected_samples = v, export_format = "svg")
  S(facet_by_group = TRUE, facet_source = "pick", facet_legends = "each", facet_n_panels = 2,
    panelpick_1_name = "Panel 1", panelpick_1_samples = v[1:2], panelpick_2_name = "Panel 2", panelpick_2_samples = v[c(1, 3)])
  S(legend_position = "floating")
  r$note_each <- as.character(output$float_facet_note$html %||% "")
  pl <- main_group_plots(min_panels = 2L); r$n_names <- vapply(pl, function(p) length(npc_grobs(p)), 1L)
  lay <- label_layout_now(); r$lay <- lay
  u <- env$float_label_plain(env$APP_DEFAULTS$legend_title %||% ""); uid <- env$safe_id(v[1]); r$v1 <- v[1]
  r$u_text <- lay$panels[[2]]$samples[[1]]$text
  r$before <- lapply(pl, name_xy, lab = r$u_text)
  # drag the first sample's name in Panel 2 only
  S(kc_label_drop = list(kind = "sample", id = uid, panel = "Panel 2", dfx = -0.4, dfy = -0.5, n = 1))
  pl2 <- main_group_plots(min_panels = 2L); r$after <- lapply(pl2, name_xy, lab = r$u_text)
  r$lay2 <- label_layout_now()
  r$fig <- tryCatch(file.exists(output$downloadPlot), error = function(e) FALSE)
  r$fp_before_junk <- rv$float_pos
  # a junk panel or sample is refused
  S(kc_label_drop = list(kind = "sample", id = uid, panel = "No such panel", dfx = 0.1, dfy = 0.1, n = 2)); r$junk1 <- identical(rv$float_pos, r$fp_before_junk)
  S(kc_label_drop = list(kind = "sample", id = "nope", panel = "Panel 1", dfx = 0.1, dfy = 0.1, n = 3)); r$pos_n <- length(rv$float_pos); r$junk1 <- r$junk1 && identical(rv$float_pos, r$fp_before_junk)
  # with the line and marker
  S(float_with_key = TRUE); pl3 <- main_group_plots(min_panels = 2L)
  r$entries <- vapply(pl3, function(p) sum(vapply(npc_grobs(p), function(g) grepl("^float_entry_", g$name), NA)), 1L)
  r$after_key <- lapply(pl3, name_xy, lab = r$u_text); r$lay3 <- label_layout_now()
  # saved and brought back
  doc <- settings_json_list(); r$saved <- doc$label_positions$samples
  # one legend for all panels: the note, no per-panel data
  S(facet_legends = "shared"); r$note_shared <- as.character(output$float_facet_note$html %||% ""); r$lay_shared <- label_layout_now()
}))
r2 <- new.env()
suppressWarnings(testServer(app, {
  S <- session$setInputs
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; S(selected_samples = v)
  S(facet_by_group = TRUE, facet_source = "pick", facet_legends = "each", facet_n_panels = 2,
    panelpick_1_name = "Panel 1", panelpick_1_samples = v[1:2], panelpick_2_name = "Panel 2", panelpick_2_samples = v[c(1, 3)], legend_position = "floating")
  f <- tempfile(fileext = ".json"); writeLines(jsonlite::toJSON(list(global_settings = list(legend_position = "floating"), label_positions = list(samples = r$saved)), auto_unbox = TRUE, digits = 8), f)
  S(loadSettings = list(datapath = f, name = "s.json")); r2$lay <- label_layout_now()
}))

cat("\n--- names in each panel ---\n")
check("no 'names cannot be dragged' note with a legend in each panel", !grepl("cannot be dragged", r$note_each, fixed = TRUE))
check("each panel draws its own names", all(r$n_names == 2L))
check("the page gets every panel's names, in panel order", length(r$lay$panels) == 2L && identical(vapply(r$lay$panels, `[[`, "", "name"), c("Panel 1", "Panel 2")) &&
      all(vapply(r$lay$panels, function(p) length(p$samples), 1L) == 2L))

cat("\n--- dragging a name in one panel ---\n")
b <- r$before; a <- r$after
check("before: the shared sample sits in the same place in both panels", !is.null(b[[1]]) && isTRUE(all.equal(b[[1]], b[[2]])))
check("dragged in Panel 2: it moves there", !is.null(a[[2]]) && abs(a[[2]][2] - (b[[2]][2] - 0.5)) < 0.02 && a[[2]][1] < b[[2]][1] - 0.2)
check("and stays put in Panel 1", isTRUE(all.equal(a[[1]], b[[1]])))
check("the page is told the new place", abs(r$lay2$panels[[2]]$samples[[1]]$fy - a[[2]][2]) < 1e-6)
check("the figure exports", isTRUE(r$fig))
check("a drop for an unknown panel or sample changes nothing", isTRUE(r$junk1) && r$pos_n == 1L)

cat("\n--- with the line and marker ---\n")
check("each panel draws one entry per sample with its line and marker", all(r$entries == 2L))
check("the dragged place is kept", abs(r$after_key[[2]][2] - a[[2]][2]) < 1e-6)
check("the page is told how far left each entry reaches", all(vapply(r$lay3$panels, function(p) all(vapply(p$samples, function(s) s$kmm > 0, NA)), NA)))

cat("\n--- saved, loaded; one legend for all panels ---\n")
check("the panel's place is saved in settings", length(r$saved) == 1L && grepl("Panel 2", names(r$saved)[1], fixed = TRUE))
check("a settings file brings it back", !is.null(r2$lay) && abs(r2$lay$panels[[2]]$samples[[1]]$fy - a[[2]][2]) < 1e-6 &&
      abs(r2$lay$panels[[1]]$samples[[1]]$fy - b[[1]][2]) < 1e-6)
check("one legend for all panels: the note says the ordinary legend is used; nothing to drag", grepl("cannot be dragged", r$note_shared, fixed = TRUE) && is.null(r$lay_shared))

cat(sprintf("\n============ SUMMARY: %d passed / %d failed / 0 skipped ============\n", pass, fail))
if (fail > 0) quit(status = 1)
