# ============================================================================
# v2.35.0: the samples under each panel (Panels > each panel) are buttons drawn as the sample is drawn in that panel;
# clicking one opens its editor (colour picker and swatches, name, line, marker, fill, "As the figure"). A name clicked in
# one panel's legend on the figure edits that sample in that panel (kc_panel_sample_edit). The page's own text size and
# font (ui_text_size, ui_font) live in the browser only. Blank = as the figure, so nothing changes until a choice is made.
# Demo data only.
# Run from the repository root:  Rscript tests/test_v235_panel_sample_editor.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v235_panel_sample_editor.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
check("APP_VERSION is 2.35.0 or later", package_version(env$APP_VERSION) >= "2.35.0")

src <- paste(readLines("Lysis_Curve_App_v28.R", warn = FALSE), collapse = "\n")
check("the page has the panel editor script (buttons, picker, figure editor) and the page text / font script",
      all(vapply(c("kcPanelChips", "window.kcPsmpOpen", "window.kcPsmpPopover", "kc_psmp_reset", "kc_ui_text_size", "kc_ui_font_css"),
                 grepl, NA, x = src, fixed = TRUE)))
check("a name clicked in one panel's legend opens that panel's editor (data-kc-panel)",
      grepl("t.setAttribute('data-kc-panel', list[hit].name)", src, fixed = TRUE) && grepl("window.kcPsmpPopover(kcPop, kpn, kcCur.sample)", src, fixed = TRUE))

r <- new.env()
suppressWarnings(testServer(app, {
  S <- session$setInputs
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; S(selected_samples = v, export_format = "svg")
  S(facet_by_group = TRUE, facet_source = "pick", facet_legends = "each", facet_n_panels = 2,
    panelpick_1_name = "Panel 1", panelpick_1_samples = v[1:2], panelpick_2_name = "Panel 2", panelpick_2_samples = v[c(1, 3)])
  r$v <- v
  ui <- as.character(htmltools::renderTags(output$panel_custom_ui$html)$html %||% output$panel_custom_ui$html)
  r$ui <- ui
  st0 <- panel_sample_styles(); r$st0 <- st0
  r$fig0 <- tryCatch({ f <- output$downloadPlot; paste(readLines(f, warn = FALSE), collapse = "\n") }, error = function(e) "")
  # an edit from the figure (no box on the page in a test: it goes to the store)
  S(kc_panel_sample_edit = list(panel = "Panel 2", sample = v[3], field = "color", value = "#e69f00", n = 1))
  S(kc_panel_sample_edit = list(panel = "Panel 2", sample = v[3], field = "line", value = "dashed", n = 2))
  S(kc_panel_sample_edit = list(panel = "Panel 2", sample = v[3], field = "shape", value = "15", n = 3))
  r$store <- rv$panel_cfg[["Panel 2"]]$samples[[v[3]]]
  r$st1 <- panel_sample_styles()
  r$fig1 <- tryCatch({ f <- output$downloadPlot; paste(readLines(f, warn = FALSE), collapse = "\n") }, error = function(e) "")
  r$key1 <- tryCatch({ f <- output$downloadLegendKey; paste(readLines(f, warn = FALSE), collapse = "\n") }, error = function(e) "")
  r$text1 <- as.character(output$figure_legend_text)
  # refused: a bad colour, a field that does not exist, a sample not in that panel, a panel that does not exist
  before <- rv$panel_cfg
  S(kc_panel_sample_edit = list(panel = "Panel 2", sample = v[3], field = "color", value = "red; x", n = 4))
  S(kc_panel_sample_edit = list(panel = "Panel 2", sample = v[3], field = "size", value = "9", n = 5))
  S(kc_panel_sample_edit = list(panel = "Panel 2", sample = v[2], field = "color", value = "#000000", n = 6))
  S(kc_panel_sample_edit = list(panel = "Nope", sample = v[3], field = "color", value = "#000000", n = 7))
  S(kc_panel_sample_edit = list(panel = "Panel 2", sample = v[3], field = "line", value = "wavy", n = 8))
  r$refused <- identical(rv$panel_cfg, before)
  # saved in the settings / project document, and back from it
  doc <- settings_json_list(); r$saved <- doc$panel_settings
  r$no_ui_font <- !any(c("ui_text_size", "ui_font") %in% names(doc$global_settings %||% list()))
  S(ui_text_size = "xlarge", ui_font = "georgia"); doc2 <- settings_json_list()
  r$no_ui_font2 <- !any(c("ui_text_size", "ui_font") %in% names(doc2$global_settings %||% list()))
  # Reset this sample: every field back to "as the figure"
  S(kc_psmp_reset = list(panel = "Panel 2", sample = v[3], n = 9))
  r$after_reset <- rv$panel_cfg[["Panel 2"]]$samples[[v[3]]]
  r$st2 <- panel_sample_styles()
  r$fig2 <- tryCatch({ f <- output$downloadPlot; paste(readLines(f, warn = FALSE), collapse = "\n") }, error = function(e) "")
}))

cat("\n--- the buttons and editors under each panel ---\n")
v <- r$v
check("each panel lists its samples as buttons (Panel 1: two, Panel 2: two)",
      lengths(regmatches(r$ui, gregexpr("class=\"kc-psmp-chip\"", r$ui))) == 4L &&
      grepl("data-panel=\"Panel 1\"", r$ui, fixed = TRUE) && grepl("data-panel=\"Panel 2\"", r$ui, fixed = TRUE))
check("one editor per sample per panel, hidden until its button is clicked",
      lengths(regmatches(r$ui, gregexpr("class=\"kc-psmp-ed\"[^>]*style=\"display:none;\"", r$ui))) == 4L)
check("the editor keeps the boxes the panel settings always had (name, colour, marker, fill, line)",
      all(vapply(c("name", "color", "shape", "filled", "line"), function(f) grepl(paste0("__", env$safe_id(v[3]), "_", f, "\""), r$ui, fixed = TRUE), NA)))
check("the colour has a picker and a swatch row next to the box; blank says 'as the figure'",
      grepl("class=\"kc-psmp-pick\"", r$ui, fixed = TRUE) && grepl("class=\"kc-psmp-sw\"", r$ui, fixed = TRUE) && grepl("placeholder=\"as the figure\"", r$ui, fixed = TRUE))
check("an 'As the figure' button per sample", lengths(regmatches(r$ui, gregexpr("kc-psmp-reset", r$ui))) == 4L)

cat("\n--- how each sample is drawn in each panel ---\n")
check("styles for both panels, each with its own samples", identical(names(r$st0), c("Panel 1", "Panel 2")) &&
      identical(names(r$st0[["Panel 2"]]), v[c(1, 3)]))
s0 <- r$st0[["Panel 2"]][[v[3]]]
check("untouched: the figure's colour, a hex code, nothing of its own", grepl("^#[0-9A-F]{6}$", s0$col) && !isTRUE(s0$own))

cat("\n--- an edit from the figure ---\n")
check("the colour, line and marker are stored for that sample in that panel",
      identical(r$store$color, "#E69F00") && identical(r$store$line, "dashed") && identical(r$store$shape, "15"))
s1 <- r$st1[["Panel 2"]][[v[3]]]
check("the button's style follows (orange, dashed, square, marked as changed)",
      identical(s1$col, "#E69F00") && identical(s1$lt, "dashed") && identical(s1$shape, 15L) && isTRUE(s1$own))
check("the same sample in the other panel is untouched", identical(r$st1[["Panel 1"]][[v[1]]], r$st0[["Panel 1"]][[v[1]]]))
check("the figure changes", nzchar(r$fig1) && !identical(r$fig0, r$fig1) && grepl("stroke-dasharray", r$fig1))
check("the legend key follows (the orange of panel 2 is in it)", grepl("#E69F00", r$key1, ignore.case = TRUE))
check("the legend text starter says it in words", grepl("orange", r$text1) && grepl("dashed", r$text1))
check("refused: a bad colour or line, an unknown field, a sample not in that panel, an unknown panel", isTRUE(r$refused))
check("saved in the document under the panel", identical(r$saved[["Panel 2"]]$samples[[v[3]]]$color, "#E69F00"))
check("the page's text size and font are not saved in settings or projects", isTRUE(r$no_ui_font) && isTRUE(r$no_ui_font2))

cat("\n--- As the figure ---\n")
check("Reset clears every field of that sample in that panel", length(r$after_reset) == 0L)
check("the style is the figure's again", identical(r$st2[["Panel 2"]][[v[3]]]$col, s0$col) && !isTRUE(r$st2[["Panel 2"]][[v[3]]]$own))
check("the figure is as before the edits", identical(r$fig0, r$fig2))

cat("\n--- the names of saved project and settings files ---\n")
r3 <- new.env()
suppressWarnings(testServer(app, {
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(session$setInputs, env$APP_DEFAULTS)
  r3$auto <- project_file_stem()
  session$setInputs(project_file_name = "  WT vs r: lysis/run 2.kcproj ")
  r3$own <- project_file_stem()
  r3$clean <- c(user_file_stem("a\\b?c*.JSON", "json"), user_file_stem(" ...", "json"), user_file_stem("x.kcproj", "kcproj|json"))
  session$setInputs(project_file_name = "")
  r3$blank <- project_file_stem()
  r3$excl <- !any(c("project_file_name", "settings_file_name") %in% names(settings_json_list()$global_settings %||% list()))
}))
check("blank: the data's name and the date and time, as before", grepl("_project_[0-9]{8}_[0-9]{6}$", r3$auto) && grepl("_project_[0-9]{8}_[0-9]{6}$", r3$blank))
check("a typed name is used as typed, without the extension and with no characters a file name cannot hold",
      identical(r3$own, "WT vs r_ lysis_run 2"))
check("odd names are cleaned (folders, wildcards, leading dots, a typed extension)", identical(r3$clean, c("a_b_c_", "", "x")))
check("the name boxes are not saved as settings", isTRUE(r3$excl))
check("the page has both name boxes and opening a project fills its own name back in",
      grepl('textInput("project_file_name"', src, fixed = TRUE) && grepl('textInput("settings_file_name"', src, fixed = TRUE) &&
      grepl('updateTextInput(session, "project_file_name"', src, fixed = TRUE))

cat(sprintf("\n============ SUMMARY: %d passed / %d failed / 0 skipped ============\n", pass, fail))
if (fail > 0) quit(status = 1)
