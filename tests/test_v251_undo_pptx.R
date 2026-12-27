# ============================================================================
# v2.51.0: Undo for the one-click changes; the PowerPoint carries the legend key and legend text
#   - Clear & Reset, Load Settings, a palette pick, a colour scheme, a journal preset, the one-click looks and "reset
#     label positions" keep the settings as they were; Undo puts them back through the settings reader. Ten are kept,
#     a change that did nothing leaves nothing to undo, and the palette menu goes back with the colours.
#   - a per-panel, per-figure or picked-panel box that is not on the page when the store is replaced no longer beats the
#     store with its old value (a settings file, a reset or Undo with Panels off).
#   - the PowerPoint export has a slide with the legend key and the legend text starter, also when the figure has no
#     legend and in Panels mode.
# A test session has no page: update*() changes no box here, so the identical-figure proof of Undo is done in the
# browser; these checks pin the kept settings, the stack and the store-wins rule. The file takes about ten minutes:
# every step redraws the whole app.
# Built-in demo data only.
# Run from the repository root:  Rscript tests/test_v251_undo_pptx.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v251_undo_pptx.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
options(killcurve.themes_dir = file.path(tempdir(), paste0("kc_undo_", Sys.getpid())))
pass <- 0L; fail <- 0L; skipped <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
skipit <- function(desc) { skipped <<- skipped + 1L; cat("SKIP:", desc, "\n") }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
check("APP_VERSION is 2.51.0 or later", package_version(env$APP_VERSION) >= "2.51.0")
`%||%` <- function(a, b) if (is.null(a)) b else a
NOTES <- character(0)
LINKS <- logical(0)
env$showNotification <- function(ui, ..., action = NULL) { NOTES <<- c(NOTES, paste(as.character(ui), collapse = " ")); LINKS <<- c(LINKS, !is.null(action)); invisible(NULL) }

# ── the page ────────────────────────────────────────────────────────────────
ui_html <- paste(as.character(app$ui), collapse = "\n")
if (!nzchar(ui_html) || !grepl("clearSettings", ui_html, fixed = TRUE)) ui_html <- paste(as.character(env$ui), collapse = "\n")
check("the Undo button has its place under Save Settings / Clear & Reset", {
  a <- regexpr('id="clearSettings"', ui_html, fixed = TRUE); b <- regexpr('id="undo_ui"', ui_html, fixed = TRUE); f <- regexpr('id="loadSettings"', ui_html, fixed = TRUE)
  a > 0 && b > a && f > b })
check("the reset dialog no longer says it cannot be taken back without a saved file", {
  src <- paste(readLines("Lysis_Curve_App_v28.R", warn = FALSE), collapse = "\n")
  grepl("Undo (under Save / Load) brings the styling back", src, fixed = TRUE) && !grepl("Use Save Settings first if you want a copy", src, fixed = TRUE) })

# ── where the key and the text go on a slide ────────────────────────────────
L1 <- env$pptx_key_layout(c(1.2, 0.7), 10, 7.5)
check("a small key keeps its own size at the left and the text takes the space beside it",
      isTRUE(L1$vector) && isTRUE(all.equal(L1$key[3:4], c(1.2, 0.7))) && L1$text[1] >= L1$key[1] + L1$key[3] && L1$text[1] + L1$text[3] <= 10 - 0.3 + 1e-9)
L2 <- env$pptx_key_layout(c(6, 9), 10, 7.5)
check("a key larger than the slide is scaled to fit (same shape) and the text goes under it, all on the slide",
      !isTRUE(L2$vector) && abs(L2$key[3] / L2$key[4] - 6 / 9) < 1e-6 && L2$text[2] >= L2$key[2] + L2$key[4] &&
        L2$text[2] + L2$text[4] <= 7.5 + 1e-9 && L2$key[1] + L2$key[3] <= 10)
L3 <- env$pptx_key_layout(c(7, 0.4), 13.333, 7.5)
check("a wide, flat key keeps its size with the text under it", isTRUE(L3$vector) && isTRUE(all.equal(L3$key[3:4], c(7, 0.4))) && L3$text[2] > L3$key[2] + L3$key[4])
check("the legend text is 12 pt when it fits its box and goes down to 8 pt for a long one",
      identical(env$pptx_text_size(300, 8, 6), 12L) && env$pptx_text_size(6000, 8, 3) == 8 && env$pptx_text_size(2500, 8, 3) %in% 9:11)
L4 <- env$pptx_key_layout(NULL, 10, 7.5)
check("with no key the text has the slide", is.null(L4$key) && L4$text[3] > 9 && L4$text[4] > 6)

# ── one session for the server checks ───────────────────────────────────────
R <- list()
suppressWarnings(testServer(app, {
  S <- session$setInputs
  ingest_data(env$make_demo_data("moi_series"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; S(selected_samples = v, metrics_ref_sample = v[1], export_format = "svg"); session$flushReact()
  R$v <<- v
  stack <- function() undo_stack()
  cfg_id <- function(g, f) panel_cfg_id(g, f)

  # Panels on, one panel with a title, a legend place and a colour of its own; a renamed sample; a dragged label
  S(facet_by_group = TRUE, facet_source = "each"); session$flushReact()
  g1 <- v[1]; g2 <- v[2]
  a <- list("No phage", "inside-custom", 0.6, 0.3); names(a) <- vapply(c("title", "legend", "legend_x", "legend_y"), function(f) cfg_id(g1, f), "")
  do.call(S, a); session$flushReact()
  rv$qe_colors <- list(); cur <- list(); cur[[v[3]]] <- "#CC0066"; rv$qe_colors <- cur
  rv$float_pos <- setNames(list(list(x = 0.4, y = 0.5)), v[2])   # places are fractions of the panel
  S(plot_title = "Demo run"); session$flushReact()
  R$stack0 <<- length(stack())

  # ---- Clear & Reset keeps the settings first --------------------------------
  S(clearSettings_confirm = 1); session$flushReact()
  st <- stack(); R$after_reset <<- list(n = length(st), label = st[[1]]$label, doc = st[[1]]$doc,
                                        cleared = c(length(rv$panel_cfg), length(rv$qe_colors), length(rv$float_pos)))
  # what the page does next: the boxes take the blanking Reset sent them and report it, and Panels goes off, so the
  # boxes leave the page holding blanks. Those blanks must not beat the settings Undo brings back.
  a0 <- list("", "", NA_real_, NA_real_); names(a0) <- names(a); do.call(S, a0); session$flushReact()
  S(facet_by_group = FALSE); session$flushReact()
  R$blank_after_reset <<- panel_cfg_get(g1)$title
  S(undo_last_change = 1); session$flushReact()
  S(facet_by_group = TRUE); session$flushReact()
  R$after_undo <<- list(n = length(stack()), status = rv$settings_status$msg, cfg = rv$panel_cfg[[g1]], qe = rv$imported_settings$samples[[v[3]]]$color,
                        float = rv$float_pos[[v[2]]], title = panel_cfg_get(g1)$title, legend = panel_cfg_get(g1)$legend)

  # ---- a box that left the page does not beat the store ----------------------
  # blank the box as Reset does in the page, then load settings that name a title: the file's title is used
  # (the page first draws the box again from the restored settings, and the box reports that value)
  b <- list("No phage"); names(b) <- cfg_id(g1, "title"); do.call(S, b); session$flushReact()
  b[[1]] <- ""; do.call(S, b); session$flushReact()
  R$blank_box_wins <<- panel_cfg_get(g1)$title            # a box the user blanked is a blank title
  doc <- settings_json_list(all_samples = TRUE); doc$panel_settings[[pkey(g1)]] <- list(title = "From the file", legend = "top")
  f <- tempfile(fileext = ".json"); jsonlite::write_json(doc, f, auto_unbox = TRUE, digits = NA); load_settings_file(f); session$flushReact()
  R$store_wins <<- c(panel_cfg_get(g1)$title, panel_cfg_get(g1)$legend)
  # the box reports the value it was given (the page echoing the update, or the box drawn again): the box counts
  # again from then on, with the same title
  R$marked_before_echo <<- exists(names(b), envir = box_marks, inherits = FALSE)
  b[[1]] <- "From the file"; do.call(S, b); session$flushReact()
  R$echo <<- list(title = panel_cfg_get(g1)$title, marked = exists(names(b), envir = box_marks, inherits = FALSE))
  # and what the user types afterwards counts again, also back to the very value the box held when the file was read
  b[[1]] <- "Typed"; do.call(S, b); session$flushReact(); R$typed <<- panel_cfg_get(g1)$title
  b[[1]] <- ""; do.call(S, b); session$flushReact(); R$typed_blank <<- panel_cfg_get(g1)$title
  # a box counts again as soon as it reports, also when nothing read it in between: after a file is read the box goes
  # to another value and straight back to the one it held, and that is the user's value, not the file's
  b[[1]] <- "Held"; do.call(S, b); session$flushReact()
  doc3 <- settings_json_list(all_samples = TRUE); doc3$panel_settings[[pkey(g1)]] <- list(title = "File two")
  f3 <- tempfile(fileext = ".json"); jsonlite::write_json(doc3, f3, auto_unbox = TRUE, digits = NA); load_settings_file(f3)
  b[[1]] <- "Other"; do.call(S, b); b[[1]] <- "Held"; do.call(S, b); session$flushReact(); R$eager <<- panel_cfg_get(g1)$title
  # a reset marks the boxes too: the per-panel settings do not come back when Panels is turned on again
  b[[1]] <- "Left over"; do.call(S, b); session$flushReact()
  S(clearSettings_confirm = 2); session$flushReact(); R$reset_clears_box <<- panel_cfg_get(g1)$title %||% ""
  S(undo_last_change = 2); session$flushReact(); R$undo_reset_box <<- panel_cfg_get(g1)$title %||% ""

  # ---- picked panels: the pair of boxes ------------------------------------
  S(facet_by_group = TRUE, facet_source = "pick", facet_n_panels = 2); session$flushReact()
  S(panelpick_1_name = "High", panelpick_1_samples = v[1:2], panelpick_2_name = "Low", panelpick_2_samples = v[c(1, 3)]); session$flushReact()
  d2 <- settings_json_list(all_samples = TRUE); R$pick_doc <<- d2$panel_picks
  d2$panel_picks <- list(list(name = "High", samples = as.list(v[2:3])), list(name = "Other", samples = as.list(v[1])))
  f2 <- tempfile(fileext = ".json"); jsonlite::write_json(d2, f2, auto_unbox = TRUE, digits = NA); load_settings_file(f2); session$flushReact()
  pk <- panel_picks_now(); R$pick_store <<- list(n1 = pk[[1]]$name, s1 = pk[[1]]$samples, n2 = pk[[2]]$name, s2 = pk[[2]]$samples)
  S(panelpick_1_samples = v[3]); session$flushReact()      # the user changes one box of the pair: the pair counts again
  pk <- panel_picks_now(); R$pick_typed <<- list(n1 = pk[[1]]$name, s1 = pk[[1]]$samples)
  S(facet_source = "each"); session$flushReact()

  # ---- the palette menu goes back with the colours -------------------------
  n0 <- length(stack())
  S(color_palette = "colorblind"); session$flushReact(); S(color_palette = "viridis"); session$flushReact()
  S(kc_palette_pick = list(value = "viridis", n = 1)); session$flushReact()
  st <- stack(); R$palette <<- list(added = length(st) - n0, label = st[[length(st)]]$label, kept = st[[length(st)]]$doc$global_settings$color_palette)
  # the page can also report the pick before the menu's new value
  S(kc_palette_pick = list(value = "plasma", n = 2)); session$flushReact(); S(color_palette = "plasma"); session$flushReact()
  st <- stack(); R$palette2 <<- st[[length(st)]]$doc$global_settings$color_palette

  # ---- a sample that is not selected, and a colour picked inside a panel while Panels is off --------
  S(facet_by_group = TRUE, facet_source = "each"); session$flushReact()
  cid <- panel_smp_id(g2, g2, "color"); cb <- list("#009E73"); names(cb) <- cid; do.call(S, cb); session$flushReact()
  R$panel_colour_set <<- panel_smp_get(g2, g2)[[g2]]$color
  S(facet_by_group = FALSE, selected_samples = v[1:2]); session$flushReact()
  cur <- rv$qe_colors; cur[[v[3]]] <- "#112233"; rv$qe_colors <- cur
  dn <- rv$display_names %||% setNames(v, v); dn[[v[3]]] <- "Third, renamed"; rv$display_names <- dn
  S(kc_palette_pick = list(value = "viridis", n = 3)); session$flushReact()
  R$unsel_after_pick <<- rv$qe_colors[[v[3]]]
  R$panel_colour_after_pick <<- panel_smp_get(g2, g2)[[g2]]$color %||% ""
  S(undo_last_change = 20); session$flushReact()
  R$unsel_after_undo <<- list(qe = rv$qe_colors[[v[3]]], name = unname(rv$display_names[[v[3]]]), panel_colour = panel_smp_get(g2, g2)[[g2]]$color %||% "")
  S(selected_samples = v); session$flushReact()

  # ---- panels that are not shown now keep what their boxes hold through an Undo --------------------
  S(facet_by_group = TRUE, facet_source = "pick", facet_n_panels = 2); session$flushReact()
  S(panelpick_1_name = "Kept one", panelpick_1_samples = v[1:2], panelpick_2_name = "Kept two", panelpick_2_samples = v[3]); session$flushReact()
  S(facet_source = "each"); session$flushReact()
  tb <- list("Each title"); names(tb) <- cfg_id(g2, "title"); do.call(S, tb); session$flushReact()
  S(facet_source = "group"); session$flushReact()          # neither the picked panels nor the panel of g2 is shown now
  S(apply_style_band = 50); session$flushReact(); S(undo_last_change = 21); session$flushReact()
  S(facet_source = "pick"); session$flushReact(); pk <- panel_picks_now()
  R$dormant_picks <<- list(n1 = pk[[1]]$name, s1 = pk[[1]]$samples, n2 = pk[[2]]$name, s2 = pk[[2]]$samples)
  S(facet_source = "each"); session$flushReact(); R$dormant_title <<- panel_cfg_get(g2)$title

  # ---- a group with nothing ticked, night mode and the pre-slide style ---------------------------
  S(notes_caption_fields = character(0), night_mode = TRUE); session$flushReact()
  S(apply_style_slide = 1); session$flushReact()
  st <- stack(); e <- st[[length(st)]]
  R$extras <<- list(empty = e$extras$empty, in_doc = "notes_caption_fields" %in% names(e$doc$global_settings), night = e$extras$night,
                    slide_before = is.null(e$extras$before_slide), slide_now = !is.null(before_slide()))
  S(undo_last_change = 22); session$flushReact()
  R$extras_undo <<- list(status = rv$settings_status$type, slide = is.null(before_slide()))
  S(night_mode = FALSE); session$flushReact()
  NOTES <<- character(0); S(wide_slide = 1); session$flushReact(); S(fit_target = 1); session$flushReact()
  R$silent_notes <<- NOTES; S(undo_last_change = 23); session$flushReact(); S(undo_last_change = 24); session$flushReact()

  # ---- the looks and the preset each keep one; a change that did nothing keeps none ------------
  n1 <- length(stack())
  S(apply_legacy_look = 1); session$flushReact(); S(apply_style_band = 1); session$flushReact(); S(apply_style_pdf = 1); session$flushReact()
  S(apply_journal_preset = 1); session$flushReact()
  R$looks <<- vapply(utils::tail(stack(), length(stack()) - n1), function(z) z$label, "")
  n2 <- length(stack())
  S(active_theme = ""); S(apply_theme = 1); session$flushReact(); R$no_scheme <<- length(stack()) - n2
  bad <- tempfile(fileext = ".json"); writeLines("this is not json {", bad)
  S(loadSettings = list(datapath = bad, name = "bad.json")); session$flushReact(); R$bad_file <<- length(stack()) - n2
  rv$float_pos <- list(); rv$note_pos <- list(); S(reset_label_positions = 1); session$flushReact(); R$no_labels <<- length(stack()) - n2
  rv$float_pos <- setNames(list(list(x = 0.5, y = 0.4)), v[1]); S(reset_label_positions = 2); session$flushReact()
  R$labels <<- list(added = length(stack()) - n2, cleared = length(rv$float_pos))
  S(undo_last_change = 3); session$flushReact(); R$labels_back <<- rv$float_pos[[v[1]]]
  good <- tempfile(fileext = ".json"); jsonlite::write_json(settings_json_list(), good, auto_unbox = TRUE, digits = NA)
  S(loadSettings = list(datapath = good, name = "good.json")); session$flushReact()
  R$good_file <<- list(added = length(stack()) - n2, label = stack()[[length(stack())]]$label)
  # a file with one value it cannot use is applied all the same (and says so): its entry stays
  dk <- settings_json_list(); dk$global_settings$line_thickness <- "not a number"; dk$global_settings$no_such_setting <- 1
  odd <- tempfile(fileext = ".json"); jsonlite::write_json(dk, odd, auto_unbox = TRUE, digits = NA); n3 <- length(stack())
  NOTES <<- character(0); LINKS <<- logical(0)
  S(loadSettings = list(datapath = odd, name = "odd.json")); session$flushReact()
  R$odd_file <<- list(added = length(stack()) - n3, status = rv$settings_status$type,
                      notes = NOTES, links = LINKS)

  # ---- ten are kept -----------------------------------------------------------
  undo_stack(list()); for (i in 1:14) undo_keep(paste("change", i))     # (kept directly: fourteen looks would redraw the app fourteen times)
  R$cap <<- length(stack()); R$cap_labels <<- c(stack()[[1]]$label, stack()[[10]]$label)
  # the saved settings do not carry the Undo buttons
  R$saved_names <<- names(settings_json_list()$global_settings)
  # nothing to undo: no error, nothing changes
  NOTES <<- character(0); undo_apply(); R$cap_after_one <<- length(stack())
  R$undo_quiet <<- list(notes = NOTES, status = rv$settings_status$type, details = rv$settings_status$details %||% "")
  undo_stack(list()); session$flushReact()
  R$empty <<- tryCatch({ undo_apply(); "ok" }, error = function(e) conditionMessage(e))
  R$ui_empty <<- is.null(tryCatch(output$undo_ui, error = function(e) NULL)) || !grepl("undo_last_change", paste(unlist(tryCatch(output$undo_ui, error = function(e) "")), collapse = " "), fixed = TRUE)

  # ---- PowerPoint: the legend key slide --------------------------------------
  if (requireNamespace("officer", quietly = TRUE) && requireNamespace("rvg", quietly = TRUE)) {
    deck <- function() { pp <- output$downloadPPTX; prs <- officer::read_pptx(pp); n <- length(prs)
      ks <- officer::slide_summary(prs, n)
      # every top-level shape's place from the slide's own XML, in inches (the summary gives none for the key's group)
      sx <- prs$slide$get_slide(n)$get()
      xf <- xml2::xml_find_all(sx, "//*[local-name()='spTree']/*/*/*[local-name()='xfrm'] | //*[local-name()='spTree']/*/*[local-name()='xfrm']")
      num <- function(nodes, a) as.numeric(xml2::xml_attr(nodes, a)) / 914400
      shp <- data.frame(x = num(xml2::xml_find_first(xf, "./*[local-name()='off']"), "x"), y = num(xml2::xml_find_first(xf, "./*[local-name()='off']"), "y"),
                        w = num(xml2::xml_find_first(xf, "./*[local-name()='ext']"), "cx"), h = num(xml2::xml_find_first(xf, "./*[local-name()='ext']"), "cy"))
      shp <- shp[!(shp$w == 0 & shp$h == 0), , drop = FALSE]   # the slide's own shape tree has an empty frame of its own
      list(n = n, text = ks$text, rows = nrow(ks), shapes = shp, size = officer::slide_size(prs)) }
    S(facet_by_group = FALSE, notes_pptx_slide = FALSE, legend_position = "right"); session$flushReact(); R$deck_plain <<- deck()
    S(legend_position = "none"); session$flushReact(); R$deck_none <<- deck()
    S(legend_position = "inside-auto", facet_by_group = TRUE, facet_source = "each"); session$flushReact(); R$deck_panels <<- deck()
    R$names <<- vapply(v, dname, ""); R$legend_text <<- figure_legend_string()
  }
  # ---- new data: the kept settings named the old data's samples and go --------
  S(apply_style_band = 99); session$flushReact(); n_before <- length(stack())
  ingest_data(env$make_demo_data("lysis"), "Demo two"); session$flushReact()
  R$new_data <<- c(before = n_before, after = length(stack()))
}))

d0 <- R$after_reset$doc
check("nothing is kept before a one-click change is made", identical(R$stack0, 0L))
check("Clear & Reset keeps the settings as they were, labelled, before it clears them",
      identical(R$after_reset$n, 1L) && identical(R$after_reset$label, "Clear & Reset") && all(R$after_reset$cleared == 0L))
check("the kept settings hold the panel's own title and legend place, the picked colour, the dragged label and the title",
      identical(d0$panel_settings[[1]]$title, "No phage") && identical(d0$panel_settings[[1]]$legend, "inside-custom") &&
        isTRUE(all.equal(c(d0$panel_settings[[1]]$legend_x, d0$panel_settings[[1]]$legend_y), c(0.6, 0.3))) &&
        any(vapply(d0$sample_aesthetics, function(z) identical(toupper(z$color %||% ""), "#CC0066"), NA)) &&
        length(d0$label_positions$samples) == 1L && identical(d0$global_settings$plot_title, "Demo run"))
check("Undo takes the entry off and says what was undone",
      identical(R$after_undo$n, 0L) && grepl("Undone: Clear & Reset", R$after_undo$status, fixed = TRUE))
# (the picked colour comes back as the sample's own colour: the reader hands it to the sample's colour boxes)
check("Undo brings back the per-panel settings, the picked colour and the dragged label",
      identical(R$after_undo$cfg$title, "No phage") && identical(R$after_undo$cfg$legend, "inside-custom") &&
        identical(toupper(R$after_undo$qe %||% ""), "#CC0066") && isTRUE(all.equal(unname(unlist(R$after_undo$float)), c(0.4, 0.5))))
check("the restored panel settings are the ones used although the boxes left the page holding the blanks Reset gave them",
      identical(R$blank_after_reset, "") && identical(R$after_undo$title, "No phage") && identical(R$after_undo$legend, "inside-custom"))
check("a box the user blanks is a blank title (a box on the page wins, as before)", identical(R$blank_box_wins, ""))
check("a settings file read while that box is off the page wins over the box's old value",
      identical(R$store_wins, c("From the file", "top")))
check("the box reporting the value it was given keeps the title, and the box counts again from then on",
      isTRUE(R$marked_before_echo) && identical(R$echo$title, "From the file") && identical(R$echo$marked, FALSE))
check("what is typed in the box afterwards counts again, also back to the value it held when the file was read",
      identical(R$typed, "Typed") && identical(R$typed_blank, ""))
check("Clear & Reset is not undone by a box left over from before, and Undo brings that title back",
      identical(R$reset_clears_box, "") && identical(R$undo_reset_box, "Left over"))
check("picked panels: the file's names and samples win over the boxes' old values",
      identical(R$pick_store$n1, "High") && identical(sort(R$pick_store$s1), sort(R$v[2:3])) &&
        identical(R$pick_store$n2, "Other") && identical(R$pick_store$s2, R$v[1]) &&
        identical(sort(unlist(R$pick_doc[[1]]$samples)), sort(R$v[1:2])))
check("picked panels: changing one box of a pair makes the pair count again", identical(R$pick_typed$n1, "High") && identical(R$pick_typed$s1, R$v[3]))
check("a palette pick keeps one entry that names the palette the menu showed before",
      identical(R$palette$added, 1L) && identical(R$palette$label, "Colour palette") && identical(R$palette$kept, "colorblind"))
check("the same when the page reports the pick before the menu's new value", identical(R$palette2, "viridis"))
check("a box that reports another value and then the one it held again is the user's value, not the file's", identical(R$eager, "Held"))
check("a palette pick recolours a sample that is not selected, and Undo gives it its colour and name back",
      !identical(R$unsel_after_pick, "#112233") && identical(R$unsel_after_undo$qe, "#112233") && identical(R$unsel_after_undo$name, "Third, renamed"))
check("a colour picked inside a panel is cleared by a palette pick also while Panels is off, and Undo brings it back",
      identical(toupper(R$panel_colour_set), "#009E73") && identical(R$panel_colour_after_pick, "") && identical(toupper(R$unsel_after_undo$panel_colour), "#009E73"))
check("Undo of a look leaves the picked panels that are not shown now as they were",
      identical(R$dormant_picks$n1, "Kept one") && identical(sort(R$dormant_picks$s1), sort(R$v[1:2])) &&
        identical(R$dormant_picks$n2, "Kept two") && identical(R$dormant_picks$s2, R$v[3]))
check("and the settings of a panel that is not shown now", identical(R$dormant_title, "Each title"))
check("a group with nothing ticked is kept beside the settings (not written as an empty value), with night mode and the pre-slide style",
      "notes_caption_fields" %in% R$extras$empty && identical(R$extras$in_doc, FALSE) && isTRUE(R$extras$night) &&
        isTRUE(R$extras$slide_before) && isTRUE(R$extras$slide_now))
check("Undo of the slide look reads back cleanly and forgets the pre-slide style it had taken",
      identical(R$extras_undo$status, "ok") && isTRUE(R$extras_undo$slide))
check("the 16:9 look and the fit to the journal target each say what they did (their notice carries Undo)",
      any(grepl("16:9 slide look applied", R$silent_notes, fixed = TRUE)) && any(grepl("fitted to the journal target", R$silent_notes, fixed = TRUE)))
check("each one-click look and the journal preset keep one entry, in order",
      identical(unname(R$looks), c("Legacy look", "Band style", "PDF vector look", "Journal preset")))
check("applying no scheme, reading a broken settings file and resetting labels that were never dragged leave nothing to undo",
      identical(R$no_scheme, 0L) && identical(R$bad_file, 0L) && identical(R$no_labels, 0L))
check("resetting dragged labels can be undone", identical(R$labels$added, 1L) && identical(R$labels$cleared, 0L) &&
        isTRUE(all.equal(unname(unlist(R$labels_back)), c(0.5, 0.4))))
check("a settings file that was read keeps one entry", identical(R$good_file$added, 1L) && identical(R$good_file$label, "Load Settings"))
check("a settings file with a value it cannot use is applied, and keeps its entry", identical(R$odd_file$added, 1L) && identical(R$odd_file$status, "ok"))
check("Undo reads the kept settings back without a warning (blank number boxes are not reported as the wrong type)",
      identical(R$undo_quiet$status, "ok") && !any(grepl("wrong type|clamped", c(R$undo_quiet$notes, R$undo_quiet$details))))
check("that file shows ONE notice (the one that says what was ignored), and it carries the Undo link",
      length(R$odd_file$notes) == 1L && grepl("wrong type", R$odd_file$notes) && isTRUE(R$odd_file$links))
check("ten changes are kept, the oldest dropped, and Undo takes the newest",
      identical(R$cap, 10L) && identical(R$cap_labels, c("change 5", "change 14")) && identical(R$cap_after_one, 9L))
check("the Undo buttons are not written into a settings file", !any(c("undo_last_change", "undo_last_toast") %in% R$saved_names))
check("Undo with nothing kept does nothing and shows no button", identical(R$empty, "ok") && isTRUE(R$ui_empty))
check("loading new data empties the list (its entries named the old data's samples)", R$new_data[["before"]] >= 1L && identical(R$new_data[["after"]], 0L))

if (!is.null(R$deck_plain)) {
  key_slide <- function(d) any(grepl("Legend key", d$text, fixed = TRUE)) && d$rows >= 3L &&
    all(vapply(R$names, function(s) any(grepl(s, d$text, fixed = TRUE)), NA))
  check("PowerPoint: a slide after the figure has the heading, the key and the legend text naming every sample",
        identical(R$deck_plain$n, length(R$names) + 2L) && key_slide(R$deck_plain))
  check("PowerPoint: the legend text on the slide is the figure's legend text starter",
        any(vapply(R$deck_panels$text, function(z) identical(z, R$legend_text), NA)))
  check("PowerPoint: a figure with its legend off still gets the key slide", key_slide(R$deck_none))
  check("PowerPoint: Panels mode gets the key slide too", key_slide(R$deck_panels))
  on_slide <- function(d) { b <- d$shapes; sz <- d$size
    nrow(b) >= 3L && !anyNA(b) && all(b$w > 0 & b$h > 0 & b$x >= 0 & b$y >= 0 & b$x + b$w <= sz$width + 1e-6 & b$y + b$h <= sz$height + 1e-6) }
  check("PowerPoint: the heading, the key and the text each have their place on the slide (with a legend, without, in Panels mode)",
        on_slide(R$deck_plain) && on_slide(R$deck_none) && on_slide(R$deck_panels))
  check("PowerPoint: the key and the text do not overlap", {
    b <- R$deck_panels$shapes; b <- b[order(b$y, b$x), ]; k <- b[2, ]; tx <- b[3, ]   # after the heading: the key, then the text (beside or under it)
    k$x + k$w <= tx$x + 1e-6 || k$y + k$h <= tx$y + 1e-6 || tx$x + tx$w <= k$x + 1e-6 })
} else for (i in 1:6) skipit("PowerPoint key slide (officer / rvg not installed)")

cat(sprintf("\nSummary: %d passed, %d failed, %d skipped\n", pass, fail, skipped))
if (fail > 0L) quit(status = 1L)
