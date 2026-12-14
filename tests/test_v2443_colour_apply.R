# ============================================================================
# v2.44.3: a colour scheme or a palette applied to a figure whose samples already have colours.
#   - "Use on these samples" / Apply: colours picked inside a panel ("A legend in each panel") follow the scheme too;
#     the panel's own marker, line and name stay; the automatic apply when a file is loaded keeps them
#   - a palette PICKED in Color Palettes (kc_palette_pick, sent by the page only for the user's own pick) gives every
#     sample its colours in order, replacing a scheme's colours, colours picked by hand and inside a panel; a palette set
#     by a file / reset (color_palette alone) changes only samples without colours of their own, as before
#   - picked palette -> saved to a scheme -> applied gives the palette's colours (it used to save, and give, black)
# Run from the repository root:  Rscript tests/test_v2443_colour_apply.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v2443_colour_apply.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
th_dir <- file.path(tempdir(), paste0("kc_schemes_2443_", Sys.getpid())); unlink(th_dir, recursive = TRUE)
options(killcurve.themes_dir = th_dir)
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
src <- paste(readLines("Lysis_Curve_App_v28.R", warn = FALSE), collapse = "\n")
check("APP_VERSION is 2.44.3 or later", package_version(env$APP_VERSION) >= "2.44.3")

r <- new.env()
suppressWarnings(testServer(app, {
  S <- session$setInputs
  ingest_data(env$make_demo_data("moi_series"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; r$v <- v; S(selected_samples = v[1:3])
  S(facet_by_group = TRUE, facet_source = "pick", facet_legends = "each", facet_n_panels = 2,
    panelpick_1_name = "Panel 1", panelpick_1_samples = v[1:2], panelpick_2_name = "Panel 2", panelpick_2_samples = v[c(1, 3)])
  edit <- function(g, x, f, val, n) S(kc_panel_sample_edit = list(panel = g, sample = x, field = f, value = val, n = n))
  edit("Panel 2", v[3], "color", "#e69f00", 1); edit("Panel 2", v[1], "color", "#00ff00", 2); edit("Panel 2", v[3], "line", "dashed", 3)
  r$before <- panel_sample_styles()

  # --- a scheme applied with the button ---
  env$theme_write("Paper", setNames(lapply(c("#111111", "#CC79A7", "#0072B2"), function(cc) list(color = cc)), v[1:3]),
                  palette = c("#111111", "#CC79A7", "#0072B2"))
  S(active_theme = "Paper"); S(qe_scheme_apply = 1)
  r$after <- panel_sample_styles(); r$msg <- scheme_applied_message("Paper", 3L)
  r$store_after <- rv$panel_cfg

  # --- the automatic apply when a file is loaded keeps colours picked inside a panel ---
  edit("Panel 2", v[3], "color", "#e69f00", 4)
  S(theme_autoapply = TRUE); theme_autoapply_on_load()
  r$auto <- panel_sample_styles(); r$auto_msg <- scheme_applied_message("Paper", 3L)

  # --- a palette set by a file / reset (no pick from the page): samples with colours keep them, as before ---
  S(color_palette = "plasma")
  r$set_only <- resolve_aesthetics(v[1:3])$colors

  # --- a palette picked in the menu ---
  S(kc_palette_pick = list(value = "viridis", n = 1))
  r$vir <- grDevices::rgb(t(grDevices::col2rgb(env$get_palette_colors("viridis", length(v)))), maxColorValue = 255)
  r$picked <- panel_sample_styles(); r$picked_fig <- resolve_aesthetics(v[1:3])$colors
  # junk and "custom" picks do nothing
  S(kc_palette_pick = list(value = "custom", n = 2)); S(kc_palette_pick = list(value = "../x", n = 3)); S(kc_palette_pick = "nope")
  r$after_junk <- resolve_aesthetics(v[1:3])$colors

  # --- the reported case: samples drawn black, a palette picked, saved to a scheme, applied ---
  apply_sample_aes(setNames(lapply(v, function(x) list(color = "#000000")), v), v, via_qe = TRUE); session$flushReact()
  r$black <- resolve_aesthetics(v[1:3])$colors
  S(kc_palette_pick = list(value = "viridis", n = 4))
  S(theme_name = "Paper two"); S(save_theme = 1)
  r$saved <- env$theme_read("Paper_two")
  apply_sample_aes(setNames(lapply(v, function(x) list(color = "#000000")), v), v, via_qe = TRUE); session$flushReact()
  S(active_theme = "Paper_two"); S(apply_theme = 1)
  r$reapplied <- resolve_aesthetics(v[1:3])$colors
}))

v <- r$v
cat("\n--- a scheme applied with the button ---\n")
check("before: the panel's own colours are drawn in Panel 2", identical(r$before[["Panel 2"]][[v[1]]]$col, "#00FF00") && identical(r$before[["Panel 2"]][[v[3]]]$col, "#E69F00"))
check("after: every panel draws the scheme's colours", identical(r$after[["Panel 2"]][[v[1]]]$col, "#111111") && identical(r$after[["Panel 2"]][[v[3]]]$col, "#0072B2") &&
      identical(r$after[["Panel 1"]][[v[2]]]$col, "#CC79A7"))
check("the panel's own line type stays", identical(r$after[["Panel 2"]][[v[3]]]$lt, "dashed") && isTRUE(r$after[["Panel 2"]][[v[3]]]$own))
check("the stored panel colours are gone (the line is kept)", is.null(r$store_after[["Panel 2"]]$samples[[v[3]]]$color) &&
      identical(r$store_after[["Panel 2"]]$samples[[v[3]]]$line, "dashed") && is.null(r$store_after[["Panel 2"]]$samples[[v[1]]]))
check("the message says the panel colours follow the scheme", grepl("2 colours picked inside a panel now follow the scheme", r$msg, fixed = TRUE))
check("the automatic apply on loading a file keeps a colour picked inside a panel (and says nothing about panels)",
      identical(r$auto[["Panel 2"]][[v[3]]]$col, "#E69F00") && !grepl("inside a panel", r$auto_msg, fixed = TRUE))

cat("\n--- palettes ---\n")
check("a palette set without a pick (a file, a reset) leaves samples with colours of their own as they were",
      identical(unname(r$set_only), c("#111111", "#CC79A7", "#0072B2")))
check("a picked palette gives every sample its colours in order, in every panel (a panel's own colour too)",
      identical(unname(toupper(r$picked_fig)), toupper(r$vir[1:3])) &&
      identical(r$picked[["Panel 2"]][[v[3]]]$col, toupper(r$vir[3])) && identical(r$picked[["Panel 2"]][[v[1]]]$col, toupper(r$vir[1])))
check("the panel's own line type stays after a picked palette", identical(r$picked[["Panel 2"]][[v[3]]]$lt, "dashed"))
check("a 'custom', unknown or malformed pick changes nothing", identical(r$after_junk, r$picked_fig))

cat("\n--- the reported case: black samples, palette, scheme ---\n")
check("the samples start black", all(toupper(r$black) == "#000000"))
check("a palette picked, then saved to a scheme: the scheme holds the palette's colours for the samples (not black)",
      identical(toupper(unname(vapply(r$saved$sample_aesthetics[v[1:3]], function(a) a$color, ""))), toupper(r$vir[1:3])))
check("applying that scheme to black samples gives the palette's colours", identical(toupper(unname(r$reapplied)), toupper(r$vir[1:3])))

cat("\n--- the page ---\n")
check("the page reports only a palette the user picks (kc_palette_pick after a click or key in the menu)",
      grepl("closest('.kc-pal-pick')", src, fixed = TRUE) && grepl("Shiny.setInputValue('kc_palette_pick'", src, fixed = TRUE) &&
      grepl("panel-section kc-pal-pick", src, fixed = TRUE))
check("the note under the palette menu no longer says the menu loses to a scheme", !grepl("which win over this menu", src, fixed = TRUE))

unlink(th_dir, recursive = TRUE)
cat(sprintf("\n============ SUMMARY: %d passed / %d failed / 0 skipped ============\n", pass, fail))
if (fail > 0L) quit(status = 1)
