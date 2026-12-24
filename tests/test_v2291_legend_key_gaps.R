# ============================================================================
# v2.29.1: the legend-key gaps left by the 2026-11-25 audit.
#   gap 1  a figure that names its samples on the axis can carry its key (its own switch, off by default)
#   gap 7  a wrapped legend and its standalone key are laid out alike
#   gap 8  no glyph in the key that the figure does not draw (lines hidden; a panel's own hide settings)
#   gap 9  colour words: one distinct wording per distinct colour; greys are grey, pale blues are blue
#   and    a key for the Q-Q and residual figures; the key in the HTML / PDF report when the figure carries none
# Run from the repository root:  Rscript tests/test_v2291_legend_key_gaps.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v2291_legend_key_gaps.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
options(killcurve.themes_dir = file.path(tempdir(), paste0("kc_kg_", Sys.getpid())))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
check("APP_VERSION is 2.29.1 or later", package_version(env$APP_VERSION) >= "2.29.1")
check("the axis-figure switch is appended to APP_DEFAULTS, off", { nm <- names(env$APP_DEFAULTS); all(nm[-seq_len(match("analysis_key_on_axis_figure", nm))] %in% c("auc_common_window", "tcmp_metrics", "tcmp_method", "tcmp_adjust_across", "lysis_min_drop_pct", "tcmp_censor", "auc_extend_last", "event_marks", "legend_background", "float_with_key", "legend_ncol", "figure_background")) } && identical(env$APP_DEFAULTS$analysis_key_on_axis_figure, FALSE))

cat("\n--- gap 9: colour words ---\n")
cw <- env$colour_words; w1 <- env$colour_word
check("the words of the standard palettes are unchanged",
      identical(w1(c("#000000", "#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7")), c("black", "orange", "blue", "teal", "yellow", "blue", "orange", "pink")) &&
        identical(w1(c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00", "#A65628", "#F781BF", "#999999")), c("red", "blue", "green", "purple", "orange", "brown", "pink", "grey")) &&
        identical(w1(c("#800080", "#800000", "#808080", "#999933", "#222255", "#FF00FF", "#117733", "#A6761D", "#CC0066")), c("purple", "maroon", "grey", "olive", "navy", "magenta", "green", "brown", "crimson")))
check("a grey is grey whatever its lightness (it read 'pink' and 'white'); only near-black is black, near-white white",
      identical(w1(c("#BBBBBB", "#CACACA", "#D9D9D9", "#5F5F5F", "#262626", "#FAFAFA")), c("grey", "grey", "grey", "grey", "black", "white")))
check("a pale or dull blue is blue (it read 'white', 'pink', 'grey')", identical(w1(c("#C6DBEF", "#A6BED9", "#86A2C3", "#6785AD", "#ABCDEF", "#8DA0CB")), rep("blue", 6)))
gp <- toupper(env$get_palette_colors("gray", 6)); bp <- toupper(env$get_palette_colors("blues", 6))
check("the app's Grayscale and Blues palettes: every colour its own wording, none of them pink or white",
      !anyDuplicated(cw(gp)) && !anyDuplicated(cw(bp)) && !any(grepl("pink|white", c(cw(gp), cw(bp)))))
check("two = dark / light; three = dark, plain, light (as before)", identical(cw(c("#0072B2", "#56B4E9")), c("dark blue", "light blue")) && identical(cw(c("#0072B2", "#377EB8", "#56B4E9")), c("dark blue", "blue", "light blue")))
four <- cw(c("#08306B", "#1F78B4", "#377EB8", "#56B4E9", "#C6DBEF"))
check("four and five of one word are told apart (medium-dark / medium-light; very dark ... very light)",
      identical(cw(c("#1F78B4", "#377EB8", "#56B4E9", "#C6DBEF")), c("dark blue", "medium-dark blue", "medium-light blue", "light blue")) && !anyDuplicated(four))
six <- cw(toupper(env$get_palette_colors("gray", 9)))
check("six or more of one word carry their hex code, so no two different colours share a wording", !anyDuplicated(six) && all(grepl("^grey #[0-9A-F]{6}$", six[-1])))
check("the same colour opaque and translucent: the plain word and 'faded'", identical(cw(c("#000000", "#00000080")), c("black", "faded black")))
check("identical colours keep identical words; NA stays NA", identical(cw(c("#0072B2", "#0072B2", NA, "#E69F00")), c("blue", "blue", NA, "orange")))

mkd <- function(lst, t, sd = 0.03, seed = 2) { set.seed(seed); cols <- list(Time = t); nm <- character(0)
  for (n in names(lst)) for (r in 1:3) { cols[[length(cols) + 1]] <- round(lst[[n]] * exp(rnorm(length(t), 0, sd)), 5); nm <- c(nm, n) }
  d <- as.data.frame(cols); names(d) <- c("Time", nm); d }
t7 <- seq(0, 180, 15); grow <- function(t) 0.05 * exp(0.025 * t) / (1 + 0.05 * exp(0.025 * t) / 1.5); lyse <- function(t, t0) grow(pmin(t, t0)) * ifelse(t > t0, exp(-0.06 * (t - t0)), 1)
d4 <- mkd(list(Host = grow(t7), `Host + phage A` = lyse(t7, 90), `Host + phage B` = lyse(t7, 120), Mutant = grow(t7) * 0.8), t7)
d12 <- mkd(setNames(lapply(1:12, function(i) grow(t7) * (1 - i / 30)), sprintf("Host with phage number %02d", 1:12)), t7)   # names long enough that the legend must be re-wrapped
klabs <- function(k) if (is.null(k)) character(0) else env$legend_key_labels(k)
pdf_pages <- function(f) {   # the number of pages: "/Type /Page" objects in the file (NA when the writer hides them in compressed streams)
  x <- tryCatch(suppressWarnings(rawToChar(readBin(f, "raw", file.size(f)), multiple = FALSE)), error = function(e) NA_character_)
  if (is.na(x)) x <- tryCatch(paste(suppressWarnings(readLines(f, warn = FALSE, skipNul = TRUE, encoding = "latin1")), collapse = "\n"), error = function(e) "")
  n <- lengths(regmatches(x, gregexpr("/Type[[:space:]]*/Page([^s]|$)", x, useBytes = TRUE))); if (n > 0L) n else NA_integer_ }
key_bytes <- function(k) { f <- tempfile(fileext = ".svg"); env$write_legend_key(k, f, "svg"); readLines(f, warn = FALSE) }
fig_legend <- function(p) {   # the labels of the legend ON the figure, in reading order (inside or outside); character(0) for none
  g <- env$kc_with_scratch_device(function() ggplot2::ggplotGrob(p)); i <- which(grepl("guide-box", g$layout$name, fixed = TRUE) & !vapply(g$grobs, inherits, NA, "zeroGrob"))
  unlist(lapply(g$grobs[i], env$legend_key_labels)) }

cat("\n--- gap 8: no glyph in the key that the figure does not draw ---\n")
G <- new.env()
testServer(app, {
  S <- session$setInputs
  ingest_data(d4, "d.csv"); do.call(S, env$APP_DEFAULTS); S(selected_samples = rv$od_vars, export_format = "svg")
  eb <- function(p) Filter(function(l) inherits(l$geom, "GeomErrorbar") && !inherits(l$geom, "GeomKcCapPastMarker"), p$layers)[[1]]
  G$default <- eb(generate_plot())$show.legend
  S(hide_lines = TRUE); p <- generate_plot(); G$hidden <- eb(p)$show.legend
  f <- tempfile(fileext = ".svg"); env$write_legend_key(legend_key_for(p), f, "svg"); s <- paste(readLines(f, warn = FALSE), collapse = " ")
  G$key_circles <- lengths(regmatches(s, gregexpr("<circle", s))); G$key_polys <- lengths(regmatches(s, gregexpr("<polygon", s)))
  S(show_points = FALSE); l0 <- eb(generate_plot()); G$bars_only <- list(leg = l0$show.legend, glyph = !is.null(l0$constructor) || TRUE)
  f2 <- tempfile(fileext = ".svg"); env$write_legend_key(legend_key_for(generate_plot()), f2, "svg"); G$bars_only_key <- sum(grepl("<circle", readLines(f2, warn = FALSE)))
  S(show_points = TRUE, hide_lines = FALSE)
  # one panel hides its lines, another its points
  S(group_Host = "one", group_Host___phage_A = "one", group_Host___phage_B = "two", group_Mutant = "two", facet_by_group = TRUE, facet_source = "group", panel_style_match = "own"); session$flushReact()
  base <- generate_plot(); ebl <- eb(base)
  q <- env$apply_panel_cfg(base, list(hide_lines = TRUE)); G$panel_bar_leg <- eb(q)$show.legend; G$shared_untouched <- !isFALSE(ebl$show.legend)
  G$plain_key <- klabs(main_legend_key())
  rv$panel_cfg <- list(two = list(hide_points = TRUE)); session$flushReact()
  G$stacked_key <- klabs(main_legend_key())
  rv$panel_cfg <- list(); S(facet_by_group = FALSE)
})
# v2.40.0: with the lines drawn the bars' key line sat under the sample's line and filled a dashed line's gaps; the
# sample's line is the key, so the bars give no glyph there either
check("lines shown: the error bars add no glyph of their own (the sample's line is the key)", isFALSE(G$default))
check("lines hidden with markers drawn: the error bars give no glyph (no disc under each marker in the key)", identical(G$hidden, FALSE) && G$key_circles == 1L && G$key_polys == 3L)
check("bars alone (no markers, no lines): the key still has a glyph for each sample", !isFALSE(G$bars_only$leg) && G$bars_only_key == 4L)
check("a panel that hides its lines: that panel's bars give no line glyph (as in the figure, v2.40.0)", identical(G$panel_bar_leg, FALSE) && identical(G$shared_untouched, FALSE))
check("a panel that hides its points: the key is the panels' own keys, each under its panel", !any(G$plain_key %in% c("one", "two")) && all(c("one", "two") %in% G$stacked_key))

cat("\n--- gap 7: a wrapped legend and its key ---\n")
W <- new.env()
testServer(app, {
  S <- session$setInputs
  ingest_data(d12, "d12.csv"); do.call(S, env$APP_DEFAULTS); S(selected_samples = rv$od_vars, export_format = "svg", legend_position = "bottom")
  p <- generate_plot(); d <- panel_dims_mm("main"); g <- env$fixed_panel_grob(p, d[1], d[2])
  W$wrap <- attr(g, "kc_legend_wrap")
  i <- which(grepl("guide-box", g$layout$name, fixed = TRUE) & !vapply(g$grobs, inherits, NA, "zeroGrob")); W$on_fig <- unlist(lapply(g$grobs[i], env$legend_key_labels))
  W$key <- klabs(main_legend_key()); W$old <- klabs(legend_key_for(p))
  S(legend_position = "right"); p2 <- generate_plot(); W$right_same <- identical(klabs(main_legend_key()), klabs(legend_key_for(p2)))
  S(legend_position = "bottom", panel_size_mode = "fit"); p3 <- generate_plot(); W$fit_same <- identical(klabs(main_legend_key()), klabs(legend_key_for(p3)))
})
check("12 samples at the bottom: the fixed figure wraps its legend into rows", is.list(W$wrap) && isTRUE(W$wrap$row) && W$wrap$k >= 2L)
check("the key reads the same way as the legend on the figure (it used to read by column)", length(W$key) == 12L && identical(W$key, W$on_fig) && !identical(W$old, W$on_fig))
check("a legend that is not wrapped, and a figure drawn at a typed size, keep ggplot's own layout in figure and key", isTRUE(W$right_same) && isTRUE(W$fit_same))

cat("\n--- gap 1: the key on a figure that names its samples on the axis ---\n")
A <- new.env()
testServer(app, {
  S <- session$setInputs
  ingest_data(d4, "d.csv"); do.call(S, env$APP_DEFAULTS); S(selected_samples = rv$od_vars, export_format = "svg", metrics_ref_sample = "Host"); session$flushReact()
  for (ty in env$AXIS_NAMED_FIGURES) {
    S(analysis_type = ty, analysis_key_on_axis_figure = FALSE); p0 <- generate_analysis_plot(ty)
    if (is_placeholder_plot(p0)) { A[[ty]] <- list(ph = TRUE); next }   # v2.48.0: the dose-response needs an MOI in the names (tests/test_v248_improvements.R checks its key)
    S(analysis_key_on_axis_figure = TRUE); p1 <- generate_analysis_plot(ty)
    A[[ty]] <- list(off_fig = fig_legend(p0), on_fig = fig_legend(p1), key_off = klabs(legend_key_for(p0)), key_on = klabs(legend_key_for(p1)),
                    bytes_same = identical(key_bytes(legend_key_for(p0)), key_bytes(legend_key_for(p1))),
                    size_off = size_from_grob(fixed_figure(p0, ty), ty), ph = is_placeholder_plot(p0))
  }
  S(analysis_key_on_axis_figure = FALSE, analysis_key_on_figure = FALSE)
  A$plain_off <- list(ms = fig_legend(generate_analysis_plot("metric_summary")), gr = fig_legend(generate_analysis_plot("growth_rate")))
  S(analysis_key_on_axis_figure = TRUE); A$axis_on_plain_off <- fig_legend(generate_analysis_plot("metric_summary"))
  A$saved <- settings_json_list()$global_settings$analysis_key_on_axis_figure
  S(analysis_key_on_figure = TRUE, compose_panels = c("main", "metric_summary")); A$compose <- klabs(compose_legend_key())
})
rt <- htmltools::renderTags(env$ui); h <- paste(rt$head, rt$html)
check("with these names (no MOI) only the dose-response has nothing to draw", identical(names(Filter(function(a) isTRUE(a$ph), mget(env$AXIS_NAMED_FIGURES, envir = A))), "dose_response"))
for (ty in setdiff(env$AXIS_NAMED_FIGURES, "dose_response")) { a <- A[[ty]]
  check(paste0(ty, ": off (the default) the figure carries no key; on, it carries the key; the downloaded key is the same either way, entry for entry and byte for byte"),
        !isTRUE(a$ph) && length(a$off_fig) == 0L && length(a$on_fig) >= 2L && identical(a$key_off, a$on_fig) && identical(a$key_on, a$on_fig) && isTRUE(a$bytes_same)) }
check("the tab's switch for the other figures does not put a key on, or take it off, an axis-named figure",
      length(A$plain_off$ms) == 0L && length(A$plain_off$gr) == 0L && length(A$axis_on_plain_off) >= 2L)
check("the switch is saved with the settings, and the page shows one switch at a time", identical(A$saved, TRUE) && grepl("id=\"analysis_key_on_axis_figure\"", h, fixed = TRUE) &&
        grepl("indexOf(input.analysis_type) !== -1", h, fixed = TRUE))
check("Compose: the metric summary's panel has its key in the composed key", sum(A$compose == "Host + phage A") == 2L)

cat("\n--- a key for the Q-Q and residual figures; the key in reports ---\n")
check("the Q-Q and residual figures have a key button and a text starter", all(vapply(c("downloadQQLegendKey", "s22_qq_legend_text", "downloadFitResidLegendKey", "fit_resid_legend_text"),
                                                                                    function(i) grepl(paste0("id=\"", i, "\""), h, fixed = TRUE), NA)))
R <- new.env()
testServer(app, {
  S <- session$setInputs
  ingest_data(d4, "d.csv"); do.call(S, env$APP_DEFAULTS); S(selected_samples = rv$od_vars, export_format = "svg", report_title = "", report_author = "", report_notes = "")
  m1 <- report_meta(); R$on_fig <- c(is.null(m1$key), is.null(m1$key_b64)); R$html_on <- grepl("<h3>Legend key</h3>", html_report_string(m1), fixed = TRUE)
  S(legend_position = "none"); m2 <- report_meta(); R$off_fig <- c(inherits(m2$key, "gtable"), is.character(m2$key_b64) && nchar(m2$key_b64) > 200)
  R$html_off <- grepl("<h3>Legend key</h3><img alt='Legend key", html_report_string(m2), fixed = TRUE)
  f <- tempfile(fileext = ".pdf"); R$pdf <- tryCatch({ pdf_report_file(f, m2); file.exists(f) && file.size(f) > 1000 }, error = function(e) conditionMessage(e))
  f1 <- tempfile(fileext = ".pdf"); S(legend_position = "right"); pdf_report_file(f1, m1); R$pdf_pages <- c(pdf_pages(f1), pdf_pages(f))
})
check("legend on the figure: the report adds no key (the figure shows it)", all(R$on_fig) && !isTRUE(R$html_on))
check("no legend on the figure: the HTML report shows the legend key under the legend text", all(R$off_fig) && isTRUE(R$html_off))
check("and the PDF report is written, with one more page for the key", isTRUE(R$pdf) && (anyNA(R$pdf_pages) || R$pdf_pages[2] == R$pdf_pages[1] + 1L))

cat("\n", pass, "passed,", fail, "failed\n")
if (fail > 0) quit(status = 1)
