# ============================================================================
# v2.52.0: the AUC figure and the metric summary in panels fitted to a journal column, with long sample names
#   - slanted names: the names of an inner panel run under the panel on its left, only the first column has room for them;
#     the figure is exactly as wide as the column, no name is cut or covered, the panels keep 60 % or more of their size
#     (or what the slanted names need to stand clear of one another)
#   - names that need more than that: the figure is wider than the column and a notice says so, with both widths; it is not
#     given for lysis curves, whose axis has no names
#   - the names are laid out for the size the column gives the panels: on two lines or slanted, never on one another; names on the
#     left of narrow panels are slanted instead; a figure's own tick text size counts
#   - a single name under a panel: on two lines as wide as the panel, or slanted and whole
#   - a key under each panel that its cell holds in more rows takes no room from the panels
# Synthetic data only.
# Run from the repository root:  Rscript tests/test_v252_fitted_panels.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v252_fitted_panels.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
options(killcurve.themes_dir = file.path(tempdir(), paste0("kc_fp_", Sys.getpid())))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
check("APP_VERSION is 2.52.0 or later", package_version(env$APP_VERSION) >= "2.52.0")
`%||%` <- function(a, b) if (is.null(a)) b else a
said <- character(0); env$showNotification <- function(ui, ...) { said <<- c(said, paste(as.character(ui), collapse = " ")); invisible(NULL) }
# only the server's own functions are used here, so the page's outputs are not drawn (they were most of the running time)
for (f in c("renderPlot", "renderImage", "renderUI", "renderTable", "renderText", "renderPrint")) assign(f, function(...) shiny::renderText(""), envir = env)

# eight samples, three replicates each: growth, with lysis at `lys` minutes (NA = none)
synth <- function(nms, lys = c(NA, 60, 75, NA, NA, 90, 60, NA)) {
  set.seed(7); t <- seq(0, 240, by = 15); grow <- function(t) 1.4 / (1 + ((1.4 - 0.05) / 0.05) * exp(-0.028 * t))
  m <- do.call(cbind, lapply(seq_along(nms), function(i) replicate(3, {
    y <- if (is.na(lys[i])) grow(t) else ifelse(t < lys[i], grow(t), pmax(grow(lys[i]) * exp(-0.06 * (t - lys[i])), 0.02))
    pmax(y * (1 + rnorm(length(y), 0, 0.04)), 0.01) })))
  colnames(m) <- rep(nms, each = 3); cbind(data.frame(Time = t, check.names = FALSE), as.data.frame(m, check.names = FALSE))
}
FULL <- c("Wild type strain grown without virus in broth", "Virus Alpha added at ten per cell in fresh broth", "Virus Beta added at one per ten in fresh broth", "Wild type strain with saline only in fresh broth",
          "Sham treatment with boiled extract of phage in broth", "Virus Gamma added at ten per cell in fresh broth", "Virus Delta added at one per ten in fresh broth", "Sham treatment with sterile broth only in water")
NAMES <- function(len) paste0(substr(FULL, 1, len - 2), sprintf("%02d", 1:8))      # eight names of exactly `len` characters

# ── what a figure shows, read from the drawn figure ─────────────────────────────────────────────────────────────────
shot <- function(g, pad = 0) { sz <- attr(g, "size_mm"); cap <- ragg::agg_capture(width = sz[1] + 2 * pad, height = sz[2], units = "mm", res = 150, background = "white"); on.exit(grDevices::dev.off())
  grid::grid.newpage(); grid::pushViewport(grid::viewport(width = grid::unit(sz[1], "mm"), height = grid::unit(sz[2], "mm"), clip = "off")); grid::grid.draw(g); m <- cap(); d <- dim(m)
  matrix(255 - colMeans(grDevices::col2rgb(m)), d[1]) }                            # 0 = white
edge_ink <- function(g) { m <- shot(g); c(left = any(m[, 1:2] > 2), right = any(m[, ncol(m) - 0:1] > 2)) }      # a name or a legend that is cut off
all_ink <- function(g) sum(shot(g, pad = 12)) / 255                               # everything drawn, whatever of it lies past the figure
# the texts of a figure as drawn (svg): how many are slanted, and do two horizontal ones on one line lie over each other?
svg_of <- function(g) { sz <- attr(g, "size_mm"); f <- tempfile(fileext = ".svg"); svglite::svglite(f, width = sz[1] / 25.4, height = sz[2] / 25.4); grid::grid.newpage(); grid::grid.draw(g); grDevices::dev.off()
  paste(readLines(f, warn = FALSE), collapse = "\n") }
# slanted names: the smallest distance between the lines of two neighbours, in heights of a letter (from 0.95 on they stand clear)
slant_gap <- function(tx) { m <- regmatches(tx, gregexpr("<text transform='translate\\([0-9.]+,[0-9.]+\\) rotate\\(-45[^>]*font-size: [0-9.]+px", tx))[[1]]; if (length(m) < 2L) return(NA_real_)
  x <- sort(unique(round(as.numeric(sub(".*translate\\(([0-9.]+),.*", "\\1", m)), 1))); if (length(x) < 2L) NA_real_ else min(diff(x)) * sin(pi / 4) / as.numeric(sub(".*font-size: ([0-9.]+)px", "\\1", m[1])) }
slanted <- function(tx) { a <- abs(as.numeric(sub(".*rotate\\((-?[0-9.]+)\\).*", "\\1", regmatches(tx, gregexpr("<text transform='[^']*rotate\\(-?[0-9.]+\\)", tx))[[1]]))); sum(a > 10 & a < 80) }
flat_names_clash <- function(tx) {
  m <- regmatches(tx, gregexpr("<text x='[0-9.]+' y='[0-9.]+'[^>]*textLength='[0-9.]+px'[^>]*>[^<]*", tx))[[1]]; if (length(m) < 2L) return(FALSE)
  x <- as.numeric(sub(".*<text x='([0-9.]+)'.*", "\\1", m)); y <- as.numeric(sub(".* y='([0-9.]+)'.*", "\\1", m)); l <- as.numeric(sub(".*textLength='([0-9.]+)px'.*", "\\1", m))
  a <- x - l * ifelse(grepl("text-anchor='middle'", m), 0.5, ifelse(grepl("text-anchor='end'", m), 1, 0)); b <- a + l
  any(vapply(split(seq_along(m), round(y, 1)), function(i) { i <- i[order(a[i])]; length(i) > 1L && any(a[i][-1] < b[i][-length(i)] - 0.5) }, NA)) }

run_case <- function(names, per, cases, setup = function(e) NULL, drawn = FALSE) {      # drawn: compare what is seen with the panels one by one
  out <- list(); np <- length(names) %/% per
  suppressWarnings(testServer(app, {
    S <- session$setInputs; ingest_data(synth(names), "Demo"); do.call(S, env$APP_DEFAULTS)
    v <- rv$od_vars; S(selected_samples = v, analysis_metrics = "max_od"); session$flushReact()
    S(facet_by_group = TRUE, facet_source = "pick", facet_legends = "each", facet_n_panels = np, analysis_panels = TRUE); session$flushReact()
    for (i in seq_len(np)) do.call(S, stats::setNames(list(paste0("P", i), v[seq((i - 1) * per + 1, i * per)]), paste0("panelpick_", i, c("_name", "_samples"))))
    setup(environment()); session$flushReact()
    unsaid <- function() rm(list = ls(guard_seen, all.names = TRUE), envir = guard_seen)      # (a notice is given once in 20 s: forget what was said)
    for (k in names(cases)) { x <- cases[[k]]; S(facet_size_mode = x$mode, facet_ncol = x$ncol %||% NA); session$flushReact()
      for (ty in x$types %||% c("auc", "metric_summary")) { said <<- character(0); unsaid(); g <- fixed_figure(generate_analysis_plot(ty), ty); told <- paste(said, collapse = " "); tx <- svg_of(g)
        out[[paste(k, ty)]] <<- list(size = attr(g, "size_mm"), panel = attr(g, "panel_mm"), ink = edge_ink(g), clash = flat_names_clash(tx), slanted = slanted(tx), gap = slant_gap(tx), said = told, drawn = if (drawn) all_ink(g) / sum(vapply(attr(auc_composite(ty), "items"), all_ink, 0)) else NA) } }
  }))
  if (nzchar(Sys.getenv("KC_SHOW"))) for (k in names(out)) { x <- out[[k]]; cat(sprintf("  L%d %-26s %s mm, panel %s, edges %s, clash %s, slanted %d, gap %.2f, drawn %.4f | %s\n", nchar(names[1]), k, paste(sprintf("%.2f", x$size), collapse = " x "),
    paste(sprintf("%.1f", x$panel), collapse = " x "), paste(x$ink, collapse = " "), x$clash, x$slanted, x$gap, x$drawn, substr(x$said, 1, 160))) }
  out
}
COL <- c(single = 84, double = 175)                                                # ASM, the journal the app starts with
own <- c(single = 27.7, double4 = 29.4)                                            # what a column leaves a panel whose names need no room
at <- function(r, k) r[grep(paste0("^", k, " "), names(r))]
whole <- function(x) !any(x$ink)

# ── slanted 33-character names, two samples a panel ─────────────────────────────────────────────────────────────────
r33 <- run_case(NAMES(33), 2L, list(single = list(mode = "fit_single"), double4 = list(mode = "fit_double", ncol = 4), double3 = list(mode = "fit_double", ncol = 3), each = list(mode = "each")), function(e) e$S(auc_orientation = "angled"), drawn = TRUE)
check("33-character names, fitted to one column (2 x 2) and to two (four in a row, three in a row): the figure is exactly the column's width",
      all(vapply(at(r33, "single"), function(x) abs(x$size[1] - COL[["single"]]) < 0.1, NA)) && all(vapply(c(at(r33, "double4"), at(r33, "double3")), function(x) abs(x$size[1] - COL[["double"]]) < 0.1, NA)) && !any(vapply(r33, function(x) grepl("too little room", x$said), NA)))
check("... no name is cut at an edge, and the figure shows as much as its panels do one by one (nothing of a name is covered or lost)", all(vapply(r33, function(x) whole(x) && abs(x$drawn - 1) < 0.002, NA)))
check("... the panels keep 60 % or more of the size they have without room for names (27.7 and 29.4 mm; they went down to 10 mm)",
      all(vapply(at(r33, "single"), function(x) x$panel[1] >= 0.6 * own[["single"]], NA)) && all(vapply(at(r33, "double4"), function(x) x$panel[1] >= 0.8 * own[["double4"]], NA)))
check("... panels of their own size keep it, and only the first column makes the figure wider", all(vapply(at(r33, "each"), function(x) isTRUE(all.equal(unname(x$panel), c(65, 65))) && x$size[1] < 158.7 + 6, NA)))

# ── names that need more than the panels can give up ────────────────────────────────────────────────────────────────
r42 <- run_case(NAMES(42), 2L, list(single = list(mode = "fit_single"), double4 = list(mode = "fit_double", ncol = 4)), function(e) e$S(auc_orientation = "angled"))
x <- at(r42, "single")
check("42-character names in one column: the panels keep 60 % of their size and the names are whole, so the figure is wider than the column", all(vapply(x, function(z) abs(z$panel[1] - 0.6 * own[["single"]]) < 0.1 && whole(z) && z$size[1] > COL[["single"]] + 1, NA)))
says_so <- function(z) grepl(sprintf("in a column of 84 mm, so the figure is %s mm wide", format(round(z$size[1], 1))), z$said, fixed = TRUE)
check("... a notice says so, with the width of the column and of the figure (AUC figure and metric summary)", length(x) == 2L && all(vapply(x, says_so, NA)))
check("... four in a row in two columns hold the same names within the column, without a notice", all(vapply(at(r42, "double4"), function(z) abs(z$size[1] - COL[["double"]]) < 0.1 && whole(z) && !grepl("too little room", z$said), NA)))

# three panels in a row in one column: they are at their smallest (10 mm) before the names have the room they need
r33t <- run_case(NAMES(33)[1:6], 2L, list(single = list(mode = "fit_single", ncol = 3)), function(e) e$S(auc_orientation = "angled"))
check("33-character names under three panels in a row in one column: panels of 10 mm, names whole, the figure wider than the column, and the notice says so",
      length(r33t) == 2L && all(vapply(r33t, function(z) abs(z$panel[1] - 10) < 0.05 && whole(z) && z$size[1] > COL[["single"]] + 1 && says_so(z), NA)))
# larger text: 60 % would leave the slanted names lying on each other
r42b <- run_case(NAMES(42), 4L, list(single = list(mode = "fit_single")), function(e) e$S(auc_orientation = "angled", afig_auc__tick_pt = 10, afig_metric_summary__tick_pt = 10))
check("four 42-character names a panel at 10 pt: the panels stop at the width the slanted names need to stand clear of each other (more than 60 %), and the notice says so",
      length(r42b) == 2L && all(vapply(r42b, function(z) z$gap >= 0.95 && z$panel[1] > 0.65 * own[["single"]] && whole(z) && says_so(z), NA)))
check("... in every case above slanted names stand clear of each other", all(vapply(c(r33, r42, r33t), function(z) z$slanted == 0 || isTRUE(z$gap >= 0.95), NA)))
# lysis curves have the time on their axis: wide legends beside three of them make the figure wider than the column, but no name does
main_said <- NULL
suppressWarnings(testServer(app, {
  S <- session$setInputs; ingest_data(synth(NAMES(33)[1:6]), "Demo"); do.call(S, env$APP_DEFAULTS); v <- rv$od_vars; S(selected_samples = v); session$flushReact()
  S(facet_by_group = TRUE, facet_source = "pick", facet_legends = "each", facet_n_panels = 3, facet_ncol = 3, facet_size_mode = "fit_single", legend_position = "right"); session$flushReact()
  for (i in 1:3) do.call(S, stats::setNames(list(paste0("P", i), v[c(2 * i - 1, 2 * i)]), paste0("panelpick_", i, c("_name", "_samples")))); session$flushReact()
  said <<- character(0); g <- panel_composite(); main_said <<- list(size = attr(g, "size_mm"), said = paste(said, collapse = " ")) }))
check("three lysis curves with a legend beside each, wider than the column: no word about sample names on an axis", main_said$size[1] > COL[["single"]] + 1 && !grepl("too little room", main_said$said))

# ── the names are laid out for the size the panels get ──────────────────────────────────────────────────────────────
auto <- function(len, per) run_case(NAMES(len), per, c(list(single = list(mode = "fit_single")), if (per == 2L) list(double4 = list(mode = "fit_double", ncol = 4))))
r9 <- auto(9, 2L); r20 <- auto(20, 2L); r20b <- auto(20, 4L)
check("9-character names under small fitted panels stand on two lines, not over each other (they were laid out for a 65 mm panel)", all(vapply(r9, function(x) !x$clash && x$slanted == 0 && whole(x), NA)))
check("20-character names under them are slanted, whole and not over each other", all(vapply(r20, function(x) !x$clash && x$slanted == 8 && whole(x), NA)))
check("four 20-character names a panel, one column: the AUC figure slants them (on the left they left panels of 10 mm and a figure wider than the column)",
      r20b[["single auc"]]$slanted == 8 && r20b[["single auc"]]$panel[1] > 20 && abs(r20b[["single auc"]]$size[1] - COL[["single"]]) < 0.1 && whole(r20b[["single auc"]]))
rl <- run_case(NAMES(20), 4L, list(double = list(mode = "fit_double"), each = list(mode = "each")))
check("... where there is room for them beside the panels (two columns, or panels of their own size) they stay on the left", all(vapply(rl[c("double auc", "each auc")], function(x) x$slanted == 0 && x$panel[1] > 40 && whole(x), NA)))

# at the size they are drawn in: a figure's own tick text size counts, not the general one
rt <- run_case(NAMES(9), 4L, list(each = list(mode = "each")), function(e) e$S(afig_metric_summary__tick_pt = 14, afig_auc__tick_pt = 14))
check("9-character names under 65 mm panels fit on one line at 8 pt, not at the figure's own 14 pt: they are laid out for 14 pt", all(vapply(rt, function(x) !x$clash && whole(x), NA)))

# time to threshold, at its own tick text size
tt <- NULL
suppressWarnings(testServer(app, {
  S <- session$setInputs; ingest_data(synth(NAMES(9)[1:4]), "Demo"); do.call(S, env$APP_DEFAULTS); S(selected_samples = rv$od_vars); session$flushReact()
  tt <<- lapply(c(general = NA, own = 14), function(pt) { S(afig_time_to_threshold__tick_pt = pt); session$flushReact(); g <- fixed_figure(generate_analysis_plot("time_to_threshold"), "time_to_threshold"); tx <- svg_of(g)
    list(clash = flat_names_clash(tx), slanted = slanted(tx), ink = edge_ink(g), height = attr(g, "size_mm")[2]) }) }))
check("four 9-character names under time to threshold: on one line at the general size, not over each other at the figure's own 14 pt", !tt$general$clash && tt$general$slanted == 0 && !tt$own$clash && whole(tt$own) && tt$own$height > tt$general$height + 3)

# ── a single name under a panel ─────────────────────────────────────────────────────────────────────────────────────
# (one of the panel's two samples lyses: the time of lysis has one name; its far end was taken for where a level line from its middle leaves it)
lys1 <- run_case(NAMES(34)[1:4], 2L, list(single = list(mode = "fit_single", ncol = 2, types = "metric_summary"), share = list(mode = "share", ncol = 2, types = "metric_summary")), function(e) e$S(analysis_metrics = "lysis_time"), drawn = TRUE)
check("one 34-character name under each panel fitted to a column: on two lines, whole, the panel as large as the column leaves it",
      { z <- lys1[["single metric_summary"]]; z$slanted == 0 && !z$clash && whole(z) && abs(z$drawn - 1) < 0.002 && z$panel[1] > 29 && abs(z$size[1] - COL[["single"]]) < 0.1 })
check("... under panels that share the area it is slanted, and whole", { z <- lys1[["share metric_summary"]]; z$slanted == 2 && whole(z) && abs(z$drawn - 1) < 0.002 })
one <- run_case(NAMES(34)[1:2], 1L, list(single = list(mode = "fit_single", ncol = 2, types = "auc")), function(e) e$S(auc_orientation = "angled"), drawn = TRUE)
check("one slanted 34-character name under each AUC panel fitted to a column: whole, the figure exactly the column's width", { z <- one[["single auc"]]; z$slanted == 2 && whole(z) && abs(z$drawn - 1) < 0.002 && abs(z$size[1] - COL[["single"]]) < 0.1 })

# ── a key under each panel ──────────────────────────────────────────────────────────────────────────────────────────
rk <- run_case(NAMES(20), 2L, list(single = list(mode = "fit_single"), double4 = list(mode = "fit_double", ncol = 4)), function(e) e$S(auc_orientation = "angled", analysis_key_on_axis_figure = TRUE, legend_position = "bottom"))
check("20-character names and a key under each panel: the key stands in two rows, the figure is exactly the column's width, names and keys whole",
      all(vapply(names(rk), function(k) { x <- rk[[k]]; abs(x$size[1] - COL[[if (startsWith(k, "single")) "single" else "double"]]) < 0.1 && whole(x) && x$panel[1] > 0.9 * own[[sub(" .*", "", k)]] }, NA)))

cat(sprintf("\nSummary: %d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
