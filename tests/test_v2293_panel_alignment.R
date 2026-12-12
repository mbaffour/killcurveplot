# ============================================================================
# v2.29.3: the panels of a multi-panel figure line up. Rows share their top edge and columns their left edge whatever
# one panel has in front of its plotting area (a legend on top or on the left, a title of its own, wider tick labels,
# facet strips); the "fit" size mode gives equal, aligned panels; every Compose panel is one size; the key of the
# OD-at-chosen-times figure goes inside its Compose panel when a corner is free of bars.
# The positions are read from the exported SVG (the panel frames), not from the layout code under test.
# Run from the repository root:  Rscript tests/test_v2293_panel_alignment.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v2293_panel_alignment.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
check("APP_VERSION is 2.29.3 or later", package_version(env$APP_VERSION) >= "2.29.3")

cat("\n--- the layout grid (compose_cells) on hand-built items ---\n")
item <- function(w, h, off = NULL) { g <- gtable::gtable(widths = grid::unit(c(off[1] %||% 5, w - (off[1] %||% 5)), "mm"), heights = grid::unit(c(off[2] %||% 3, h - (off[2] %||% 3)), "mm"))
  g <- gtable::gtable_add_grob(g, grid::rectGrob(), t = 2, l = 2, name = "panel"); attr(g, "size_mm") <- c(w, h); if (!is.null(off)) attr(g, "panel_off_mm") <- off; g }
`%||%` <- function(a, b) if (is.null(a)) b else a
cc <- env$compose_cells
a <- cc(list(item(80, 70, c(10, 5)), item(80, 70, c(10, 5)), item(80, 70, c(10, 5))), 3)
check("items with the same in front of their panels: nothing moves, the cell is the item's size",
      all(a$dx == 0) && all(a$dy == 0) && all(vapply(a$dxu, is.null, NA)) && all(vapply(a$dyu, is.null, NA)) && a$cw == 80 && a$ch == 70)
b <- cc(list(item(80, 70, c(10, 5)), item(80, 78, c(10, 13)), item(80, 70, c(10, 5))), 3)
check("one item with 8 mm more above its panel: its row neighbours move down 8 mm, the cells grow to hold them",
      isTRUE(all.equal(b$dy, c(8, 0, 8))) && all(b$dx == 0) && b$ch == 78 && !is.null(b$dyu[[1]]) && all(vapply(b$dxu, is.null, NA)))
d <- cc(list(item(80, 70, c(10, 5)), item(105, 70, c(35, 5)), item(80, 70, c(10, 5))), 1)
check("one column, one item with 25 mm more left of its panel: the others move right 25 mm",
      isTRUE(all.equal(d$dx, c(25, 0, 25))) && all(d$dy == 0) && d$cw == 105)
e <- cc(list(item(80, 70, c(10, 5)), item(80, 78, c(10, 13)), item(90, 70, c(20, 5)), item(80, 70, c(10, 5))), 2)
check("a 2 x 2 grid: rows line up by their tops and columns by their lefts, each on its own",
      isTRUE(all.equal(e$dy, c(8, 0, 0, 0))) && isTRUE(all.equal(e$dx, c(10, 0, 0, 0))) && e$cw == 90 && e$ch == 78)
f <- cc(list(item(80, 70), item(80, 78, c(10, 13)), item(80, 70, c(10, 5))), 3)
check("an item that says nothing about its panel stays at its cell's top-left and moves nobody",
      f$dy[1] == 0 && is.null(f$dyu[[1]]) && isTRUE(all.equal(f$dy[2:3], c(0, 8))))
gf <- env$compose_fixed_figure(list(item(80, 70, c(10, 5)), item(80, 78, c(10, 13))), ncol = 2, tags_on = FALSE)
check("compose_fixed_figure uses that grid (two cells of 80 x 78 mm)", isTRUE(all.equal(attr(gf, "size_mm"), c(160, 78))))

# the panels of an svglite file: the panel frames (stroked rectangles with no fill of their own), in reading order, mm
svg_panels <- function(f) {
  x <- paste(readLines(f, warn = FALSE), collapse = " ")
  m <- regmatches(x, gregexpr("<rect[^>]*>", x))[[1]]
  m <- m[grepl("style='stroke-width: [0-9.]+;'", m)]
  num <- function(s, a) suppressWarnings(as.numeric(sub(paste0(".*[ '\"]", a, "='([-0-9.eE]+)'.*"), "\\1", s)))
  d <- data.frame(x = num(m, "x"), y = num(m, "y"), w = num(m, "width"), h = num(m, "height"))
  d <- d[is.finite(d$x) & is.finite(d$y) & is.finite(d$w) & is.finite(d$h) & d$w > 0 & d$h > 0, ]
  if (!nrow(d)) return(data.frame(left = numeric(0), top = numeric(0), w = numeric(0), h = numeric(0)))
  d <- d[!duplicated(round(d[, c("x", "y", "w", "h")], 1)), ]
  d <- d[order(round(d$y / (0.5 * min(d$h))), d$x), ]
  k <- 25.4 / 72; data.frame(left = d$x * k, top = d$y * k, w = d$w * k, h = d$h * k)
}
drawn <- function(obj, size_in) {
  f <- tempfile(fileext = ".svg"); on.exit(unlink(f), add = TRUE)
  svglite::svglite(f, width = size_in[1], height = size_in[2], bg = "white")
  if (inherits(obj, "ggplot")) print(obj) else { grid::grid.newpage(); grid::grid.draw(obj) }
  grDevices::dev.off(); svg_panels(f)
}
same <- function(v, tol = 0.02) length(v) >= 1L && all(is.finite(v)) && diff(range(v)) <= tol     # mm
all65 <- function(p) nrow(p) >= 1L && all(abs(p$w - 65) < 0.02) && all(abs(p$h - 65) < 0.02)
rows_ok <- function(p, ncol) all(vapply(split(p$top, (seq_len(nrow(p)) - 1L) %/% ncol), same, NA))
cols_ok <- function(p, ncol) all(vapply(split(p$left, (seq_len(nrow(p)) - 1L) %% ncol), same, NA))

curve <- function(t, kind, i) switch(kind,
  grow = 0.05 + 2.8 / (1 + exp(-0.05 * (t - 90))),
  lyse = ifelse(t < 120, 0.05 + 2.8 / (1 + exp(-0.05 * (t - 90))) * (1 - 0.05 * i), pmax(2.2 * exp(-0.02 * i * (t - 120)), 0.08)))
mk <- function(nm) { t <- seq(0, 300, 20); set.seed(11); cols <- list(Time = t)
  for (i in seq_along(nm)) for (r in 1:3) cols[[length(cols) + 1]] <- round(curve(t, if (i == 1) "grow" else "lyse", i) * exp(rnorm(length(t), 0, 0.03)), 4)
  d <- as.data.frame(cols); names(d) <- c("Time", rep(nm, each = 3)); d }
d4 <- mk(c("Host", "Host + phage A", "Host + phage B", "Mutant")); d6 <- mk(c("Host", paste("Phage", 1:5)))
r <- new.env()
pos_of <- function(p) as.character(ggplot2::calc_element("legend.position", ggplot2::theme_get() + p$theme))[1]
testServer(app, {
  S <- session$setInputs
  main <- function() drawn(main_plot_obj(), export_size_in())
  comp <- function() { ci <- compose_info(); list(p = drawn(ci$plot, c(ci$width_mm, ci$height_mm) / 25.4), size = c(ci$width_mm, ci$height_mm), g = attr(ci$plot, "size_mm"),
                                                 pos = vapply(ci$panels, pos_of, ""), names = names(ci$panels)) }
  cfg <- function(g, ...) { k <- pkey(g); rv$panel_cfg[[k]] <- modifyList(rv$panel_cfg[[k]] %||% list(), list(...)); session$flushReact() }
  reset <- function() { rv$panel_cfg <- list(); session$flushReact() }
  ingest_data(d4, "four.csv"); do.call(S, env$APP_DEFAULTS); S(selected_samples = rv$od_vars, export_format = "svg", y_scale_type = "log")
  r$single <- main()
  S(facet_by_group = TRUE, facet_source = "each", facet_every = "Host", facet_letters = "upper")
  r$split3 <- main()
  for (side in c("top", "left", "bottom", "right")) { cfg("Host + phage B", legend = side); r[[paste0("p2_", side)]] <- main(); reset() }
  S(facet_strip_style = "none"); cfg("Host + phage B", title = "A title of its own"); r$p2_title <- main(); reset(); S(facet_strip_style = "plain")
  S(facet_ncol = 1); cfg("Host + phage B", legend = "left"); r$col_left <- main()
  cfg("Host + phage B", legend = "", ymin = 0.0001, ymax = 100000); r$col_ticks <- main(); reset(); S(facet_ncol = NA)
  S(facet_size_mode = "fit_double"); cfg("Host + phage B", legend = "top"); r$fitd <- main(); r$fitd_w <- attr(main_plot_obj(), "size_mm")[1]; reset(); S(facet_size_mode = "each")
  # the "fit" size mode: the figure keeps its typed size, the panels share it
  S(panel_size_mode = "fit")
  r$fit3 <- main()
  # (v2.33.0: three panels in an 89 mm figure leave about 10 mm each at 8 / 9 pt text, and none with a key beside one;
  # the layout rule is checked at the 6 / 7 pt text it was written for)
  S(axis_text_font_size = 6, axis_label_font_size = 7, legend_font_size = 6, legend_key_mm = 4, theme_base_pt = 7)
  for (side in c("bottom", "right", "top")) { cfg("Host + phage B", legend = side); r[[paste0("fit_p2_", side)]] <- main(); reset() }
  S(axis_text_font_size = env$APP_DEFAULTS$axis_text_font_size, axis_label_font_size = env$APP_DEFAULTS$axis_label_font_size,
    legend_font_size = env$APP_DEFAULTS$legend_font_size, legend_key_mm = env$APP_DEFAULTS$legend_key_mm, theme_base_pt = env$APP_DEFAULTS$theme_base_pt)
  S(facet_strip_style = "none"); cfg("Host + phage B", title = "A title of its own"); r$fit_title <- main(); reset(); S(facet_strip_style = "plain")
  S(facet_by_group = FALSE, compose_panels = c("main", "growth_rate", "heatmap", "od_at_times")); r$fit_comp <- comp()
  S(panel_size_mode = "fixed")
  # Compose, journal standard
  S(compose_panels = c("main", "growth_rate")); r$c2 <- comp()
  S(compose_panels = c("main", "metric_summary")); r$c_strip <- comp()
  # (v2.33.0: with the 8 pt key the OD-at-times bars reach every corner it would take; the free-corner rule is checked
  # with the 6 pt key and the 7 pt spacing base, the sizes it was written for)
  S(legend_font_size = 6, legend_key_mm = 4, theme_base_pt = 7)
  S(compose_panels = c("main", "landmarks", "heatmap", "od_at_times", "phenotype_heatmap", "phases")); r$c6 <- comp()
  S(legend_font_size = env$APP_DEFAULTS$legend_font_size, legend_key_mm = env$APP_DEFAULTS$legend_key_mm, theme_base_pt = env$APP_DEFAULTS$theme_base_pt)
  r$pheno_alone <- attr(fixed_figure(generate_analysis_plot("phenotype_heatmap"), "phenotype_heatmap"), "panel_mm")
  r$alone <- vapply(c("landmarks", "phases", "od_at_times"), function(ty) pos_of(generate_analysis_plot(ty)), "")
  S(extract_times = "100, 120, 140, 160, 200, 300"); S(compose_panels = c("main", "od_at_times")); r$c_full <- comp(); S(extract_times = "")
  S(legend_position = "inside-top-right"); r$c_named <- comp(); S(legend_position = env$APP_DEFAULTS$legend_position)
  S(facet_by_group = TRUE, compose_panels = c("main", "growth_rate")); r$c_split <- comp(); S(facet_by_group = FALSE)
  r$key_ok <- tryCatch(inherits(compose_legend_key(), c("gtable", "grob")), error = function(e) FALSE)
  # five panels on a 3 + 2 grid
  ingest_data(d6, "six.csv"); S(selected_samples = rv$od_vars, facet_by_group = TRUE, facet_source = "each", facet_every = "Host")
  r$split5 <- main(); cfg("Phage 4", ymin = 0.0001, ymax = 100000); r$p4_ticks <- main(); reset()
  S(facet_strip_style = "none"); cfg("Phage 5", title = "Title on five"); r$p5_title <- main(); reset()
})

cat("\n--- the split figure, journal standard ---\n")
check("one panel: 65 x 65 mm", nrow(r$single) == 1L && all65(r$single))
check("three panels, no settings: 65 x 65 mm each, tops in line", nrow(r$split3) == 3L && all65(r$split3) && same(r$split3$top))
for (side in c("top", "left", "bottom", "right"))
  check(paste0("panel 2 with its legend on the ", side, ": the three panels keep 65 x 65 mm and their tops stay in line"),
        nrow(r[[paste0("p2_", side)]]) == 3L && all65(r[[paste0("p2_", side)]]) && same(r[[paste0("p2_", side)]]$top))
check("a legend on top of panel 2 moves every panel of the row down with it (not panel 2 alone)", all(r$p2_top$top > r$split3$top + 5))
check("panel names off and a title on panel 2 only: tops in line", nrow(r$p2_title) == 3L && all65(r$p2_title) && same(r$p2_title$top))
check("one column, panel 2 with its legend on the left: the three left edges are in line", nrow(r$col_left) == 3L && all65(r$col_left) && same(r$col_left$left) && r$col_left$left[1] > 30)
check("one column, panel 2 with wider tick labels: the three left edges are in line", nrow(r$col_ticks) == 3L && all65(r$col_ticks) && same(r$col_ticks$left))
check("five panels on a 3 + 2 grid: 65 x 65 mm, rows and columns in line", nrow(r$split5) == 5L && all65(r$split5) && rows_ok(r$split5, 3) && cols_ok(r$split5, 3))
check("... with wider tick labels on panel 4: panel 1 above it moves to the same left edge", nrow(r$p4_ticks) == 5L && all65(r$p4_ticks) && rows_ok(r$p4_ticks, 3) && cols_ok(r$p4_ticks, 3) &&
        r$p4_ticks$left[1] > r$split5$left[1] + 1)
check("... names off and a title on panel 5 only: panel 4 beside it moves down to the same top edge", nrow(r$p5_title) == 5L && all65(r$p5_title) && rows_ok(r$p5_title, 3) && cols_ok(r$p5_title, 3))
check("Fit a double column with a legend on top of one panel: the figure is still 175 mm wide (ASM double column), panels equal and in line",
      abs(r$fitd_w - 175) < 1 && nrow(r$fitd) == 3L && same(r$fitd$w) && same(r$fitd$h) && same(r$fitd$top))

cat("\n--- the 'fit' size mode (the figure keeps its typed size) ---\n")
eq <- function(p, n) nrow(p) == n && same(p$w) && same(p$h) && all(p$w > 1) && all(p$h > 1)
check("three panels: the same size, tops in line", eq(r$fit3, 3L) && same(r$fit3$top))
check("panel 2 with its legend at the bottom: the three panels are still the same size (it used to be 7 mm shorter)", eq(r$fit_p2_bottom, 3L) && same(r$fit_p2_bottom$top))
check("panel 2 with its legend on the right: three panels of the same width (panel 2 used to have no width)", eq(r$fit_p2_right, 3L) && same(r$fit_p2_right$top))
check("panel 2 with its legend on top: the same size, tops in line", eq(r$fit_p2_top, 3L) && same(r$fit_p2_top$top))
check("names off, a title on panel 2 only: the same size, tops in line", eq(r$fit_title, 3L) && same(r$fit_title$top))
check("Compose in the fit mode (lysis curve, growth rate, heatmap, OD at chosen times): four panels of one size, rows and columns in line",
      eq(r$fit_comp$p, 4L) && rows_ok(r$fit_comp$p, 2) && cols_ok(r$fit_comp$p, 2))

cat("\n--- Compose, journal standard ---\n")
check("lysis curve + growth rate: 65 x 65 mm, tops in line", nrow(r$c2$p) == 2L && all65(r$c2$p) && same(r$c2$p$top))
check("lysis curve + metric summary (strips above its panels): every top in line", nrow(r$c_strip$p) >= 2L && all65(r$c_strip$p) && same(r$c_strip$p$top))
check("six different figure kinds on a 2-column grid: rows and columns in line", nrow(r$c6$p) == 6L && rows_ok(r$c6$p, 2) && cols_ok(r$c6$p, 2))
check("... and every panel is 65 x 65 mm, the phenotype heatmap included", all65(r$c6$p))
check("the phenotype heatmap on its own: a square plotting box (v2.42: Square plotting boxes across figures, on by default)", isTRUE(all.equal(unname(r$pheno_alone), c(65, 65))))
check("the composed figure's stated size is the size of what is drawn", isTRUE(all.equal(unname(r$c6$size), unname(r$c6$g), tolerance = 1e-6)))
ix <- function(z, ty) which(sub(":.*$", "", z$names) == ty)
check("OD at chosen times, three time groups: its key is inside its panel (a corner is free of bars)", identical(unname(r$c6$pos[ix(r$c6, "od_at_times")]), "inside"))
check("the landmark and phase keys and both colour bars stay beside their panels",
      all(r$c6$pos[c(ix(r$c6, "landmarks"), ix(r$c6, "phases"), ix(r$c6, "heatmap"), ix(r$c6, "phenotype_heatmap"))] == "right"))
check("OD at chosen times, six time groups (bars in every corner): the key stays beside the panel", identical(unname(r$c_full$pos[ix(r$c_full, "od_at_times")]), "right"))
check("... unless the legend setting names a corner", identical(unname(r$c_named$pos[ix(r$c_named, "od_at_times")]), "inside"))
check("on their own the three figures keep their key on the right", all(r$alone == "right"))
check("split lysis curve (3 panels) + growth rate: four panels of 65 x 65 mm, rows and columns in line",
      nrow(r$c_split$p) == 4L && all65(r$c_split$p) && rows_ok(r$c_split$p, 2) && cols_ok(r$c_split$p, 2))
check("the composed figure still has its legend key", isTRUE(r$key_ok))
cat("\n", pass, "passed,", fail, "failed\n")
if (fail > 0) quit(status = 1)
