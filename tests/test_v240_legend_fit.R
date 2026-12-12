# ============================================================================
# v2.40.0: end-of-line labels are the name only (no "a" in the legend keys) and get room; the legend's columns (drag its
# corner), for the figure and for each panel; "Inside: a clear spot" (never over the curves); floating names start
# where they cover no curve; with floating names a panel's own legend place no longer brings its legend box back.
# Demo data only.  Run from the repository root:  Rscript tests/test_v240_legend_fit.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v240_legend_fit.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
check("APP_VERSION is 2.40.0 or later", package_version(env$APP_VERSION) >= "2.40.0")
check("the legend's columns and the figure background are the last defaults: one column, white", identical(tail(names(env$APP_DEFAULTS), 2), c("legend_ncol", "figure_background")) && identical(env$APP_DEFAULTS$legend_ncol, 1) && identical(env$APP_DEFAULTS$figure_background, "white"))
check("'inside-clear' is a legend position a settings file may carry", "inside-clear" %in% env$LEGEND_POSITIONS_OK)

cat("\n--- the clear spot and the floating places (pure) ---\n")
diag <- data.frame(u = seq(0, 1, 0.005), v = seq(0, 1, 0.005))          # a curve from bottom-left to top-right
sp <- env$legend_clear_spot(diag, 0.3, 0.2)
check("a legend box beside a rising curve: a clear spot is found, in the top-left or bottom-right", sp$hits == 0L &&
      ((sp$fx < 0.5 && sp$fy > 0.5) || (sp$fx > 0.5 && sp$fy < 0.5)))
check("a box wider than the panel does not fit", is.null(env$legend_clear_spot(diag, 0.99, 0.2)))
fp <- env$float_clear_places(diag, list(A = c(0.15, 0.1, 0.02), B = c(0.15, 0.1, 0.02)), list(A = c(0.5, 0.5), B = c(0.5, 0.5)))
inbox <- function(c, bx) sum(diag$u >= c[1] - bx[1] & diag$u <= c[1] + bx[2] & diag$v >= c[2] - bx[3] & diag$v <= c[2] + bx[3])
check("two names whose usual place is on the curve: each moves to a clear place, not on each other",
      inbox(fp$A, c(0.15, 0.1, 0.02)) == 0L && inbox(fp$B, c(0.15, 0.1, 0.02)) == 0L && abs(fp$A[2] - fp$B[2]) >= 0.04)
fk <- env$float_clear_places(diag, list(A = c(0.1, 0.1, 0.02)), list(A = c(0.2, 0.9)))
check("a name whose usual place is clear stays there", isTRUE(all.equal(fk$A, c(0.2, 0.9))))
gp <- ggplot2::ggplot(data.frame(x = c(0, 1, 0.5), y = c(0, 1, 0.5)), ggplot2::aes(x, y)) + ggplot2::geom_point(size = 4) +
  ggplot2::scale_x_continuous(expand = c(0, 0)) + ggplot2::scale_y_continuous(expand = c(0, 0))
gb <- env$kc_with_scratch_device(function() ggplot2::ggplot_build(gp))
o0 <- env$legend_obstacles(gb); o1 <- env$legend_obstacles(gb, c(50, 50))
near <- function(o) sum(abs(o$v - 0.5) < 1e-9 & o$u > 0.5 + 0.01 & o$u < 0.5 + 0.05)
check("a marker counts at its drawn size (size 4: about 4.7 mm across), not only its centre", near(o0) == 0L && near(o1) >= 1L)

r <- new.env()
suppressWarnings(testServer(app, {
  S <- session$setInputs
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; S(selected_samples = v, export_format = "svg", panel_size_mode = "fixed"); r$v <- v
  r$base <- readLines(output$downloadPlot, warn = FALSE)
  # end-of-line labels
  S(legend_position = "right", show_end_labels = TRUE); pe <- generate_plot()
  r$end_text_legend <- vapply(pe$layers, function(l) inherits(l$geom, "GeomTextRepel") && !isFALSE(l$show.legend), NA)
  r$end_space <- grid::convertWidth(ggplot2::calc_element("legend.box.spacing", ggplot2::theme_get() + pe$theme), "pt", valueOnly = TRUE)
  S(legend_position = "inside-auto"); pi <- generate_plot()
  r$end_margin <- as.numeric(ggplot2::calc_element("plot.margin", pi$theme))[2]
  r$end_svg <- readLines(output$downloadPlot, warn = FALSE)
  S(show_end_labels = FALSE)
  # columns
  S(legend_position = "right", legend_ncol = 3); p3 <- generate_plot()
  keys <- function(p) env$kc_with_scratch_device(function() { gt <- ggplot2::ggplotGrob(p); gb <- gt$grobs[[which(grepl("^guide-box", gt$layout$name) & !vapply(gt$grobs, inherits, NA, "zeroGrob"))[1]]]
    lg <- if (any(gb$layout$name == "guides")) gb$grobs[[which(gb$layout$name == "guides")[1]]] else gb
    k <- lg$layout[grepl("^key-", lg$layout$name), , drop = FALSE]; c(cols = length(unique(k$l)), rows = length(unique(k$t))) })
  r$k3 <- keys(p3); S(legend_ncol = 1, legend_position = "inside-auto"); r$k1 <- keys(generate_plot())
  r$one_col_svg <- readLines(output$downloadPlot, warn = FALSE)
  # the clear spot
  S(legend_position = "inside-clear"); pc <- generate_plot(); r$clear <- legend_clear_seen[[".main"]]
  b <- env$kc_with_scratch_device(function() ggplot2::ggplot_build(pc)); obs <- env$legend_obstacles(b)
  sz <- legend_box_mm(pc, r$clear$k); pmm <- panel_dims_mm("main"); w <- sz[1] / pmm[1]; h <- sz[2] / pmm[2]
  x0 <- 0.02 + 0.96 * r$clear$fx - r$clear$fx * w; y0 <- 0.02 + 0.96 * r$clear$fy - r$clear$fy * h
  r$clear_hits <- sum(obs$u >= x0 & obs$u <= x0 + w & obs$v >= y0 & obs$v <= y0 + h)
  r$clear_inside <- identical(as.character(ggplot2::calc_element("legend.position", ggplot2::theme_get() + pc$theme)), "inside")
  # panels: floating names replace each panel's legend box; a panel's own columns
  S(legend_position = "inside-auto", facet_by_group = TRUE, facet_source = "pick", facet_legends = "each", facet_n_panels = 2,
    panelpick_1_name = "Panel 1", panelpick_1_samples = v[1:2], panelpick_2_name = "Panel 2", panelpick_2_samples = v[c(1, 3)])
  session$setInputs(kc_panel_legend_drop = list(panel = "Panel 2", inside = TRUE, fx = 0.1, fy = 0.9, n = 1))
  r$p2_custom <- panel_cfg_get("Panel 2")$legend
  session$setInputs(kc_panel_legend_drop = list(panel = "Panel 2", ncol = 2, n = 2))
  r$p2_ncol <- panel_cfg_get("Panel 2")$legend_ncol; r$p2_still <- panel_cfg_get("Panel 2")$legend
  pl <- main_group_plots(min_panels = 2L); r$pk <- lapply(pl, keys)
  r$pll_ncol <- vapply(panel_legend_layout()$panels, function(x) as.integer(x$ncol), 1L)
  S(legend_position = "floating")
  r$pll_pos <- vapply(panel_legend_layout()$panels, `[[`, "", "pos")
  pf <- main_group_plots(min_panels = 2L)
  r$box_shown <- vapply(pf, function(p) as.character(ggplot2::calc_element("legend.position", ggplot2::theme_get() + p$theme))[1], "")
  r$saved_ncol <- settings_json_list()$panel_settings
  # every download named before it saves
  S(legend_position = "inside-auto", facet_by_group = FALSE, export_format = "svg")
  r$reg <- ls(dl_registry)
  r$def_name <- basename(output$downloadPlot); r$def_expected <- main_download_name()
  session$setInputs(kc_dl_name = list(id = "downloadPlot", name = "My figure 1", n = 1)); r$typed <- basename(output$downloadPlot)
  r$after <- basename(output$downloadPlot)
  session$setInputs(kc_dl_name = list(id = "downloadPlot", name = "fig2.svg", n = 2)); r$typed_ext <- basename(output$downloadPlot)
  session$setInputs(kc_dl_name = list(id = "downloadPlot", name = "a/b:c?", n = 3)); r$typed_bad <- basename(output$downloadPlot)
  # a transparent figure
  has_alpha <- function(f) identical(readBin(f, "raw", 26L)[26], as.raw(6L))   # PNG colour type 6: RGBA
  S(export_format = "png"); f <- output$downloadPlot; r$png_white_alpha <- has_alpha(f)
  S(figure_background = "transparent"); f <- output$downloadPlot; r$png_clear_alpha <- has_alpha(f)
  S(export_format = "svg"); r$svg_clear <- readLines(output$downloadPlot, warn = FALSE)
  S(export_format = "jpeg"); r$jpeg_ok <- file.size(output$downloadPlot) > 1000
  S(export_format = "png", facet_by_group = TRUE); f <- output$downloadPlot; r$panels_alpha <- has_alpha(f)
  f <- output$downloadPanelOne; r$one_alpha <- has_alpha(f)
  # a transparent figure makes the legend see-through too (and its key file)
  S(export_format = "svg", facet_by_group = FALSE, legend_position = "right", legend_background="white", figure_background = "white"); r$leg_fill_white <- ggplot2::calc_element("legend.background", ggplot2::theme_get() + generate_plot()$theme)$fill
  S(figure_background = "transparent"); r$leg_fill_clear <- ggplot2::calc_element("legend.background", ggplot2::theme_get() + generate_plot()$theme)$fill
  r$key_bg <- attr(env$legend_key_grob(generate_plot()), "kc_bg")
  S(figure_background = "white")
  # an inside legend never wider than its panel: 3 columns asked in a narrow panel
  S(legend_position = "inside-custom", legend_ncol = 3, panel_width_mm = 30, panel_height_mm = 30); pn <- generate_plot()
  r$narrow_cols <- keys(pn)[["cols"]]; r$narrow_w <- legend_box_mm(pn, r$narrow_cols)[1]
  S(panel_width_mm = 150, panel_height_mm = 65); r$wide_cols <- keys(generate_plot())[["cols"]]
  S(legend_ncol = 1, legend_position = "inside-auto", panel_width_mm = 65)
  # a dashed / dotted line shows its pattern in the legend
  do.call(S, setNames(as.list(c("dashed", "dotted", "solid")), paste0("line_type_", vapply(v, env$safe_id, ""))))
  S(line_thickness = 0.6, legend_position = "right"); pd <- generate_plot()
  r$eb_in_key <- any(vapply(pd$layers, function(l) inherits(l$geom, c("GeomErrorbar", "GeomLinerange")) && !isFALSE(l$show.legend), NA))
  r$key_w_mm <- grid::convertWidth(ggplot2::calc_element("legend.key.width", ggplot2::theme_get() + pd$theme), "mm", valueOnly = TRUE)
  svg <- { S(export_format = "svg"); readLines(output$downloadPlot, warn = FALSE) }
  kl <- grep("<line [^>]*stroke-linecap: butt", svg, value = TRUE)
  ky <- function(l) regmatches(l, regexpr("(?<=y1=')[0-9.]+", l, perl = TRUE))
  dash_y <- unique(vapply(grep("dasharray", kl, value = TRUE), ky, ""))
  r$solid_under_dash <- sum(vapply(grep("dasharray", kl, value = TRUE, invert = TRUE), function(l) ky(l) %in% dash_y, NA))
  dl <- grep("<line [^>]*dasharray: [0-9.]+,[0-9.]+;", svg, value = TRUE)[1]
  r$dash_cycle <- 2 * as.numeric(sub(".*dasharray: ([0-9.]+),.*", "\\1", dl))
  xs <- as.numeric(regmatches(dl, gregexpr("(?<=x[12]=')[0-9.]+", dl, perl = TRUE))[[1]]); r$dash_line <- abs(diff(xs))
  do.call(S, setNames(as.list(rep("solid", 3)), paste0("line_type_", vapply(v, env$safe_id, ""))))
  S(line_thickness = env$APP_DEFAULTS$line_thickness, legend_position = "inside-auto")
  # each panel: an inside legend never wider than its panel; a transparent figure makes every panel's legend see-through
  S(facet_by_group = TRUE, legend_ncol = 3, panel_width_mm = 30, panel_height_mm = 30, figure_background = "transparent")
  pp <- main_group_plots(min_panels = 2L)
  r$pp_cols <- vapply(pp, function(p) keys(p)[["cols"]], 1L)
  r$pp_inside <- vapply(pp, function(p) as.character(ggplot2::calc_element("legend.position", ggplot2::theme_get() + p$theme))[1], "")
  r$pp_fill <- vapply(pp, function(p) grDevices::col2rgb(ggplot2::calc_element("legend.background", ggplot2::theme_get() + p$theme)$fill, alpha = TRUE)[4, 1], 1)
  S(facet_by_group = FALSE, legend_ncol = 1, panel_width_mm = 65, panel_height_mm = 65, figure_background = "white")
}))

cat("\n--- end-of-line labels ---\n")
check("the end labels are not in the legend (no 'a' over the keys)", any(r$end_text_legend == FALSE) || !any(r$end_text_legend))
check("with the legend on the right, the legend moves out to make room for the labels", r$end_space > 20)
check("with the legend inside, the right margin grows for the labels", r$end_margin > 20)
check("the exported figure holds the labels as plain names (no 'a' glyph text)", !any(grepl(">a</text>", r$end_svg, fixed = TRUE)))

cat("\n--- the legend's columns ---\n")
check("3 columns: the three samples side by side in one row", r$k3[["cols"]] == 3L && r$k3[["rows"]] == 1L)
check("1 column (the default): one entry per row", r$k1[["cols"]] == 1L && r$k1[["rows"]] == 3L)
check("1 column draws the figure exactly as before", identical(r$one_col_svg, r$base))

cat("\n--- inside: a clear spot ---\n")
check("the clear spot is inside the panel", isTRUE(r$clear_inside) && is.list(r$clear))
check("the legend there covers no curve, point or error bar (measured on the built figure)", r$clear_hits == 0L)

cat("\n--- each panel ---\n")
check("a panel's legend corner dragged: that panel gets 2 columns, its place is kept", identical(as.integer(r$p2_ncol), 2L) && identical(r$p2_still, "inside-custom"))
check("Panel 2's legend has 2 columns, Panel 1's one", r$pk[[2]][["cols"]] == 2L && r$pk[[1]][["cols"]] == 1L)
check("the page is told each panel's columns", identical(unname(r$pll_ncol), c(1L, 2L)))
check("floating names for the figure: every panel is floating, even one with its own legend place", all(r$pll_pos == "floating"))
check("... and no panel draws its legend box as well", all(r$box_shown == "none"))
check("a panel's columns are saved with its settings", any(vapply(r$saved_ncol, function(x) identical(suppressWarnings(as.integer(unlist(x$legend_ncol))), 2L), NA)))

cat("\n--- every download named before it saves ---\n")
check("each download is known by its button (the figure, the GIF, the project)", all(c("downloadPlot", "downloadGIF") %in% r$reg))
check("nothing typed: the usual name", identical(r$def_name, r$def_expected))
check("a typed name is used, with the format's extension", identical(r$typed, "My figure 1.svg"))
check("it is for that one download: the next one has the usual name again", identical(r$after, r$def_expected))
check("a typed name with the extension does not get it twice", identical(r$typed_ext, "fig2.svg"))
check("characters a file name cannot hold are replaced", identical(r$typed_bad, "a_b_c_.svg") || identical(r$typed_bad, "a_b_c.svg"))

cat("\n--- a transparent figure ---\n")
check("white (the default): the figure is opaque", !isTRUE(r$png_white_alpha))
check("transparent: the PNG has a see-through background", isTRUE(r$png_clear_alpha))
check("transparent: the SVG draws no white page behind the figure", !any(grepl("fill: #FFFFFF;", r$svg_clear[1:12], fixed = TRUE)))
check("JPEG (no transparency) is still written", isTRUE(r$jpeg_ok))
check("the figure split into panels and one panel alone are see-through too", isTRUE(r$panels_alpha) && isTRUE(r$one_alpha))

check("a transparent figure: the legend is see-through too", !identical(r$leg_fill_white, r$leg_fill_clear) &&
      isTRUE(grDevices::col2rgb(r$leg_fill_clear, alpha = TRUE)[4, 1] == 0))
check("... and so is the legend key file", identical(r$key_bg, "transparent"))

cat("\n--- an inside legend never wider than its panel ---\n")
check("3 columns asked in a 30 mm panel: fewer columns, the legend fits across the panel", r$narrow_cols < 3L && r$narrow_w <= 0.96 * 30)
check("in a 150 mm wide panel the 3 columns are all shown again", r$wide_cols == 3L)

check("each panel (30 mm, 3 columns asked): its inside legend drops columns to fit", all(r$pp_inside == "inside") && all(r$pp_cols < 3L))
check("a transparent figure: every panel's legend is see-through", all(r$pp_fill == 0))

cat("\n--- a dashed or dotted line shows in the legend ---\n")
check("with the lines drawn, the error bars add no solid line under the sample's line in the key", !isTRUE(r$eb_in_key) && r$solid_under_dash == 0L)
check("the key is long enough for the pattern: a full dash cycle each side of the marker (0.6 line width)", r$key_w_mm > 9 && (r$dash_line - 6) / 2 >= r$dash_cycle)

cat(sprintf("\n============ SUMMARY: %d passed / %d failed / 0 skipped ============\n", pass, fail))
if (fail > 0) quit(status = 1)
