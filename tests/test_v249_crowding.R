# ============================================================================
# v2.49.0: crowding in figures
#   - a key that "Inside: emptiest corner" put over what a figure draws moves to a clear place inside the panel. A panel
#     of a composed figure keeps its key inside (up to three columns, long names wrapped, else where it covers least);
#     an analysis figure on its own has it beside the panel when no place inside is clear
#   - per-time comparison: a long end label is wrapped and takes at most 45 % of the panel; the stars of several samples
#     at one time point are stacked, not printed over each other
#   - difference figure: the asterisks of samples that coincide at one time are stacked
# Built-in demo data only (one sample renamed to a long made-up name).
# Run from the repository root:  Rscript tests/test_v249_crowding.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v249_crowding.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
options(killcurve.themes_dir = file.path(tempdir(), paste0("kc_cr_", Sys.getpid())))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
check("APP_VERSION is 2.49.0 or later", package_version(env$APP_VERSION) >= "2.49.0")

cat("\n--- helpers ---\n")
sa <- env$stack_apart
check("things at one place are moved one height apart, the lowest staying where it is", isTRUE(all.equal(sa(c(0.3, 0.3, 0.3), 0.1), c(0.3, 0.4, 0.5))))
check("things already apart are not moved", isTRUE(all.equal(sa(c(0.2, 0.5, 0.8), 0.1), c(0.2, 0.5, 0.8))))
check("a stack that would leave the top moves down instead", isTRUE(all.equal(sa(c(0.95, 0.96), 0.1), c(0.85, 0.95))))
check("each thing has its own height (a two-line label needs two lines)", isTRUE(all.equal(sa(c(0.5, 0.5), c(0.1, 0.2)), c(0.5, 0.65))))
check("the order given is kept, whatever the order asked for", isTRUE(all.equal(sa(c(0.5, 0.5, 0.2), 0.1, ord = c(3L, 2L, 1L)), c(0.6, 0.5, 0.2))))
sc <- env$stack_clear
check("marks at one place are stacked upwards, one height apart", isTRUE(all.equal(sc(c(0.3, 0.3, 0.3), 0.1), c(0.3, 0.4, 0.5))))
check("a mark that would lie on a marker goes above it, and the next one above that", isTRUE(all.equal(sc(c(0.3, 0.3), 0.1, keep = cbind(0.33, 0.43)), c(0.48, 0.58))))
check("a mark that fits between two markers stays there", isTRUE(all.equal(sc(c(0.3, 0.3), 0.1, keep = cbind(0.46, 0.5)), c(0.3, 0.4))))
ob <- data.frame(u = c(0.05, 0.5, 0.95), v = c(0.95, 0.5, 0.05))
check("a key box counts what lies under it at a corner", env$legend_spot_hits(ob, 0.3, 0.2, 0, 1) == 1L && env$legend_spot_hits(ob, 0.3, 0.2, 1, 1) == 0L && env$legend_spot_hits(ob, 0.3, 0.2, 1, 0) == 1L)

fig_legend <- function(p) tryCatch({ g <- env$kc_with_scratch_device(function() ggplot2::ggplotGrob(p))
  i <- which(grepl("guide-box", g$layout$name, fixed = TRUE) & !vapply(g$grobs, inherits, NA, "zeroGrob")); unlist(lapply(g$grobs[i], env$legend_key_labels)) }, error = function(e) character(0))
klabs <- function(k) if (is.null(k)) character(0) else env$legend_key_labels(k)
gt_layers <- function(p, cl) which(vapply(p$layers, function(l) class(l$geom)[1], "") == cl)

R <- list()
NOTES <- character(0)
env$showNotification <- function(ui, ...) { NOTES <<- c(NOTES, paste(as.character(ui), collapse = " ")); invisible(NULL) }
suppressWarnings(testServer(app, {
  S <- session$setInputs
  ingest_data(env$make_demo_data("moi_series"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; S(selected_samples = v, metrics_ref_sample = v[1], export_format = "svg"); session$flushReact()
  pmm <- panel_dims_mm("main")
  # how a figure's key lies: where it is, and how many plotted things are under it
  key_state <- function(p, kind = "main") {
    pos <- as.character(ggplot2::calc_element("legend.position", ggplot2::theme_get() + p$theme))[1]
    if (!identical(pos, "inside")) return(list(pos = pos, hits = NA_integer_, labs = fig_legend(p)))
    b <- ggplot_build(p); sz <- legend_box_as_drawn(p); just <- p$theme$legend.justification.inside
    list(pos = pos, hits = env$legend_spot_hits(figure_obstacles(b, pmm, inherits(p$coordinates, "CoordFlip")), sz[1] / pmm[1], sz[2] / pmm[2], just[1], just[2]),
         w = sz[1] / pmm[1], labs = fig_legend(p), just = just)
  }
  # per-time comparison: stars and end labels
  S(analysis_type = "per_time"); pt <- generate_analysis_plot("per_time"); b <- ggplot_build(pt); tx <- gt_layers(pt, "GeomText")
  st <- b$data[[tx[1]]]; yr <- b$layout$panel_params[[1]]$y.range; star_mm <- st$size[1] * ggplot2::.pt * 0.3528
  R$star_gap <- min(unlist(lapply(split(st$y, st$x), function(y) if (length(y) > 1L) diff(sort(y)) / diff(yr) * pmm[2] else Inf)))
  R$star_mm <- star_mm; R$star_n <- max(table(st$x))
  mkp <- do.call(rbind, lapply(gt_layers(pt, "GeomPoint"), function(i) b$data[[i]][, c("x", "y")])); many <- as.numeric(names(which(table(st$x) > 1L)))
  R$star_marker <- min(unlist(lapply(many, function(x0) { ys <- st$y[st$x == x0]; ym <- mkp$y[abs(mkp$x - x0) < 1e-6 & is.finite(mkp$y)]; min(abs(outer(ys, ym, "-"))) / diff(yr) * pmm[2] })))
  # the difference figure's asterisks
  S(analysis_type = "difference"); df <- generate_analysis_plot("difference"); bd <- ggplot_build(df)
  li <- which(vapply(seq_along(df$layers), function(i) inherits(df$layers[[i]]$geom, "GeomPoint") && all(bd$data[[i]]$shape == 8), NA))
  mk <- bd$data[[li[1]]]; yrd <- bd$layout$panel_params[[1]]$y.range
  R$ast_gap <- min(unlist(lapply(split(mk$y, mk$x), function(y) if (length(y) > 1L) diff(sort(y)) / diff(yrd) * pmm[2] else Inf))); R$ast_n <- max(table(mk$x))
  dpt <- do.call(rbind, lapply(setdiff(gt_layers(df, "GeomPoint"), li), function(i) bd$data[[i]][, c("x", "y")])); manyd <- as.numeric(names(which(table(mk$x) > 1L)))
  R$ast_marker <- min(unlist(lapply(manyd, function(x0) { ys <- mk$y[mk$x == x0]; ym <- dpt$y[abs(dpt$x - x0) < 1e-6 & is.finite(dpt$y)]; min(abs(outer(ys, ym, "-"))) / diff(yrd) * pmm[2] })))
  # an analysis figure on its own: six samples do not fit clear of the normalized curves
  S(analysis_type = "normalized"); R$alone <- key_state(generate_analysis_plot("normalized"), "normalized")
  # a composed figure of six samples: the keys of its panels
  S(compose_panels = c("main", "normalized", "growth_rate", "auc")); session$flushReact()
  pl <- compose_info()$panels; R$comp <- lapply(pl, key_state); R$comp_names <- names(pl)
  R$base <- list(main = key_state(key_switch(with_panels_inside(generate_plot()), "compose")),                      # where the corner rule alone puts them
                 normalized = key_state(key_switch(with_panels_inside(generate_analysis_plot("normalized")), "compose")))
  R$base_growth <- key_state(key_switch(with_panels_inside(generate_analysis_plot("growth_rate")), "compose"))
  R$crowded <- names(pl)[vapply(pl, function(z) isTRUE(attr(z, "kc_key_crowded")), NA)]
  ci <- compose_info(); R$crowded_tags <- ci$key_crowded; R$hidden <- ci$key_hidden; R$cnote <- paste(unlist(output$compose_note$html), collapse = " ")
  R$drawn_labs <- lapply(ci$drawn, fig_legend)
  # the figure as it is drawn: how often the first sample is named (once in the one key, once on the AUC panel's axis)
  tf <- tempfile(fileext = ".svg"); svglite::svglite(tf, width = ci$width_mm / 25.4, height = ci$height_mm / 25.4)
  if (inherits(ci$plot, "ggplot")) print(ci$plot) else grid::grid.draw(ci$plot); grDevices::dev.off()
  R$named <- lengths(regmatches(paste(readLines(tf, warn = FALSE), collapse = " "), gregexpr(paste0(">", v[1], "<"), paste(readLines(tf, warn = FALSE), collapse = " "), fixed = TRUE)))
  # panels in other colours are other samples to the reader: the key is not hidden
  oc <- suppressMessages(pl$normalized + ggplot2::scale_colour_manual(values = setNames(rep("#123456", length(v)), figure_key_entries(pl$normalized)$key)))
  attr(oc, "kc_key_crowded") <- TRUE; attr(oc, "kc_key_hits") <- 5
  R$other_colours <- hide_repeated_keys(list(main = pl$main, normalized = oc))$donor
  R$same_colours <- hide_repeated_keys(list(main = pl$main, normalized = pl$normalized))$donor
  R$one_panel <- hide_repeated_keys(list(normalized = pl$normalized))$donor
  # only panels with no clear place: the least covered one keeps the key
  S(compose_panels = c("normalized", "growth_rate")); session$flushReact(); c2 <- compose_info()
  R$two <- list(hidden = c2$key_hidden, crowded = c2$key_crowded, shown = vapply(c2$drawn, function(z) length(fig_legend(z)) > 0L, NA),
                hits = vapply(c2$panels, function(z) as.numeric(attr(z, "kc_key_hits")), 0), names = names(c2$panels))
  S(compose_panels = c("main", "normalized", "growth_rate", "auc")); session$flushReact()
  R$comp_key_same <- vapply(pl, function(z) { k <- klabs(legend_key_for(z)); f <- fig_legend(z); !length(f) || identical(k, f) }, NA)
  R$comp_ncol <- vapply(pl, function(z) { n <- tryCatch(z$guides$guides$colour$params$ncol, error = function(e) NULL); if (is.null(n)) 1L else as.integer(n) }, 1L)
  pw <- patchwork::wrap_plots(pl$main, pl$normalized); R$pw_same <- identical(uncrowd_inside_key(pw, "main", panel = TRUE), pw)
  # a key dragged on an analysis figure is that figure's own setting, and stays where it was dropped
  S(analysis_type = "normalized", kc_afig_legend_drop = list(panel = "normalized", inside = TRUE, fx = 0.5, fy = 0.5, n = 1)); session$flushReact()
  dr <- generate_analysis_plot("normalized"); R$dragged <- list(pos = as.character(ggplot2::calc_element("legend.position", ggplot2::theme_get() + dr$theme))[1], at = as.numeric(dr$theme$legend.position.inside))
  # a corner that was chosen stays, even over the curves
  S(legend_position = "inside-top-left"); session$flushReact(); R$chosen <- key_state(compose_info()$panels$main)
  R$chosen_hidden <- compose_info()$key_hidden; R$chosen_drawn <- vapply(compose_info()$drawn[c("main", "normalized", "growth_rate")], function(z) length(fig_legend(z)) > 0L, NA)
  # "a clear spot (never over the curves)" is held to the same in the panels
  S(legend_position = "inside-clear"); session$flushReact(); R$clear <- key_state(compose_info()$panels$main)
  S(legend_position = "inside-auto"); session$flushReact()
  R <<- R
}))
check("per-time comparison: several samples carry a star at one time point (four lysed cultures at the floor)", R$star_n >= 3L)
check("their stars are at least half a star's height apart (they were printed over each other)", is.finite(R$star_gap) && R$star_gap >= 0.55 * R$star_mm)
check("stacked stars are not on the marker of any curve at that time", is.finite(R$star_marker) && R$star_marker >= 0.3 * R$star_mm)
check("difference figure: asterisks that coincide at one time are stacked apart", R$ast_n >= 2L && is.finite(R$ast_gap) && R$ast_gap >= 1.5)
check("and are not on the marker of any curve at that time", is.finite(R$ast_marker) && R$ast_marker >= 0.8)
check("the test has a crowded case: the corner rule alone puts both keys over the curves", R$base$main$hits > 0L && R$base$normalized$hits > 0L)
check("composed figure: every panel with a key keeps it inside the panel", all(vapply(R$comp, function(k) k$pos %in% c("inside", "none"), NA)) && identical(R$comp$main$pos, "inside") && identical(R$comp$normalized$pos, "inside"))
check("the lysis curve's key is clear of everything the panel draws, in more than one column", identical(R$comp$main$hits, 0L) && R$comp_ncol[["main"]] >= 2L && length(R$comp$main$labs) == 6L)
check("a key with no clear place covers less than the corner rule left it covering", R$comp$normalized$hits < R$base$normalized$hits && R$comp$normalized$w < 0.96)
check("a panel that is busy everywhere (growth rate with its bands) keeps its key inside, covering no more than before", identical(R$comp$growth_rate$pos, "inside") && R$comp$growth_rate$hits <= R$base_growth$hits)
check("the panels with no clear place are marked", setequal(R$crowded, c("normalized", "growth_rate")))
check("in the figure as composed they do not draw their key: the lysis curve panel (a) names the same samples", identical(R$hidden, c(b = "a", c = "a")) && !length(R$crowded_tags) &&
        !length(R$drawn_labs$normalized) && !length(R$drawn_labs$growth_rate) && length(R$drawn_labs$main) == 6L)
check("the drawn figure names the first sample twice: in the one key and on the AUC panel's axis", identical(as.integer(R$named), 2L))
check("the note under the composed figure says so, by the panels' letters, in one sentence", grepl("Panels b, c show no key here", R$cnote, fixed = TRUE) && grepl("panel a names the same samples", R$cnote, fixed = TRUE) &&
        !grepl("covers the least", R$cnote, fixed = TRUE))
check("and it is a note, not a pop-up: building the figure shows no notification about the key", !any(grepl("No place inside|covers the least|no key here", NOTES)))
check("a panel whose samples are in other colours keeps its key; with the same colours it is the one hidden; a panel on its own keeps it",
      identical(as.integer(R$other_colours), c(0L, 0L)) && identical(as.integer(R$same_colours), c(0L, 1L)) && identical(as.integer(R$one_panel), 0L))
check("only panels with no clear place: one key stays, in the panel where it covers the least, and the note names both",
      sum(R$two$shown) == 1L && length(R$two$hidden) == 1L && length(R$two$crowded) == 1L && identical(unname(which(R$two$shown)), unname(which.min(R$two$hits))))
check("a chosen corner shows the key in every panel (nothing is hidden)", !length(R$chosen_hidden) && all(R$chosen_drawn))
check("an analysis figure on its own: the key is clear inside, or beside the panel", (identical(R$alone$pos, "inside") && identical(R$alone$hits, 0L)) || identical(R$alone$pos, "right"))
check("a figure already put together from panels is left as it is", isTRUE(R$pw_same))
check("a key dragged on an analysis figure stays where it was dropped, even over the curves", identical(R$dragged$pos, "inside") && isTRUE(all.equal(R$dragged$at, c(0.5, 0.5), tolerance = 0.05)))
check("legend position 'a clear spot': the panel's key is inside and clear too", identical(R$clear$pos, "inside") && identical(R$clear$hits, 0L))
check("the downloaded key of every panel reads as the key on the panel", all(R$comp_key_same))
check("a corner that was chosen is kept, even over the curves", identical(R$chosen$pos, "inside") && identical(as.numeric(R$chosen$just), c(0, 1)) && R$chosen$hits > 0L)

cat("\n--- a long sample name ---\n")
L <- list()
dat <- env$make_demo_data("lysis"); u <- unique(names(dat)[-1]); long <- "Host strain K-12 with phage (MOI 0.01)"; names(dat)[names(dat) == u[2]] <- long
suppressWarnings(testServer(app, {
  S <- session$setInputs; ingest_data(dat, "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; S(selected_samples = v, metrics_ref_sample = v[1], export_format = "svg"); session$flushReact(); pmm <- panel_dims_mm("main")
  S(analysis_type = "per_time"); pt <- generate_analysis_plot("per_time"); b <- ggplot_build(pt); tx <- gt_layers(pt, "GeomText"); lb <- b$data[[max(tx)]]
  xr <- b$layout$panel_params[[1]]$x.range; L$curve_share <- (max(prepare_plot_data()$time) - xr[1]) / diff(xr)
  L$labels <- lb$label; L$lab_y <- lb$y; L$yr <- b$layout$panel_params[[1]]$y.range; L$line <- nin("legend_font_size", 14) * 0.3528 * 1.2 / pmm[2]
  S(analysis_type = "difference"); df <- generate_analysis_plot("difference")
  pos <- as.character(ggplot2::calc_element("legend.position", ggplot2::theme_get() + df$theme))[1]; L$diff_pos <- pos
  if (identical(pos, "inside")) { sz <- legend_box_as_drawn(df); just <- df$theme$legend.justification.inside
    L$diff_hits <- env$legend_spot_hits(figure_obstacles(ggplot_build(df), pmm), sz[1] / pmm[1], sz[2] / pmm[2], just[1], just[2]) }
  L$diff_labs <- fig_legend(df); L$diff_key <- klabs(legend_key_for(df))
  # composed: the key with the long name stays inside its panel, the name on two lines
  S(compose_panels = c("main", "normalized")); session$flushReact(); pl <- compose_info()$panels
  L$comp <- lapply(pl, function(z) { sz <- legend_box_as_drawn(z); just <- z$theme$legend.justification.inside
    list(pos = as.character(ggplot2::calc_element("legend.position", ggplot2::theme_get() + z$theme))[1], w = sz[1] / pmm[1], h = sz[2] / pmm[2],
         hits = env$legend_spot_hits(figure_obstacles(ggplot_build(z), pmm), sz[1] / pmm[1], sz[2] / pmm[2], just[1], just[2]),
         raw = unname(unlist(lapply(z$scales$scales, function(s) if (is.character(s$labels)) s$labels))), same = identical(fig_legend(z), klabs(legend_key_for(z)))) })
  L$comp_text <- figure_legend_text_for(pl$main); L$comp_all_text <- compose_legend_text()
  ck <- compose_legend_key(); L$comp_key <- klabs(ck); L$comp_key_one <- identical(L$comp_key, klabs(legend_key_for(pl$main)))
  L$hidden <- compose_info()$key_hidden
  L <<- L
}))
wr <- grepl("\n", L$labels, fixed = TRUE)
check("per-time comparison: the curves keep more than half of the panel (a 38-character name squeezed them into a tenth)", L$curve_share >= 0.5)
check("the long name is wrapped onto lines, whole, and the short names are not", sum(wr) == 1L && identical(gsub("\\s+", " ", trimws(gsub("\n", " ", L$labels[wr]))), long))
o <- order(L$lab_y); gap <- diff(L$lab_y[o]) / diff(L$yr); need <- (lengths(strsplit(L$labels[o], "\n", fixed = TRUE))[-1] + lengths(strsplit(L$labels[o], "\n", fixed = TRUE))[-length(o)]) / 2 * L$line
check("a wrapped label keeps the room of its lines from the next label", all(gap >= need * 0.98))
check("its lines are of about one length (no last word alone)", min(nchar(trimws(strsplit(L$labels[wr], "\n", fixed = TRUE)[[1]]))) >= 8L)
we <- env$wrap_even
check("a name is wrapped onto lines of about one length, within the width", identical(we(long, 33L), c("Host strain K-12 with", "phage (MOI 0.01)")) && identical(we("Short", 33L), "Short") && all(nchar(we(long, 14L)) <= 14L))
check("difference figure: the key with the long name is not over the curves (inside and clear, or beside the panel)",
      (identical(L$diff_pos, "inside") && identical(L$diff_hits, 0L)) || identical(L$diff_pos, "right"))
check("its downloaded key still reads as the key on the figure", length(L$diff_labs) >= 2L && identical(L$diff_labs, L$diff_key))
check("composed figure: a key wider than its panel stays inside, its long name on lines", all(vapply(L$comp, function(k) identical(k$pos, "inside") && k$w < 0.96 && k$h < 0.96, NA)) &&
        all(vapply(L$comp, function(k) any(grepl("\n", k$raw, fixed = TRUE)) && sub("\n", " ", grep("\n", k$raw, fixed = TRUE, value = TRUE)[1], fixed = TRUE) == long, NA)))
check("the lines are of about one length (no last word alone)", all(vapply(L$comp, function(k) { z <- strsplit(grep("\n", k$raw, fixed = TRUE, value = TRUE)[1], "\n", fixed = TRUE)[[1]]; length(z) == 2L && min(nchar(z)) >= 12L }, NA)))
check("the lysis curve's wrapped key covers nothing", identical(L$comp$main$hits, 0L))
check("the downloaded key of each panel reads as its wrapped key", all(vapply(L$comp, function(k) k$same, NA)))
check("the Compose tab's downloaded key is one key for panels with the same samples, as drawn in the first panel", length(L$comp_key) == 3L && isTRUE(L$comp_key_one))
check("a name wrapped in one panel still counts as the same sample: the crowded panel's key is hidden for the first panel's", !length(L$hidden) || identical(L$hidden, c(b = "a")))
check("the Compose tab's legend text has no line break in a name", !grepl("\n", L$comp_all_text, fixed = TRUE) && grepl(long, L$comp_all_text, fixed = TRUE))
check("the legend text names the sample on one line", grepl(long, paste(L$comp_text, collapse = " "), fixed = TRUE))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0) quit(status = 1)
