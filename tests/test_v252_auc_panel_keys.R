# ============================================================================
# v2.52.0: keys clear of the marks in the AUC figure and the metric summary drawn in the main figure's panels, and
#          axis names that reached past the figure's edge
#   - a name under the first or last tick that reaches past the figure's edge (a slanted long name) is no longer cut
#     off: the figure grows by what the name needs, the panel keeps its size
#   - with "Place the key on the figure" ticked and the legend inside (emptiest corner / a clear spot), a panel's key
#     that lay over its marks moves to a clear place inside the panel: anywhere clear in one column, then two or three
#     columns, then its names on more lines; measured at the size the panel is drawn at. A mean bar counts over its
#     whole width. With no clear place the key goes where it covers the least, and a panel whose samples another panel
#     names does not draw its key in the figure (alone it keeps it). The note under the figure says which panels.
#   - in the pictures themselves (a panel drawn with its key and without it): nothing is under a key, or the note names
#     its panel; a key measured alone for other columns is the size of the key of the figure built again
#   - the downloaded key and the legend text follow the panels as placed; nothing changes with the key off (default),
#     with a legend place set for the figure, or with the legend outside
# Synthetic data only.
# Run from the repository root:  Rscript tests/test_v252_auc_panel_keys.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v252_auc_panel_keys.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
options(killcurve.themes_dir = file.path(tempdir(), paste0("kc_apk_", Sys.getpid())))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
check("APP_VERSION is 2.52.0 or later", package_version(env$APP_VERSION) >= "2.52.0")
`%||%` <- function(a, b) if (is.null(a)) b else a
env$showNotification <- function(ui, ...) invisible(NULL)
# only the server's own functions are used here, so the page's outputs are not drawn (they were most of the running time)
for (f in c("renderPlot", "renderImage", "renderUI", "renderTable", "renderText", "renderPrint")) assign(f, function(...) shiny::renderText(""), envir = env)

# eight samples, three replicates each: growth, with lysis at `lys` minutes (NA = none)
synth <- function(nms, lys) {
  set.seed(7); t <- seq(0, 240, by = 15); grow <- function(t) 1.4 / (1 + ((1.4 - 0.05) / 0.05) * exp(-0.028 * t))
  m <- do.call(cbind, lapply(seq_along(nms), function(i) replicate(3, {
    y <- if (is.na(lys[i])) grow(t) else ifelse(t < lys[i], grow(t), pmax(grow(lys[i]) * exp(-0.06 * (t - lys[i])), 0.02))
    pmax(y * (1 + rnorm(length(y), 0, 0.04)), 0.01) })))
  colnames(m) <- rep(nms, each = 3); cbind(data.frame(Time = t, check.names = FALSE), as.data.frame(m, check.names = FALSE))
}
LYS <- c(NA, 60, 75, NA, NA, 90, 60, NA)                         # high, low, low, high in each set of four
SHORT <- c("Control A", "Phage X", "Phage Y", "Control B", "Mock A", "Phage Z", "Phage W", "Mock B")
LONG  <- c("Uninfected culture, no phage added", "Phage X at a multiplicity of 10", "Phage Y at a multiplicity of 0.1", "Uninfected culture, buffer only",
           "Mock infection, heat-killed lysate", "Phage Z at a multiplicity of 10", "Phage W at a multiplicity of 0.1", "Mock infection, filtered medium")

# ── an axis name past the figure's edge ─────────────────────────────────────────────────────────────────────────────
df <- data.frame(name = factor(LONG[1:4], levels = LONG[1:4]), y = c(1, 2, 3, 4))
p_ang <- ggplot(df, aes(name, y)) + geom_point() + guides(x = guide_axis(angle = 45)) + theme_classic(base_size = 9)
p_flat <- ggplot(data.frame(name = c("A", "B", "C"), y = 1:3), aes(name, y)) + geom_point() + theme_classic(base_size = 9)
raw <- function(p, w, h) {          # the figure with its panel set to w x h mm and nothing else done to it
  g <- env$kc_plot_grob(p); lay <- g$layout[grepl("^panel", g$layout$name), , drop = FALSE]
  g$widths[lay$l[1]] <- grid::unit(w, "mm"); g$heights[lay$t[1]] <- grid::unit(h, "mm")
  for (i in which(grid::unitType(g$widths) == "null")) g$widths[i] <- grid::unit(0, "mm")
  for (i in which(grid::unitType(g$heights) == "null")) g$heights[i] <- grid::unit(0, "mm")
  g
}
r0 <- raw(p_ang, 50, 40); ov0 <- env$axis_text_overhang_mm(r0); sz0 <- env$figure_size_mm(r0)
g1 <- env$fixed_panel_grob_once(p_ang, 50, 40); ov1 <- env$axis_text_overhang_mm(g1); sz1 <- attr(g1, "size_mm")
check("a slanted long name under the first tick reaches past the figure's left edge when nothing is done (several mm)", ov0[1] > 3 && ov0[2] == 0)
check("the figure as built holds it: nothing reaches past an edge any more", all(ov1 <= 0.05))
check("the figure grew by what the name needed (and half a millimetre), the panel kept its size, the height is unchanged",
      abs(sz1[1] - (sz0[1] + ov0[1] + 0.5)) < 0.1 && abs(sz1[2] - sz0[2]) < 0.01 && isTRUE(all.equal(attr(g1, "panel_mm"), c(50, 40))))
gf <- env$fixed_panel_grob_once(p_flat, 50, 40)
check("a figure whose names stay inside is the size it was", all(env$axis_text_overhang_mm(raw(p_flat, 50, 40)) == 0) &&
        isTRUE(all.equal(unname(attr(gf, "size_mm")), unname(env$figure_size_mm(raw(p_flat, 50, 40))), tolerance = 1e-6)))

# ── the panels ───────────────────────────────────────────────────────────────────────────────────────────────────────
run_case <- function(names, setup, read, lys = LYS) {
  out <- NULL
  suppressWarnings(testServer(app, {
    S <- session$setInputs
    ingest_data(synth(names, lys), "Demo"); do.call(S, env$APP_DEFAULTS)
    v <- rv$od_vars; S(selected_samples = v, analysis_metrics = "max_od"); session$flushReact()
    pick <- function(s1, s2) { S(facet_by_group = TRUE, facet_source = "pick", facet_legends = "each", facet_n_panels = 2, analysis_panels = TRUE); session$flushReact()
      S(panelpick_1_name = "Set 1", panelpick_1_samples = s1, panelpick_2_name = "Set 2", panelpick_2_samples = s2); session$flushReact() }
    pos <- function(p) as.character(ggplot2::calc_element("legend.position", ggplot2::theme_get() + p$theme))[1]
    # how many of the panel's marks lie under its key where the key is
    hits_of <- function(z, pmm) {
      b <- env$kc_with_scratch_device(function() ggplot2::ggplot_build(z)); sz <- legend_box_as_drawn(z, b); j <- z$theme$legend.justification.inside
      if (is.null(sz) || !is.numeric(j)) return(NA_integer_)
      obs <- figure_obstacles(b, pmm, flip = inherits(z$coordinates, "CoordFlip"), wide = TRUE)
      env$legend_spot_hits(obs, sz[1] / pmm[1], sz[2] / pmm[2], j[1], j[2])
    }
    # the panel as it was built before its key was looked at (the emptiest corner)
    before <- function(z, type) do.call(build_analysis_plot, c(list(type), attr(z, "kc_panel_args")))
    setup(environment()); session$flushReact()
    out <<- read(environment())
  }))
  out
}
srv <- function(e, nm) get(nm, envir = e, inherits = TRUE)        # a function of the app's server, from inside the session
both <- function(e, f) setNames(lapply(c("auc", "metric_summary"), function(ty) f(ty, srv(e, "auc_split_info")(ty))), c("auc", "metric_summary"))
# the size a panel has in the figure: its cell in the first of the panel figures that the composed one is put together from
panel_cell_mm <- function(fig) { g <- attr(fig, "items")[[1]]; i <- which(grepl("^panel", g$layout$name))[1]
  c(grid::convertWidth(g$widths[g$layout$l[i]], "mm", valueOnly = TRUE), grid::convertHeight(g$heights[g$layout$t[i]], "mm", valueOnly = TRUE)) }
summary_of <- function(e) both(e, function(ty, si) list(
  n = length(si$plots), pmm = si$panel_mm, drawn = panel_cell_mm(srv(e, "auc_composite")(ty)),
  pos = vapply(si$plots, e$pos, ""), placed = vapply(si$plots, function(z) !is.null(attr(z, "kc_key_place")), NA),
  after = vapply(si$plots, function(z) e$hits_of(z, si$panel_mm), 0), before = vapply(si$plots, function(z) e$hits_of(e$before(z, ty), si$panel_mm), 0),
  cols = vapply(si$plots, function(z) as.integer(attr(z, "kc_key_place")$k %||% 1L), 0L),
  wrapped = vapply(si$plots, function(z) isTRUE(attr(z, "kc_key_wrapped")), NA),
  looked = !is.null(attr(si$plots, "kc_fit_mm")) || any(vapply(si$plots, function(z) !is.null(attr(z, "kc_key_entries")), NA)),      # were the keys measured?
  hidden = si$key_hidden, crowded = si$key_crowded, note = attr(srv(e, "generate_analysis_plot")(ty), "kc_key_note")))

key_on <- function(e, lp = "inside-auto") e$S(analysis_key_on_axis_figure = TRUE, legend_position = lp)

# short names, two samples high and two low in each panel: the emptiest corner still lay over a mean bar
r <- run_case(SHORT, function(e) { e$pick(e$v[1:4], e$v[5:8]); key_on(e) }, summary_of)
for (ty in names(r)) { x <- r[[ty]]
  check(sprintf("%s in panels (short names): the size the keys are measured at is the size the panels are drawn at", ty), length(x$drawn) == 2L && all(x$drawn > 5) && isTRUE(all.equal(unname(x$pmm), unname(x$drawn))))
  check(sprintf("%s in panels (short names): every key is inside its panel and covers none of its marks", ty), all(x$pos == "inside") && all(x$after == 0))
  check(sprintf("%s in panels (short names): nothing is left out or reported", ty), !length(x$hidden) && !length(x$crowded) && is.null(x$note))
}
# the same looked at in the picture alone (nothing of the app's own measuring): the panel drawn at its size with its key
# and without it; the key is where the two differ. How many dark pixels of the picture without it are in that rectangle?
ink_under_key <- function(z, pmm) {
  shot <- function(p) { g <- env$fixed_panel_grob(p, pmm[1], pmm[2], wrap_legend = FALSE); sz <- attr(g, "size_mm")
    cap <- ragg::agg_capture(width = sz[1], height = sz[2], units = "mm", res = 150, background = "white"); on.exit(grDevices::dev.off())
    grid::grid.newpage(); grid::grid.draw(g); m <- cap(); matrix(toupper(substr(as.character(m), 1, 7)), nrow(m)) }
  bare <- z + ggplot2::theme(legend.position = "none"); at <- attributes(z); for (n in setdiff(names(at), names(attributes(bare)))) attr(bare, n) <- at[[n]]
  a <- shot(z); b <- shot(bare); d <- a != b; if (!any(d)) return(NA_integer_)
  r <- range(which(rowSums(d) > 0)); k <- range(which(colSums(d) > 0)); sum(!(b[r[1]:r[2], k[1]:k[2]] %in% c("#FFFFFF", "WHITE")))
}
ru <- run_case(SHORT, function(e) { e$pick(e$v[1:4], e$v[5:8]); key_on(e) }, function(e) {
  see <- function(...) { do.call(e$S, list(...)); srv(e, "session")$flushReact(); both(e, function(ty, si) { pm <- attr(srv(e, "auc_composite")(ty), "panel_mm")
    note <- paste(attr(srv(e, "generate_analysis_plot")(ty), "kc_key_note"), collapse = " ")
    data.frame(type = ty, ink = vapply(si$plots, ink_under_key, 0L, pmm = pm), named = vapply(si$levels, function(l) grepl(paste0("'", l, "'"), note, fixed = TRUE), NA)) }) }
  reset <- lapply(srv(e, "auc_split_info")("auc")$plots, function(z) { b <- env$kc_with_scratch_device(function() ggplot2::ggplot_build(z)); full <- srv(e, "legend_box_as_drawn"); one <- srv(e, "legend_box_reset")
    z2 <- z; z2$scales <- z$scales$clone(); for (sc in z2$scales$scales) if (inherits(sc, "ScaleDiscrete") && any(sc$aesthetics %in% c("colour", "fill", "shape", "linetype"))) sc$labels <- function(b) vapply(as.character(b), function(s) paste(env$wrap_even(s, 6), collapse = "\n"), "", USE.NAMES = FALSE)
    apart <- function(a, b) if (length(a) == 2L && length(b) == 2L && all(c(a, b) > 1)) max(abs(a - b)) else Inf      # (nothing measured is not the same size)
    max(apart(one(b, 2), full(env$legend_with_rows(z, 2, row = FALSE))), apart(one(b, 3), full(env$legend_with_rows(z, 3, row = FALSE))), apart(one(b, 1, 6), full(z2)), apart(one(b, 2, 6), full(env$legend_with_rows(z2, 2, row = FALSE)))) })
  list(own = lapply(c(dot = "dot", box = "box", violin = "violin"), function(st) see(metric_style = st, facet_size_mode = "each")),
       share = lapply(c(dot = "dot", bar = "bar", box = "box"), function(st) see(metric_style = st, auc_style = if (st == "bar") "bar" else "dot", facet_size_mode = "share")), reset = unlist(reset)) })
if (nzchar(Sys.getenv("KC_SHOW"))) print(ru)
own <- do.call(rbind, unlist(ru$own, recursive = FALSE)); shared <- do.call(rbind, unlist(ru$share, recursive = FALSE))
check("panels of their own size, in the pictures: a key is drawn in every panel and nothing is under it (points, mean bars over their whole width, boxes, violins)", nrow(own) == 12L && all(own$ink %in% 0L))
check("panels sharing the area (32 mm), in the pictures: nothing is under a key, or the note under the figure names its panel; some are named", nrow(shared) == 12L && all(shared$ink %in% 0L | shared$named) && any(shared$named & shared$ink > 0))
check("a key measured alone, for two or three columns and with its names on more lines, is the size it has in the figure built again", length(ru$reset) == 2L && all(ru$reset < 0.01))
check("metric summary in panels (short names): a key lay over a mark before (the check is not empty), and that key was moved",
      any(r$metric_summary$before > 0) && all(r$metric_summary$placed[r$metric_summary$before > 0]))

# long names: no one-column place is clear in the AUC panels; the names go on more lines
rl <- run_case(LONG, function(e) { e$pick(e$v[1:4], e$v[5:8]); key_on(e) }, function(e) c(summary_of(e), list(
  keys = both(e, function(ty, si) lapply(si$plots, function(z) { k <- srv(e, "legend_key_for")(srv(e, "legend_as_on_figure")(z, ty)); b <- srv(e, "legend_box_as_drawn")(z)
    list(key = if (is.null(k)) NULL else c(attr(k, "width_in"), attr(k, "height_in")) * 25.4, box = b, labels = srv(e, "figure_key_entries")(z)$label,
         text = srv(e, "figure_legend_text_for")(z), axis = tryCatch(levels(z$data$sample) %||% unique(as.character(z$data$sample)), error = function(e2) NULL)) })),
  whole_text = srv(e, "figure_legend_text_for")(srv(e, "generate_analysis_plot")("auc")))))
for (ty in c("auc", "metric_summary")) { x <- rl[[ty]]
  check(sprintf("%s in panels (long names): keys lay over marks before; none does now, and every key is inside its panel", ty),
        any(x$before > 0) && all(x$after == 0) && all(x$pos == "inside") && !length(x$crowded) && !length(x$hidden))
}
check("AUC in panels (long names): the keys are in one column with their names on more lines", all(rl$auc$wrapped) && all(rl$auc$cols == 1L))
ka <- rl$keys$auc
check("... the downloaded key of each panel is the key the panel shows: the same wrapped names, about the same size",
      all(vapply(ka, function(z) !is.null(z$key) && any(grepl("\n", z$labels, fixed = TRUE)) && all(abs(z$key - 4 - z$box) < 0.5), NA)))          # (the key file has a 2 mm margin all round)
check("... the legend text names each sample on one line, as loaded", all(vapply(ka, function(z) !grepl("\n", z$text, fixed = TRUE), NA)) &&
        all(vapply(LONG, function(n) grepl(n, rl$whole_text, fixed = TRUE), NA)) && !grepl("\n", rl$whole_text, fixed = TRUE))

# what must not change
r_off <- run_case(LONG, function(e) { e$pick(e$v[1:4], e$v[5:8]); e$S(legend_position = "inside-auto") }, summary_of)       # the key switch off (the default)
check("with the key off (the default) no panel has a key and no key was measured (with it on they were)", !any(unlist(lapply(r_off, function(x) x$looked))) && all(unlist(lapply(r, function(x) x$looked))) && all(unlist(lapply(r_off, function(x) x$pos)) == "none") &&
        !any(unlist(lapply(r_off, function(x) x$placed))) && is.null(r_off$auc$note) && is.null(r_off$metric_summary$note))
r_right <- run_case(LONG, function(e) { e$pick(e$v[1:4], e$v[5:8]); key_on(e, "right") }, summary_of)
check("with the legend beside the figure each panel's key stays beside it", all(unlist(lapply(r_right, function(x) x$pos)) == "right") && !any(unlist(lapply(r_right, function(x) x$placed))))
r_own <- run_case(LONG, function(e) { e$pick(e$v[1:4], e$v[5:8]); key_on(e); e$S(afig_auc__legend = "inside-top-left") }, function(e) {
  si <- srv(e, "auc_split_info")("auc"); list(placed = vapply(si$plots, function(z) !is.null(attr(z, "kc_key_place")), NA), just = lapply(si$plots, function(z) z$theme$legend.justification.inside)) })
check("a legend place set for the AUC figure itself is kept in every panel (top left), covered marks or not",
      !any(r_own$placed) && all(vapply(r_own$just, function(j) isTRUE(all.equal(as.numeric(j), c(0, 1))), NA)))

# more than four samples in a panel: the key is beside the panel, as before (an analysis figure's key goes inside up to four)
r6 <- run_case(SHORT, function(e) { e$pick(e$v[1:6], e$v[1:6]); key_on(e) }, summary_of)
check("a panel of more than four samples keeps its key beside it, as before", all(unlist(lapply(r6, function(x) x$pos)) == "right") && !any(unlist(lapply(r6, function(x) x$placed))))

# no clear place. With four samples or fewer a clear place was found in every arrangement tried, so the rule is checked
# on panels marked by hand as having none: both panels draw the same three samples.
rh <- run_case(SHORT, function(e) { e$pick(e$v[1:3], e$v[1:3]); key_on(e) }, function(e) both(e, function(ty, si) {
  mark <- function(z, h) { attr(z, "kc_key_crowded") <- TRUE; attr(z, "kc_key_hits") <- h; z }
  pl <- si$plots; pl[[1]] <- mark(pl[[1]], 9); pl[[2]] <- mark(pl[[2]], 4)
  pc <- srv(e, "panel_composite")(pl, kind = ty); pc0 <- srv(e, "panel_composite")(si$plots, kind = ty)
  one <- pl; one[[2]] <- si$plots[[2]]; pc1 <- srv(e, "panel_composite")(one, kind = ty)
  items <- attr(pc, "items"); has_key <- function(g) any(grepl("guide-box", g$layout$name) & !vapply(g$grobs, inherits, NA, "zeroGrob"))
  list(natural = list(hidden = si$key_hidden, crowded = si$key_crowded, comp = attr(pc0, "key_hidden")),
       hidden = attr(pc, "key_hidden"), crowded = attr(pc, "key_crowded"), one = attr(pc1, "key_hidden"),
       alone_key = vapply(items, has_key, NA), names = names(pl),
       note = srv(e, "panel_key_note_text")(attr(pc, "key_hidden"), attr(pc, "key_crowded"), own = FALSE),
       note_main = srv(e, "panel_key_note_text")(attr(pc, "key_hidden"), character(0))) }))
for (ty in names(rh)) { x <- rh[[ty]]
  check(sprintf("%s in panels (three samples twice): as built every key has a clear place, nothing is left out", ty),
        !length(x$natural$hidden) && !length(x$natural$crowded) && !length(x$natural$comp))
  check(sprintf("%s ...: with no clear place in either panel, the more covered panel does not draw its key in the figure and the other keeps it", ty),
        identical(unname(x$hidden), x$names[2]) && identical(names(x$hidden), x$names[1]) && identical(x$crowded, x$names[2]))
  check(sprintf("%s ...: with no clear place in one panel only, that panel leaves its key to the other", ty), identical(names(x$one), x$names[1]) && identical(unname(x$one), x$names[2]))
  check(sprintf("%s ...: each panel on its own keeps its key", ty), all(x$alone_key))
  check(sprintf("%s ...: the note names the panel that shows no key and points to this figure's settings (the main figure's note to the panel's)", ty),
        grepl("'Set 1' shows no key in this figure", x$note$hidden, fixed = TRUE) && grepl("this figure's settings", x$note$hidden, fixed = TRUE) &&
          grepl("covers the least", x$note$crowded, fixed = TRUE) && grepl("the panel's settings", x$note_main$hidden, fixed = TRUE))
}

# ── the page and the documents ──────────────────────────────────────────────────────────────────────────────────────
src <- readLines("Lysis_Curve_App_v28.R", warn = FALSE)
check("the note is put on the figure as its own note (never in the legend text) and shown where the figure's other notes are (no pop-up)",
      any(grepl('attr(p, "kc_key_note") <- unlist(panel_key_note_text(si$key_hidden, si$key_crowded, own = FALSE))', src, fixed = TRUE)) &&
        any(grepl('kn <- attr(active_analysis(), "kc_key_note")', src, fixed = TRUE)) && !any(grepl('figure_note.*kc_key_note <-', src)))
cl <- readLines("CHANGELOG.md", warn = FALSE)
check("the changelog has a v2.52.0 entry", any(grepl("^## v2\\.52\\.0", cl)))

cat(sprintf("\nSummary: %d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
