# ============================================================================
# v2.52.0: the real figures, drawn, with long sample names slanted under the panel (tests/test_v252_auc_panel_keys.R
# checks the measuring and the keys in panels)
#   - metric summary, time to threshold and the AUC figure on their own (square panel, the locked journal page, its own
#     size): the first name is whole; the panel keeps its size and the figure grows, the locked page keeps its size unless
#     that leaves a wide panel under 40 % of its size or its names on one another; so it is with a single name
#   - a legend under, above or beside a figure stays inside it (moved where the panel is off centre; on the AUC figure's page
#     in the rows the page's width holds, the page given up when that leaves the panel too little), and the downloaded key
#     has the same rows; names and legends that were whole stay where they were; a legend's frame is whole too, and a legend
#     longer than the figure starts inside it
#   - the AUC page with a key under it is not measured more than a few times; that a key was taken off is said when it was
#   - panels fitted to a journal column are the column's width (more in tests/test_v252_fitted_panels.R); at the size of the
#     export no key is lost to room that the names are not given
#   - a key in two columns is one legend in every style, and the downloaded key is the same
#   - a name wrapped in a panel's key opens its sample when it is clicked (the page's own function, run in node)
# Synthetic data only.
# Run from the repository root:  Rscript tests/test_v252_real_figures.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v252_real_figures.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
options(killcurve.themes_dir = file.path(tempdir(), paste0("kc_rf_", Sys.getpid())))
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
summary_of <- function(e) both(e, function(ty, si) list(
  n = length(si$plots), pmm = si$panel_mm, drawn = attr(srv(e, "auc_composite")(ty), "panel_mm"),
  pos = vapply(si$plots, e$pos, ""), placed = vapply(si$plots, function(z) !is.null(attr(z, "kc_key_place")), NA),
  after = vapply(si$plots, function(z) e$hits_of(z, si$panel_mm), 0), before = vapply(si$plots, function(z) e$hits_of(e$before(z, ty), si$panel_mm), 0),
  cols = vapply(si$plots, function(z) as.integer(attr(z, "kc_key_place")$k %||% 1L), 0L),
  wrapped = vapply(si$plots, function(z) isTRUE(attr(z, "kc_key_wrapped")), NA),
  hidden = si$key_hidden, crowded = si$key_crowded, note = attr(srv(e, "generate_analysis_plot")(ty), "kc_key_note")))

key_on <- function(e, lp = "inside-auto") e$S(analysis_key_on_axis_figure = TRUE, legend_position = lp)

flush <- function(e) srv(e, "session")$flushReact()

# ── the real figures on their own: drawn, and the first and last tenths of a millimetre looked at ───────────────────────
# is there anything drawn at the figure's left / right edge? (a name or a legend that is cut off is; a whole one is not)
edge_ink <- function(g, sz = attr(g, "size_mm"), side = "columns") {      # side = "rows": the top and the bottom edge
  cap <- ragg::agg_capture(width = sz[1], height = sz[2], units = "mm", res = 200, background = "white"); on.exit(grDevices::dev.off())
  grid::grid.newpage(); grid::grid.draw(g); m <- cap(); w <- ncol(m); ink <- matrix(!(toupper(substr(m, 1, 7)) %in% c("#FFFFFF", "WHITE")), nrow(m))
  if (side == "rows") return(c(top = any(ink[1:2, ]), bottom = any(ink[nrow(ink) - 0:1, ])))
  c(left = any(ink[, 1:2]), right = any(ink[, (w - 1):w]))
}
MIXED <- c("Uninfected culture, no phage added", "Phage X", "Phage Y", "Control B", SHORT[5:8])
MID30 <- paste0(substr(c("Uninfected culture with no phage added", "Phage X at a multiplicity of ten in broth", "Phage Y at a multiplicity of a tenth in broth", "Uninfected culture with buffer only added",
                         "Mock infection using heat-killed lysate", "Phage Z at a multiplicity of ten in medium", "Phage W at a multiplicity of a tenth in", "Mock infection using filtered medium in"), 1, 28), sprintf("%02d", 1:8))
ra <- run_case(LONG, function(e) { e$S(selected_samples = e$v[1:4], auc_orientation = "angled") }, function(e) {
  fig <- function(ty, ...) { do.call(e$S, list(...)); flush(e); p <- srv(e, "generate_analysis_plot")(ty); g <- srv(e, "fixed_figure")(p, ty)
    list(ink = edge_ink(g), size = attr(g, "size_mm"), panel = attr(g, "panel_mm"), over = attr(g, "overhang_mm")) }
  list(ms = fig("metric_summary"), ttt = fig("time_to_threshold"), auc_sq = fig("auc", panel_square = TRUE), auc_own = fig("auc", auc_lock_size = FALSE), page = c(srv(e, "journal_target_width")(), srv(e, "nin")("journal_height_mm", 65)))
})
# the AUC figure with a wide (not square) panel on its journal page: how its slanted names stand, read from the drawn figure
# (gap: between the lines of two neighbours, in heights of a letter), and what is said
free <- function(names, n) run_case(names, function(e) e$S(selected_samples = e$v[seq_len(n)], auc_orientation = "angled", panel_square = FALSE), function(e) {
  said <- character(0); assign("showNotification", function(ui, ...) { said <<- c(said, as.character(ui)); invisible(NULL) }, envir = env); on.exit(assign("showNotification", function(ui, ...) invisible(NULL), envir = env))
  g <- srv(e, "fixed_figure")(srv(e, "generate_analysis_plot")("auc"), "auc"); sz <- attr(g, "size_mm"); f <- tempfile(fileext = ".svg"); svglite::svglite(f, width = sz[1] / 25.4, height = sz[2] / 25.4); grid::grid.newpage(); grid::grid.draw(g); grDevices::dev.off()
  tx <- paste(readLines(f, warn = FALSE), collapse = "\n"); m <- regmatches(tx, gregexpr("<text transform='translate\\([0-9.]+,[0-9.]+\\) rotate\\(-45[^>]*font-size: [0-9.]+px", tx))[[1]]
  x <- sort(as.numeric(sub(".*translate\\(([0-9.]+),.*", "\\1", m))); fs <- as.numeric(sub(".*font-size: ([0-9.]+)px", "\\1", m[1]))
  list(ink = edge_ink(g), size = sz, over = attr(g, "overhang_mm"), panel = attr(g, "panel_mm"), names = length(m), gap = min(diff(x)) * sin(pi / 4) / fs, said = paste(said, collapse = " ")) }, lys = rep(LYS, 2)[seq_along(names)])
ra$auc_free <- free(MID30[1:4], 4)
for (nm in c("ms", "ttt", "auc_sq", "auc_free", "auc_own"))
  check(sprintf("alone, long slanted names, %s: the first name is whole (nothing is drawn at an edge) and room was made for it",
                c(ms = "metric summary", ttt = "time to threshold", auc_sq = "AUC (square panel)", auc_free = "AUC on the locked journal page", auc_own = "AUC at its own size")[[nm]]),
        !any(ra[[nm]]$ink) && ra[[nm]]$over[1] > 3)
check("... on the locked page the page keeps its size; elsewhere the panel keeps its 65 mm and the figure grows",
      isTRUE(all.equal(unname(ra$auc_free$size), unname(ra$page))) && all(vapply(ra[c("ms", "ttt", "auc_own")], function(x) isTRUE(all.equal(unname(x$panel), c(65, 65))) && x$size[1] > 85, NA)))
# a single slanted name (one of two samples lyses; one sample in the AUC figure): its far end was taken for where a level line
# from its middle leaves it, and it was still cut off
SIXTY <- paste0(substr(c("Uninfected culture grown overnight in rich broth and diluted in the morning", "Phage X at a multiplicity of ten, added to a culture at an optical density of a fifth"), 1, 58), sprintf("%02d", 1:2))
r1n <- run_case(SIXTY, function(e) e$S(analysis_metrics = "lysis_time", auc_orientation = "angled", auc_lock_size = FALSE), function(e) {
  fig <- function(ty) { g <- srv(e, "fixed_figure")(srv(e, "generate_analysis_plot")(ty), ty); list(ink = edge_ink(g), over = attr(g, "overhang_mm"), panel = attr(g, "panel_mm"), n = nrow(env$axis_names_mm(g))) }
  ms <- fig("metric_summary"); e$S(selected_samples = e$v[2]); flush(e); list(ms = ms, auc = fig("auc")) }, lys = c(NA, 60))
if (nzchar(Sys.getenv("KC_SHOW"))) print(r1n)
check("alone, one slanted 60-character name (metric summary of the time of lysis, AUC figure of one sample): it is whole, the panel keeps its size",
      all(vapply(r1n, function(x) x$n == 1L && !any(x$ink) && x$over[1] > 5 && isTRUE(all.equal(unname(x$panel), c(65, 65))), NA)))
FOURTEEN <- paste0(rep(substr(MID30, 1, 26), 2)[1:14], sprintf("%02d", 1:14))      # 28 characters each
gu <- list(low = free(LONG[1:4], 4), many = free(FOURTEEN, 14))
if (nzchar(Sys.getenv("KC_SHOW"))) { print(ra$auc_free); print(gu) }
given_up <- function(x) isTRUE(all.equal(unname(x$panel), c(65, 65))) && x$size[1] > 84 && x$size[2] > 65 && !any(x$ink) && grepl("leave too little room for the AUC panel", x$said, fixed = TRUE)
check("a wide AUC panel whose slanted names leave it under 40 % of its height gives the page up, with a notice (four 34-character names)", gu$low$names == 4L && given_up(gu$low))
check("... and so does one whose names would lie on each other in the narrower panel (fourteen 28-character names): they stand clear", gu$many$names == 14L && given_up(gu$many) && gu$many$gap >= 1)
rm(ra)

# a legend beside, under or above a figure is centred on the panel: its far end left the figure where one side has more room
# (the axis title, a long slanted name); on the AUC figure's page it was one row, however long
rb <- run_case(MIXED, function(e) { e$S(selected_samples = e$v[1:4]); key_on(e, "bottom") }, function(e) {
  fig <- function(ty, lp) { e$S(legend_position = lp); p <- if (ty == "main") srv(e, "generate_plot")() else srv(e, "generate_analysis_plot")(ty)
    g <- srv(e, "fixed_figure")(p, ty); k <- srv(e, "legend_key_for")(srv(e, "legend_as_on_figure")(p, ty))
    list(ink = edge_ink(g), size = attr(g, "size_mm"), key = c(attr(k, "width_in"), attr(k, "height_in")) * 25.4 - 4, box = env$kc_with_scratch_device(function() srv(e, "guide_box_mm")(g))) }
  lapply(c(bottom = "bottom", top = "top", right = "right"), function(lp) lapply(c(main = "main", ms = "metric_summary", auc = "auc"), fig, lp = lp)) })
if (nzchar(Sys.getenv("KC_SHOW"))) print(lapply(rb, function(x) lapply(x, function(y) list(size = y$size, ink = y$ink, box = y$box, key = y$key))))
for (lp in names(rb)) check(sprintf("legend %s, one long name: the lysis curve, the metric summary and the AUC figure on its page are whole at both edges", c(bottom = "underneath", top = "above", right = "beside")[[lp]]),
                            !any(unlist(lapply(rb[[lp]], function(x) x$ink))))
keyed <- vapply(unlist(rb, recursive = FALSE), function(x) !is.null(x$box) && all(x$box > 5), NA)
check("... every one of these figures shows its key, but for the 59 mm key beside the AUC figure on its 84 mm page (taken off as before)", identical(names(keyed)[!keyed], "right.auc"))
check("... two rows are enough underneath, and the AUC page keeps its size", all(vapply(rb$bottom, function(x) !is.null(x$box) && x$box[2] < 17, NA)) && isTRUE(all.equal(unname(rb$bottom$auc$size), c(84, 65))))
check("... wherever the key is on the figure the downloaded key is the same size (the same rows)",
      sum(keyed) == 8L && all(vapply(unlist(rb, recursive = FALSE)[keyed], function(x) max(abs(x$key - x$box)) < 0.5, NA)))

# four 20-character names slanted under the AUC figure on its page, and in a key under or beside it: the key stays, the page is
# given up (a square panel would be under 40 % of its size, a wide one lower than its axis title is long), and a notice says why
AT20 <- c("Uninfected culture01", "Phage X at a multi02", "Phage Y at a multi03", "Uninfected culture04")
rp <- run_case(AT20, function(e) { e$S(auc_orientation = "angled"); key_on(e) }, function(e) {
  said <- character(0); assign("showNotification", function(ui, ...) { said <<- c(said, as.character(ui)); invisible(NULL) }, envir = env); on.exit(assign("showNotification", function(ui, ...) invisible(NULL), envir = env))
  lapply(list(under_square = c("bottom", TRUE), under_wide = c("bottom", FALSE), beside_square = c("right", TRUE), beside_wide = c("right", FALSE)), function(v) {
    e$S(legend_position = v[1], panel_square = as.logical(v[2])); flush(e); said <<- character(0); seen <- srv(e, "guard_seen"); rm(list = ls(seen, all.names = TRUE), envir = seen); g <- srv(e, "fixed_figure")(srv(e, "generate_analysis_plot")("auc"), "auc")
    list(ink = edge_ink(g), top = edge_ink(g, side = "rows"), size = attr(g, "size_mm"), panel = attr(g, "panel_mm"), box = env$kc_with_scratch_device(function() srv(e, "guide_box_mm")(g)), said = paste(said, collapse = " ")) }) })
if (nzchar(Sys.getenv("KC_SHOW"))) print(rp)
check("20-character names slanted under the AUC figure with a key under or beside it: whole, with their key and axis title, on a figure larger than the page (square and wide panel)",
      all(vapply(rp, function(x) !any(x$ink) && !any(x$top) && !is.null(x$box) && x$size[2] > 65 && isTRUE(all.equal(unname(x$panel), c(65, 65))), NA)))
check("... and the notice names the key as well as the names", all(vapply(rp, function(x) grepl("sample names and the key leave too little room", x$said, fixed = TRUE), NA)))
# a key beside the figure that would leave the axes too little of the page is taken off, and a notice says so; where the page is
# given up (longer names) the figure has its key, and nothing says that it went
key_said <- function(names, lp) run_case(names, function(e) { e$S(selected_samples = e$v, auc_orientation = "angled"); key_on(e, lp) }, function(e) {
  said <- character(0); assign("showNotification", function(ui, ...) { said <<- c(said, as.character(ui)); invisible(NULL) }, envir = env); on.exit(assign("showNotification", function(ui, ...) invisible(NULL), envir = env))
  g <- srv(e, "fixed_figure")(srv(e, "generate_analysis_plot")("auc"), "auc"); list(size = attr(g, "size_mm"), key = !is.null(env$kc_with_scratch_device(function() srv(e, "guide_box_mm")(g))), off = any(grepl("key moved off the page", said, fixed = TRUE))) }, lys = LYS[seq_along(names)])
ks <- list(on_page = key_said(paste0(substr(MID30[1:3], 1, 23), sprintf("%02d", 1:3)), "right"), given_up = key_said(LONG[1:3], "bottom"))
if (nzchar(Sys.getenv("KC_SHOW"))) print(ks)
check("a key taken off the AUC figure's page is said to be; one that is drawn, as the page is given up, is not",
      isTRUE(all.equal(unname(ks$on_page$size), c(84, 65))) && !ks$on_page$key && ks$on_page$off && ks$given_up$size[2] > 65 && ks$given_up$key && !ks$given_up$off)
# a key of twelve names is not tried row by row
times <- NULL
suppressWarnings(testServer(app, {
  S <- session$setInputs; ingest_data(synth(sprintf("Strain %02d with phage at MOI %d", 1:12, 1:12), rep(LYS[1:4], 3)), "Demo"); do.call(S, env$APP_DEFAULTS)
  S(selected_samples = rv$od_vars, legend_position = "bottom", analysis_key_on_axis_figure = TRUE); session$flushReact(); p <- generate_analysis_plot("auc")
  n <- 0L; old <- env$kc_with_measure_device; assign("kc_with_measure_device", function(...) { n <<- n + 1L; old(...) }, envir = env); on.exit(assign("kc_with_measure_device", old, envir = env))
  count <- function(f) { n <<- 0L; f(); n }
  times <<- c(page = count(function() fixed_figure(p, "auc")), key = count(function() legend_key_for(legend_as_on_figure(p, "auc"))))
}))
if (nzchar(Sys.getenv("KC_SHOW"))) print(times)
check("a key of twelve names under the AUC figure: its rows are worked out from the names' lengths, not by drawing the figure for each number of rows (at most ten measurements)", all(times <= 10L))

# what was whole is not touched: slanted names that end in the blank beside a square panel on the AUC page, and legends that
# end inside the figure
rw <- run_case(MID30, function(e) e$S(auc_orientation = "angled"), function(e) { g <- srv(e, "fixed_figure")(srv(e, "generate_analysis_plot")("auc"), "auc"); list(ink = edge_ink(g), over = attr(g, "overhang_mm"), size = attr(g, "size_mm")) })
check("eight 30-character names beside a square panel on the AUC page: whole in the blank of the page, so no room is added and the panel stays in the middle",
      !any(rw$ink) && isTRUE(all.equal(unname(rw$over), c(0, 0))) && isTRUE(all.equal(unname(rw$size), c(84, 65))))
at_of <- function(demo) { out <- NULL
  suppressWarnings(testServer(app, { S <- session$setInputs; ingest_data(env$make_demo_data(demo), "Demo"); do.call(S, env$APP_DEFAULTS); S(selected_samples = rv$od_vars, legend_position = "bottom"); session$flushReact()
    g <- fixed_figure(generate_plot(), "main"); out <<- list(x = as.character(g$grobs[[which(g$layout$name == "guide-box-bottom")]]$vp$x), ink = edge_ink(g)) })); out }
wh <- at_of("resistance"); mv <- at_of("hours")
check("a legend that ends inside the figure stays centred on the panel; one that ends past the edge is moved", identical(wh$x, "0.5npc") && !any(wh$ink) && !identical(mv$x, "0.5npc") && !any(mv$ink))

# a legend with a frame round it: the frame is inside the figure too. Of these name lengths the frame ended past the edge
past <- function(g) { sz <- attr(g, "size_mm"); cap <- ragg::agg_capture(width = sz[1] + 20, height = sz[2], units = "mm", res = 200, background = "white"); on.exit(grDevices::dev.off())      # 10 mm more at each side
  grid::grid.newpage(); grid::pushViewport(grid::viewport(width = grid::unit(sz[1], "mm"), height = grid::unit(sz[2], "mm"), clip = "off")); grid::grid.draw(g); m <- cap(); x <- which(colSums(matrix(!(toupper(substr(m, 1, 7)) %in% c("#FFFFFF", "WHITE")), nrow(m))) > 0) / 200 * 25.4
  c(left = 10 - min(x), right = max(x) - 10 - sz[1]) }                             # how far the drawing reaches past the figure (mm; below 0 = blank)
under_main <- function(names, ...) { out <- NULL
  suppressWarnings(testServer(app, { S <- session$setInputs; ingest_data(synth(names, rep(LYS[1:4], 2)[seq_along(names)]), "Demo"); do.call(S, env$APP_DEFAULTS); S(selected_samples = rv$od_vars, legend_position = "bottom", ...); session$flushReact()
    out <<- past(fixed_figure(generate_plot(), "main")) })); out }
fr <- vapply(c(13, 15, 18), function(k) under_main(c("Buffer only", paste0("Kappa MOI 0.", strrep("1", k)), "Theta host", paste0("Zeta MOI 0.", strrep("1", k))), legend_box_border = TRUE, legend_background = "white"), numeric(2))
if (nzchar(Sys.getenv("KC_SHOW"))) print(fr)
check("a legend underneath with a frame round it: the frame is whole, half a millimetre or more from both edges", all(fr < -0.5))
# a name longer than the figure cannot be whole: the legend starts at the figure's edge (it was centred, and lost its keys)
lg <- under_main(paste(c("Uninfected control culture grown overnight in rich broth, diluted before the run", "Culture infected with phage lambda at a multiplicity of ten in the same rich broth"), 1:2))
if (nzchar(Sys.getenv("KC_SHOW"))) print(lg)
check("a legend whose names are longer than the figure starts inside it: its keys and the start of the names are seen, the end is not", lg[["left"]] < 0.05 && lg[["right"]] > 5)

# a key no number of rows can make short enough (a long legend title beside its names): one name a row at the most
rt1 <- run_case(SHORT, function(e) { e$S(legend_title = "A long title for the legend of this figure"); key_on(e, "bottom") }, function(e) {
  g <- srv(e, "fixed_figure")(srv(e, "generate_plot")(), "main"); list(box = env$kc_with_scratch_device(function() srv(e, "guide_box_mm")(g)), rows = attr(g, "kc_legend_wrap")$k) })
check("a key with a title as long as the figure is wide takes at most a row for each of its eight names (it took sixteen, half of them empty)", isTRUE(rt1$rows <= 8L) && rt1$box[2] < 60)

# names as long as the figure is wide (six samples under the OD rate): the drawn letters are longer than the legend's columns,
# which are measured on another device, so its end is taken from the names themselves
rl <- NULL
suppressWarnings(testServer(app, {
  S <- session$setInputs; ingest_data(env$make_demo_data("moi_series"), "Demo"); do.call(S, env$APP_DEFAULTS); S(selected_samples = rv$od_vars, legend_position = "bottom", analysis_key_on_axis_figure = TRUE)
  rl <<- lapply(c(od_rate = "od_rate", treatment_effects = "treatment_effects"), function(ty) { g <- fixed_figure(generate_analysis_plot(ty), ty); sz <- attr(g, "size_mm")
    cap <- ragg::agg_capture(width = sz[1], height = sz[2], units = "mm", res = 300, background = "white"); on.exit(grDevices::dev.off())
    grid::grid.newpage(); grid::grid.draw(g); m <- cap(); x <- which(colSums(matrix(!(toupper(substr(m, 1, 7)) %in% c("#FFFFFF", "WHITE")), nrow(m))) > 0)
    c(left = min(x) - 1, right = ncol(m) - max(x)) / 300 * 25.4 }) }))
if (nzchar(Sys.getenv("KC_SHOW"))) print(rl)
check("a legend almost as wide as the figure, and one under a figure with a wide axis: half a millimetre or more is blank at both edges", all(unlist(rl) >= 0.5))

# fitted to a journal column, and at the size of the export
rf <- run_case(LONG, function(e) { e$pick(e$v[1:4], e$v[5:8]); key_on(e); e$S(facet_size_mode = "fit_double") }, function(e) {
  fit <- both(e, function(ty, si) { g <- srv(e, "auc_composite")(ty); list(size = attr(g, "size_mm"), drawn = attr(g, "panel_mm"), measured = si$panel_mm, ink = edge_ink(g)) })
  tw <- env$journal_width_mm(srv(e, "sel1")("journal_family", "asm"), "double", 89)
  e$S(facet_size_mode = "each", panel_size_mode = "fit", export_units = "mm", export_width = 183, export_height = 80, legend_position = "right"); flush(e)
  list(fit = fit, tw = tw, off = isTRUE(attr(srv(e, "auc_composite")("metric_summary"), "kc_separate_key")), cell = srv(e, "auc_split_info")("metric_summary")$panel_mm) })
for (ty in names(rf$fit)) { x <- rf$fit[[ty]]
  check(sprintf("%s in panels fitted to a double column: the figure is the column's width with the long names whole, keys measured at the drawn size", ty),
        abs(x$size[1] - rf$tw) < 0.3 && !any(x$ink) && isTRUE(all.equal(unname(x$drawn), unname(x$measured), tolerance = 0.01))) }
check("at the size of the export a square panel's key is measured in a square", isTRUE(all.equal(rf$cell[1], rf$cell[2])))
MID <- paste0(c("Uninfected control cultu", "Phage X at a multiplicit", "Phage Y at a multiplicit", "Mock infection of heat k", "Second uninfected cultur", "Phage Z at a multiplicit", "Phage W at a multiplicit", "Mock infection by filter"))
MID <- paste0(substr(MID, 1, 22), " ", 1:8)
rx <- run_case(MID, function(e) { e$pick(e$v[1:4], e$v[5:8]); key_on(e, "right"); e$S(panel_size_mode = "fit", export_units = "mm", export_width = 183, export_height = 80) }, function(e)
  isTRUE(attr(srv(e, "auc_composite")("metric_summary"), "kc_separate_key")))
check("at the size of the export (183 x 80 mm, 24-character names) a key beside its panel stays in the figure: no room is counted that the names are not given", identical(rx, FALSE))

# a low, wide panel: the key has a clear place in two columns only
rc <- run_case(SHORT, function(e) { e$pick(e$v[1:4], e$v[5:8]); key_on(e); e$S(panel_square = FALSE, panel_width_mm = 65, panel_height_mm = 24, facet_size_mode = "each") }, function(e) {
  blocks <- function(q) { gt <- env$kc_with_scratch_device(function() ggplot2::ggplotGrob(q)); i <- which(grepl("^guide-box", gt$layout$name) & !vapply(gt$grobs, inherits, NA, "zeroGrob"))
    sum(vapply(i, function(k) sum(gt$grobs[[k]]$layout$name == "guides"), 0)) }
  out <- list()
  for (st in c("dot", "bar", "box", "violin")) { e$S(metric_style = st, auc_style = if (st == "bar") "bar" else "dot"); flush(e)
    out[[st]] <- both(e, function(ty, si) lapply(si$plots, function(z) { k <- srv(e, "legend_key_for")(srv(e, "legend_as_on_figure")(z, ty))
      list(cols = attr(z, "kc_key_place")$k %||% 1L, blocks = blocks(z), hits = e$hits_of(z, si$panel_mm), diff = max(abs(c(attr(k, "width_in"), attr(k, "height_in")) * 25.4 - 4 - srv(e, "legend_box_as_drawn")(z)))) })) }
  out })
flat <- unlist(unlist(rc, recursive = FALSE), recursive = FALSE)
if (nzchar(Sys.getenv("KC_SHOW"))) print(vapply(flat, function(x) c(x$cols, x$blocks, x$hits, x$diff), numeric(4)))
check("in a low, wide panel a key with no clear place in one column takes two, clear of the marks (points and mean bars)", all(vapply(flat[grepl("^dot", names(flat))], function(x) x$cols == 2L && x$hits == 0, NA)))
check("... in every style (dots, bars, boxes, violins) a key in two columns is one legend, and the downloaded key is the same size",
      all(vapply(names(rc), function(st) any(vapply(flat[startsWith(names(flat), st)], function(x) x$cols == 2L, NA)), NA)) && all(vapply(flat, function(x) x$blocks == 1 && x$diff < 0.5, NA)))

# a name wrapped onto lines in a panel's key opens its sample when it is clicked: the page's own function, run in node
rt <- htmltools::renderTags(env$ui); h <- paste(rt$head, rt$html)
js_fun <- function(name) {
  at <- regexpr(paste0("function ", name, "("), h, fixed = TRUE); if (at < 0) return(NULL)
  ch <- strsplit(substr(h, at, min(nchar(h), at + 60000L)), "")[[1]]; depth <- 0L; seen <- FALSE
  for (i in seq_along(ch)) { if (ch[i] == "{") { depth <- depth + 1L; seen <- TRUE } else if (ch[i] == "}") depth <- depth - 1L
    if (seen && depth == 0L) return(paste(ch[seq_len(i)], collapse = "")) }
  NULL
}
mark <- js_fun("kcMarkAfig"); wrapped <- js_fun("kcMarkWrapped"); norm <- js_fun("kcNorm"); in_panels <- js_fun("kcTextPanels")   # (v2.52.1)
check("the analysis figure marks the lines of a wrapped name after the names and titles", !is.null(mark) && grepl("kcMarkWrapped(host, ss, look);", mark, fixed = TRUE) &&
        regexpr("want.push", mark, fixed = TRUE) < regexpr("kcMarkWrapped(host, ss, look);", mark, fixed = TRUE))
node <- Sys.which("node"); if (!nzchar(node) && file.exists(path.expand("~/.local/bin/node"))) node <- path.expand("~/.local/bin/node")
if (!nzchar(node) || is.null(mark) || is.null(wrapped) || is.null(norm)) cat("SKIP: node is not installed: the page function is not run (3 checks)\n") else {
  js <- c(norm, wrapped, in_panels, mark, '
function E(s, x, y, w, h) { var a = {}; return {textContent: s, a: a, getAttribute: function(k) { return a[k] === undefined ? null : a[k]; }, hasAttribute: function(k) { return a[k] !== undefined; },
  setAttribute: function(k, v) { a[k] = v; }, removeAttribute: function(k) { delete a[k]; }, classList: {add: function() {}, remove: function() {}}, getBBox: function() { return {x: x, y: y, width: w, height: h}; }}; }
// one panel (200 x 200 at 120, 10) with its names on the left, the first wrapped on the axis too; the key inside it
var els = [E("Uninfected culture,",20,30,90,9), E("no phage added",45,40,65,9), E("Phage X",75,80,35,9), E("Uninfected culture,",160,100,90,9), E("no phage added",160,110,65,9), E("Phage X",160,125,35,9), E("AUC (min)",190,225,60,11)];
var svg = {viewBox: {baseVal: {width: 330, height: 240}}, querySelectorAll: function(q) { return q === "text" ? els : els.filter(function(e) { return e.a["data-kc"] === "sample"; }); }};
var host = {querySelector: function() { return svg; }, querySelectorAll: function() { return els; }}, document = {getElementById: function() { return host; }};
function kcAfigData() { return {ids: {title: "ti", xlab: "xl", ylab: "yl"}, title: "", xlab: "AUC (min)", ylab: "", flipped: true}; }
function kcSamples() { return [{name: "Uninfected culture, no phage added", id: "a"}, {name: "Phage X", id: "b"}]; }
function kcRects() { return []; } function kcMeasuredBoxes() { return [{x: 120, y: 10, w: 200, h: 200}]; }
kcMarkAfig();
console.log(JSON.stringify(els.map(function(e) { return [e.a["data-kc"] || "-", e.a["data-kc-id"] || "-", e.a["data-kc-more"] || "-", e.a["data-kc-axis"] || "-"].join("/"); })));')
  f <- tempfile(fileext = ".js"); writeLines(enc2utf8(js), f, useBytes = TRUE)
  res <- tryCatch(jsonlite::fromJSON(paste(system2(node, shQuote(f), stdout = TRUE, stderr = TRUE), collapse = "\n")), error = function(e) NULL)
  if (nzchar(Sys.getenv("KC_SHOW"))) print(res)
  check("both lines of a wrapped name in the key open that sample, the second as a further line", identical(res[4:5], c("sample/a/-/-", "sample/a/1/-")))
  check("a whole name in the key and on the axis as before, the one on the axis marked as such", identical(res[c(3, 6)], c("sample/b/-/1", "sample/b/-/-")))
  check("the axis title is still the axis title", identical(res[7], "xl/-/-/-"))
}
cat(sprintf("\nSummary: %d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
