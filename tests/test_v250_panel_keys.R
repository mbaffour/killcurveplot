# ============================================================================
# v2.50.0: keys clear of the curves in the main figure's own Panels mode
#   - a legend in each panel: a key that the emptiest corner put over its panel's curves moves to a clear place inside
#     that panel (up to three columns, a key wider than the panel wrapped), measured against the size the panel is
#     drawn at. A panel with a legend place of its own is left as set. A GIF frame has the finished panel's key place.
#   - a panel with no clear place does not draw its key in the figure when another panel names the same samples, drawn
#     the same way; alone it keeps its key. The note under the figure says which panels; there is no pop-up.
#   - one legend for the figure: the key is measured against the panel that owns its corner; another clear corner, then
#     two or three columns, and with no clear corner the key goes beside the block of panels.
# Built-in demo data only.
# Run from the repository root:  Rscript tests/test_v250_panel_keys.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v250_panel_keys.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
options(killcurve.themes_dir = file.path(tempdir(), paste0("kc_pk_", Sys.getpid())))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
check("APP_VERSION is 2.50.0 or later", package_version(env$APP_VERSION) >= "2.50.0")
`%||%` <- function(a, b) if (is.null(a)) b else a

NOTES <- character(0)
env$showNotification <- function(ui, ...) { NOTES <<- c(NOTES, paste(as.character(ui), collapse = " ")); invisible(NULL) }
count_in <- function(lines, what) sum(lengths(regmatches(lines, gregexpr(what, lines, fixed = TRUE))))

# one session per case: the settings of one case never reach the next
run_case <- function(setup, read) {
  out <- NULL
  suppressWarnings(testServer(app, {
    S <- session$setInputs
    ingest_data(env$make_demo_data("moi_series"), "Demo"); do.call(S, env$APP_DEFAULTS)
    v <- rv$od_vars; S(selected_samples = v, metrics_ref_sample = v[1], export_format = "svg"); session$flushReact()
    pick <- function(n1, s1, n2, s2) { S(facet_by_group = TRUE, facet_source = "pick", facet_n_panels = 2); session$flushReact()
      S(panelpick_1_name = n1, panelpick_1_samples = s1, panelpick_2_name = n2, panelpick_2_samples = s2); session$flushReact() }
    cfg <- function(g, ...) { a <- list(...); names(a) <- vapply(names(a), function(f) panel_cfg_id(g, f), ""); do.call(S, a); session$flushReact() }
    pos <- function(p) as.character(ggplot2::calc_element("legend.position", ggplot2::theme_get() + p$theme))[1]
    # how many plotted things lie under a panel's key, measured as the figure draws the panel
    under <- function(p, pmm) { if (!identical(pos(p), "inside")) return(NA_integer_)
      b <- ggplot_build(p); sz <- legend_box_as_drawn(p); j <- p$theme$legend.justification.inside
      env$legend_spot_hits(figure_obstacles(b, pmm), sz[1] / pmm[1], sz[2] / pmm[2], j[1], j[2]) }
    note <- function() tryCatch(gsub("\\s+", " ", gsub("<[^>]+>", "", paste(unlist(output$panel_key_note$html), collapse = " "))), error = function(e) "")
    state <- function() { pl <- main_group_plots(2L); pmm <- main_panel_mm(pl); pc <- panel_composite(pl)
      list(pl = pl, pmm = pmm, pos = vapply(pl, pos, ""), just = lapply(pl, function(z) z$theme$legend.justification.inside),
           place = lapply(pl, attr, "kc_key_place"), crowded = vapply(pl, function(z) isTRUE(attr(z, "kc_key_crowded")), NA),
           under = vapply(pl, under, 0, pmm = pmm), hidden = attr(pc, "key_hidden"), crowded_fig = attr(pc, "key_crowded"), drawn_mm = attr(pc, "panel_mm"), note = note()) }
    environment(setup) <- environment(); environment(read) <- environment()
    setup(); session$flushReact(); out <<- read()
  }))
  out
}

cat("\n--- a legend in each panel ---\n")
A <- run_case(function() pick("All", v, "First three", v[1:3]), function() {
  st <- state()
  S(gif_panel_mode = "together", gif_order = v, gif_what = ".figure"); g <- gif_plan(v)
  fr <- main_group_plots(2L, frame = g$spec[[2]])
  st$frame_just <- fr[[1]]$theme$legend.justification.inside; st$frame_pos <- pos(fr[[1]]); st$frame_n <- length(unique(as.character(fr[[1]]$data$variable)))
  st$svg <- readLines(output$downloadPlot, warn = FALSE); st$v <- v
  st })
check("the six-sample panel's key is inside its panel, clear of everything the panel draws, in two columns",
      identical(A$pos[[1]], "inside") && identical(as.integer(A$under[[1]]), 0L) && identical(A$place[[1]]$k, 2L))
check("the three-sample panel, whose key covered nothing, is left exactly as it was", is.null(A$place[[2]]) && identical(as.numeric(A$just[[2]]), c(0, 1)) && identical(as.integer(A$under[[2]]), 0L))
check("no panel is marked, no key is dropped, nothing is said under the figure", !any(A$crowded) && !length(A$hidden) && !length(A$crowded_fig) && !nzchar(trimws(A$note)))
check("the figure names the first sample in both keys", identical(count_in(A$svg, ">Uninfected<"), 2L))
check("a GIF frame of that panel (two samples so far) has the finished panel's key place", A$frame_n == 2L && identical(A$frame_pos, "inside") &&
        isTRUE(all.equal(as.numeric(A$frame_just), as.numeric(A$just[[1]]))))

B <- run_case(function() { a <- list(facet_source = "manual", facet_by_group = TRUE, facet_legends = "each"); ids <- vapply(v, env$safe_id, "")
  for (i in seq_along(v)) a[[paste0("facet_of_", ids[i])]] <- rep(c("Low MOI", "High MOI"), each = 3)[i]; do.call(S, a) }, function() state())
check("two panels whose keys cover nothing: neither is moved", all(vapply(B$place, is.null, NA)) && all(B$under == 0L) && !any(B$crowded) && !nzchar(trimws(B$note)))

C <- run_case(function() { pick("All", v, "First three", v[1:3]); cfg("All", legend = "inside-top-right") }, function() state())
check("a panel with a legend place of its own keeps it, even over its curves", is.null(C$place[[1]]) && identical(as.numeric(C$just[[1]]), c(1, 1)) && C$under[[1]] > 0L && !C$crowded[[1]])

C2 <- run_case(function() { pick("All", v, "First three", v[1:3]); cfg("All", legend_ncol = 1) }, function() state())
check("a panel's own columns are kept, one column included (the corner of its legend dragged back to one)",
      identical(C2$pos[[1]], "inside") && (is.null(C2$place[[1]]) || identical(C2$place[[1]]$k, 1L)))

cat("\n--- a panel with no clear place ---\n")
D <- run_case(function() { pick("Whole run", v, "First hour", v); cfg("First hour", xmax = 60); S(y_scale_type = "linear") }, function() {
  st <- state(); st$svg <- readLines(output$downloadPlot, warn = FALSE)
  S(panel_one_pick = "Whole run"); st$alone <- readLines(output$downloadPanelOne, warn = FALSE)
  S(gif_panel_mode = "together", gif_order = v, gif_what = ".figure"); g <- gif_plan(v)
  st$frame_hidden <- attr(panel_composite(main_group_plots(2L, frame = g$spec[[1]])), "key_hidden")
  S(compose_panels = "main"); session$flushReact(); ci <- compose_info(); st$compose_hidden <- ci$key_hidden; st$compose_n <- ci$n
  st })
check("the whole-run panel (six curves on a linear axis) has no clear place for its key", D$crowded[[1]] && D$under[[1]] > 0L && !D$crowded[[2]] && identical(as.integer(D$under[[2]]), 0L))
check("the panel itself keeps its key", identical(D$pos[[1]], "inside"))
check("in the figure it does not draw it: the other panel names the same samples, drawn the same way",
      identical(names(D$hidden), "main_by_group:Whole run") && identical(unname(D$hidden), "main_by_group:First hour") && !length(D$crowded_fig))
check("the figure names the first sample once", identical(count_in(D$svg, ">Uninfected<"), 1L))
check("the panel downloaded on its own names it too: alone it keeps its key", identical(count_in(D$alone, ">Uninfected<"), 1L))
check("the note under the figure says so, by the panels' names", grepl("Panel 'Whole run' shows no key in this figure", D$note, fixed = TRUE) &&
        grepl("panel 'First hour' names the same samples", D$note, fixed = TRUE) && !grepl("covers the least", D$note, fixed = TRUE))
check("a GIF frame hides the key the finished figure hides", identical(names(D$frame_hidden), "main_by_group:Whole run"))
check("the composed figure treats the two panels the same way", D$compose_n == 2L && identical(unname(D$compose_hidden), "b") && identical(names(D$compose_hidden), "a"))

E <- run_case(function() { pick("Whole run", v, "First hour", v); cfg("First hour", xmax = 60); S(y_scale_type = "linear")
  a <- list(); a[[panel_smp_id("First hour", v[2], "shape")]] <- "18"; do.call(S, a) }, function() state())
check("a sample drawn with another marker in the other panel: the key stays, where it covers the least, and the note says so",
      E$crowded[[1]] && !length(E$hidden) && identical(E$crowded_fig, "main_by_group:Whole run") && grepl("No place inside panel 'Whole run' is clear", E$note, fixed = TRUE))

G <- run_case(function() { pick("All", v, "First three", v[1:3]); S(y_scale_type = "linear") }, function() state())
check("a panel with no clear place whose samples no other panel names keeps its key", G$crowded[[1]] && !length(G$hidden) && identical(G$pos[[1]], "inside"))
check("no pop-up in any of these cases", !any(grepl("clear of", NOTES, fixed = TRUE)))

cat("\n--- the size the panel is drawn at ---\n")
H <- run_case(function() { pick("All", v, "First three", v[1:3]); S(facet_size_mode = "share", panel_square = FALSE) }, function() { st <- state(); st$d <- panel_dims_mm("main"); st })
check("panels sharing the panel area are measured at their share of it", isTRUE(all.equal(as.numeric(H$pmm), as.numeric(H$d) / c(2, 1))) && isTRUE(all.equal(as.numeric(H$pmm), as.numeric(H$drawn_mm))))
I <- run_case(function() { pick("All", v, "First three", v[1:3]); S(facet_size_mode = "fit_double") }, function() state())
check("panels fitted to a journal column are measured at the size they are drawn at", isTRUE(all.equal(as.numeric(I$pmm), as.numeric(I$drawn_mm), tolerance = 1e-6)))

cat("\n--- one legend for the figure ---\n")
shared_state <- function() { p <- generate_plot(); list(pos = pos(p), just = p$theme$legend.justification.inside, seen = key_place_seen[[".main:shared"]],
                                                          ncol = length(unique(ggplot_build(p)$layout$layout$COL)), note = note()) }
busy <- function(S, v) S(selected_samples = v[1:5], facet_by_group = TRUE, facet_source = "each", facet_every = v[1], facet_legends = "shared", custom_y_limits = TRUE, y_min = 0.03, y_max = 2)
J <- run_case(function() busy(S, v), shared_state)
check("four panels, the first one busy at the top left: the one key goes to a clear place inside the block of panels",
      identical(J$pos, "inside") && !isTRUE(J$seen$same) && identical(J$seen$corner, "custom") && !isTRUE(all.equal(as.numeric(J$just), c(0, 1))))
K <- run_case(function() { busy(S, v); S(legend_position = "inside-top-left") }, shared_state)
check("a corner chosen under Legend position is kept", identical(K$pos, "inside") && identical(as.numeric(K$just), c(0, 1)))
L <- run_case(function() { busy(S, v); S(panel_size_mode = "fit") }, shared_state)
check("panels too small for the key (it never lies across two panels): the key goes beside the block of panels", identical(L$pos, "right") && identical(L$seen$corner, "right"))
M <- run_case(function() { a <- list(facet_source = "manual", facet_by_group = TRUE, facet_legends = "shared"); ids <- vapply(v, env$safe_id, "")
  for (i in seq_along(v)) a[[paste0("facet_of_", ids[i])]] <- rep(c("Low MOI", "High MOI"), each = 3)[i]; do.call(S, a) }, shared_state)
check("a key that covers nothing stays in the corner it had", identical(M$pos, "inside") && isTRUE(M$seen$same) && !nzchar(trimws(M$note)))

cat("\n--- one figure, no panels ---\n")
N <- run_case(function() NULL, function() list(note = note(), pos = pos(generate_plot())))
check("a figure that is not split into panels has no note and its key as before", !nzchar(trimws(N$note)) && N$pos %in% c("inside", "right"))

cat(sprintf("\nSummary: %d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
