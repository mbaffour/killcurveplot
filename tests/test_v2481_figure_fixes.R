# ============================================================================
# v2.48.1: figure fixes from the 2026-12-24 review of every figure
#   - the AUC figure keeps its panel when sample names are long (the figure grows; it used to shrink to a sliver)
#   - analysis figures with a time axis are ticked as the main figure (0 / 60 / 120 ..., not 0 / 50 / 100)
#   - the per-time comparison's end labels are stacked, never printed over each other; no tick past the last reading
#   - the phenotype heatmap's turned column names are one line each
# Built-in demo data only (one sample renamed to a long made-up name).
# Run from the repository root:  Rscript tests/test_v2481_figure_fixes.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v2481_figure_fixes.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
options(killcurve.themes_dir = file.path(tempdir(), paste0("kc_ff_", Sys.getpid())))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
check("APP_VERSION is 2.48.1 or later", package_version(env$APP_VERSION) >= "2.48.1")

cat("\n--- tick helper ---\n")
check("a step with a cap draws no tick past the cap", identical(env$afig_step_breaks(60, cap = 240)(c(-5, 390)), c(0, 60, 120, 180, 240)) &&
        identical(env$afig_step_breaks(60)(c(-5, 390)), seq(0, 360, by = 60)))

b_short <- tryCatch(env$afig_step_breaks(60)(c(10, 50)), error = function(e) NULL)
check("a short axis with no multiple of the step inside it gets ggplot's ticks (it used to stop the figure)",
      is.numeric(b_short) && length(b_short) >= 2L && all(b_short >= 10 & b_short <= 50))
check("the main figure's step is used only when it gives two ticks or more; a typed step is kept as typed",
      !identical(env$afig_step_breaks(60, 240, 2L)(c(7, 100)), 60) && identical(env$afig_step_breaks(60)(c(7, 100)), 60))

xb <- function(p) { br <- ggplot_build(p)$layout$panel_params[[1]]$x$breaks; br[!is.na(br)] }
R <- list()
suppressWarnings(testServer(app, {
  S <- session$setInputs
  ingest_data(env$make_demo_data("moi_series"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; S(selected_samples = v, metrics_ref_sample = v[1], export_format = "svg"); session$flushReact()
  R$main <- xb(generate_plot()); R$tmax <- max(prepare_plot_data()$time)
  for (ty in env$MAIN_TICK_FIGURES) { S(analysis_type = ty); p <- generate_analysis_plot(ty); R$ticks[[ty]] <- if (is_placeholder_plot(p)) NA else xb(p) }
  S(analysis_type = "replicate_facets"); R$facets <- xb(generate_analysis_plot("replicate_facets"))
  S(x_tick_interval = 30, analysis_type = "normalized"); R$typed <- xb(generate_analysis_plot("normalized")); S(x_tick_interval = NA)
  S(use_advanced_ticks = FALSE); R$plain <- xb(generate_analysis_plot("normalized")); S(use_advanced_ticks = TRUE)
  S(analysis_type = "per_time"); pt <- generate_analysis_plot("per_time")
  R$pt_layers <- vapply(pt$layers, function(l) class(l$geom)[1], "")
  b <- ggplot_build(pt); li <- max(which(R$pt_layers == "GeomText")); d <- b$data[[li]]
  R$lab <- data.frame(label = trimws(d$label), y = d$y, x = d$x); R$yr <- b$layout$panel_params[[1]]$y.range
  R$line_pt <- nin("legend_font_size", 14) * 0.3528 * 1.2 / nin("panel_height_mm", nin("panel_width_mm", 65)); R$names <- unname(resolve_aesthetics(v)$leg_labels)
  # the figure's own settings: a panel 40 mm high, a linear y axis with a typed range, its own tick step
  S(y_scale_type = "linear", afig_per_time__panel_h = 40, afig_per_time__ymin = 0, afig_per_time__ymax = 2, afig_per_time__xstep = 45); session$flushReact()
  pt2 <- generate_analysis_plot("per_time"); b2 <- ggplot_build(pt2); l2 <- max(which(vapply(pt2$layers, function(l) class(l$geom)[1], "") == "GeomText"))
  R$own <- list(y = b2$data[[l2]]$y, yr = b2$layout$panel_params[[1]]$y.range, x = xb(pt2), line = nin("legend_font_size", 14) * 0.3528 * 1.2 / 40, ph = panel_dims_mm("per_time")[2])
  S(y_scale_type = "log", afig_per_time__panel_h = NA, afig_per_time__ymin = NA, afig_per_time__ymax = NA, afig_per_time__xstep = NA); session$flushReact()
  S(analysis_type = "phenotype_heatmap"); ph <- generate_analysis_plot("phenotype_heatmap")
  R$ph_labs <- as.character(ggplot_build(ph)$layout$panel_params[[1]]$x$get_labels()); R$ph_n <- length(unique(ph$data$metric))
  R <<- R
}))
ok <- !vapply(R$ticks, function(x) length(x) == 1L && is.na(x), NA)
check("every analysis figure with a time axis is drawn (none is a placeholder)", all(ok))
check("their ticks are the main figure's (multiples of its step, none past the last reading)",
      all(vapply(R$ticks[ok], function(x) length(x) >= 2L && all(x %in% R$main) && max(x) <= ceiling(R$tmax / 60) * 60, NA)) && all(diff(R$main) == 60))
check("the small multiples keep their own three ticks per panel", !all(R$facets %in% R$main) || length(R$facets) <= 3L)
check("a typed tick interval of the main figure is followed", length(R$typed) >= 4L && all(R$typed %% 30 == 0) && any(R$typed %% 60 != 0))
check("with the main figure's ticks left to ggplot, the analysis figure's are too", !identical(R$plain, R$typed) && length(R$plain) >= 2L)
check("per-time comparison: the end labels are plain text placed by the app (no repelled labels)", !any(grepl("Repel", R$pt_layers)) && nrow(R$lab) == 6L && setequal(R$lab$label, R$names))
gap <- diff(sort(R$lab$y)) / diff(R$yr)
check("every end label is at least one line of text from the next (six curves, four ending together at the floor)", all(gap >= R$line_pt * 0.98) && all(R$lab$y > R$yr[1] & R$lab$y < R$yr[2]))
check("the figure's own settings are read (panel 40 mm high, y to 2, a tick every 45 min)", isTRUE(all.equal(R$own$ph, 40)) && isTRUE(all.equal(R$own$yr, c(0, 2))))
check("the figure's own tick step wins over the main figure's, and draws no tick in the label area past the last reading", length(R$own$x) >= 3L && all(R$own$x %% 45 == 0) && any(R$own$x %% 60 != 0) && max(R$own$x) <= ceiling(R$tmax / 45) * 45)
check("its own panel height and a typed linear y range: the end labels are still a line apart, inside the panel",
      all(diff(sort(R$own$y)) / diff(R$own$yr) >= R$own$line * 0.98) && all(R$own$y > R$own$yr[1] & R$own$y < R$own$yr[2]))
check("phenotype heatmap: more than four metrics are turned, each name on one line", R$ph_n > 4L && length(R$ph_labs) == R$ph_n && !any(grepl("\n", R$ph_labs, fixed = TRUE)))

cat("\n--- the AUC figure with long sample names ---\n")
A <- list()
for (k in c("short", "long")) {
  dat <- env$make_demo_data("lysis"); u <- unique(names(dat)[-1])
  if (k == "long") names(dat)[names(dat) == u[2]] <- "Host strain K-12 with lytic phage (MOI 10, added at 30 min)"
  suppressWarnings(testServer(app, {
    S <- session$setInputs; ingest_data(dat, "Demo"); do.call(S, env$APP_DEFAULTS)
    v <- rv$od_vars; S(selected_samples = v, metrics_ref_sample = v[1], export_format = "svg", analysis_type = "auc"); session$flushReact()
    p <- generate_analysis_plot("auc"); g <- fixed_figure(p, "auc"); lay <- g$layout[grepl("^panel", g$layout$name), , drop = FALSE]
    A[[k]] <<- list(size = attr(g, "size_mm"), page = c(journal_target_width(), nin("journal_height_mm", 65)), set = panel_dims_mm("auc"),
                    panel = env$kc_with_scratch_device(function() c(grid::convertWidth(sum(g$widths[unique(lay$l)]), "mm", valueOnly = TRUE), grid::convertHeight(sum(g$heights[unique(lay$t)]), "mm", valueOnly = TRUE))),
                    names = as.character(ggplot_build(p)$layout$panel_params[[1]]$y$get_labels() %||% ggplot_build(p)$layout$panel_params[[1]]$x$get_labels()))
  }))
}
check("short names: the AUC figure stays on the journal page, as before", isTRUE(all.equal(as.numeric(A$short$size), as.numeric(A$short$page), tolerance = 1e-6)))
check("a 59-character name: the panel keeps its set size and the figure grows past the page",
      abs(A$long$panel[1] - A$long$set[1]) < 0.5 && abs(A$long$panel[2] - A$long$set[2]) < 0.5 && A$long$size[1] > A$long$page[1] + 20)
check("the long name is on the figure in full", any(grepl("added at 30 min)", A$long$names, fixed = TRUE)))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0) quit(status = 1)
