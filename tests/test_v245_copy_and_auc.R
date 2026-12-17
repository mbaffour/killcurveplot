# ============================================================================
# v2.45.0: copy the data; the AUC figure's labels and axis; the AUC figure and a one-metric summary in the main
# figure's panels.
#   - kc_tsv(): a table as tab-separated text (header, one line per row, empty cells for missing values); the loaded
#     data copied this way pastes back through Data > Enter data as the same table
#   - Copy data on a figure: the main figure's means and error bars; the AUC figure's replicate areas and means
#   - a Copy table button on every table drawn on the page
#   - sample names laid out from their measured widths (wrapped onto two lines, never staggered); the AUC axis from 0
#   - with the main figure split into panels the AUC figure (and a metric summary of one metric) has the same panels,
#     one shared value axis, the whole figure or one panel, a key and a legend text for each
#   - the metric summary puts each metric's name on its value axis (a real y-axis title for one metric)
#   - a file saved before v2.45 keeps the AUC figure as it was
# Run from the repository root:  Rscript tests/test_v245_copy_and_auc.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v245_copy_and_auc.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
src <- paste(readLines("Lysis_Curve_App_v28.R", warn = FALSE), collapse = "\n")
check("APP_VERSION is 2.45.0 or later", package_version(env$APP_VERSION) >= "2.45.0")

cat("\n--- tab-separated text ---\n")
d0 <- data.frame(Time = c(0, 15.5), WT = c(0.05, NA), Note = c("a\tb", "=SUM(A1)"), check.names = FALSE, stringsAsFactors = FALSE)
t0 <- env$kc_tsv(d0); l0 <- strsplit(t0, "\n", fixed = TRUE)[[1]]
check("a header row and one line per row, tab-separated", identical(l0[1], "Time\tWT\tNote") && length(l0) == 3L)
check("a missing value is an empty cell; a tab inside a cell becomes a space", identical(l0[2], "0\t0.05\ta b") && startsWith(l0[3], "15.5\t\t"))
check("a cell a spreadsheet would run as a formula is defused, as in the CSV downloads", identical(strsplit(l0[3], "\t", fixed = TRUE)[[1]][3], " =SUM(A1)"))
t2 <- env$kc_tsv(list(One = data.frame(a = 1), Two = data.frame(b = 2)))
check("several tables: each under its name, a blank line between", identical(t2, "One\na\n1\n\nTwo\nb\n2\n"))
check("figure numbers are rounded to the digits asked for; the data itself is not",
      identical(env$kc_tsv(data.frame(x = 0.123456789123), digits = 6), "x\n0.123457\n") && identical(env$kc_tsv(data.frame(x = 0.123456789123)), "x\n0.123456789123\n"))

cat("\n--- sample names from their measured widths ---\n")
w <- env$text_width_mm(c("Uninfected", "A much longer sample name"), 7, "")
check("a longer name measures wider", length(w) == 2L && all(is.finite(w)) && w[2] > w[1] && w[1] > 0)
la <- env$axis_name_layout(c("WT", "Mutant"), 20, 7, "")
check("names that fit stay horizontal, unchanged", isTRUE(la$fits) && la$angle == 0 && identical(unname(la$labels), c("WT", "Mutant")))
lb <- env$axis_name_layout(c("Uninfected", "Phage MOI 0.1"), max(w[1] + 2, env$text_width_mm("Phage MOI", 7, "") + 2), 7, "")
check("a name too wide for its slot goes onto two lines at a space", isTRUE(lb$fits) && lb$angle == 0 && grepl("\n", lb$labels[["Phage MOI 0.1"]], fixed = TRUE) &&
      identical(gsub("\n", " ", lb$labels[["Phage MOI 0.1"]], fixed = TRUE), "Phage MOI 0.1"))
lc <- env$axis_name_layout(c("Averyveryverylongsinglewordname", "B"), 8, 7, "")
check("names that cannot fit are turned 45 degrees, never staggered", !isTRUE(lc$fits) && lc$angle == 45)
check("'angled' and 'vertical' are honoured", env$axis_name_layout("WT", 50, 7, "", "angled")$angle == 45 && env$axis_name_layout("WT", 50, 7, "", "vertical")$angle == 90)
check("the staggered two-row names are gone from the sample-named figures", !grepl("guide_axis(n.dodge = 2)", src, fixed = TRUE))

r <- new.env()
suppressWarnings(testServer(app, {
  S <- session$setInputs
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; r$v <- v; S(selected_samples = v, metrics_ref_sample = v[1], export_format = "svg", analysis_type = "auc")
  r$defaults <- c(zero = isTRUE(env$APP_DEFAULTS$auc_zero), panels = isTRUE(env$APP_DEFAULTS$analysis_panels))

  # --- the loaded data, copied and pasted back ---
  r$od_tsv <- env$kc_tsv(rv$data); r$od <- rv$data
  r$back <- env$parse_pasted_text(r$od_tsv, "auto")

  # --- the main figure's numbers ---
  r$main <- figure_data_table("main"); r$pd <- prepare_plot_data()

  # --- the AUC figure: one panel ---
  p1 <- generate_analysis_plot("auc")
  r$one_split <- isTRUE(attr(p1, "kc_auc_split")); r$one_ylim <- ggplot2::ggplot_build(p1)$layout$panel_scales_y[[1]]$range$range
  r$auc_tab <- figure_data_table("analysis"); r$auc_rep <- s22_auc_current()$replicates
  S(auc_zero = FALSE); r$nozero_ylim <- ggplot2::ggplot_build(generate_analysis_plot("auc"))$layout$panel_scales_y[[1]]$range$range
  S(auc_zero = TRUE)
  r$auto_flip <- inherits(generate_analysis_plot("auc")$coordinates, "CoordFlip")   # three short names, Automatic
  S(auc_orientation = "left");   r$left <- inherits(generate_analysis_plot("auc")$coordinates, "CoordFlip")
  S(auc_orientation = "angled"); pa <- generate_analysis_plot("auc"); r$angled_flip <- inherits(pa$coordinates, "CoordFlip")
  S(auc_orientation = "auto")

  # --- the AUC figure in the main figure's panels ---
  S(facet_by_group = TRUE, facet_source = "pick", facet_legends = "each", facet_n_panels = 2,
    panelpick_1_name = "Controls", panelpick_1_samples = v[1:2], panelpick_2_name = "Low MOI", panelpick_2_samples = v[c(1, 3)])
  S(kc_panel_sample_edit = list(panel = "Low MOI", sample = v[3], field = "color", value = "#ff00ff", n = 1))
  si <- auc_split_info("auc"); r$si_names <- names(si$plots); r$si_levels <- si$levels
  rng <- lapply(si$plots, function(z) ggplot2::ggplot_build(z)$layout$panel_scales_y[[1]]$range$range)
  r$ranges <- rng
  r$p_samples <- lapply(si$plots, function(z) as.character(unique(z$data$sample)))
  r$p_titles <- vapply(si$plots, function(z) env$label_plain_text(z$labels$title), "")
  e2 <- figure_key_entries(si$plots[[2]]); r$p2_cols <- toupper(e2$colour); r$p2_labs <- e2$label
  p2 <- generate_analysis_plot("auc"); r$split <- isTRUE(attr(p2, "kc_auc_split"))
  r$whole <- fixed_mode(); obj <- analysis_plot_obj(); r$obj_cls <- class(obj)[1]; r$obj_n <- attr(obj, "n_panels")
  r$whole_mm <- attr(obj, "size_mm")
  pa1 <- panel_alone("Low MOI", si$plots, kind = "auc"); r$alone_mm <- attr(pa1$fig, "size_mm"); r$alone_in <- pa1$size_in
  r$key_whole <- legend_key_for(p2); r$key_one <- legend_key_for(legend_as_on_figure(si$plots[[2]], "auc"))
  r$text_whole <- figure_legend_text_for(p2)
  sn <- canvas_snapshot("analysis", "main_by_group:Low MOI", "bundle"); r$snap_text <- sn$text; r$snap_key <- !is.null(sn$key); r$snap_stem <- sn$stem
  r$tab_split <- figure_data_table("analysis"); r$tab_one <- figure_data_table("analysis", "main_by_group:Low MOI")
  f <- tempfile(fileext = ".svg"); canvas_write(canvas_snapshot("analysis", "main_by_group:Low MOI", "image"), "image", f, "svg", editable = FALSE)
  r$one_svg <- paste(readLines(f, warn = FALSE), collapse = "\n"); unlink(f)
  # the control drawn in another panel is said
  S(panelpick_2_samples = v[3]); r$note_other <- unlist(lapply(auc_split_info("auc")$plots, function(z) attr(z, "figure_note")))
  S(panelpick_2_samples = v[c(1, 3)])

  # --- a metric summary of one metric has the panels too; of two metrics it does not ---
  S(analysis_type = "metric_summary", analysis_metrics = "max_od")
  sm <- auc_split_info("metric_summary"); r$ms_n <- length(sm$plots)
  r$ms_ranges <- lapply(sm$plots, function(z) ggplot2::ggplot_build(z)$layout$panel_scales_y[[1]]$range$range)
  r$ms_ylab <- env$label_plain_text(sm$plots[[1]]$labels$y)
  r$ms_obj_n <- attr(analysis_plot_obj(), "n_panels")
  S(analysis_metrics = c("max_od", "lysis_time")); r$ms_two <- is.null(auc_split_info("metric_summary"))
  S(analysis_metrics = "max_od")

  # --- the metric's name on its value axis (not above the panel) ---
  S(facet_by_group = FALSE)
  strip_of <- function(p) { g <- ggplot2::ggplotGrob(p); list(left = any(grepl("^strip-l", g$layout$name)), top = any(grepl("^strip-t", g$layout$name)),
                                                              y = env$label_plain_text(p$labels$y), shown = !inherits(ggplot2::calc_element("strip.text", ggplot2::theme_get() + p$theme), "element_blank")) }
  r$ax_one <- strip_of(generate_analysis_plot("metric_summary"))
  S(afig_metric_summary__ylab = "Highest OD reached"); r$ax_own <- env$label_plain_text(generate_analysis_plot("metric_summary")$labels$y)
  S(afig_metric_summary__ylab = "")
  S(analysis_metrics = c("auc", "lysis_time")); r$ax_two <- strip_of(generate_analysis_plot("metric_summary"))
  S(metric_label_axis = FALSE); r$ax_off <- strip_of(generate_analysis_plot("metric_summary")); S(metric_label_axis = TRUE)
  S(analysis_metrics = "max_od", facet_by_group = TRUE)

  # --- the switch off, and a composed figure: one panel ---
  S(analysis_type = "auc", analysis_panels = FALSE)
  r$off <- is.null(auc_split_info("auc")) && !isTRUE(attr(generate_analysis_plot("auc"), "kc_auc_split"))
  S(analysis_panels = TRUE)
}))

cat("\n--- copy the data ---\n")
check("the copied data has every row and column of the loaded table", {
  l <- strsplit(r$od_tsv, "\n", fixed = TRUE)[[1]]
  length(l) == nrow(r$od) + 1L && identical(strsplit(l[1], "\t", fixed = TRUE)[[1]], colnames(r$od)) })
check("pasted back through Enter data it is the same table (replicate names repeated, numbers unchanged)",
      is.data.frame(r$back) && identical(dim(r$back), dim(r$od)) && identical(sub("[.]\\d+$", "", colnames(r$back)), sub("[.]\\d+$", "", colnames(r$od))) &&
      isTRUE(all.equal(unname(as.matrix(sapply(r$back, as.numeric))), unname(as.matrix(sapply(r$od, as.numeric))), tolerance = 1e-12)))
check("the main figure's data: one row per sample and time, with the mean, SD, SEM, n and the error bar's ends",
      nrow(r$main) == nrow(r$pd) && all(c("Sample", "Mean", "SD", "SEM", "n") %in% names(r$main)) && any(grepl("^Low [(]mean - SEM[)]$", names(r$main))) &&
      isTRUE(all.equal(sort(r$main$Mean), sort(r$pd$mean_value))))
check("the AUC figure's data: the replicate areas, one column per sample, and the means",
      is.list(r$auc_tab) && length(r$auc_tab) == 2L && ncol(r$auc_tab[[1]]) == length(r$v) &&
      isTRUE(all.equal(sort(unlist(r$auc_tab[[1]], use.names = FALSE)), sort(r$auc_rep$auc[is.finite(r$auc_rep$auc)]))) &&
      isTRUE(all.equal(r$auc_tab[[2]][[3]], unname(vapply(r$v, function(x) mean(r$auc_rep$auc[r$auc_rep$sample == x]), 0)))))
check("the page: a Copy data button on every figure toolbar, the loaded data and the summary table; a Copy table button on each table",
      grepl("kcCanvasCopy('%s','data')", src, fixed = TRUE) && grepl("kcCopyLink('copy_od_tsv','od_data')", src, fixed = TRUE) &&
      grepl("kcCopyLink('copy_stats_summary_tsv','table')", src, fixed = TRUE) && grepl("window.kcCopyTable = function", src, fixed = TRUE) &&
      grepl("b.textContent = 'Copy table'", src, fixed = TRUE))
check("the copy script builds its tab and line break without escapes in the R string", grepl("TAB = String.fromCharCode(9), NL = String.fromCharCode(10)", src, fixed = TRUE))

cat("\n--- the AUC figure's axis and names ---\n")
check("new work starts the area axis at 0 and follows the main figure's panels", all(r$defaults))
check("the area axis starts at 0", r$one_ylim[1] == 0 && r$nozero_ylim[1] > 0)
check("Automatic keeps the area on the y-axis for a few short names (names below)", !isTRUE(r$auto_flip))
check("names on the left when asked; 'turned 45' keeps them below", isTRUE(r$left) && !isTRUE(r$angled_flip))
check("a file saved before v2.45 keeps the axis and the single panel it had",
      grepl("setdiff(c(\"auc_zero\", \"analysis_panels\", \"legend_ncol\"", src, fixed = TRUE) &&
      grepl("nm %in% c(\"panel_square\", \"float_with_key\", \"auc_zero\", \"analysis_panels\")) updateCheckboxInput(session, nm, value = FALSE)", src, fixed = TRUE))

cat("\n--- the AUC figure in the main figure's panels ---\n")
v <- r$v
check("without panels on the main figure the AUC figure is one panel", !r$one_split)
check("one AUC panel per panel of the main figure, in its order", identical(r$si_levels, c("Controls", "Low MOI")) && isTRUE(r$split))
check("each panel holds its own samples", setequal(r$p_samples[[1]], c("Uninfected", "Phage MOI 10")) && setequal(r$p_samples[[2]], c("Uninfected", "Phage MOI 0.1")))
check("the panel's name is its title", identical(unname(r$p_titles), c("Controls", "Low MOI")))
check("a colour picked inside a panel is the colour the AUC panel draws", "#FF00FF" %in% r$p2_cols && length(r$p2_cols) == 2L)
check("the panels share one area axis, from 0", isTRUE(all.equal(r$ranges[[1]], r$ranges[[2]])) && r$ranges[[1]][1] == 0)
check("the figure is the panels laid out together (2 panels)", identical(r$obj_n, 2L) && length(r$whole_mm) == 2L)
check("one panel on its own is narrower than the whole figure", length(r$alone_mm) == 2L && r$alone_mm[1] < r$whole_mm[1] && all(is.finite(r$alone_in)))
check("the whole figure's key lists each panel's samples under the panel's name; one panel has its own key",
      !is.null(r$key_whole) && !is.null(r$key_one) && attr(r$key_whole, "height_in") > attr(r$key_one, "height_in"))
check("the legend text names each panel and its samples as that panel draws them",
      grepl("Controls: ", r$text_whole, fixed = TRUE) && grepl("Low MOI: ", r$text_whole, fixed = TRUE) && grepl("magenta|purple|pink", r$text_whole))
check("one panel saved on its own: its image, its key and a text that starts with its name",
      isTRUE(r$snap_key) && startsWith(r$snap_text, "Low MOI\n") && grepl("<svg", r$one_svg, fixed = TRUE) && grepl("Low MOI", r$one_svg, fixed = TRUE) &&
      !grepl("Controls", r$one_svg, fixed = TRUE))
check("a sentence is not repeated in the legend text", lengths(regmatches(r$snap_text, gregexpr("AUC over the whole curve", r$snap_text, fixed = TRUE))) == 1L)
check("Copy data: every panel's table under its name, or one panel's",
      length(r$tab_split) == 4L && all(grepl("^(Controls|Low MOI) - ", names(r$tab_split))) && length(r$tab_one) == 2L && ncol(r$tab_one[[1]]) == 2L)
check("stars against a control drawn in another panel are explained", any(grepl("is drawn in another panel", r$note_other, fixed = TRUE)))
check("the panel picker and Every panel (ZIP) are offered for the analysis figure", grepl("kind %in% c(\"main\",\"compose\",\"analysis\",\"auc\")) uiOutput(id(\"pick\")", src, fixed = TRUE))

cat("\n--- a metric summary of one metric ---\n")
check("it has the main figure's panels and one shared value axis", r$ms_n == 2L && isTRUE(all.equal(r$ms_ranges[[1]], r$ms_ranges[[2]])) && identical(r$ms_obj_n, 2L))
check("the metric is the y-axis title of each panel", grepl("Peak OD", r$ms_ylab, fixed = TRUE))
check("with two metrics it stays one figure (a facet for each metric)", isTRUE(r$ms_two))
check("one metric: its name is the y-axis title, not a strip above the panel", grepl("Peak OD", r$ax_one$y, fixed = TRUE) && !r$ax_one$shown)
check("one metric: this figure's own Y-axis title replaces the metric's name", identical(r$ax_own, "Highest OD reached"))
check("several metrics: each name beside its own value axis (on the left)", isTRUE(r$ax_two$left) && !isTRUE(r$ax_two$top))
check("'Metric name on its value axis' unticked: above the panel, as before", isTRUE(r$ax_off$top) && !isTRUE(r$ax_off$left))
check("the switch off: one panel again", isTRUE(r$off))

cat(sprintf("\n============ SUMMARY: %d passed / %d failed / 0 skipped ============\n", pass, fail))
if (fail > 0L) quit(status = 1)
