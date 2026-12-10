# v2.32.0: publication check of the figures, and the which-test guide.
#  - the legend text starter of a summary figure says what is drawn (centre, whiskers, n, replicate circles)
#  - a comparison that cannot reach p < 0.05 with these replicates is named in a "No stars:" note
#  - the AUC time span is stated as a fact (no advice), keeping its opening words
#  - no text below 6 pt for stars and heatmap cell values; faded unfitted points in their own colour
#  - the size header knows the double column and the page width; the Compose note warns past the double column
#  - the guide is in Help and names only demo samples
# Run from the repository root: Rscript tests/test_v232_publication.R
suppressPackageStartupMessages({library(shiny); library(tidyverse); library(ggpubr); library(scales); library(ggrepel); library(ggprism); library(svglite); library(jsonlite)})
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value

cat("\n--- pure helpers ---\n")
check("APP_VERSION is 2.32.0 or later", package_version(env$APP_VERSION) >= "2.32.0")
jp <- list(single = 89, double = 183)
check("size header: 77 mm fits a single column (and two across)", grepl("^fits: single column", env$figure_fit_text(77, jp)$text))
check("size header: 145 mm fits the double column (it said 'exceeds 89 mm column')", identical(env$figure_fit_text(145, jp)$text, "fits: double column"))
check("size header: 208 mm is wider than the page", identical(env$figure_fit_text(208, jp)$text, "wider than the page (double column 183 mm)") && !env$figure_fit_text(208, jp)$fits)
s <- list(differ = TRUE, ranges = data.frame(sample = c("A", "B"), from = c(0, 0), to = c(40, 360)), short = "A", shared = c(0, 40))
sw <- env$auc_span_warning(s)
check("AUC span: still starts 'The samples were not read over the same times' and gives no advice",
      identical(sw, "The samples were not read over the same times (A: 0 to 40; the others to 360): each AUC is the area over that sample's own readings."))
mk <- function(s, v) data.frame(sample = s, replicate = as.character(seq_along(v)), lysis_time = NA_real_, time_max_od = NA_real_, t_end = 360, auc = v, stringsAsFactors = FALSE)
mw <- env$treatment_comparison(rbind(mk("Ctrl", c(800, 830, 850)), mk("Phage", c(40, 38, 36))), "Ctrl", metrics = "auc", method = "nonparametric")
check("the comparison's table carries each row's smallest possible p (3 vs 3 Mann-Whitney: 0.1)", isTRUE(all.equal(attr(mw$table, "p_min"), 0.1)))
check("the guide is in Help (third, after the tutorial and the labelling guide), and the file exists",
      identical(env$HELP_GUIDES[[3]]$file, "docs/WHICH_TEST.md") && file.exists("docs/WHICH_TEST.md") && identical(env$HELP_GUIDES[[1]]$file, "docs/TUTORIAL.md"))
g <- readLines("docs/WHICH_TEST.md", warn = FALSE)
check("the guide names Welch for AUC, the log-rank floor, the run-end test and per-time stars as descriptive",
      any(grepl("Area under the curve.*Welch", g)) && any(grepl("3 against 3 it cannot go below p = 0.1", g)) &&
        any(grepl("Compare with the end of the run", g)) && any(grepl("Descriptive only", g)))
check("the guide's examples use the demo samples", any(grepl("Uninfected, Phage MOI 0.1, Phage MOI 10", g, fixed = TRUE)) && any(grepl("The AUC of Phage MOI 10 was", g, fixed = TRUE)))

cat("\n--- figures on the demo data ---\n")
R <- new.env()
testServer(app, {
  S <- session$setInputs
  ingest_data(env$make_demo_data("lysis"), "demo.csv"); do.call(S, env$APP_DEFAULTS)
  S(selected_samples = rv$od_vars, error_type = "sem", nb_replicate = "biological replicates", metrics_ref_sample = "Uninfected",
    stats_mark = TRUE, analysis_metrics = c("auc", "lysis_time"), tcmp_method = "welch"); session$flushReact()
  R$ms <- generate_analysis_plot("metric_summary"); R$ms_txt <- figure_legend_text_for(R$ms)
  R$auc_txt <- figure_legend_text_for(generate_analysis_plot("auc"))
  R$main_txt <- figure_legend_string()
  S(tcmp_method = "nonparametric"); session$flushReact()
  R$ms_mw <- generate_analysis_plot("metric_summary"); R$ms_mw_note <- attr(R$ms_mw, "figure_note"); R$ms_mw_txt <- figure_legend_text_for(R$ms_mw)
  S(tcmp_method = "welch", metric_style = "bar"); session$flushReact(); R$bar_txt <- figure_legend_text_for(generate_analysis_plot("metric_summary"))
  S(metric_style = "box"); session$flushReact(); R$box_txt <- figure_legend_text_for(generate_analysis_plot("metric_summary"))
  R$fit <- generate_analysis_plot("fit_overlay"); R$fit_note <- attr(R$fit, "figure_note")
  R$pheno <- generate_analysis_plot("phenotype_heatmap")
  R$per <- generate_analysis_plot("per_time")
  R$ttt <- generate_analysis_plot("time_to_threshold")
  R$te <- generate_analysis_plot("treatment_effects")
  R$lf_demo <- generate_analysis_plot("lysed_fraction")
  S(compose_panels = c("main", "metric_summary", "auc", "treatment_effects"), compose_ncol = "4"); session$flushReact()
  R$cw <- compose_info()$width_mm; R$cnote <- paste(unlist(output$compose_note$html), collapse = " ")
})
check("metric summary (dot): the text says horizontal lines = the mean of n = 3 replicates (notebook words), whiskers = s.e.m., circles = replicates",
      grepl("Horizontal lines show the mean of n = 3 replicates \\(biological replicates\\) per sample; whiskers indicate s.e.m. Open circles show the individual replicate values.", R$ms_txt))
check("bar style says bars; box style says median and interquartile range", grepl("^.*Bars show the mean of n = 3", R$bar_txt) && grepl("Boxes show the median and interquartile range", R$box_txt))
check("the AUC figure's text says the same", grepl("whiskers indicate s.e.m.", R$auc_txt) && grepl("Open circles show the individual replicate values", R$auc_txt))
check("the main figure's legend text is unchanged in form (it already said n and the error measure)", grepl("show the mean of n = 3 replicates", R$main_txt) && !grepl("Horizontal lines show", R$main_txt))
check("Mann-Whitney with 3 vs 3: a 'No stars:' note names the comparisons that cannot reach p < 0.05, and the legend text carries it",
      any(grepl("^No stars: with these replicates the test cannot reach p < 0.05 \\(smallest p 0.1\\)", R$ms_mw_note)) && grepl("No stars:", R$ms_mw_txt))
check("with Welch no such note for the AUC", !any(grepl("^No stars:.*AUC", attr(R$ms, "figure_note"))))
lay_size <- function(p, geom) unlist(lapply(p$layers, function(l) if (inherits(l$geom, geom) && !is.null(l$aes_params$size)) l$aes_params$size))
txt_pt <- function(p) { z <- unlist(lapply(p$layers, function(l) if (inherits(l$geom, "GeomText") && is.numeric(l$aes_params$size)) l$aes_params$size)); z * ggplot2::.pt }
check("phenotype heatmap cell values are at least 6 pt", length(txt_pt(R$pheno)) >= 1 && all(txt_pt(R$pheno) >= 6 - 1e-6))
check("per-time stars are drawn and at least 6 pt", length(txt_pt(R$per)) >= 1 && all(txt_pt(R$per) >= 6 - 1e-6))
check("treatment-effects stars are drawn and at least 6 pt", length(txt_pt(R$te)) >= 1 && all(txt_pt(R$te) >= 6 - 1e-6))
faded <- Filter(function(l) inherits(l$geom, "GeomPoint") && isTRUE(all.equal(l$aes_params$alpha, 0.35)), R$fit$layers)
check("fitted growth: unfitted points are faded in their own colour (mapped colour, no grey), and the note says so",
        (length(faded) >= 1 && "colour" %in% names(faded[[1]]$mapping) && is.null(faded[[1]]$aes_params$colour) && any(grepl("^Faded points: readings outside the fitted range", R$fit_note))))
check("time to threshold: the axis names the quantity", grepl("Time to.*A.*0\\.5", paste(deparse(R$ttt$labels$y), collapse = "")))
check("Compose: four columns are wider than the double column (ASM 175 mm, the default since v2.33.0) and the note says so",
      R$cw > 175 && grepl("Wider than this journal's double column \\(175 mm\\)", R$cnote))

# fraction lysed with an early rise to 1 in the top-left corner (where the key would go): the key must not sit over it
early <- env$make_demo_data("lysis"); early[, 5:7] <- c(0.05, 0.07, 0.01, rep(NA, 10))   # lyses at 30 min and its readings stop (as a lysed culture often is)
testServer(app, { ingest_data(early, "early.csv"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars); session$flushReact()
  p <- generate_analysis_plot("lysed_fraction"); R$lf_pos <- p$theme$legend.position; R$lf_just <- p$theme$legend.justification.inside %||% p$theme$legend.justification
  R$lf_top <- p$scales$get_scales("y")$limits[2]
  pp <- with_panels_inside(generate_analysis_plot("lysed_fraction")); R$lfp_top <- pp$scales$get_scales("y")$limits[2]; R$lfp_pos <- pp$theme$legend.position })
cat("early-rise key:", format(R$lf_pos), format(R$lf_just), "\n")
check("fraction lysed: a rise to 1 at the left keeps the key out of the top-left corner",
      !(identical(R$lf_pos, "inside") && isTRUE(all(as.numeric(R$lf_just) == c(0, 1)))))

check("fraction lysed as a composed panel (key inside): a band above 1 for the key; the figure alone keeps its 0-1 axis",
      identical(R$lfp_pos, "inside") && R$lfp_top > 1.2 && identical(R$lf_top, 1))

cat("\n", pass, "passed,", fail, "failed\n")
if (fail > 0) quit(status = 1)
