# ============================================================================
# v2.46.0: slopes (Statistics > Slopes)
#   - slope_table(): the whole-curve slope of every replicate (least-squares line of the value on time, over a time window),
#     with its standard error and R², and the mean, SD, SEM and 95 % CI per sample
#   - slope_points_table(): the slope at each time point of every replicate (centred difference, from the reading before, or
#     the rolling regression of the dOD/dt figure), and the mean, SD, SEM and 95 % CI per sample and time
#   - on the linear, ln or log10 scale; a reading <= 0 has no logarithm and is left out
#   - consistent with the engine: the rolling slopes are the dOD/dt and specific-growth-rate figures' values, the slopes
#     from the reading before are the steepest-decline metric's, and the window from the peak to the trough is lysis_rate
#   - the Statistics section, its settings, its CSV files, the statistics archive and the methods sentence
# Run from the repository root:  Rscript tests/test_v246_slopes.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v246_slopes.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
near <- function(a, b, tol = 1e-9) length(a) == length(b) && all(is.finite(a) == is.finite(b)) && all(abs(a[is.finite(a)] - b[is.finite(b)]) < tol)
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
src <- paste(readLines("Lysis_Curve_App_v28.R", warn = FALSE), collapse = "\n")
check("APP_VERSION is 2.46.0 or later", package_version(env$APP_VERSION) >= "2.46.0")

# A replicate frame as the app builds it (variable / time / value / replicate)
mk <- function(t, y, s = "S", r = 1L) data.frame(variable = s, time = t, value = y, replicate = r, stringsAsFactors = FALSE)

cat("\n--- whole-curve slope ---\n")
ln1 <- mk(0:9, 2 * (0:9) + 1)
w1 <- env$slope_table(ln1, "linear")
check("a straight line: slope 2, intercept 1, R² 1, standard error 0, 10 readings",
      near(w1$replicates$slope, 2) && near(w1$replicates$intercept, 1) && near(w1$replicates$r_squared, 1) && near(w1$replicates$se, 0) && w1$replicates$n_points == 10L)
set.seed(46)
tt <- seq(0, 120, by = 10); noisy <- mk(tt, 0.1 + 0.004 * tt + rnorm(length(tt), 0, 0.02))
wn <- env$slope_table(noisy, "linear")$replicates; fit <- summary(lm(value ~ time, data = noisy))
check("slope, standard error, intercept and R² are lm()'s", near(wn$slope, coef(fit)[2, 1]) && near(wn$se, coef(fit)[2, 2]) &&
      near(wn$intercept, coef(fit)[1, 1]) && near(wn$r_squared, fit$r.squared))
ex <- mk(tt, 0.05 * exp(0.03 * tt))
check("an exponential curve on the ln scale: slope = the specific rate 0.03, R² 1", near(env$slope_table(ex, "ln")$replicates$slope, 0.03) &&
      near(env$slope_table(ex, "ln")$replicates$r_squared, 1))
check("on the log10 scale: 0.03 / ln 10", near(env$slope_table(ex, "log10")$replicates$slope, 0.03 / log(10)))
wwin <- env$slope_table(ex, "ln", t_from = "30", t_to = 60)$replicates
check("a time window keeps the readings inside it (30 to 60: 4 readings)", wwin$n_points == 4L && wwin$t_start == 30 && wwin$t_end == 60 && near(wwin$slope, 0.03))
check("a blank window is the whole curve", env$slope_table(ex, "ln", t_from = "", t_to = "")$replicates$n_points == length(tt))
bad <- env$slope_table(ex, "ln", t_from = 60, t_to = 30)$replicates
check("a window that ends before it starts: no slope, said in the note", is.na(bad$slope) && grepl("invalid time window", bad$note))
z <- mk(tt, c(0, 0.05 * exp(0.03 * tt[-1])))
wz <- env$slope_table(z, "ln")$replicates
check("ln: a reading of 0 is left out (noted), the rest give the rate", near(wz$slope, 0.03) && wz$n_points == length(tt) - 1L && grepl("left out", wz$note))
check("linear: the same 0 reading is used", env$slope_table(z, "linear")$replicates$n_points == length(tt))
two <- env$slope_table(mk(c(0, 10), c(1, 2)), "linear")$replicates
check("two readings: a slope, no standard error", near(two$slope, 0.1) && is.na(two$se) && grepl("no standard error", two$note))
check("one reading: no slope", is.na(env$slope_table(mk(0, 1), "linear")$replicates$slope))
check("a flat curve: slope 0, R² not defined", near(env$slope_table(mk(tt, rep(0.5, length(tt))), "linear")$replicates$slope, 0) &&
      is.na(env$slope_table(mk(tt, rep(0.5, length(tt))), "linear")$replicates$r_squared))
reps <- rbind(mk(0:4, 1 * (0:4), "A", 1L), mk(0:4, 2 * (0:4), "A", 2L), mk(0:4, 4 * (0:4), "A", 3L), mk(0:4, -(0:4), "B", 1L))
sm <- env$slope_table(reps, "linear")$summary
check("per sample: n, mean, SD, SEM and the t-based 95 % CI of the replicate slopes",
      identical(sm$sample, c("A", "B")) && identical(as.integer(sm$n), c(3L, 1L)) && near(sm$mean[1], 7 / 3) && near(sm$sd[1], sd(c(1, 2, 4))) &&
      near(sm$sem[1], sd(c(1, 2, 4)) / sqrt(3)) && near(sm$ci_hi[1], 7 / 3 + qt(0.975, 2) * sd(c(1, 2, 4)) / sqrt(3)) && is.na(sm$sd[2]) && is.na(sm$ci_lo[2]))
check("the columns of the per-replicate and per-sample tables",
      identical(names(env$slope_table(reps)$replicates), c("sample", "replicate", "well", "slope", "se", "intercept", "r_squared", "n_points", "t_start", "t_end", "note")) &&
      identical(names(sm), c("sample", "n", "mean", "sd", "sem", "ci_lo", "ci_hi", "mean_r_squared")))
check("nothing to work on: empty tables, not an error", nrow(env$slope_table(NULL)$summary) == 0 && nrow(env$slope_points_table(NULL)$summary) == 0)

cat("\n--- slope at each time point ---\n")
pc <- env$slope_points_table(ln1, "linear", "central")$replicates
check("a straight line: every centred slope is 2, one per reading", nrow(pc) == 10L && near(pc$slope, rep(2, 10)))
check("from the reading before: one slope per reading after the first", { pb <- env$slope_points_table(ln1, "linear", "backward")$replicates; nrow(pb) == 9L && near(pb$slope, rep(2, 9)) && identical(pb$time, 1:9 + 0) && identical(pb$from, 0:8 + 0) })
ug <- mk(c(0, 10, 30, 35), c(1, 3, 2, 6))
pu <- env$slope_points_table(ug, "linear", "central")$replicates
check("an uneven grid by hand: (3-1)/10, (2-1)/30, (6-3)/25, (6-2)/5", near(pu$slope, c(0.2, 1 / 30, 3 / 25, 0.8)) &&
      identical(pu$from, c(0, 0, 10, 30)) && identical(pu$to, c(10, 30, 35, 35)))
check("from the reading before, by hand: 0.2, -0.05, 0.8", near(env$slope_points_table(ug, "linear", "backward")$replicates$slope, c(0.2, -0.05, 0.8)))
pz <- env$slope_points_table(z, "ln", "central")$replicates
check("ln: the slopes that touch the reading of 0 have none; the others are the rate", all(is.na(pz$slope[1:2])) && near(pz$slope[-(1:2)], rep(0.03, length(tt) - 2)))
pr <- env$slope_points_table(reps, "linear", "central")$summary
check("per sample and time: n, mean and SD across the replicates", all(pr$n[pr$sample == "A"] == 3L) && near(pr$mean[pr$sample == "A"], rep(7 / 3, 5)) &&
      near(pr$sd[pr$sample == "A"], rep(sd(c(1, 2, 4)), 5)) && all(pr$n[pr$sample == "B"] == 1L))
check("the window applies to the time points too", { pw <- env$slope_points_table(ex, "ln", "central", t_from = 20, t_to = 50)$replicates; identical(range(pw$time), c(20, 50)) && identical(range(c(pw$from, pw$to)), c(20, 50)) })

cat("\n--- consistent with the engine ---\n")
dm <- env$make_demo_data("lysis")
cols <- which(names(dm) != "Time")   # replicates share a column name
rp <- do.call(rbind, lapply(cols, function(j) { s <- names(dm)[j]; r <- sum(names(dm)[seq_len(j)] == s); mk(dm$Time, dm[[j]], s, r) }))
rp <- rp[is.finite(rp$value), , drop = FALSE]
od <- env$compute_od_rate_curves(rp, 5); sp <- env$slope_points_table(rp, "linear", "rolling", window = 5)$summary
m <- merge(od, sp, by.x = c("variable", "time"), by.y = c("sample", "time"))
check("rolling, linear: the dOD/dt figure's mean and SD at every time", nrow(m) == nrow(od) && near(m$rate_mean, m$mean) && near(m$rate_sd, m$sd))
gr <- env$compute_growth_rate_curves(rp, 5); sg <- env$slope_points_table(rp, "ln", "rolling", window = 5)$summary
m2 <- merge(gr, sg, by.x = c("variable", "time"), by.y = c("sample", "time"))
check("rolling, ln: the specific growth rate figure's mean at every time", nrow(m2) == nrow(gr) && near(m2$mu_mean, m2$mean))
one <- rp[rp$variable == rp$variable[1] & rp$replicate == 1L, , drop = FALSE]
cm <- env$compute_one_curve_metrics(one$time, one$value, "x")
bk <- env$slope_points_table(one, "linear", "backward")$replicates
check("from the reading before: the most negative is the steepest-decline metric", near(min(bk$slope, na.rm = TRUE), cm$steepest_decline_rate))
lysed <- NULL; for (s in unique(rp$variable)) { o <- rp[rp$variable == s & rp$replicate == 1L, ]; cc <- env$compute_one_curve_metrics(o$time, o$value, s); if (is.finite(cc$lysis_rate)) { lysed <- list(o = o, cc = cc); break } }
if (!is.null(lysed)) {
  o <- lysed$o; post <- o$time > lysed$cc$time_max_od; tr <- o$time[post][which.min(o$value[post])]
  check("whole-curve slope from the peak to the trough is lysis_rate", near(env$slope_table(o, "linear", lysed$cc$time_max_od, tr)$replicates$slope, lysed$cc$lysis_rate))
} else check("a demo curve lyses (to compare with lysis_rate)", FALSE)

cat("\n--- the app: settings, section, files ---\n")
check("settings: linear-or-log follows the y-axis, centred differences, the whole curve, off the reports until opened",
      identical(env$APP_DEFAULTS$slope_scale, "axis") && identical(env$APP_DEFAULTS$slope_point_method, "central") &&
      identical(env$APP_DEFAULTS$slope_from, "") && identical(env$APP_DEFAULTS$slope_to, ""))
check("the scale and time-point menus", all(c("axis", "linear", "ln", "log10") %in% env$SLOPE_SCALE_CHOICES) && all(c("central", "backward", "rolling") %in% env$SLOPE_POINT_CHOICES))
has <- function(x) grepl(x, src, fixed = TRUE)
check("the Statistics section and its four tables and CSV files", has("id=\"guide_slopes\"") || has("id = \"guide_slopes\"")) 
check("the tables are drawn", all(vapply(c("s22_slope_table", "s22_slope_rep_table", "s22_slope_points_table"), has, NA)))
check("opening the section is not saved as a setting", grepl("\"slope_section_open\",", src, fixed = TRUE) && length(gregexpr("\"slope_section_open\",", src, fixed = TRUE)[[1]]) == 2L)
check("CSV downloads", all(vapply(c("downloadSlopeCSV", "downloadSlopeRepCSV", "downloadSlopePointsCSV", "downloadSlopePointsRepCSV"), has, NA)))

suppressWarnings(testServer(app, {
  S <- session$setInputs
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(S, env$APP_DEFAULTS)
  v <- rv$od_vars; S(selected_samples = v, metrics_ref_sample = v[1])
  r <- list()
  r$axis_scale <- s22_slope_scale(); S(y_scale_type = "linear"); r$lin_scale <- s22_slope_scale(); S(y_scale_type = "log")
  r$cur <- s22_slope_current(); r$pts <- s22_slope_points_current()
  r$rp <- prepare_replicate_data()
  S(slope_scale = "ln", slope_from = "0", slope_to = "60"); r$ln <- s22_slope_current()
  S(slope_scale = "axis", slope_from = "", slope_to = "")
  r$unit <- s22_slope_unit()
  S(main_tabs = "Statistics")   # the Statistics tab visited, the Slopes section not opened
  r$tabs_before <- vapply(stats22_tables_current(), function(e) e$file, "")
  r$meth_before <- stats22_methods_sentences()
  r$tabs_forced <- vapply(stats22_tables_current(force = TRUE), function(e) e$file, "")
  S(slope_section_open = TRUE)
  r$tabs_after <- vapply(stats22_tables_current(), function(e) e$file, "")
  r$meth_after <- stats22_methods_sentences()
  r <<- r
}))
check("'As the y-axis' is log10 on the default log axis, linear on a linear axis", identical(r$axis_scale, "log10") && identical(r$lin_scale, "linear"))
check("the section's slopes are the engine's on the data as plotted",
      { e <- env$slope_table(r$rp, "log10"); nrow(r$cur$summary) == length(unique(r$rp$variable)) && near(r$cur$replicates$slope, e$replicates$slope) })
check("a slope at every time point for every sample", nrow(r$pts$summary) > 0 && setequal(unique(r$pts$summary$sample), unique(r$rp$variable)))
check("the window and the ln scale reach the table", all(r$ln$replicates$t_end <= 60, na.rm = TRUE) && all(r$ln$replicates$t_start >= 0, na.rm = TRUE))
check("the unit in words: log10(OD) per min", grepl("log10(", r$unit, fixed = TRUE) && grepl("per", r$unit, fixed = TRUE))
check("with the Statistics tab visited, not in the reports or the methods until the section is opened (an untouched session is what it was)",
      !any(grepl("^slopes_", r$tabs_before)) && !any(grepl("slope", r$meth_before, ignore.case = TRUE)))
check("the statistics archive always has the four slope tables", all(c("slopes_per_sample.csv", "slopes_per_replicate.csv", "slopes_per_time_point.csv", "slopes_per_time_point_replicates.csv") %in% r$tabs_forced))
check("once opened: in the reports and the methods draft", all(c("slopes_per_sample.csv", "slopes_per_time_point.csv") %in% r$tabs_after) &&
      any(grepl("least-squares", r$meth_after, fixed = TRUE)))

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0) quit(status = 1)
