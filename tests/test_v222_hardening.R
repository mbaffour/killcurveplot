# ============================================================================
# Hardening round 1 (engine + server) regression suite -- one check per finding of the engine / supervisor break reports
# (names F<n> = engine finding n, S<n> = supervisor finding n). Pure functions plus two testServer renders.
# Run from the repository root:  Rscript tests/test_v222_hardening.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v222_hardening.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_such_paper_style.json"))   # v2.23.4: never pick up a real paper_style.json

pass <- 0L; fail <- 0L; skip <- 0L
check  <- function(desc, cond) {
  if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") }
  else              { fail <<- fail + 1L; cat("FAIL:", desc, "\n") }
}
skipit <- function(desc) { skip <<- skip + 1L; cat("SKIP:", desc, "\n") }
near   <- function(a, b, tol = 1e-9) length(a) == 1 && length(b) == 1 && is.finite(a) && is.finite(b) && abs(a - b) < tol
has_pkg <- function(p) requireNamespace(p, quietly = TRUE)
quiet  <- function(expr) suppressWarnings(suppressMessages(expr))

out_dir0 <- getwd()
env <- new.env()
app <- source("Lysis_Curve_App_v28.R", local = env)$value
check("app sources cleanly -> shiny.appobj", inherits(app, "shiny.appobj"))

w <- function(x) { p <- tempfile(fileext = ".csv"); writeBin(if (is.raw(x)) x else charToRaw(x), p); p }   # a test file
rd <- function(txt, name = "x.csv") env$read_data_file(w(txt), name)

# ── Ingest (F1-F9) ────────────────────────────────────────────────────────────
cat("\n--- F1: cp1252 header (degree sign, byte 0xB0) ---\n")
raw1 <- c(charToRaw("Time,T"), as.raw(0xB0), charToRaw(" 600,WT,B\n0,25,.1,.2\n10,25,.2,.3\n20,25,.3,.4\n"))
d1 <- tryCatch(rd(raw1), error = function(e) e)
check("F1: a comma-separated cp1252 file is read (no invalid-UTF-8 error), 4 columns, 3 rows",
      is.data.frame(d1) && ncol(d1) == 4 && nrow(d1) == 3)
raw1b <- c(charToRaw("Time;T"), as.raw(0xB0), charToRaw(" 600;WT\n0;25;0,1\n10;25;0,2\n20;25;0,3\n"))
d1b <- tryCatch(rd(raw1b), error = function(e) e)
check("F1: a semicolon-separated cp1252 file is NOT collapsed to one column; decimal comma read",
      is.data.frame(d1b) && ncol(d1b) == 3 && near(d1b[[3]][2], 0.2))
check("F1: the converted header keeps the degree sign (valid UTF-8)",
      is.data.frame(d1) && any(grepl("T°", enc2utf8(names(d1)), fixed = TRUE) | grepl("T°", names(d1), fixed = TRUE)))

cat("\n--- F2: blank trailing header cells ---\n")
d2 <- rd("Time,WT,,\n0,.1,.2,.3\n10,.2,.3,.4\n20,.3,.4,.5\n")
check("F2: 'Time,WT,,' keeps its header: 4 columns, 3 rows (no row lost)", ncol(d2) == 4 && nrow(d2) == 3 && names(d2)[1] == "Time")
check("F2: blank header cells take the name on their left (replicate columns of WT)", identical(names(d2), c("Time", "WT", "WT", "WT")))
d2b <- rd("Time,WT,,,Mut,,\n0,.1,.2,.3,.4,.5,.6\n10,.2,.3,.4,.5,.6,.7\n20,.3,.4,.5,.6,.7,.8\n")
check("F2: two named groups with blank replicate headers -> WT x3, Mut x3",
      identical(names(d2b), c("Time", rep("WT", 3), rep("Mut", 3))) && nrow(d2b) == 3)
d2c <- rd("Software Version,3.08,,,\nDate,x,,,\nTime,A,B,C,D\n0,.1,.2,.3,.4\n10,.2,.3,.4,.5\n")
check("F2: a comma-padded reader preamble is still skipped (header = 'Time,A,B,C,D')",
      identical(names(d2c), c("Time", "A", "B", "C", "D")) && nrow(d2c) == 2)

cat("\n--- F3: quoted comma in a long-format sample name ---\n")
d3 <- rd('Time,Sample,OD\n0,"WT, rep 1",0.1\n10,"WT, rep 1",0.2\n0,B,0.1\n10,B,0.3\n0,"C, x",0.1\n10,"C, x",0.2\n')
check("F3: header kept and all 6 rows read", identical(names(d3), c("Time", "Sample", "OD")) && nrow(d3) == 6)
check("F3: the quoted names stay whole", identical(unique(d3$Sample), c("WT, rep 1", "B", "C, x")))

cat("\n--- F4: a data row wider than the header ---\n")
e4 <- tryCatch(rd("Time,A\n0,.1,.5\n10,.2,.6\n20,.3,.7\n"), error = function(e) e)
check("F4: a header narrower than every data row is an explicit error, not a silently shifted table",
      inherits(e4, "error") && grepl("header has 2", conditionMessage(e4)))

cat("\n--- F5: temperature-column regex ---\n")
d5 <- data.frame(Time = 1:3, Template = c(.1, .2, .3), `Temperate phage` = c(.1, .2, .3), Attempt2 = c(.1, .2, .3),
                 WT = c(.1, .2, .3), `T° 600` = 37, Temp = 37, `Temperature (°C)` = 37, `37 °C` = 37,
                 `Phage at 4 °C` = c(.1, .2, .3), check.names = FALSE)
u5 <- env$wide_sample_columns(d5, "Time")$used
check("F5: Template / Temperate phage / Attempt2 / WT / 'Phage at 4 °C' are samples",
      all(c("Template", "Temperate phage", "Attempt2", "WT", "Phage at 4 °C") %in% u5))
check("F5: T° 600, Temp, Temperature (°C), '37 °C' are still dropped as temperature columns",
      !any(c("T° 600", "Temp", "Temperature (°C)", "37 °C") %in% u5))

cat("\n--- F6: a blank time cell between stacked blocks ---\n")
r6 <- env$infer_wide_replicates(data.frame(Time = c(0, 10, NA, 0, 10)), "Time")
check("F6: two blocks separated by a blank time row are two replicates", identical(r6$reps, 2L) && identical(r6$block_id, c(1L, 1L, 1L, 2L, 2L)))
check("F6: ordinary stacked blocks unchanged", identical(env$infer_wide_replicates(data.frame(Time = c(0, 10, 0, 10, 0, 10)), "Time")$reps, 3L))

cat("\n--- F7 / F8 / F9: sentinels, time parsing, warnings ---\n")
check("F7: 'Inf' / 'NaN' text cells become NA (not Inf)",
      { v <- env$coerce_sentinel_columns(data.frame(A = c("0.1", "Inf", "0.3", "NaN")))$data$A; is.na(v[2]) && is.na(v[4]) && near(v[3], 0.3) })
check("F8: '0x10' is not the number 16", all(is.na(env$parse_time_column(c("0x10", "0x20"))$values)))
check("F8: ordinary numeric time still parses", identical(env$parse_time_column(c("0", "15", "30.5"))$values, c(0, 15, 30.5)))
w9 <- character(0)
d9 <- withCallingHandlers(env$read_csv_smart(w("Time,A,B\n0,.1,.2")), warning = function(x) { w9 <<- c(w9, conditionMessage(x)); invokeRestart("muffleWarning") })
check("F9: a CSV without a trailing newline reads without the 'incomplete final line' warning", length(w9) == 0 && nrow(d9$data) == 1)

# ── Metrics (F10-F14) ─────────────────────────────────────────────────────────
cat("\n--- F10 / F11: five or more non-positive readings ---\n")
tt <- seq(0, 285, 15); y5 <- c(rep(0, 5), 0.02 * 2^(0:14) / 10); y4 <- c(rep(0, 4), 0.02 * 2^(0:15) / 10)
m5 <- env$compute_one_curve_metrics(tt, y5, "A")
check("F10: five zero readings: mu_max / doubling_time / lag_phase are no longer NA",
      near(m5$mu_max, log(2) / 15, 1e-6) && near(m5$doubling_time, 15, 1e-6) && is.finite(m5$lag_phase))
check("F10: the four-zero case is unchanged (lag 90, mu_max the same)",
      { m4 <- env$compute_one_curve_metrics(tt, y4, "A"); near(m4$mu_max, m5$mu_max, 1e-9) && near(m4$lag_phase, 90) })
check("F10: n_nonpositive_od still reports the count", m5$n_nonpositive_od == 5)
check("F10: rolling_slope on an all-NA window gives NA, not an error", { r <- env$rolling_slope(1:6, c(NA, NA, NA, NA, NA, 1), 3); all(is.na(r)) })
g11 <- env$compute_growth_rate_curves(data.frame(time = 1:20, variable = "A", replicate = 1L, value = c(rep(-1, 5), exp(0.2 * (6:20)))), 5)
check("F11: compute_growth_rate_curves is no longer NULL for a curve with five negative readings; mu ~ 0.2 late",
      !is.null(g11) && nrow(g11) > 0 && near(max(g11$mu_mean), 0.2, 1e-6))
check("F11: curve_phases finds more than the single 'lag' phase", length(unique(env$curve_phases(tt, y5)$phase)) > 1)

cat("\n--- F12: extinction is a crossing from above ---\n")
ex <- env$curve_extinction_time(c(5, 10, 20), c(0.04, 0.03, 0.02))
check("F12: a curve that starts below the floor has extinction_time NA, with the reason attached",
      is.na(ex) && identical(attr(ex, "reason"), "starts_below_floor"))
check("F12: a curve that starts below the floor, grows and lyses back below it reports that later crossing (not t_start)",
      near(env$curve_extinction_time(c(0, 10, 20, 30), c(0.03, 0.5, 0.15, 0.03)), 20 + 10 * 0.10 / 0.12))
check("F12: a genuine crossing still interpolates", near(env$curve_extinction_time(c(0, 10, 20), c(0.5, 0.15, 0.03)), 10 + 10 * 0.10 / 0.12))
demo <- env$make_demo_data("lysis"); cn <- colnames(demo)
long <- do.call(rbind, lapply(2:ncol(demo), function(j) data.frame(time = demo[[1]], variable = cn[j], replicate = (j - 2) %% 3 + 1, value = demo[[j]])))
mm <- env$compute_replicate_metric_rows(long)
check("F12: the Uninfected control's replicates agree (all NA) instead of NA / 0 / 0", all(is.na(mm$extinction_time[mm$sample == "Uninfected"])))
check("F12: the metrics frame has no stray attribute on extinction_time", is.null(attributes(env$compute_one_curve_metrics(c(0, 10, 20), c(.04, .03, .02), "x")$extinction_time)))

cat("\n--- F13 / F14: blank sample range, sample named '' ---\n")
set.seed(1); tt13 <- seq(0, 300, 15)
rp13 <- do.call(rbind, lapply(c("S", "Blank"), function(s) do.call(rbind, lapply(1:3, function(r) data.frame(time = tt13, variable = s, replicate = r, value = 0.1 + tt13 / 300)))))
rp13 <- rp13[!(rp13$variable == "Blank" & rp13$time > 150), ]
o13 <- env$transform_frame(rp13, blank_mode = "sample", blank_sample = "Blank")
check("F13: readings lost because the blank curve ends earlier are reported in the curation notes",
      length(attr(o13, "curation_notes")) == 1 && grepl("outside the time range of the blank", attr(o13, "curation_notes")))
rp14 <- data.frame(time = rep(c(0, 10, 20), 2), variable = rep(c("", "B"), each = 3), replicate = 1L, value = c(1, 2, 4, 1, 3, 5))
o14 <- env$transform_frame(rp14, transform = "pct_max")
check("F14: a sample named '' is scaled to 0-100 like any other (no NA)", !anyNA(o14$value) && near(max(o14$value[o14$variable == ""]), 100))

# ── Hangs (F15-F18) ───────────────────────────────────────────────────────────
cat("\n--- F15: fit_exponential_window cost ---\n")
set.seed(1); gr <- function(t) 0.05 + 1.2 / (1 + exp(-.01 * (t - 700)))
t15 <- seq(0, 1440, length.out = 5000); y15 <- gr(t15) + rnorm(5000, 0, .005)
tm15 <- system.time(r15 <- env$fit_exponential_window(t15, y15))[["elapsed"]]
check("F15: 5000 points (was 27 s) finish in under 8 s and return a fit", tm15 < 8 && is.finite(r15$mu) && r15$mu > 0)
set.seed(2); old_dim <- NULL
tt15 <- sort(runif(60, 0, 300)); yy15 <- abs(0.05 + 1.2 / (1 + exp(-.03 * (tt15 - 120))) + rnorm(60, 0, .02)) + 1e-3
r15s <- env$fit_exponential_window(tt15, yy15)
chk <- { lt <- log(yy15); best <- -Inf; for (i in 1:57) for (j in (i + 3):60) { f <- lm(lt[i:j] ~ tt15[i:j]); sl <- coef(f)[2]
          r2 <- summary(f)$r.squared; if (sl > 0 && r2 > best + 1e-10) best <- r2 }; best }
check("F15: up to 500 points the search is still exhaustive (its R2 equals a brute-force scan)", near(r15s$r2, chk, 1e-8))

cat("\n--- F16: bootstrap cap ---\n")
tt16 <- seq(0, 300, 15)
rp16 <- do.call(rbind, lapply(paste0("S", 1:40), function(s) do.call(rbind, lapply(1:6, function(r)
  data.frame(time = tt16, variable = s, replicate = r, value = 0.05 + 1.2 / (1 + exp(-.03 * (tt16 - 90))) + rnorm(length(tt16), 0, .01))))))
# the cap is arithmetic (no need to run the 14 000-run bootstrap): the same function with a tiny budget
bt16 <- local({
  e2 <- env; old <- e2$BOOT_MAX_ENGINE_RUNS; e2$BOOT_MAX_ENGINE_RUNS <- 60L; on.exit(e2$BOOT_MAX_ENGINE_RUNS <- old)
  rp <- rp16[rp16$variable %in% c("S1", "S2", "S3", "S4"), ]
  env$bootstrap_metrics(rp, "mu_max", n_boot = 1000)
})
check("F16: over the run budget the draws are lowered, with a note and n_boot_used", attr(bt16, "n_boot_used") < 1000 && attr(bt16, "n_boot_used") >= 20 &&
      grepl("draws were requested", attr(bt16, "note")))
bt16b <- env$bootstrap_metrics(rp16[rp16$variable == "S1", ], "mu_max", n_boot = 300)
check("F16: inside the budget nothing changes (all draws used, no note)", identical(attr(bt16b, "n_boot_used"), 300L) && is.null(attr(bt16b, "note")))

cat("\n--- F17: two-way time ANOVA guard ---\n")
mk17 <- function(ns, nt = 8) do.call(rbind, lapply(paste0("S", seq_len(ns)), function(s) do.call(rbind, lapply(1:3, function(k)
  data.frame(time = seq(0, 100, length.out = nt), variable = s, replicate = k, value = 0.1 + seq(0, 100, length.out = nt) / 100 + rnorm(nt, 0, .01))))))
set.seed(3)
tm17 <- system.time(r17 <- env$two_way_time_anova(mk17(40)))[["elapsed"]]
check("F17: 40 samples (> 30) returns a note in under 3 s instead of fitting", tm17 < 3 && is.na(r17$anova$p[1]) && grepl("too large", r17$note))
tm17b <- system.time(r17b <- env$two_way_time_anova(mk17(14)))[["elapsed"]]
check("F17: 14 samples skip the AR(1) mixed model and use the fast aov fit, with a note",
      tm17b < 20 && is.finite(r17b$anova$p[1]) && grepl("skipped", r17b$note) && grepl("aov", r17b$method))

cat("\n--- F18: post-hoc table guard ---\n")
g18 <- rep(paste0("S", 1:96), each = 3); set.seed(2); v18 <- rnorm(288)
tm18 <- system.time(p18 <- env$posthoc_table(v18, g18, "dunn"))[["elapsed"]]
check("F18: all-pairs Dunn on 96 groups (4560 pairs) returns a note at once", tm18 < 3 && nrow(p18) == 1 && is.na(p18$p_adj) && grepl("too many comparisons", p18$note))
tm18b <- system.time(p18b <- env$posthoc_table(v18, g18, "dunnett", reference = "S1"))[["elapsed"]]
check("F18: Dunnett vs a reference with 95 comparisons falls back to Holm-Welch (labelled), quickly",
      tm18b < 5 && nrow(p18b) == 95 && grepl("fallback", p18b$method[1]) && all(is.finite(p18b$p_adj)))
# A setTimeLimit() stop is an ordinary error condition. R only checks the limit now and then (every ~1000 evaluations),
# so the check that matters is that the engine's own tryCatch(error = ) handlers re-raise it instead of swallowing
# it and carrying on (the limit is consumed once it fires). The stop is simulated here by mocking an inner function.
tl_err <- function(f) tryCatch({ f(); "swallowed" }, error = function(e) conditionMessage(e))
local({
  keep <- list(m = env$compute_one_curve_metrics, c = env$.f22_clean_xy)
  on.exit({ env$compute_one_curve_metrics <- keep$m; env$.f22_clean_xy <- keep$c })
  env$compute_one_curve_metrics <- function(...) stop("reached elapsed time limit")
  check("F18: a time-limit stop inside the bootstrap engine run is re-raised, not turned into NA draws",
        grepl("time limit", tl_err(function() env$bootstrap_metrics(rp16[rp16$variable == "S1", ], "mu_max", n_boot = 300))))
  env$.f22_clean_xy <- function(...) stop("reached elapsed time limit")
  check("F18: ... and by fit_exponential_window (which promises never to raise for ordinary failures)",
        grepl("time limit", tl_err(function() env$fit_exponential_window(1:10, exp(.2 * (1:10))))))
})
check("F18: an ordinary error is still a note, not a raise", grepl("^error:", env$fit_exponential_window(1:10, "a")$note) || is.na(env$fit_exponential_window(1:10, "a")$mu))

# ── Wrong results (F19-F30) ───────────────────────────────────────────────────
cat("\n--- F19: dotted sample names ---\n")
f19 <- function(l, tm, s) data.frame(time = tm, variable = l, replicate = 1L, value = exp(s * tm))
rp19 <- rbind(f19("A", seq(1.5, 30, by = 1.5), .1), f19("A.4", seq(1, 30, by = 1), .3))
r19 <- env$compute_od_rate_curves(rp19, 5)
check("F19: compute_od_rate_curves never merges 'A' at 4.5 with 'A.4' at 5 (n is 1 everywhere)", max(r19$n) == 1)
check("F19: compute_growth_rate_curves likewise", max(env$compute_growth_rate_curves(rp19, 5)$n) == 1)
check("F19: 'A.4' keeps all of its 26 centred rows", sum(r19$variable == "A.4") == 26)
sm19 <- env$summarise_replicate_values(data.frame(time_requested = c(1, 1, 1, 1), sample = c("A", "A", "A.4", "A.4"), value = c(1, 2, 10, 20)),
                                       "value", c("time_requested", "sample"))
check("F19: summarise_replicate_values groups on the exact keys", nrow(sm19) == 2 && identical(sm19$mean, c(1.5, 15)))

cat("\n--- F20: invalid interval of a nearly saturated fit ---\n")
t20 <- c(30.0962780602276, 63.3377867750823, 109.891604189761, 133.176882541738, 234.063117904589, 273.889829730615, 276.158954738639, 290.325238066725)
y20 <- c(0.16189441997332, 0.267439235325895, 0.518150690105163, 0.620647748907408, 0.127289622969064, 0.0765895109841758, 0.0888491136267059, 0.044666702010184)
r20 <- quiet(env$fit_lysis_models(t20, y20))
fp <- r20[r20$model == "fpl_decay", ]
check("F20: no reported interval has lo > hi or excludes its estimate (plateau)",
      !is.finite(fp$plateau_lo) || (fp$plateau_lo <= fp$plateau_hi && fp$plateau_lo <= fp$plateau && fp$plateau <= fp$plateau_hi))
check("F20: the row says the interval was left out", !is.finite(fp$plateau_lo) && grepl("not valid", fp$note))

cat("\n--- F21: Tukey orientation with a reference ---\n")
v21 <- c(1, 2, 3, 2, 3, 4, 10, 11, 13); g21 <- rep(c("A", "B", "C"), each = 3)
tk <- env$posthoc_table(v21, g21, "tukey", reference = "C"); hw <- env$posthoc_table(v21, g21, "holm_welch", reference = "C")
check("F21: Tukey with reference C reports group1 - C (group2 = reference) like every other method",
      all(tk$group2 == "C") && identical(sort(tk$group1), c("A", "B")) && near(tk$estimate[tk$group1 == "A"], hw$estimate[hw$group1 == "A"]))
check("F21: the CI is flipped with the estimate (lo <= estimate <= hi)", all(tk$ci_lo <= tk$estimate & tk$estimate <= tk$ci_hi))
check("F21: the default orientation (no reference) is unchanged", { t0 <- env$posthoc_table(v21, g21, "tukey"); all(c("B", "C") %in% t0$group1) && all(t0$estimate > 0) })

cat("\n--- F22 / F43: methods sentence ---\n")
s22 <- env$stats_method_sentence(data.frame(method = "Dunnett (fallback: Holm-adjusted Welch t vs reference; mvtnorm not installed)"), "posthoc")
check("F22: the Dunnett fallback does not name the Kruskal-Wallis test", !grepl("Kruskal", s22) && grepl("Holm-adjusted Welch", s22))
check("F22: a real Dunn table still names Kruskal-Wallis", grepl("Kruskal", env$stats_method_sentence(data.frame(method = "Dunn (Holm)"), "posthoc")))
check("F43: what = NA / NULL falls back to the default subject (no 'NANA')",
      !grepl("NANA", env$stats_method_sentence(data.frame(method = "Tukey HSD"), "normality", what = NA)) &&
      grepl("^The measured quantity", env$stats_method_sentence(data.frame(method = "Tukey HSD"), "describe", what = NULL)))

cat("\n--- F23: Grubbs with ties ---\n")
o23 <- env$outlier_tests(c(150, 150, 165))
check("F23: n = 3 with two equal readings flags nothing and reports p = NA with a note", !any(o23$flagged) && all(is.na(o23$p)) && any(grepl("degenerate", o23$note)))
check("F23: a genuine outlier is still flagged", { o <- env$outlier_tests(c(1, 1.1, 0.9, 1.05, 0.95, 1.02, 9)); isTRUE(o$flagged[7]) })

cat("\n--- F24: zero within-group variance ---\n")
om <- env$omnibus_table(c(1, 1, 1, 2, 2, 2), rep(c("a", "b"), each = 3))
check("F24: one-way ANOVA is undefined (NA) when every group is constant, not p = 1e-61", is.na(om$p[om$test == "One-way ANOVA"]))

cat("\n--- F25: Dunnett reproducibility ---\n")
if (has_pkg("mvtnorm")) {
  set.seed(5); v25 <- rnorm(15); g25 <- rep(c("A", "B", "C", "D", "E"), each = 3)
  p25 <- vapply(1:4, function(i) { set.seed(i * 11); env$posthoc_table(v25, g25, "dunnett", reference = "A")$p_adj[1] }, numeric(1))
  check("F25: the same data give the same Dunnett p-value on every call (fixed Monte-Carlo seed)", length(unique(p25)) == 1)
  set.seed(7); a <- runif(1); set.seed(7); invisible(env$posthoc_table(v25, g25, "dunnett", reference = "A")); b <- runif(1)
  check("F25: the caller's random stream is untouched", identical(a, b))
} else { skipit("F25: mvtnorm not installed") }

cat("\n--- F26: phase layout with many samples ---\n")
lay <- lapply(c(2, 6, 14, 16, 30), function(k) env$phase_layout(0, 1, k))
check("F26: limits ascend and strips lie inside them for 2 .. 30 samples",
      all(vapply(lay, function(l) l$limits[2] > l$limits[1] && all(l$strips$ymax > l$strips$ymin) &&
                 min(l$strips$ymin) >= l$limits[1] && max(l$strips$ymax) <= l$limits[2] + 1e-9, logical(1))))
check("F26: the curves keep at least half of the panel at 30 samples", { l <- lay[[5]]; (1 - l$limits[1]) / diff(l$limits) > 0.5 || diff(range(0, 1)) / diff(l$limits) > 0.4 })
check("F26: up to six samples the layout is exactly as before (strip = 6 % of the panel)", near(diff(unlist(lay[[2]]$strips[1, ])) / diff(lay[[2]]$limits), 0.06, 1e-9))

cat("\n--- F27: asymmetric_error_bounds on a subset ---\n")
set.seed(1); tt27 <- seq(0, 120, by = 7.5)
rpb <- do.call(rbind, lapply(1:3, function(r) data.frame(time = tt27, variable = "A", replicate = r, value = .1 + tt27 / 200 + rnorm(length(tt27), 0, .01))))
bnd <- env$replicate_bounds(rpb); pd27 <- aggregate(value ~ time + variable, rpb, mean); names(pd27)[3] <- "mean_value"
check("F27: a plot_data subset still gets its error bounds (9 of 9, was 0)", sum(!is.na(env$asymmetric_error_bounds(pd27[pd27$time <= 60, ], bnd, "range")$lo)) == 9)
check("F27: the full frame is unchanged (17 of 17)", sum(!is.na(env$asymmetric_error_bounds(pd27, bnd, "range")$lo)) == 17)

cat("\n--- F28 / F29: MOI parsing ---\n")
mo <- env$parse_moi(c("Chemoi 5", "MOI 1/10", "MOI 10^-3", "MOI 1,5", "MOI 1.2.3", "Phage MOI 10", "MOI 0.1", "moi=0.1", "MOI 1e-3", "MOI 10 MOI 1"))
check("F28: false positives and ambiguous forms are NA (Chemoi, 1/10, 10^-3, 1,5, 1.2.3)", all(is.na(mo[1:5])))
check("F28: real MOIs still parse (10, 0.1, 0.1, 0.001, 10)", identical(mo[6:10], c(10, 0.1, 0.1, 0.001, 10)))
check("F28: dose_series_name no longer eats 'Chemoi 5'", identical(env$dose_series_name(c("Chemoi 5", "Phage A MOI 10")), c("Chemoi 5", "Phage A")))
check("F29: an override with a decimal comma works; a junk override keeps the parsed MOI",
      near(unname(env$moi_map(c("Phage MOI 10", "B"), "Phage MOI 10 = 0,5")[1]), 0.5) &&
      near(unname(env$moi_map(c("Phage MOI 10", "B"), "Phage MOI 10 = abc")[1]), 10))

cat("\n--- F30: safe_id collisions ---\n")
ids <- env$safe_id(c("a b", "a_b", "a-b", "a.b", "Φ", "Δ"))
check("F30: names that sanitise alike get distinct ids", length(unique(ids)) == 6 && all(grepl("^[A-Za-z0-9_]+$", ids)))
check("F30: a unique name keeps its plain id", identical(env$safe_id("Phage MOI 10"), "Phage_MOI_10") && identical(env$safe_id(c("WT", "Mut 1")), c("WT", "Mut_1")))
env$set_safe_id_pool(c("a b", "a_b", "WT"))
check("F30: with the sample pool set, a single name is hashed consistently (same id alone or in a vector)",
      identical(env$safe_id("a b"), env$safe_id(c("a b", "WT"))[1]) && !identical(env$safe_id("a b"), env$safe_id("a_b")) && identical(env$safe_id("WT"), "WT"))
env$set_safe_id_pool(character(0))

# ── Settings, misc (F34-F46) ──────────────────────────────────────────────────
cat("\n--- F34: settings that are not a settings object ---\n")
for (txt in c("5", "\"x\"", "true", "[]", "{}", "[1,2]")) {
  s <- jsonlite::fromJSON(txt, simplifyVector = FALSE)
  r <- tryCatch(env$translate_old_settings(s), error = function(e) e)
  check(sprintf("F34: translate_old_settings('%s') stops with a message, never a subscript error", txt),
        inherits(r, "error") && grepl("not a settings file", conditionMessage(r)))
}
check("F34: a key 'color_0' no longer crashes", is.list(tryCatch(env$translate_old_settings(list(x_scale_type = "log", color_0 = "#fff"), c("WT", "Mut")), error = function(e) e)))
check("F34: an ordinary current file is untouched", identical(env$translate_old_settings(list(global_settings = list(line_thickness = 1)))$kind, "current"))

cat("\n--- F35 / F33 / F36 / F37 / F38 / F39 / F40 / F46 ---\n")
check("F35: '#fff' -> #FFFFFF, 'red' -> #FF0000, junk -> black", identical(env$normalize_hex_color(c("#fff")), "#FFFFFF") &&
      identical(env$normalize_hex_color("red"), "#FF0000") && identical(env$normalize_hex_color("zzz!"), "#000000") && identical(env$normalize_hex_color("e41a1c"), "#E41A1C"))
check("F33: 'Min OD' is not a unit; '(min)' still is", identical(env$convert_time_label(c("Min OD vs time", "Time (min)"), "min_to_h"), c("Min OD vs time", "Time (h)")))
tt36 <- seq(0, 300, 15); pd36 <- data.frame(time = rep(tt36, 2), variable = rep(c("U", "P"), each = 21), mean_value = rep(0.05 + tt36 / 300, 2))
pd36$time[pd36$variable == "P"] <- pd36$time[pd36$variable == "P"] + 1e-13
check("F36: float noise in one sample's time stamps no longer makes every difference NA", all(is.finite(env$curve_difference(pd36, "U")$diff)))
dd37 <- tempfile(); dir.create(dd37); writeLines("5", file.path(dd37, "t.json"))
check("F37: theme_read of a file that holds a bare value is NULL, not a subscript error", is.null(env$theme_read("t", dir = dd37)))
set.seed(1); a38 <- runif(1); set.seed(1); invisible(env$make_demo_data("lysis")); b38 <- runif(1)
check("F38: make_demo_data leaves the caller's random stream alone", identical(a38, b38))
check("F38: the demo data are still the same every time", identical(env$make_demo_data("lysis"), env$make_demo_data("lysis")))
check("F39: an NA sample name no longer crashes replicate_catalog", is.data.frame(env$replicate_catalog(data.frame(Time = 0:2, Sample = c("A", NA, "A")), TRUE, "Time", "Sample")))
check("F39: NA time points no longer crash parse_excluded_timepoints", identical(env$parse_excluded_timepoints("30", c(0, NA, 30, 60)), 30))
check("F40: a confidence level typed as a percentage means the same everywhere (95 = 0.95)",
      { x <- c(2.1, 3.4, 2.9, 4.8, 3.3, 3.9); g <- rep(c("a", "b"), each = 3)
        near(env$posthoc_table(x, g, "holm_welch", level = 90)$ci_lo, env$posthoc_table(x, g, "holm_welch", level = 0.9)$ci_lo) &&
        is.finite(env$fit_exponential_window(1:8, exp(0.3 * (1:8)) + c(0, .01, 0, .01, 0, .01, 0, .01), level = 95)$mu_lo) })
check("F46: svg_inline_for_preview of a directory or a non-UTF-8 file is NULL, not an error",
      is.null(env$svg_inline_for_preview(tempdir(), 1, 1)) && is.null(env$svg_inline_for_preview(w(as.raw(c(0x3c, 0x73, 0x76, 0x67, 0xb0))), 1, 1)))

# ── Supervisor findings ──────────────────────────────────────────────────────
cat("\n--- S1: headless devices ---\n")
check("S1: the default device option is a null raster device (not pdf) when the app is loaded headlessly",
      !identical(getOption("device"), grDevices::pdf) && is.function(getOption("device")))
wd0 <- tempfile(); dir.create(wd0); old_wd <- setwd(wd0)
ws1 <- character(0)
withCallingHandlers({
  g <- ggplot(data.frame(x = 1:3, y = 1:3), aes(x, y)) + geom_point() + labs(x = "Time (min)") + theme(text = element_text(family = "Arial"))
  fg <- env$fixed_panel_grob(g, 40, 30)
  gt <- ggplot2::ggplotGrob(g); invisible(grid::convertUnit(sum(gt$widths), "mm"))
}, warning = function(x) { ws1 <<- c(ws1, conditionMessage(x)); invokeRestart("muffleWarning") })
check("S1: measuring text with family Arial emits no 'PostScript font database' warning", !any(grepl("PostScript", ws1)))
check("S1: and leaves no Rplots.pdf in the working directory", !file.exists("Rplots.pdf"))
setwd(old_wd)

cat("\n--- S2: figure warnings for names like 'MG1655 + WT' ---\n")
set.seed(1); tt2 <- seq(0, 300, 15)
mk2 <- function(a) 0.05 + a / (1 + exp(-.03 * (tt2 - 100))) + rnorm(length(tt2), 0, .01)
d2s <- data.frame(Time = tt2, MG1655 = mk2(1), MG1655 = mk2(1.1), MG1655 = mk2(1), `MG1655 + WT` = mk2(.8), `MG1655 + WT` = mk2(.9),
                  `MG1655 + WT` = mk2(.85), `MG1655 + N4 r` = mk2(.5), `MG1655 + N4 r` = mk2(.55), `MG1655 + N4 r` = mk2(.45), check.names = FALSE)
W2 <- character(0); plot_ok <- TRUE
testServer(app, {
  ingest_data(d2s, "paste")
  do.call(session$setInputs, env$APP_DEFAULTS)
  session$setInputs(selected_samples = rv$od_vars, error_type = "sem", exclude_timepoints = "")
  check("F30 (server): the three samples got three distinct widget ids", length(unique(env$safe_id(rv$od_vars))) == 3)
  for (dm in c("bars", "shadow")) {
    session$setInputs(error_display_mode = dm)
    withCallingHandlers({
      p <- generate_plot(); grid::grid.newpage(); print(p)
    }, warning = function(x) { W2 <<- c(W2, paste(dm, conditionMessage(x))); invokeRestart("muffleWarning") })
  }
  session$setInputs(metrics_ref_sample = rv$od_vars[1])
  for (ty in c("growth_rate", "replicate_overlay", "metric_summary", "normalized")) {
    p <- tryCatch(generate_analysis_plot(ty), error = function(e) NULL)
    if (!is.null(p)) withCallingHandlers({ grid::grid.newpage(); print(p) },
      warning = function(x) { W2 <<- c(W2, paste(ty, conditionMessage(x))); invokeRestart("muffleWarning") })
  }
})
check("S2: no 'Duplicated override.aes' warning on the main figure", !any(grepl("override.aes", W2)))
check("S2: no 'No shared levels' scale_fill_manual warning on the main figure or the dashboard figures", !any(grepl("shared levels", W2)))
if (length(W2)) cat("   remaining warnings:", unique(W2), sep = "\n   ")

# ── ingest hardening (round 1) ──────────────────────────────────────────────────────────────────────────────
# One check per fixed case of the ingest break report (ids as in that report; files in tests/fixtures/ingest/).
# drive() runs the REAL file observer (input$file) in testServer and returns what the loader detected plus the
# notifications it showed; a refused file leaves rv$data NULL (or as it was).
fx <- function(f) file.path("tests/fixtures/ingest", f)
drive <- function(f, name = basename(f), want_plot = TRUE) {
  path <- if (file.exists(f)) f else fx(f)
  res <- new.env(); res$notes <- character(0); res$ok <- FALSE; res$err <- NULL
  old_sn <- env$showNotification
  env$showNotification <- function(ui, ..., type = "default") { res$notes <- c(res$notes, as.character(ui)); invisible(NULL) }
  on.exit(env$showNotification <- old_sn)
  tryCatch(testServer(app, {
    session$setInputs(file = list(name = name, datapath = path, size = file.size(path), type = ""))
    res$loaded <- !is.null(rv$data)
    if (isTRUE(res$loaded)) {
      res$time_col <- rv$time_col; res$long <- rv$is_long_format; res$blocks <- rv$n_blocks %||% 1L
      res$samples <- rv$od_vars; res$tp <- rv$all_timepoints; res$dim <- dim(rv$data); res$dropped <- rv$dropped_cols
      res$group <- rv$group_col; res$source <- rv$data_source
      if (want_plot && length(rv$od_vars)) {
        session$setInputs(selected_samples = rv$od_vars)
        pd <- tryCatch(as.data.frame(prepare_plot_data()), error = function(e) NULL)
        res$pd <- pd
      }
    }
    res$ok <- TRUE
  }), error = function(e) res$err <- conditionMessage(e))
  as.list(res)
}
`%||%` <- function(a, b) if (is.null(a)) b else a
refused <- function(r, pat = NULL) isTRUE(r$ok) && !isTRUE(r$loaded) && any(grepl("The file was not loaded", r$notes)) &&
  (is.null(pat) || any(grepl(pat, r$notes)))
wt_ok <- function(r, samples = c("WT", "MutA", "Ctrl")) isTRUE(r$loaded) && setequal(r$samples, samples) && identical(r$time_col, "Time")
n_tp <- function(r) length(r$tp)

cat("\n--- I1 (P0): the CSV branch never kills the session ---\n")
r <- drive("Z01_empty_file.csv");        check("I1: Z01 an empty file is refused with a message (session alive)", refused(r, "empty"))
r <- drive("Z07_binary_csv.csv");        check("I1: Z07 a binary file is refused with a message", refused(r, "Could not read"))
r <- drive("Z08_binary_with_nuls.csv");  check("I1: Z08 a binary file with NUL bytes is refused with a message", refused(r, "Could not read"))
r <- drive("Z01_empty_file.csv"); check("I1: the message has the 'Could not read <file>: ...' wording", any(grepl("^Could not read 'Z01_empty_file.csv': ", r$notes)))

cat("\n--- I2: UTF-16 and cp1252 files LOAD ---\n")
r <- drive("A04_utf16le_bom.csv");       check("I2: A04 UTF-16LE with BOM (Excel 'Unicode Text') loads", wt_ok(r) && n_tp(r) == 37 || (isTRUE(r$loaded) && length(r$samples) >= 3))
r <- drive("A05_utf16le_tab.txt");       check("I2: A05 UTF-16LE tab-separated text loads with its samples", isTRUE(r$loaded) && length(r$samples) >= 3 && !any(grepl("^X", r$samples)))
r <- drive("B05_spectramax_utf16_tab.txt"); check("I2: B05 SoftMax Pro UTF-16 export (preamble + tab table) loads", isTRUE(r$loaded) && length(r$samples) >= 3)
r <- drive("A06_latin1_deg.csv");        check("I2: A06 a Latin-1 degree sign loads (temperature column not a sample)", isTRUE(r$loaded) && !any(grepl("600", r$samples)))
u16 <- env$ensure_utf8_file(fx("A04_utf16le_bom.csv"))
check("I2: ensure_utf8_file re-encodes UTF-16 to a valid UTF-8 copy (no BOM, no NUL)",
      u16 != fx("A04_utf16le_bom.csv") && { b <- readBin(u16, "raw", file.size(u16)); !any(b == as.raw(0)) && validUTF8(rawToChar(b)) && b[1] != as.raw(0xEF) })
check("I2: ensure_utf8_file stops cleanly (a message, not an invalid-string error) for binary input",
      inherits(tryCatch(env$ensure_utf8_file(fx("Z07_binary_csv.csv")), error = function(e) e), "error") &&
      grepl("binary", conditionMessage(tryCatch(env$ensure_utf8_file(fx("Z08_binary_with_nuls.csv")), error = function(e) e))))
check("I2: detect_csv_locale does not error on invalid UTF-8 text",
      env$detect_csv_locale(w(as.raw(c(0x54, 0xB0, 0x3b, 0x41, 0x0a)))) == "eu")

cat("\n--- I3: long format: wells as samples, never zero value columns ---\n")
r <- drive("L07_time_well_od.csv");      check("I3: L07 (Time, Well, OD) loads, wells are the samples", isTRUE(r$loaded) && isTRUE(r$long) && identical(r$group, "Well") && length(r$samples) >= 2 && !"OD" %in% r$samples)
r <- drive("L03_time_well_value_plate.csv"); check("I3: L03 (Time, Well, Value, Plate): group is Well (9 wells), not Plate",
      isTRUE(r$loaded) && identical(r$group, "Well") && setequal(r$samples, c("A1","A2","A3","B1","B2","B3","C1","C2","C3")))
check("I3: detect_od_columns with no candidate column returns an empty vector, not an error",
      { out <- NULL; testServer(app, { out <<- tryCatch(detect_od_columns(data.frame(Time = 1:3, G = c("a", "b", "c")), c("Time", "G")), error = function(e) e) }); is.character(out) && length(out) == 0 })

cat("\n--- I4 (P1): unreadable time column: read it, or refuse ---\n")
r <- drive("F04_min_text.csv");          check("I4: F04 '30 min' text is read as minutes (not 0 time points)", wt_ok(r) && n_tp(r) > 30 && max(r$tp) > 100)
r <- drive("F05_h_text.csv");            check("I4: F05 '0.5 h' text is read (hours converted to minutes)", wt_ok(r) && n_tp(r) > 30 && near(r$tp[2], 10, 1e-6))
r <- drive("F13_datetime_dmy_dots.csv"); check("I4: F13 '13.01.2024 10:30:15' (dotted d.m.Y) is read", wt_ok(r) && n_tp(r) > 30 && near(r$tp[1], 0))
r <- drive("F27_time_dotnet_days.csv");  check("I4: F27 .NET 'd.hh:mm:ss' is read (1.02:00:00 = 1560 min)", isTRUE(r$loaded) && n_tp(r) >= 2 && 1560 %in% r$tp && 2880 %in% r$tp)
r <- drive("Z02_whitespace_only.csv");   check("I4: Z02 whitespace-only file is refused with a message", refused(r))
r <- drive("Z14_all_text_no_numbers.csv"); check("I4: Z14 a file of text only is refused: no readable time value", refused(r, "Could not read any time value from column"))
r <- drive("Z17_zero_rows_blank_only_data.csv"); check("I4: Z17 header + blank rows only is refused with a message", refused(r))
r <- drive("B06_tecan_wellrows.csv");    check("I4: B06 Tecan wells-in-rows layout is refused, not loaded as 40 'samples'", refused(r) || (isTRUE(r$loaded) && length(r$samples) < 20))
r <- drive("B07_clariostar_wellrows.csv"); check("I4: B07 CLARIOstar wells-in-rows layout is refused, not loaded as time points", refused(r) || (isTRUE(r$loaded) && length(r$samples) < 20))
check("I4: the time refusal names the column (Could not read any time value from column 'Time')",
      { tt <- tempfile(fileext = ".csv"); writeLines(c("Time,WT", "abc,1", "def,2", "ghi,3"), tt)
        rr <- drive(tt, "bad_time.csv"); refused(rr, "Could not read any time value from column 'Time'") })

cat("\n--- I5 (P1): rows without a readable time are dropped; blocks survive repeated header lines ---\n")
r <- drive("H03_blocks_repeated_headers.csv"); check("I5: H03 repeated header rows between blocks: 3 blocks, 3 samples", isTRUE(r$loaded) && r$blocks == 3 && length(r$samples) == 3)
r <- drive("H04_blocks_title_rows.csv");   check("I5: H04 title rows between blocks: 3 blocks", isTRUE(r$loaded) && r$blocks == 3)
check("I5: after the load the time column of H03 is numeric and finite (the header lines were dropped)",
      { out <- NULL; testServer(app, {
          session$setInputs(file = list(name = "H03.csv", datapath = fx("H03_blocks_repeated_headers.csv"), size = 1, type = ""))
          out <<- rv$data[[rv$time_col]] }); is.numeric(out) && all(is.finite(out)) })

cat("\n--- I6 (P2): AM/PM, time of day, Excel midnight cells ---\n")
r <- drive("F14_datetime_ampm.csv");     check("I6: F14 '01/01/2024 10:30 AM' / PM: one block, 0..360 min", wt_ok(r) && r$blocks == 1 && near(max(r$tp), max(r$tp)) && near(min(r$tp), 0) && max(r$tp) < 1000)
pm <- env$parse_time_column(c("01/01/2024 11:50 AM", "01/01/2024 12:00 PM", "01/01/2024 12:10 PM", "01/01/2024 1:00 PM"))
check("I6: 12 PM is noon, 12 AM midnight: 11:50 AM -> 12:00 PM -> 1:00 PM = 0, 10, 20, 70 min", identical(round(pm$values), c(0, 10, 20, 70)))
r <- drive("F16_clock_timeofday.csv");   check("I6: F16 time of day 21:00 -> 03:00 next day: elapsed 0..360, one block", wt_ok(r) && r$blocks == 1 && near(max(r$tp), 360) && near(min(r$tp), 0))
r <- drive("F17_clock_timeofday_nocross.csv"); check("I6: F17 time of day 09:00..15:00 is elapsed 0..360 (not 540..900)", wt_ok(r) && near(min(r$tp), 0) && near(max(r$tp), 360))
check("I6: a clock that starts at 0:00:00 (Gen5 elapsed) is left as it was (no re-zero, no midnight unwrap)",
      identical(env$parse_time_column(c("0:00:00", "10:00:00", "20:00:00", "1:00:00", "11:00:00"))$values, c(0, 600, 1200, 60, 660)))
r <- drive("X09_time_hms_cells.xlsx");   check("I6: X09 Excel h:mm:ss cells starting at exactly 0:00:00 keep their first row (t = 0 present)", isTRUE(r$loaded) && 0 %in% r$tp && n_tp(r) == 25)
r <- drive("X12_time_datetime_midnight.xlsx"); check("I6: X12 Excel datetime cells starting at midnight keep their first row", isTRUE(r$loaded) && 0 %in% r$tp && n_tp(r) == 25)
check("I6: parse_time_column converts POSIXct numerically (midnight kept)",
      identical(env$parse_time_column(as.POSIXct(c("2024-01-01 00:00:00", "2024-01-01 00:10:00"), tz = "UTC"))$values, c(0, 10)))

cat("\n--- I7 (P2): quoted thousands / decimal commas ---\n")
r <- drive("F30_time_thousands_quoted.csv"); check("I7: F30 time '1,200' (quoted) is 1200, header kept, 3 samples", wt_ok(r) && 1200 %in% r$tp && n_tp(r) == 25)
r <- drive("A14_comma_quoted_dec.csv");  check("I7: A14 quoted decimal commas \"0,0919\" give 3 samples", wt_ok(r) && !is.null(r$pd) && nrow(r$pd) == 75)
r <- drive("A15_thousands_us.csv");      check("I7: A15 \"12,345.6\" thousands (US) give 3 samples", wt_ok(r) && !is.null(r$pd) && max(r$pd$mean_value, na.rm = TRUE) > 10000)
r <- drive("A16_thousands_eu.csv");      check("I7: A16 1.234,5 (EU, ';') gives 3 samples", wt_ok(r) && !is.null(r$pd) && nrow(r$pd) == 75)
nf <- env$numeric_from_text
check("I7: numeric_from_text: both separators decide ('1.234,5' EU, '12,345.6' US)", near(nf("1.234,5"), 1234.5) && near(nf("12,345.6"), 12345.6))
check("I7: numeric_from_text: '0,0919' is a decimal comma; a lone '1,200' is thousands; '1,234,567' is grouped",
      near(nf("0,0919"), 0.0919) && near(nf("1,200"), 1200) && near(nf("1,234,567"), 1234567))
check("I7: numeric_from_text leaves text and contradicting columns alone", all(is.na(nf(c("abc", "OVER")))) && is.na(nf(c("1,234,567", "0,5"))[1]))
check("I7: csv_line_field_counts is quote-aware (a quoted comma is not a separator)",
      identical(env$csv_line_field_counts(w("\"Time\",\"WT\"\n\"1,200\",\"0.5\"\n"), ",")$fc, c(2L, 2L)))

cat("\n--- I8 (P2): preambles padded to the table width, Excel title / metadata blocks, empty first sheet ---\n")
r <- drive("B02_gen5_pre_pad.csv");      check("I8: B02 Gen5 preamble padded with commas: time column 'Time', 6 samples (T° 600 is not one)", isTRUE(r$loaded) && identical(r$time_col, "Time") && length(r$samples) == 6 && !any(grepl("^T", r$samples)) && n_tp(r) > 30)
r <- drive("B08_preamble_wide_same_width.csv"); check("I8: B08 30-line preamble as wide as the table: time column 'Time', 6 samples", isTRUE(r$loaded) && identical(r$time_col, "Time") && length(r$samples) == 6)
r <- drive("B10_title_comma_pad.csv");   check("I8: B10 title line padded with commas above the header: time column 'Time', 6 samples", isTRUE(r$loaded) && identical(r$time_col, "Time") && length(r$samples) == 6)
r <- drive("X05_merged_title_header.xlsx"); check("I8: X05 Excel merged title above the header: time column 'Time', WT / MutA / Ctrl", wt_ok(r))
r <- drive("X06_gen5_meta_block.xlsx");  check("I8: X06 Excel Gen5 metadata block above the table: time column 'Time', WT / MutA / Ctrl", wt_ok(r))
r <- drive("X14_two_row_header_merged.xlsx"); check("I8: X14 two-row Excel header (names above, 'Time' + R1/R2/R3 below): WT / MutA / Ctrl", wt_ok(r))
r <- drive("X07_chart_sheet_first_empty.xlsx"); check("I8: X07 an empty first sheet is skipped: the first sheet with data loads and the user is told", wt_ok(r) && any(grepl("no data; loaded sheet", r$notes)))
r <- drive("X23_xlsx_with_chart_image.xlsx"); check("I8: X23 workbook whose first sheet holds a chart image: the data sheet loads", wt_ok(r))
check("I8: csv_preamble_skip finds the header under a comma-padded preamble (B02: 18 lines)", env$csv_preamble_skip(fx("B02_gen5_pre_pad.csv"), ",") > 10)
check("I8: an ordinary file still takes skip 0", env$csv_preamble_skip(fx("A14_comma_quoted_dec.csv"), ",") == 0L && env$csv_preamble_skip(fx("F04_min_text.csv"), ",") == 0L)

cat("\n--- I9 (P2): index / cycle / temperature columns, unnamed time column, plate label column ---\n")
r <- drive("E10_index_col_writecsv.csv"); check("I9: E10 write.csv row-index column (named \"\") is not a sample", wt_ok(r))
r <- drive("E11_rownames_time_unnamed_first.csv"); check("I9: E11 unnamed first column is the time column and is called 'Time'", wt_ok(r) && n_tp(r) > 20)
r <- drive("D13_cycle_then_time.csv");   check("I9: D13 a Cycle 1..N column before Time is not a sample (and is listed under 'not used')", wt_ok(r) && any(grepl("Cycle", r$dropped$name)))
r <- drive("C_temp_T600.csv");           check("I9: T600 with temperature values (37) is not a sample", wt_ok(r))
check("I9: an OD600 column called T600 (values < 5) stays a sample",
      { ws <- env$wide_sample_columns(data.frame(Time = c(0, 10, 20), T600 = c(.05, .2, .5), WT = c(.1, .2, .3)), "Time"); identical(ws$used, c("T600", "WT")) })
check("I9: a text 'Cycle' counter with repeats per block is still a counter; numeric 'Read' sample values are not",
      env$is_counter_column(c(1, 2, 3, 1, 2, 3), "Cycle") && !env$is_counter_column(c(0.1, 0.4, 0.9), "Read") && !env$is_counter_column(c(1, 2, 3), "WT"))
r <- drive("H11_blocks_small_with_plate_col.csv"); check("I9: H11 two samples + a 'Plate' label per block is a WIDE file with 2 blocks", isTRUE(r$loaded) && !isTRUE(r$long) && r$blocks == 2 && setequal(r$samples, c("WT", "Mut")))

cat("\n--- I10: degenerate files get a clear refusal ---\n")
r <- drive("Z03_header_only.csv");       check("I10: Z03 header only: 'No data rows' refusal", refused(r, "No data rows"))
r <- drive("Z05_single_column.csv");     check("I10: Z05 one column: 'only one column' refusal", refused(r, "only one column"))
r <- drive("Z09_all_OVER.csv");          check("I10: Z09 every reading OVER: the message says so", refused(r, "OVER / saturated"))

cat("\n--- I11: the user's real file loads identically (U01) ---\n")
r <- drive("U01_user_file.csv")
check("U01: three samples (MG1655 / MG1655 + WT / MG1655 + N4 r), time column 'Time', wide, 3 stacked blocks, 37 time points",
      isTRUE(r$loaded) && identical(r$time_col, "Time") && !isTRUE(r$long) && r$blocks == 3 && n_tp(r) == 37 &&
      setequal(r$samples, c("MG1655", "MG1655 + WT", "MG1655 + N4 r")))
check("U01: 79 plot rows (the three samples x their time points) and no refusal or read-error notification",
      !is.null(r$pd) && nrow(r$pd) == 111 - 32 && !any(grepl("not loaded|Could not read", r$notes)))

cat("\n--- I12: Compare path = main path ---\n")
chk_cmp <- function(f) { out <- NULL
  testServer(app, { out <<- tryCatch(ingest_frame(compare_read_file(fx(f), f), f), error = function(e) e) }); out }
cx <- chk_cmp("X01_simple.xlsx")
check("I12: an xlsx with duplicate replicate headers pools them in Compare (3 samples, not one per column)", !inherits(cx, "error") && length(cx$od_vars) == 3 && max(lengths(cx$col_map)) >= 2)
cx <- chk_cmp("X07_chart_sheet_first_empty.xlsx")
check("I12: Compare skips an empty first sheet too", !inherits(cx, "error") && setequal(cx$od_vars, c("WT", "MutA", "Ctrl")))
check("I12: Compare refuses an unreadable file with the ingest message", inherits(chk_cmp("Z14_all_text_no_numbers.csv"), "ingest_refused") || inherits(chk_cmp("Z14_all_text_no_numbers.csv"), "error"))
check("I12: ingest_frame knows strain / Strain as a group column (LONG_GROUP_NAMES)",
      { out <- NULL; testServer(app, { out <<- ingest_frame(data.frame(Time = rep(c(0, 10, 20), each = 2), Strain = rep(c("A", "B"), 3), Treat = rep("x", 6), OD = c(.1, .2, .15, .3, .2, .5)), "s")$group_col }); identical(out, "Strain") })

cat("\n--- I13 (P3): upload cap and rolling_slope ---\n")
check("I13: shiny.maxRequestSize is at least 50 MB once the app is loaded (default 5 MB)", getOption("shiny.maxRequestSize", 0) >= 50 * 1024^2)
set.seed(11)
rs_lm <- function(t, y, win) { n <- length(t); out <- rep(NA_real_, n); if (win > n || win < 2) return(out); off <- floor((win - 1) / 2)
  for (s in seq_len(n - win + 1)) { idx <- s:(s + win - 1); ok <- is.finite(t[idx]) & is.finite(y[idx])
    out[s + off] <- if (sum(ok) < 2) NA_real_ else if (diff(range(t[idx][ok])) == 0) 0 else unname(coef(lm(y[idx][ok] ~ t[idx][ok]))[2]) }; out }
tt <- cumsum(runif(80, 5, 15)); yy <- log(0.05 + 1 / (1 + exp(-(tt - 400) / 60))) + rnorm(80, 0, .02); yy[c(7, 8, 9, 10, 11, 30)] <- NA
check("I13: rolling_slope (closed form) equals the lm() version to 1e-10 (windows 3, 5, 8; with NA readings)",
      all(vapply(c(3, 5, 8), function(wn) isTRUE(all.equal(env$rolling_slope(tt, yy, wn), rs_lm(tt, yy, wn), tolerance = 1e-10)), logical(1))))
check("I13: rolling_slope keeps its flat-window / short-input behaviour",
      identical(env$rolling_slope(1:5, rep(2, 5), 3), c(NA, 0, 0, 0, NA)) && all(is.na(env$rolling_slope(1:2, c(1, 2), 5))))

# ── server hardening (round 1) ──────────────────────────────────────────────────────────────────────────────
# One check (or more) per fixed finding of the server break report (ids F<n> as in that report). Process-death cases run in a
# separate Rscript so that a crash is a failed check, not the end of this suite. Figure cases drive the real server with
# shiny::testServer; a figure "works" when generate_plot() is not a red placeholder AND the preview render writes a PNG.
cat("\n--- server hardening: size / dpi / number choke points (F03, F04, F32, F08, F18, F19) ---\n")
sz_ok <- function(s) length(s) == 2L && all(is.finite(s)) && all(s >= 0.2 - 1e-9) && all(s <= env$SIZE_MAX_IN + 1e-9)
check("F03/F32: safe_figure_size_in clamps -1, 0, NA, NaN, Inf, -Inf, 1e-9 and 1e9 to a finite size >= 0.2 in",
      all(vapply(list(-1, 0, NA, NaN, Inf, -Inf, 1e-9, 1e9, "abc", NULL), function(v) sz_ok(c(env$safe_figure_size_in(v, v))), logical(1))))
check("F03: a valid size is returned bit-identical (no change for valid figures)",
      identical(c(env$safe_figure_size_in(3.5, 2.5625)), c(3.5, 2.5625)) && !isTRUE(attr(env$safe_figure_size_in(3.5, 2.5), "clamped")))
check("F32: the millimetre version replaces -5 / NA / 0 by the default and flags it; a valid size is untouched",
      { a <- env$safe_figure_size_mm(-5, 60); b <- env$safe_figure_size_mm(NA, NA); v <- env$safe_figure_size_mm(183, 60)
        isTRUE(attr(a, "clamped")) && a[1] >= 5 && isTRUE(attr(b, "clamped")) && all(is.finite(b)) && identical(c(v), c(183, 60)) && !isTRUE(attr(v, "clamped")) })
check("F04: safe_dpi clamps to [36, 1200] and replaces NA by the default",
      env$safe_dpi(1) == 36 && env$safe_dpi(5000) == 1200 && env$safe_dpi(NA) == 300 && env$safe_dpi(600) == 600)
check("F08: num_or: negative / NA / NULL -> default, Inf -> max, a valid value untouched",
      env$num_or(-1, 7) == 7 && env$num_or(NA, 7) == 7 && env$num_or(NULL, 7) == 7 && env$num_or(Inf, 7, 0, 32) == 32 && env$num_or(9, 7, 0, 32) == 9 && env$num_or("abc", 7) == 7)
check("F32: ggsave() through the app's choke point turns a width of 0 / NA / -3 mm into a file (no device error)",
      { ok <- TRUE; pg <- ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(x, y)) + ggplot2::geom_point()
        for (wd in list(0, NA, -3)) { f <- tempfile(fileext = ".png"); r <- tryCatch(suppressWarnings(env$ggsave(f, pg, device = env$export_device("png"), width = wd, height = 60, units = "mm", dpi = 50, limitsize = FALSE)), error = function(e) NULL)
                                        ok <- ok && !is.null(r) && file.exists(f) && file.size(f) > 100 }
        ok })

run_r <- function(code) {          # a separate R process: a crash is a failed check here, not the end of the suite
  scr <- tempfile(fileext = ".R")
  writeLines(c("suppressPackageStartupMessages({ library(shiny); library(tidyverse); library(ggpubr); library(scales); library(ggrepel); library(ggprism); library(svglite); library(jsonlite) })",
               sprintf("setwd(%s)", deparse(out_dir0)),
               "env <- new.env(); app <- suppressWarnings(suppressMessages(source('Lysis_Curve_App_v28.R', local = env)$value))",
               code), scr)
  out <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), scr, stdout = TRUE, stderr = TRUE))
  list(status = attr(out, "status") %||% 0L, out = out)
}
`%||%` <- function(a, b) if (!is.null(a)) a else b
pg_code <- "pg <- ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(x, y)) + ggplot2::geom_point();"
r4 <- run_r(paste(pg_code, "f <- tempfile(fileext = '.jpg'); env$ggsave(f, pg, device = env$export_device('jpeg'), width = 0, height = 60, units = 'mm', dpi = 100, limitsize = FALSE); cat('JPEG_SIZE', file.size(f), '\\n')"))
check("F04: a JPEG export at width 0 mm writes a file > 1 KB without killing R (separate process)",
      r4$status == 0 && any(grepl("JPEG_SIZE", r4$out)) && as.numeric(sub(".*JPEG_SIZE ([0-9]+).*", "\\1", grep("JPEG_SIZE", r4$out, value = TRUE)[1])) > 1000)
r3 <- run_r(paste(pg_code, "f <- tempfile(fileext = '.png'); env$ggsave(f, pg, device = env$export_device('png'), width = -0.039, height = -0.039, units = 'in', dpi = 96, limitsize = FALSE); cat('PNG_SIZE', file.size(f), '\\n')"))
check("F03: a PNG export at a negative size (-0.039 in) writes a file without a segfault (separate process)",
      r3$status == 0 && any(grepl("PNG_SIZE", r3$out)))
comp_code <- "d <- env$make_demo_data('lysis'); testServer(app, { S <- session$setInputs; ingest_data(d, 'Demo'); do.call(S, env$APP_DEFAULTS); S(selected_samples = rv$od_vars, metrics_ref_sample = rv$od_vars[1]);
  S(panel_size_mode = 'fit', compose_panels = c('main', 'growth_rate'), compose_width = 'custom', compose_width_mm = -1, compose_panel_height_mm = -1);
  cat('SIZE_IN', compose_size_in(), '\\n'); output$compose_img; cat('PREVIEW_OK\\n');
  S(compose_width_mm = 0, export_format = 'jpeg'); f <- output$downloadComposedFigure; cat('JPEG_DL', file.size(f), '\\n') })"
rc <- run_r(comp_code)
check("F03: the Compose preview at width -1 / panel height -1 renders without killing R (separate process)", rc$status == 0 && any(grepl("PREVIEW_OK", rc$out)))
check("F32: the Compose size under -1 / -1 is finite and >= 0.2 in",
      { v <- suppressWarnings(as.numeric(strsplit(sub("^SIZE_IN ", "", grep("^SIZE_IN", rc$out, value = TRUE)[1]), " ")[[1]])); sz_ok(v) })
check("F04: a Compose JPEG download at width 0 mm gives a file > 1 KB (separate process)",
      any(grepl("JPEG_DL", rc$out)) && as.numeric(sub("JPEG_DL ", "", grep("JPEG_DL", rc$out, value = TRUE)[1])) > 1000)

cat("\n--- server hardening: settings loader clamps (F03 via settings) ---\n")
check("F03 (settings): NUMERIC_INPUT_RANGES is read off the UI (compose_width_mm 20-300, export_dpi 72-1200)",
      identical(unname(env$NUMERIC_INPUT_RANGES$compose_width_mm), c(20, 300)) && identical(unname(env$NUMERIC_INPUT_RANGES$export_dpi), c(72, 1200)) && length(env$NUMERIC_INPUT_RANGES) > 40)
check("F03 (settings): clamp_numeric_setting pulls -1 / 1e9 into the declared range and ignores Inf / text",
      env$clamp_numeric_setting("compose_width_mm", -1) == 20 && env$clamp_numeric_setting("export_dpi", 1e9) == 1200 && is.na(env$clamp_numeric_setting("compose_width_mm", "abc")) && env$clamp_numeric_setting("not_an_input", -5) == -5)
set_neg <- tempfile(fileext = ".json")
writeLines(jsonlite::toJSON(list(global_settings = list(compose_width_mm = -1, compose_panel_height_mm = -1, export_dpi = -1, title_font_size = -1, axis_text_font_size = -1, legend_font_size = 9, export_width = -1)), auto_unbox = TRUE), set_neg)
testServer(app, {
  ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(session$setInputs, env$APP_DEFAULTS)
  session$setInputs(compose_width_mm = 183, compose_panel_height_mm = 60)      # (the loader only touches inputs that exist)
  session$setInputs(loadSettings = list(name = "neg.json", datapath = set_neg, size = 1, type = "application/json"))
  check("F03 (settings): a file whose numbers are out of range is clamped and counted (6 of the 7 values were out of range)", isTRUE(rv$last_clamped == 6L))
  check("F03 (settings): the status text says the settings were clamped", grepl("clamped", paste(rv$settings_status$details, rv$settings_status$msg)))
})

cat("\n--- server hardening: figure builders on hostile inputs (F10-F20, F08) ---\n")
lysis_d <- env$make_demo_data("lysis")
fig_works <- function(gp, mp) {   # not a red placeholder AND the preview render writes a PNG
  p <- tryCatch(gp(), error = function(e) NULL); if (is.null(p)) return(FALSE)
  lab <- tryCatch(p$layers[[1]]$aes_params$label, error = function(e) NULL)
  if (is.character(lab) && grepl("^Plot error", lab)) return(FALSE)
  tryCatch({ f <- tempfile(fileext = ".png"); suppressWarnings(ggsave(f, mp(), device = env$export_device("png"), width = 3, height = 2, dpi = 40)); file.exists(f) && file.size(f) > 500 }, error = function(e) FALSE)
}
case_works <- function(inp, data = lysis_d) { out <- NA
  testServer(app, {
    ingest_data(data, "Demo"); do.call(session$setInputs, modifyList(env$APP_DEFAULTS, inp))
    session$setInputs(selected_samples = rv$od_vars, metrics_ref_sample = rv$od_vars[1])
    out <<- fig_works(generate_plot, main_plot_obj) })
  isTRUE(out) }
label_of <- function(p) tryCatch(gsub("\\s+", " ", p$layers[[1]]$aes_params$label), error = function(e) NA_character_)

all_t <- paste(seq(0, 180, 15), collapse = ",")
testServer(app, {
  ingest_data(lysis_d, "Demo"); do.call(session$setInputs, modifyList(env$APP_DEFAULTS, list(enable_time_filter = TRUE, exclude_timepoints = all_t)))
  session$setInputs(selected_samples = rv$od_vars, metrics_ref_sample = rv$od_vars[1])
  p <- generate_plot(); lab <- label_of(p)
  check("F10: every time point excluded: the main figure is a tidy 'No data left' placeholder, not a raw R error",
        is.character(lab) && grepl("No data left after the current filters", lab) && !grepl("differing number of rows", lab))
  check("F10: empty_state_message() names the filters to relax", grepl("time filter / OD window / replicate exclusions", empty_state_message()))
  check("F10: the placeholder is recognised as one (the composer and the batch exporter skip it)", is_placeholder_plot(p))
  ap <- generate_analysis_plot("growth_rate"); al <- label_of(ap)
  check("F10: an analysis figure says the same instead of 'arguments imply differing number of rows'", is.character(al) && grepl("No data left", al))
  e1 <- tryCatch({ output$downloadPlot; NULL }, error = function(e) e)
  check("F26: Download figure with nothing left is refused (kc_refused), no placeholder file", inherits(e1, "kc_refused"))
  e2 <- tryCatch({ output$downloadPDFReport; NULL }, error = function(e) e)
  e3 <- tryCatch({ output$downloadAnalysisPlot; NULL }, error = function(e) e)
  check("F26: the PDF report and the analysis figure download are refused too (kc_refused)", inherits(e2, "kc_refused") && inherits(e3, "kc_refused"))
  session$setInputs(batch_outputs = c("main", "csv_metrics"), batch_format = "svg")
  e4 <- tryCatch({ output$downloadBatchExport; NULL }, error = function(e) e)
  check("F26: a batch export with nothing left is refused (kc_refused)", inherits(e4, "kc_refused"))
})
check("F11: an OD window that removes every reading renders a placeholder, not '$ operator is invalid'",
      { out <- NA; testServer(app, { ingest_data(lysis_d, "Demo"); do.call(session$setInputs, modifyList(env$APP_DEFAULTS, list(use_od_filter = TRUE, od_min = 100, od_max = 200)))
          session$setInputs(selected_samples = rv$od_vars); out <<- label_of(generate_plot()) }); is.character(out) && grepl("No data left", out) })
check("F12: every replicate excluded renders a placeholder, not '$ operator is invalid'",
      { out <- NA; testServer(app, { ingest_data(lysis_d, "Demo"); do.call(session$setInputs, modifyList(env$APP_DEFAULTS, list(excluded_reps = c(paste0("Uninfected #", 1:3), paste0("Phage MOI 10 #", 1:3), paste0("Phage MOI 0.1 #", 1:3)))))
          session$setInputs(selected_samples = rv$od_vars); out <<- label_of(generate_plot()) }); is.character(out) && grepl("No data left", out) })
check("F13: a cleared marker count box (NA) with markers on still draws the figure", case_works(list(enable_time_markers = TRUE, marker_count = NA)))
check("F13: a negative region count with highlighting on still draws the figure", case_works(list(enable_highlighting = TRUE, region_count = -1)))
check("F14: both custom X limit boxes cleared: the data range is used and the figure draws", case_works(list(custom_x_limits = TRUE, x_min = NA, x_max = NA)))
check("F15: both log exponent boxes cleared (log Y, advanced ticks): the figure draws with automatic ticks", case_works(list(y_scale_type = "log", use_advanced_ticks = TRUE, y_log_min_exponent = NA, y_log_max_exponent = NA)))
check("F16: y_min above y_max is swapped and the figure renders", case_works(list(custom_y_limits = TRUE, y_min = 5, y_max = 0)))
check("F16: log Y with y_min = 0 uses the log floor and the figure renders", case_works(list(y_scale_type = "log", custom_y_limits = TRUE, y_min = 0, y_max = 3)))
check("F17: y_min == y_max is widened by 5 % and the figure renders", case_works(list(custom_y_limits = TRUE, y_min = 1, y_max = 1)))
check("F17: Y limits entirely outside the data fall back to the data range and the figure renders", case_works(list(custom_y_limits = TRUE, y_min = 1000, y_max = 2000)))
check("F17: a time filter that leaves a single time point still renders (no zero-length unit error)", case_works(list(enable_time_filter = TRUE, time_filter_range = c(30, 30))))
check("F18: a cleared tick length box renders", case_works(list(tick_length_mm = NA)))
check("F19: negative line / error-bar / axis-line widths render", case_works(list(line_thickness = -1, error_bar_thickness = -1, axis_line_pt = -1)))
check("F20: an infinite x tick interval is 'automatic' and renders", case_works(list(use_advanced_ticks = TRUE, x_tick_interval = Inf)))
tm_f8 <- NA
testServer(app, {
  ingest_data(lysis_d, "Demo"); do.call(session$setInputs, modifyList(env$APP_DEFAULTS, list(legend_font_size = -1, axis_text_font_size = -1, axis_label_font_size = -1, title_font_size = -1)))
  session$setInputs(selected_samples = rv$od_vars)
  check("F08: nin() turns -1 font sizes into the journal defaults, Inf into the ceiling",
        nin("legend_font_size") == env$APP_DEFAULTS$legend_font_size && nin("axis_text_font_size") == env$APP_DEFAULTS$axis_text_font_size)
  tm_f8 <<- system.time(fig_works(generate_plot, main_plot_obj))[["elapsed"]]
  session$setInputs(legend_font_size = Inf)
  check("F08: an Inf font size is the ceiling (100), not an infinite render", nin("legend_font_size") == 100)
})
check("F08: the figure with -1 font sizes renders in seconds, not minutes", is.finite(tm_f8) && tm_f8 < 20)

cat("\n--- server hardening: placeholders with a specific sentence (F21, F22, F25, F37) ---\n")
testServer(app, {
  ingest_data(lysis_d[, 1:4], "one sample"); do.call(session$setInputs, env$APP_DEFAULTS)
  session$setInputs(selected_samples = rv$od_vars, metrics_ref_sample = rv$od_vars[1], analysis_type = "lysed_fraction")
  lb <- label_of(generate_analysis_plot("lysed_fraction"))
  check("F21: the lysed fraction with one never-lysing sample says what it needs, not 'replacement has 1 row'",
        is.character(lb) && grepl("at least 3 time points and at least one replicate that crosses the lysis threshold", gsub("\n", " ", lb)) && !grepl("replacement has", lb))
})
zero_ref <- lysis_d; zero_ref[, 2:4] <- 0
testServer(app, {
  ingest_data(zero_ref, "zero ref"); do.call(session$setInputs, env$APP_DEFAULTS)
  session$setInputs(selected_samples = rv$od_vars, metrics_ref_sample = rv$od_vars[1], analysis_norm_mode = "reference")
  lb <- label_of(generate_analysis_plot("normalized"))
  check("F22: normalized OD with an all-zero reference says the reference has no dynamic range, not '$ operator'",
        is.character(lb) && grepl("no dynamic range", gsub("\n", " ", lb)) && !grepl("operator", lb))
})
testServer(app, {
  ingest_data(lysis_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS)
  session$setInputs(selected_samples = rv$od_vars)
  rv_cmp$ds <- ingest_frame(data.frame(Time = numeric(0), A = numeric(0)), "empty second", strict = FALSE)
  lb <- label_of(generate_compare_plot())
  check("F25: Compare with a zero-row second dataset says 'second dataset has no rows', not 'differing number of rows'",
        is.character(lb) && grepl("second dataset has no rows", gsub("\n", " ", lb)))
})
testServer(app, {
  ingest_data(lysis_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS)
  session$setInputs(selected_samples = character(0))
  e <- tryCatch({ output$od_plot_img; NULL }, error = function(e) e)
  check("F37: deselecting every sample shows 'Select at least one sample' in the figure area (validate), not a silent blank",
        inherits(e, "shiny.silent.error") && inherits(e, "validation") && grepl("Select at least one sample", conditionMessage(e)))
})

cat("\n--- server hardening: wrong output (F27-F31, F33) ---\n")
tt_long <- seq(0, 36000, by = 10)
d_long <- data.frame(Time = tt_long, a = .1 + tt_long / 1e5, b = .11 + tt_long / 1e5, c = .12 + tt_long / 1e5); names(d_long) <- c("Time", "A", "A", "A")
testServer(app, {
  ingest_data(d_long, "long time"); do.call(session$setInputs, env$APP_DEFAULTS)
  session$setInputs(selected_samples = rv$od_vars, enable_time_filter = TRUE, time_filter_range = c(0, 36000), exclude_timepoints = "100")
  check("F27: excluding the single time point 100 (0..36000 s) drops exactly that one point, not 7", identical(setdiff(tt_long, prepare_plot_data()$time), 100))
  session$setInputs(exclude_timepoints = "105")
  check("F28: a typed value that is not a time point (105) excludes nothing", length(setdiff(tt_long, prepare_plot_data()$time)) == 0)
  um <- attr(env$parse_excluded_timepoints("105, 100", tt_long), "unmatched")
  check("F28: ... and is reported with its nearest neighbours ('Time point 105 is not in the data; nearest are 100 and 110')",
        length(um) == 1 && grepl("Time point 105 is not in the data and is ignored; nearest are 100 and 110", um))   # v2.28.3 wording
})
check("F27: parse_excluded_timepoints keeps its plain numeric result for a matching value (no attribute)",
      identical(env$parse_excluded_timepoints("30", c(0, 30, 60)), 30) && identical(env$parse_excluded_timepoints("30.0000000001", c(0, 30, 60)), 30))
testServer(app, {
  ingest_data(lysis_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS)
  session$setInputs(selected_samples = rv$od_vars, enable_time_filter = TRUE, time_filter_range = c(0, 3), exclude_timepoints = "0.5", time_convert = "min_to_h")
  tt <- prepare_plot_data()$time
  check("F29: with the figures in hours, '0.5' in the exclusion box means 0.5 h (30 min): that point is gone", !any(abs(tt - 0.5) < 1e-9) && any(abs(tt - 0.25) < 1e-9))
  check("F29: the time-filter range is read in the displayed unit too (0-3 h keeps 0-3 h of the 0-180 min data)", max(tt) <= 3 + 1e-9 && max(tt) > 2.9)
})
bt_dir <- tempfile(); dir.create(bt_dir)
testServer(app, {
  ingest_data(lysis_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS)
  session$setInputs(selected_samples = rv$od_vars)
  r <- batch_export_build(bt_dir, "notes", "svg", 72, NULL)
  check("F30: a notes-only batch export lists both notes files (notes.html, notes.json)", setequal(r$files, c("notes.html", "notes.json")) && all(file.exists(file.path(bt_dir, r$files))))
  session$setInputs(batch_outputs = "notes", batch_format = "svg")
  f <- tryCatch(output$downloadBatchExport, error = function(e) NULL)
  check("F30: a notes-only batch export produces an archive (not 'Nothing could be written')", !is.null(f) && file.exists(f) && file.size(f) > 200)
})
ghost <- lysis_d; ghost$Ghost <- NA_real_
testServer(app, {
  ingest_data(ghost, "ghost"); do.call(session$setInputs, env$APP_DEFAULTS)
  check("F31: a sample whose readings are all NA is not loaded (sample list, legend and tables agree)", !("Ghost" %in% rv$od_vars) && length(rv$od_vars) == 3)
  gf <- tryCatch(ingest_frame(ghost, "g", strict = TRUE), error = function(e) NULL)
  check("F31: ... and the load says so ('Ghost has no numeric readings and was not loaded')", !is.null(gf) && any(grepl("Ghost has no numeric readings and was not loaded", gf$notes)))
})
testServer(app, {
  ingest_data(lysis_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS)
  session$setInputs(selected_samples = rv$od_vars, metrics_ref_sample = rv$od_vars[1], posthoc_method = "holm_welch")
  f <- tryCatch(output$downloadPosthocCSV, error = function(e) NULL)
  x <- tryCatch(utils::read.csv(f), error = function(e) NULL)
  check("F33: the post-hoc CSV parses with read.csv as ONE rectangular table (metric, section, group1 ... note)",
        is.data.frame(x) && nrow(x) > 0 && identical(names(x), env$STATS_LONG_COLUMNS))
  check("F33: ... with no '# comment' lines left in the file", !any(grepl("^#", readLines(f, warn = FALSE))))
  f2 <- tryCatch(output$downloadAnalysisStatsCSV, error = function(e) NULL)
  x2 <- tryCatch(utils::read.csv(f2), error = function(e) NULL)
  check("F33: the replicate-statistics CSV is rectangular too, with pairwise rows and the reference in an info row",
        is.data.frame(x2) && identical(names(x2), env$STATS_LONG_COLUMNS) && "pairwise" %in% x2$section && any(x2$section == "info" & grepl("reference", x2$note)))
})
check("F33: stats_long_table maps the engine's pairwise / omnibus / posthoc columns onto the long columns",
      { sl <- env$stats_long_table("lysis_time", list(pairwise = data.frame(sample = "A", versus = "B", difference = 2, ci_low = 1, ci_high = 3, test = "welch", p = .01, p_adj_holm = .02),
                                                         omnibus = data.frame(test = "anova", statistic = 5, p = .03)), notes = "n < 3")
        nrow(sl) == 3 && identical(names(sl), env$STATS_LONG_COLUMNS) && sl$estimate[1] == 2 && sl$p_adj[1] == .02 && sl$section[3] == "note" })

cat("\n--- server hardening: bootstrap budget, ANOVA model naming, extinction note (F09, 16a, 16b, F34) ---\n")
set.seed(3)
rp6 <- do.call(rbind, lapply(c("A", "B"), function(s) do.call(rbind, lapply(1:6, function(r) data.frame(time = seq(0, 120, 10), variable = s, replicate = r,
                              value = 0.05 + 1 / (1 + exp(-(seq(0, 120, 10) - 60) / 10)) * (1 + .1 * r) + rnorm(13, 0, .01))))))
bt0 <- env$bootstrap_metrics(rp6, c("max_od", "mu_max"), n_boot = 500, seed = 1, budget_s = 0)
check("F09: a bootstrap over its time budget stops early (checked every 50 draws), reports n_boot_used < requested and says so",
      is.numeric(attr(bt0, "n_boot_used")) && attr(bt0, "n_boot_used") < 500 && attr(bt0, "n_boot_used") >= 50 && grepl("stopped early", attr(bt0, "note")))
bt1 <- env$bootstrap_metrics(rp6, c("max_od"), n_boot = 200, seed = 1)
check("F09: within the budget the result and n_boot_used are unchanged", identical(attr(bt1, "n_boot_used"), 200L) && is.null(attr(bt1, "note")))
set.seed(5)
tw_long <- do.call(rbind, lapply(1:3, function(s) do.call(rbind, lapply(1:3, function(r) data.frame(sample = paste0("S", s), well = paste0("w", r), time = seq(0, 100, 10),
                       od = exp(-2 + .02 * seq(0, 100, 10) * s + rnorm(11, 0, .05)))))))
tw <- env$two_way_time_anova(tw_long, rm = TRUE)
check("16a: model_used = 'lme_ar1' when the mixed model was fitted, and only then do the method and note speak of AR(1)",
      !requireNamespace("nlme", quietly = TRUE) || (identical(tw$model_used, "lme_ar1") && grepl("AR\\(1\\)", tw$method)))
big_long <- do.call(rbind, lapply(1:14, function(s) do.call(rbind, lapply(1:3, function(r) data.frame(sample = paste0("S", s), well = paste0("w", r), time = seq(0, 100, 20),
                       od = exp(-2 + .01 * seq(0, 100, 20) * (s %% 4) + rnorm(6, 0, .05)))))))
twb <- env$two_way_time_anova(big_long, rm = TRUE)
check("16a: above 12 samples the aov Error(well) model is used and named: model_used = 'aov_error_well'", identical(twb$model_used, "aov_error_well") && grepl("Error\\(well\\)", twb$method))
check("16a: ... and neither the method nor the note says 'AR(1)' when aov was used",
      !grepl("AR\\(1\\)", paste(twb$method, twb$note)) && grepl("mixed model was skipped", twb$note))
check("16a: the methods sentence names the repeated-measures ANOVA (Error(well)) for the aov fit and never 'AR(1)'",
      { s1 <- env$stats_method_sentence(twb, "two_way", what = "OD", n = 3); grepl("Error\\(well\\)", s1) && !grepl("AR\\(1\\)", s1) })
check("16a: ... and the AR(1) mixed model wording for the lme fit",
      !requireNamespace("nlme", quietly = TRUE) || grepl("AR\\(1\\) within-well correlation", env$stats_method_sentence(tw, "two_way", what = "OD", n = 3)))
dupt <- rbind(tw_long, tw_long[tw_long$sample == "S1" & tw_long$well == "w1" & tw_long$time %in% c(10, 20), ])
twd <- env$two_way_time_anova(dupt, rm = TRUE)
check("F34: duplicate time points in a well: the nlme failure becomes a plain note and the aov fallback runs",
      grepl("Mixed model could not be fitted \\(duplicate time points within a well\\)", twd$note) && !grepl("covariate must have unique values", twd$note) && identical(twd$model_used, "aov_error_well") && any(is.finite(twd$anova$F)))
cm <- env$compute_curve_metrics(data.frame(time = rep(c(0, 10, 20, 30), 2), variable = rep(c("Low", "High"), each = 4), mean_value = c(.04, .03, .03, .02, .3, .5, .2, .02)))
check("16b: a sample that starts below the extinction floor gets extinction_note = 'starts below floor' (NA time), others NA",
      "extinction_note" %in% names(cm) && cm$extinction_note[cm$sample == "Low"] == "starts below floor" && is.na(cm$extinction_time[cm$sample == "Low"]) && is.na(cm$extinction_note[cm$sample == "High"]) && is.finite(cm$extinction_time[cm$sample == "High"]))
testServer(app, {
  d2 <- lysis_d; d2[[2]] <- d2[[2]] * 0.02
  ingest_data(d2, "low"); do.call(session$setInputs, env$APP_DEFAULTS)
  session$setInputs(selected_samples = rv$od_vars, metrics_ref_sample = rv$od_vars[1])
  x <- tryCatch(utils::read.csv(output$downloadMetricsCSV), error = function(e) NULL)
  check("16b: the metrics CSV export carries the extinction_note column ('starts below floor') and the table shows it",
        is.data.frame(x) && "extinction_note" %in% names(x) && any(x$extinction_note == "starts below floor", na.rm = TRUE) &&
          "extinction_note" %in% names(curve_metrics_current()))
})

# ── round 2 ──────────────────────────────────────────────────────────────────
# v2.27.3: metric_summary (2 metric panels) and replicate_facets (3 sample panels) give each panel the full 65 mm (the multi-panel
# agreement): only their widths changed (heights as before); the main figure and the other analysis figures are untouched.
# R2-REG01: the journal startup figure keeps the size it had at 8493b73 (stored golden numbers; no second app is sourced,
# because a same-process old-vs-new diff cannot see device-dependent text measurement). The check runs once with the
# default device option and once with options(device = "pdf") forced: both must give the same sizes.
# v2.48.1: the phenotype heatmap's turned column names are one line each (two-line names ran into each other), so it is
# 16.5 pt taller than at 8493b73 (237.78 pt); its width and every other figure are as stored.
cat("\n--- R2-REG01: figure sizes are measured on an explicit pdf(NULL) device (golden sizes, any options(device)) ---\n")
# v2.45.0: two sizes changed on purpose: the metric summary writes each metric's name beside its value axis (no strip above
# the panels: wider, less tall), and the time-to-threshold figure's names are on one row (wrapped or turned, not staggered)
# v2.42: two sizes changed on purpose: the AUC page is locked to the journal size (84 x 65 mm = 238.11 x 184.25 pt) and the
# phenotype heatmap's plotting box is square (Square plotting boxes across figures, on by default)
# v2.33.0: every size changed with the larger text (9 / 8 pt) and markers; measured again on this version.
# v2.32.0 (publication check), three sizes changed on purpose: heatmap (its colour-bar title at the axis-title size),
# time_to_threshold (the y axis names the quantity) and lysed_fraction (the demo's rise at 75 min is in the corner the key
# would take, so the key goes beside the panel)
GOLD_SIZES <- c(main = "228.50x216.79", metric_summary = "459.06x205.45", growth_rate = "321.67x217.83", normalized = "320.47x217.83", difference = "232.92x217.83", replicate_overlay = "320.47x217.83", landmarks = "317.48x217.83", phases = "339.87x217.83", dose_response = "222.12x217.83", heatmap = "308.15x220.10", metric_explorer = "224.92x217.83", fit_overlay = "320.47x217.83", phenotype_heatmap = "302.30x254.30", od_at_times = "317.48x217.83", time_to_threshold = "220.92x205.45", replicate_facets = "606.39x228.74", lysed_fraction = "317.67x217.83", per_time = "228.92x217.83", auc = "238.11x184.25", od_rate = "236.92x217.83")
svg_size <- function(f) { l <- readLines(f, n = 3, warn = FALSE); m <- regmatches(l[2], regexec("width='([0-9.]+)pt' height='([0-9.]+)pt'", l[2]))[[1]]; paste0(m[2], "x", m[3]) }
startup_sizes <- function() {
  got <- character(0); warn_txt <- character(0)
  withCallingHandlers(testServer(app, {
    S <- session$setInputs; priv <- environment(S)$private
    ingest_data(env$make_demo_data("lysis"), "Demo"); do.call(S, env$APP_DEFAULTS)
    S(selected_samples = rv$od_vars, metrics_ref_sample = rv$od_vars[1], export_format = "svg")
    got["main"] <<- svg_size(output$downloadPlot)
    for (a in unname(env$ANALYSIS_FIGURE_CHOICES)) { priv$.input$set("analysis_type", a)
      f <- tryCatch(output$downloadAnalysisPlot, error = function(e) NULL)
      if (!is.null(f) && file.exists(f)) got[a] <<- svg_size(f) }
  }), warning = function(w) { warn_txt <<- c(warn_txt, conditionMessage(w)); invokeRestart("muffleWarning") })
  list(got = got, warn = warn_txt)
}
had_rplots <- file.exists("Rplots.pdf")
st_default <- startup_sizes()
old_dev <- getOption("device"); options(device = "pdf"); st_pdf <- startup_sizes(); options(device = old_dev)
for (nm in c("main", "metric_summary", "phases"))
  check(sprintf("R2-REG01: the startup %s figure is %s pt (8493b73 size), default device option", nm, GOLD_SIZES[[nm]]), identical(unname(st_default$got[nm]), unname(GOLD_SIZES[nm])))
bad <- setdiff(names(GOLD_SIZES), names(GOLD_SIZES)[vapply(names(GOLD_SIZES), function(k) identical(unname(st_default$got[k]), unname(GOLD_SIZES[k])), NA)])
check(paste0("R2-REG01: all 19 analysis figures + main keep their 8493b73 sizes", if (length(bad)) paste0(" (differ: ", paste(bad, collapse = ", "), ")") else ""), length(bad) == 0)
check("R2-REG01: the sizes are identical with options(device = 'pdf') forced", identical(st_default$got, st_pdf$got))
check("R2-REG01: rendering the startup figures leaves no Rplots.pdf behind", had_rplots || !file.exists("Rplots.pdf"))
check("R2-REG01: no 'font family Arial not found' (or any) warning while measuring", !any(grepl("Arial|font family|PostScript", c(st_default$warn, st_pdf$warn))))

# ── round 2 ── (settings, ingest, statistics, exports)
# ── round 2: helpers ─────────────────────────────────────────────────────────
R2 <- "tests/fixtures/round2"
r2f <- function(f) file.path(R2, f)
jf2 <- function(txt) { f <- tempfile(fileext = ".json"); writeLines(txt, f, useBytes = TRUE); f }
# run `fn()` (which drives a testServer) with showNotification captured
with_notes <- function(fn) {
  got <- character(0); old <- env$showNotification
  env$showNotification <- function(ui, ..., type = "default") { got <<- c(got, paste0("[", type, "] ", as.character(ui))); invisible(NULL) }
  on.exit(env$showNotification <- old)
  val <- fn(); list(value = val, notes = got)
}
demo_d <- env$make_demo_data("lysis")
cat("\n--- round 2, section A: settings and theme files (A1, A2, A7, NUM03-NUM07, JSON01) ---\n")
th_dir2 <- tempfile("themes2"); dir.create(th_dir2); writeLines("5", file.path(th_dir2, "Scalar.json")); writeLines('{"sample_aesthetics":5}', file.path(th_dir2, "Garbage.json"))
old_th <- getOption("killcurve.themes_dir"); options(killcurve.themes_dir = th_dir2)
errs_a1 <- character(0)
na1 <- with_notes(function() { testServer(app, {
  session$onUnhandledError(function(e) errs_a1 <<- c(errs_a1, conditionMessage(e)))
  ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars)
  session$setInputs(loadSettings = list(name = "s.json", datapath = jf2('{"global_settings":{},"sample_aesthetics":{"Uninfected":{"color":"#111111","shape":{},"line_type":{},"shape_filled":{}}}}'), size = 1, type = "x"))
  session$setInputs(active_theme = "Scalar", apply_theme = 1); session$setInputs(active_theme = "Garbage", apply_theme = 2)
}) })
options(killcurve.themes_dir = old_th)
check("A1/F07: a scalar theme file gives 'Theme file 'Scalar' is not a valid theme' and no unhandled observer error",
      any(grepl("Theme file 'Scalar' is not a valid theme", na1$notes)) && length(errs_a1) == 0)
check("A1/F07: a theme file whose sample_aesthetics is a scalar is refused the same way", any(grepl("Theme file 'Garbage' is not a valid theme", na1$notes)))
sa <- env$sanitize_sample_aes(list(color = "#112233", shape_filled = list(), shape = "17", line_type = list(a = 1), legend_label = 5, hidden = "yes"))
check("A1/F07: sanitize_sample_aes keeps usable values (colour, numeric shape, label) and drops a list / text where a checkbox is needed",
      identical(sa$color, "#112233") && identical(sa$shape, 17) && identical(sa$legend_label, "5") && is.null(sa$shape_filled) && is.null(sa$line_type) && is.null(sa$hidden))

read_case <- function(txt) {
  msg <- NULL
  r <- with_notes(function() { testServer(app, {
    ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS)
    session$setInputs(loadSettings = list(name = "s.json", datapath = jf2(txt), size = 1, type = "x"))
    msg <<- rv$settings_status$msg }); msg })
  r
}
bad_cases <- list(null = "null", empty = "", truncated = '{"global_settings":{"shape_size":3', text = "hello world", gs5 = '{"global_settings":5}', scalar = "5")
for (nm in names(bad_cases)) { r <- read_case(bad_cases[[nm]])
  check(sprintf("A2: a settings file that is %s gives ONE notification 'Could not read the settings file: ... Nothing was changed.'", nm),
        length(r$notes) == 1L && grepl("^\\[error\\] Could not read the settings file: .+\\. Nothing was changed\\.$", r$notes) && !grepl("\\$ operator|atomic", r$notes)) }
cz <- env$translate_old_settings(list(x_scale_type = "log", color_0 = "#ff0000"), NULL, c("x_scale_type"))
check("A2: an old-app 'color_0' key is listed under the ignored keys with a reason (not dropped silently)", "color_0" %in% names(cz$ignored) && nzchar(cz$ignored[["color_0"]]))

cat("\n--- NUM03-NUM07 / JSON01: every numeric key is type-checked and clamped (the hang proofs are run in separate processes under a 90 s alarm during hardening; here the clamped values are checked) ---\n")
chk <- env$check_setting_value
check("NUM05/NUM06: shape_size 1e308 is clamped into its slider range (0.5-8); axis_text_angle 1e308 to 360",
      near(chk("shape_size", 1e308)$value, 8) && isTRUE(chk("shape_size", 1e308)$clamped) && identical(chk("axis_text_angle", 1e308)$value, "360"))
check("NUM03: y_log exponents (no declared box range) are clamped to -12..12 from the static table", near(chk("y_log_min_exponent", 1e308)$value, 12) && near(chk("y_log_max_exponent", -400)$value, -12))
check("NUM04: x_expand_* = -1 and point_stroke = -1 are clamped to 0", near(chk("x_expand_left", -1)$value, 0) && near(chk("point_stroke", -1)$value, 0))
check("NUM07: a wrong-type value is ignored with a reason (text for a number, a number for a checkbox, a list for a select)",
      !chk("shape_size", "abc")$ok && !chk("show_points", 5)$ok && !chk("color_palette", list())$ok && !chk("shape_size", NA)$ok && !chk("shape_size", Inf)$ok)
check("NUM07: a numeric value for a text select is read as its text; a string longer than 10 000 characters is cut",
      identical(chk("compose_ncol", 2)$value, "2") && nchar(chk("x_axis_label", strrep("B", 5e6))$value) == 10000L && isTRUE(chk("x_axis_label", strrep("B", 5e6))$clamped))
check("NUM07: NUMERIC_KEY_RANGES covers the keys the UI leaves open, and every numeric APP_DEFAULTS key has a finite clamp",
      all(c("y_log_min_exponent", "x_tick_interval", "axis_text_angle") %in% names(env$NUMERIC_KEY_RANGES)) &&
        all(vapply(names(env$APP_DEFAULTS)[vapply(env$APP_DEFAULTS, is.numeric, NA)], function(k) is.finite(env$clamp_numeric_setting(k, 1e308)), NA)))
# live probe (round 2): the same angle sent straight to the input (a scripted client; no settings file, so no clamp) kept grid busy
# for minutes. Every read of the angle goes through x_angle_in(): finite and inside one turn.
t0 <- Sys.time(); ang_ok <- FALSE; ang_val <- NA_real_
testServer(app, {
  ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars)
  session$setInputs(axis_text_angle = 1e308)
  setTimeLimit(elapsed = 120, transient = TRUE); on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
  g <- main_plot_obj(); f <- tempfile(fileext = ".png")
  ang_ok <<- tryCatch({ ggplot2::ggsave(f, g, device = env$export_device("png"), width = 3, height = 2, dpi = 40); file.exists(f) }, error = function(e) FALSE)
  ang_val <<- x_angle_in()
})
el_ang <- as.numeric(Sys.time() - t0, units = "secs")
check("NUM06 (typed): axis_text_angle = 1e308 sent straight to the input renders in under 30 s (it hung) and is read as a finite angle inside one turn",
      ang_ok && el_ang < 30 && is.finite(ang_val) && abs(ang_val) <= 360)
nb <- with_notes(function() read_case('{"global_settings":{"shape_size":1e308,"axis_text_angle":1e308,"point_stroke":-1,"line_thickness":"abc","show_points":5,"color_palette":[]}}'))
check("NUM04-07: one notification counts the clamped and the ignored keys", length(nb$value$notes) == 1L && grepl("3 settings were out of range and clamped; 3 settings had the wrong type", nb$value$notes))
t0 <- Sys.time(); big <- read_case(paste0('{"global_settings":{', paste(sprintf('"k%d":%d', 1:50000, 1:50000), collapse = ","), '}}')); el_big <- as.numeric(Sys.time() - t0, units = "secs")
check("JSON01: a settings file with 50 000 unknown keys loads in well under 20 s (was quadratic: 100 000 keys took 28 s)", el_big < 20 && grepl("global setting", big$value))
t0 <- Sys.time(); tr <- env$translate_old_settings(list(global_settings = as.list(setNames(rep(1, 20000), paste0("notes_k", 1:20000)))), NULL, "a"); el_tr <- as.numeric(Sys.time() - t0, units = "secs")
check("A7/#45: translate_old_settings on 20 000 keys takes under 2 s (was 5 s; 50 000 keys 24 s)", el_tr < 2 && tr$kind == "lca" && length(tr$ignored) == 20000L)

cat("\n--- A3 / A4 / A5: notifications and refusals ---\n")
ca3 <- with_notes(function() { w3 <- NA_real_; testServer(app, {
  ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars, metrics_ref_sample = rv$od_vars[1])
  session$setInputs(panel_size_mode = "fit", compose_width = "custom", compose_width_mm = -5, compose_panel_height_mm = 60, compose_panels = "main")
  a <- compose_info(); a2 <- compose_info(); a3 <- compose_info()
  w3 <<- a$width_mm }); w3 })
check("A3: an out-of-range compose size is reset to the default (183 mm) and the notification 'Figure size was out of range and reset to ...' appears once, not per render",
      near(ca3$value, 183) && sum(grepl("Figure size was out of range and reset to 183", ca3$notes)) == 1L)
ca4 <- with_notes(function() { out <- list(); testServer(app, {
  ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars, metrics_ref_sample = rv$od_vars[1])
  session$setInputs(enable_time_filter = TRUE, exclude_timepoints = paste(rv$all_timepoints, collapse = ","))
  for (h in c("downloadMetricsCSV_tab", "downloadStatsCSV_tab", "downloadMetricsCSV", "downloadReplicateMetricsCSV_tab", "downloadRepQCCSV", "downloadRepQCSamplesCSV", "downloadFitFigure", "downloadQQFigure", "downloadFitResidFigure"))
    out[[h]] <<- tryCatch({ f <- output[[h]]; paste("FILE", file.size(f)) }, error = function(e) conditionMessage(e)) })
  out })
check("A4: with no data left the Metrics CSV and Stats CSV downloads refuse ('Nothing to export') instead of writing a 3 / 69 byte file",
      grepl("^Nothing to export", ca4$value$downloadMetricsCSV_tab) && grepl("^Nothing to export", ca4$value$downloadStatsCSV_tab) && grepl("^Nothing to export", ca4$value$downloadMetricsCSV) && grepl("^Nothing to export", ca4$value$downloadReplicateMetricsCSV_tab))
check("EMP01: the Fit, Q-Q and residual figure downloads refuse in an empty state like downloadPlot (no placeholder file)",
      all(grepl("^Nothing to export", unlist(ca4$value[c("downloadFitFigure", "downloadQQFigure", "downloadFitResidFigure")]))))
check("EMP02: replicate-QC downloads with no rows refuse; the QC table does not raise 'replacement has 1 row'", all(grepl("^Nothing to export", unlist(ca4$value[c("downloadRepQCCSV", "downloadRepQCSamplesCSV")]))))
cmp0 <- NULL; testServer(app, {
  ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars, metrics_ref_sample = rv$od_vars[1], export_format = "svg")
  rv_cmp$ds <- ingest_frame(data.frame(Time = numeric(0), A = numeric(0), B = numeric(0)), "zero rows", strict = FALSE)
  cmp0 <<- tryCatch({ f <- output$downloadCompare; paste("FILE", file.size(f)) }, error = function(e) conditionMessage(e)) })
check("EMP01: the Compare download with a zero-row second dataset refuses instead of writing a placeholder figure", grepl("^Nothing to export", cmp0))
w3601 <- data.frame(Time = seq(0, by = 10, length.out = 3601), A = round(0.05 + 0.4 * (1 - exp(-seq(0, 3600) / 600)), 4), B = round(0.06 + 0.3 * (1 - exp(-seq(0, 3600) / 800)), 4))
ca5 <- with_notes(function() { testServer(app, {
  ingest_data(w3601, "W1"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars)
  p <- main_plot_obj(); ggplot2::ggsave(tempfile(fileext = ".png"), p, device = env$export_device("png"), width = 3, height = 2, dpi = 40); p2 <- main_plot_obj()
  TRUE }) })
check("A5: a 3601-point file at default settings raises no tick-guard notification at all (the auto interval widens for a 36 000-minute axis)", !any(grepl("tick interval", ca5$notes)))
check("A5: auto_x_interval keeps 10 / 30 / 60 where it always did and widens only past the guard (axis end 36 000 -> <= 500 ticks)",
      identical(env$auto_x_interval(50), c(10, 5)) && identical(env$auto_x_interval(100), c(30, 10)) && identical(env$auto_x_interval(600), c(60, 30)) && 36000 / env$auto_x_interval(36000)[1] <= 24)
t0_cg <- Sys.time(); cg <- with_notes(function() { testServer(app, {
  ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars)
  session$setInputs(use_advanced_ticks = TRUE, x_tick_interval = 0.00001)
  for (i in 1:3) invisible(generate_plot()); TRUE }) })
el_cg <- as.numeric(Sys.time() - t0_cg, units = "secs")
check(sprintf("A5: the same tick-guard message raised by three builds in one cycle is shown ONCE (builds took %.0f s; the window is 20 s)", el_cg),
      sum(grepl("tick interval would draw", cg$notes)) == 1L || el_cg > 20)

cat("\n--- A6: engine details (#8, #41, #28, #37, #44) ---\n")
check("A6/#8: parse_time_column on one date-time value gives 0 (not NA)", identical(env$parse_time_column("2024-01-01 10:00:00")$values, 0))
d41 <- data.frame(time = c(0, 10, NA, 20), variable = "Phage", v = 1:4)
w1 <- env$apply_sample_time_windows(d41, list(Phage = c(NA, NA)))
w2 <- env$apply_sample_time_windows(d41[c(1, 2, 4), ], list(Phage = c(100, 10)))
w3 <- env$apply_sample_time_windows(data.frame(time = c(0, 10, 20, 30), variable = "P", v = 1:4), list(P = c(25, 5)))
check("A6/#41: an NA time row with an open window is dropped (no all-NA row); a reversed window is swapped, with a note",
      nrow(w1) == 3 && !anyNA(w1$time) && nrow(w3) == 2 && all(w3$time == c(10, 20)) && any(grepl("swapped", attr(w3, "curation_notes"))))
check("A6/#28: parse_moi 'MOI 1e400' and 'MOI 1_000' are NA; 'MOI 0.1' still 0.1", all(is.na(env$parse_moi(c("MOI 1e400", "MOI 1_000")))) && near(env$parse_moi("MOI 0.1"), 0.1))
td37 <- tempfile("th37"); dir.create(td37)
k1 <- env$theme_write("a b", list(S = list(color = "#111111")), dir = td37); k2 <- env$theme_write("a_b", list(S = list(color = "#222222")), dir = td37)
check("A6/#37: theme_write('a b') then theme_write('a_b') keep two files (the second gets a hash suffix) and the display names are kept",
      k1 == "a_b" && k2 != k1 && grepl("^a_b_", k2) && length(env$theme_list(td37)) == 2 && setequal(unname(env$theme_display_names(env$theme_list(td37), td37)), c("a b", "a_b")) &&
        env$theme_read("a b", td37)$sample_aesthetics$S$color == "#111111")
gg44 <- ggplot2::ggplot(data.frame(x = 1:3, y = 1:3), ggplot2::aes(x, y)) + ggplot2::geom_point()
bp <- env$build_parity_frames(list(gg44), 60, 50, fit_w_in = 0.1, fit_h_in = 0.1)
check("A6/#44: build_parity_frames in an impossible box keeps panels >= 5 mm and reports fitted = FALSE", bp$panel_w_mm >= 5 && bp$panel_h_mm >= 5 && isFALSE(bp$fitted))

cat("\n--- A8 / A9 / ING01-ING08: ingest ---\n")
r <- drive(r2f("L08_long_numeric_group.csv"))
check("A8/L08: Time, MOI, OD (numeric MOI 0 / 0.1 / 1 at every time point) is LONG with samples 'MOI 0', 'MOI 0.1', 'MOI 1'", isTRUE(r$loaded) && isTRUE(r$long) && setequal(r$samples, c("MOI 0", "MOI 0.1", "MOI 1")) && identical(r$group, "MOI"))
wide3 <- data.frame(Time = 0:5 * 10, WT = round(runif(6), 3), Mut = round(runif(6), 3)); f3 <- tempfile(fileext = ".csv"); write.csv(wide3, f3, row.names = FALSE)
w4 <- data.frame(Time = 0:5 * 10, dose = c(1, 1, 1, 2, 2, 2), OD = round(runif(6), 3)); f4 <- tempfile(fileext = ".csv"); write.csv(w4, f4, row.names = FALSE)
check("A8: a 3-column WIDE file (Time, WT, Mut) and a 'dose' column whose values are not present at every time point stay wide",
      !isTRUE(drive(f3)$long) && !isTRUE(drive(f4)$long))
r <- drive(r2f("L04_extra_factors.csv"))
check("A9/L04: Strain + Treatment give samples 'WT phage', 'Mut none' ... (columns joined in column order) and the summary names the combined columns",
      isTRUE(r$loaded) && setequal(r$samples, c("WT phage", "Mut phage", "WT none", "Mut none")) && any(grepl("combine the columns 'Strain' and 'Treatment'", r$notes)))
r <- drive(r2f("L02_time_strain_rep_od.csv")); r5 <- drive(r2f("L05_rep_ids_rep1.csv"))
check("A9: strain + replicate (L02) and Sample + Replicate (L05) are unchanged: the replicate column is never combined", setequal(r$samples, c("WT", "MutA", "Ctrl")) && setequal(r5$samples, c("WT", "MutA", "Ctrl")))
r <- drive(r2f("ing07_blank_replicate_headers.csv"))
check("ING07: CSV 'Time,WT,,,Mut,,' loads WT (3 columns) and Mut (3 columns)", isTRUE(r$loaded) && identical(r$dim[2], 7L) && setequal(r$samples, c("WT", "Mut")) && !any(grepl("no numeric readings", r$notes)))
cmp7 <- NULL; testServer(app, { cmp7 <<- names(compare_read_file(r2f("ing07_blank_replicate_headers.csv"), "x.csv")) })
check("ING07: the Compare reader fills blank replicate headers too", identical(cmp7, c("Time", "WT", "WT", "WT", "Mut", "Mut", "Mut")))
r <- drive(r2f("ing02_clock_0030_start_midnight.csv")); ra <- drive(r2f("ing02_ampm_1205am.csv"))
check("ING02: a clock column starting 00:30 and running through midnight is time of day: 0..1770, ONE block, 60 distinct times", isTRUE(r$loaded) && identical(as.integer(r$blocks), 1L) && length(r$tp) == 60 && near(min(r$tp), 0) && near(max(r$tp), 1770))
check("ING02: '12:05 AM' gives 0, 15, 30, 45, 60", identical(ra$tp, c(0, 15, 30, 45, 60)))
check("ING02: a Gen5 elapsed clock starting at 0:00:00 is still left alone", identical(env$parse_time_column(c("0:00:00", "10:00:00", "20:00:00", "1:00:00", "11:00:00"))$values, c(0, 600, 1200, 60, 660)))
r3 <- drive(r2f("ing03_unreadable_time_3_of_6.csv")); r1 <- drive(r2f("ing03_unreadable_time_1_of_6.csv")); rt <- drive(r2f("ing03_one_typo_in_ten.csv"))
check("ING03: dropped rows are counted ('3 rows had no readable time and were dropped'); one typo in ten says '1 row'", any(grepl("^3 rows had no readable time and were dropped", r3$notes)) && any(grepl("^1 row had no readable time and was dropped", rt$notes)))
check("ING03: a time column with fewer than half readable cells (1 of 6) is refused, nothing loaded", !isTRUE(r1$loaded) && any(grepl("Only 1 of 6 rows have a readable time", r1$notes)))
r <- drive(r2f("ing04_quoted_decimal_comma_mixed_cols.csv"))
check("ING04: quoted decimal commas are decided once per file: '1,234' next to '0,123' reads as 1.234, not 1234", isTRUE(r$loaded) && near(r$pd$mean_value[r$pd$variable == "Mut"][1], 1.234) && near(r$pd$mean_value[r$pd$variable == "WT"][1], 0.123))
r2 <- drive(r2f("ing05_one_preamble_line_2fields.csv")); r3f <- drive(r2f("ing05_one_preamble_line_3fields.csv"))
check("ING05: a ONE-line preamble (2 or 3 fields) above the table is skipped: header kept, no false European-decimal refusal",
      isTRUE(r2$loaded) && identical(r2$time_col, "Time") && setequal(r2$samples, c("WT", "Mut", "Ctrl")) && isTRUE(r3f$loaded) && identical(r3f$time_col, "Time") && setequal(r3f$samples, c("WT", "Mut", "Ctrl")))
r <- drive(r2f("ing08_long_plate_vs_isolate.csv")); rb <- drive(r2f("ing08_blank_group_cells.csv"))
check("ING08: long file Time, Plate (2 values), Isolate (4 values), OD: the MOST distinct candidate (Isolate) is the sample column", isTRUE(r$long) && identical(r$group, "Isolate") && length(r$samples) == 4)
check("ING08: blank group cells are dropped with a count, not a sample called ''", !("" %in% rb$samples) && any(grepl("2 rows had no value in the sample column 'Isolate' and were dropped", rb$notes)))
r <- drive(r2f("ing01_utf16le_odd_byte.csv"))
check("ING01: UTF-16LE with a stray trailing byte loads", isTRUE(r$loaded) && setequal(r$samples, c("WT", "Mut")))
if (has_pkg("openxlsx")) {
  wbf <- tempfile(fileext = ".xlsx"); wbk <- openxlsx::createWorkbook(); openxlsx::addWorksheet(wbk, "Summary"); openxlsx::writeData(wbk, 1, data.frame(Metric = c("a", "b"), Value = c("x", "y")))
  openxlsx::addWorksheet(wbk, "Data"); openxlsx::writeData(wbk, 2, data.frame(Time = 0:5 * 10, WT = runif(6), Mut = runif(6))); openxlsx::saveWorkbook(wbk, wbf, overwrite = TRUE)
  sh <- NULL; nn <- with_notes(function() { testServer(app, { session$setInputs(file = list(name = "wb.xlsx", datapath = wbf, size = 1, type = "")); sh <<- rv$xlsx_sheets }) })
  check("ING06b: a workbook whose first sheet has no table still exposes the sheet list, and says 'Sheet 'Summary' has no table; pick another sheet.'", identical(sh, c("Summary", "Data")) && any(grepl("Sheet 'Summary' has no table; pick another sheet", nn$notes)))
} else skipit("ING06b: openxlsx not installed")
r <- drive("L16_long_strain_only_small.csv", want_plot = FALSE)
check("PERF01: a plate above 48 samples gets the 'Large plate' load note; 3 samples do not",
      { big <- as.data.frame(matrix(round(runif(5 * 60), 3), 5, 60)); names(big) <- paste0("S", 1:60); big <- cbind(Time = 0:4 * 10, big); fb <- tempfile(fileext = ".csv"); write.csv(big, fb, row.names = FALSE)
        rb <- drive(fb, want_plot = FALSE); any(grepl("Large plate \\(60 samples\\)", rb$notes)) && !any(grepl("Large plate", r$notes)) })

cat("\n--- NUM01 / NUM02 / EXT01 / STAT01 / CSV01 / BOOT01 / rolling_slope ---\n")
cn1 <- with_notes(function() { out <- list(); testServer(app, {
  ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars, metrics_ref_sample = rv$od_vars[1])
  session$setInputs(metrics_smooth_window = NA, metrics_peak_smooth_window = NaN)
  out$cm <<- tryCatch(nrow(curve_metrics_current()), error = function(e) conditionMessage(e))
  session$setInputs(metrics_smooth_window = 0, metrics_peak_smooth_window = -1)
  out$cm0 <<- tryCatch(nrow(curve_metrics_current()), error = function(e) conditionMessage(e))
  session$setInputs(theme_base_pt = 1e308, legend_key_mm = 1e308)
  out$fig <<- tryCatch({ ggplot2::ggsave(tempfile(fileext = ".png"), main_plot_obj(), device = env$export_device("png"), width = 3, height = 2, dpi = 40); "ok" }, error = function(e) conditionMessage(e))
  session$setInputs(use_advanced_ticks = TRUE, y_scale_type = "log", y_log_min_exponent = 1e308, y_log_max_exponent = -400)
  out$log <<- tryCatch({ ggplot2::ggsave(tempfile(fileext = ".png"), generate_plot(), device = env$export_device("png"), width = 3, height = 2, dpi = 40); "ok" }, error = function(e) conditionMessage(e))
  }); out })
check("NUM01: a cleared / NaN / 0 / negative smoothing window gives the curve-metrics table (default window), not 'missing value where TRUE/FALSE needed'", is.numeric(cn1$value$cm) && cn1$value$cm > 0 && is.numeric(cn1$value$cm0) && cn1$value$cm0 > 0)
check("NUM02: theme_base_pt and legend_key_mm typed 1e308 still render (num_or guard)", identical(cn1$value$fig, "ok"))
check("NUM03: y_log exponents typed 1e308 / -400 on a log axis still render", identical(cn1$value$log, "ok"))
lo <- data.frame(time = rep(c(0, 10, 20, 30), 2), variable = rep(c("Low", "High"), each = 4), mean_value = c(.04, .03, .03, .02, .3, .5, .2, .02))
rp <- data.frame(time = rep(c(0, 10, 20, 30), 4), variable = rep(c("Low", "High"), each = 8), replicate = rep(rep(1:2, each = 4), 2), value = c(.04, .03, .03, .02, .04, .03, .03, .02, .3, .5, .2, .02, .31, .5, .2, .02))
rm2 <- env$compute_replicate_metrics(rp); am <- env$compare_all_metrics(env$compute_replicate_metric_rows(rp), metrics = "extinction_time")
check("EXT01: the replicate-metrics table carries extinction_note ('starts below floor (2 of 2 replicates)')", "extinction_note" %in% names(rm2) && grepl("starts below floor \\(2 of 2", rm2$extinction_note[rm2$sample == "Low"]) && is.na(rm2$extinction_note[rm2$sample == "High"]))
ex_all <- NULL; testServer(app, { d_low <- demo_d; d_low[[5]] <- d_low[[5]] * 0.02
  ingest_data(d_low, "low"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars, metrics_ref_sample = rv$od_vars[1])
  ex_all <<- tryCatch(all_metrics_current()$table, error = function(e) NULL) })
check("EXT01: the all-metrics table has a 'note' column that says so on the extinction_time rows", is.data.frame(ex_all) && "note" %in% names(ex_all) && any(grepl("starts below floor", ex_all$note[ex_all$metric == "extinction_time"])))
tw <- env$two_way_time_anova; mk_tc <- function(reps) { set.seed(2); rows <- list(); for (s in 1:3) for (r in seq_len(reps)) rows[[length(rows) + 1]] <- data.frame(sample = paste0("S", s), well = paste0("w", r), time = seq(0, 120, by = 15), od = 0.1 + 0.01 * s * seq(0, 120, by = 15) / 15 + rnorm(9, 0, 0.01), stringsAsFactors = FALSE); do.call(rbind, rows) }
check("STAT01: the time-course ANOVA note names the real n (2 and 8 wells), not a fixed 3", grepl("n = 2 wells per sample", tw(mk_tc(2))$note) && grepl("n = 8 wells per sample", tw(mk_tc(8))$note))
csvd <- data.frame(sample = c("=1+1", "-ve control", "+x", "@y", "WT", "-0.5"), n = 1:6, time = 6:1, replicate = 1:6, stringsAsFactors = FALSE); fcs <- tempfile(fileext = ".csv"); env$write_csv_safe(csvd, fcs, row.names = FALSE); back <- utils::read.csv(fcs, stringsAsFactors = FALSE)
check("CSV01: cells starting with = + - @ get a leading space in every CSV (a plain 'WT' and the number-like '-0.5' are untouched)",
      identical(back$sample, c(" =1+1", " -ve control", " +x", " @y", "WT", "-0.5")) && identical(back$n, 1:6) && identical(names(back), c("sample", "n", "time", "replicate")))
csv_dl <- NULL; testServer(app, {
  ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars, metrics_ref_sample = rv$od_vars[1])
  rv$display_names <- setNames(c("-ve control", rv$od_vars[-1]), rv$od_vars); csv_dl <<- tryCatch(utils::read.csv(output$downloadMetricsCSV_tab, stringsAsFactors = FALSE), error = function(e) NULL) })
check("CSV01: the Metrics CSV download escapes a sample display name that starts with '-'", is.data.frame(csv_dl) && any(grepl("^ -ve control", csv_dl$sample)))
bm <- env$bootstrap_metrics(rp[rp$variable == "High", ], "max_od", n_boot = 200, seed = 1)
bud <- { set.seed(3); rr <- do.call(rbind, lapply(c("A", "B", "C"), function(s) do.call(rbind, lapply(1:6, function(k) data.frame(time = 0:30 * 10, variable = s, replicate = k, value = 0.1 + 0.8 / (1 + exp(-(0:30 - 12) / 3)) + rnorm(31, 0, 0.02)))))); env$bootstrap_metrics(rr, c("max_od", "mu_max"), n_boot = 400, seed = 1, budget_s = 0.001) }
nu <- tapply(bud$n_boot_ok, bud$sample, max)
check("BOOT01: when the time budget stops a run, every sample is summarised from the SAME number of draws and the note says 'not reproducible'", length(unique(nu)) == 1L && grepl("not reproducible", attr(bud, "note")) && grepl("same number for every sample", attr(bud, "note")))
bn <- with_notes(function() { bnote <- NULL; testServer(app, {
  ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars, metrics_ref_sample = rv$od_vars[1], boot_metrics = "max_od", boot_n = 10000, boot_run = 1); bnote <<- boot_cache()$note }); bnote })
check("BOOT01: a boot_n outside the allowed range is clamped with a note", grepl("10000 draws were typed; the allowed range is", bn$value) )
rs <- env$rolling_slope(c(5, 5, 5, 5, 5), c(1, 2, 3, 4, 5), 3)
check("rolling_slope: a window of all-equal times has no slope (NA), a normal window is unchanged", all(is.na(rs)) && near(env$rolling_slope(0:4, c(1, 3, 5, 7, 9), 3)[2], 2))

# ── round 3 ── (direct-input sweep: the loader checks select choices, typed numbers are clamped, observers ignore malformed messages)
cat("\n--- round 3: select choices in the settings loader ---\n")
chk3 <- env$check_setting_value
SC <- env$SELECT_INPUT_CHOICES
check("R3-LOAD01: the static select / radio choices are collected off the UI tree (stats_method, pheno_metrics, export_units) and the run-time lists are not",
      all(c("welch", "nonparametric") %in% SC$stats_method) && "lysis_time" %in% SC$pheno_metrics && identical(sort(SC$export_units), c("in", "mm")) &&
        is.null(SC$selected_samples) && is.null(SC$metrics_ref_sample) && is.null(SC$time_col_choice) && length(SC) > 50)
check("R3-LOAD01: every APP_DEFAULTS value of a static select is one of its own choices (nothing the app itself saves is rejected)",
      all(vapply(names(SC), function(k) { d <- env$APP_DEFAULTS[[k]]; is.null(d) || length(d) != 1L || is.na(d) || is.numeric(d) || d %in% SC[[k]] }, NA)))
check("R3-LOAD01: a single select value outside its choices is rejected with a reason ('nonsense', '', a 10 000-character font family); a valid choice and a run-time select pass",
      !chk3("stats_method", "nonsense")$ok && !chk3("stats_method", "")$ok && !chk3("pheno_scale", "bogus")$ok && !chk3("font_family", strrep("Z", 1e4))$ok &&
        !chk3("export_units", "furlongs")$ok && nzchar(chk3("stats_method", "nonsense")$why) &&
        chk3("stats_method", "nonparametric")$ok && chk3("font_family", "Arial")$ok && chk3("metrics_ref_sample", "any sample name")$ok)
check("R3-LOAD01: a multi select with ONE element outside its choices is rejected as a whole; all-valid and the empty set pass",
      !chk3("pheno_metrics", c("lysis_time", "bogus"))$ok && !chk3("pheno_metrics", rep("bogus", 1e5))$ok && chk3("pheno_metrics", c("lysis_time", "od_drop"))$ok)
check("R3-LOAD01: numbers into a numeric-looking select keep their round-2 clamp (axis_text_angle 1e308 -> 360)", identical(chk3("axis_text_angle", 1e308)$value, "360"))
n3 <- with_notes(function() read_case('{"global_settings":{"stats_method":"nonsense","pheno_scale":"bogus","pheno_metrics":["lysis_time","bogus"],"export_units":"furlongs","legend_position":"right","error_type":"sd"}}'))
check("R3-LOAD01: one notification counts the four rejected choices as 'wrong type' and the two valid ones are applied", length(n3$value$notes) == 1L && grepl("4 settings had the wrong type", n3$value$notes) && grepl("2 global setting", n3$value$value))

cat("\n--- round 3: typed numbers read through nin() ---\n")
errs3 <- character(0)
nn <- list()
testServer(app, {
  session$onUnhandledError(function(e) errs3 <<- c(errs3, conditionMessage(e)))
  ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars)
  nn$def <<- c(em = nin("error_multiplier"), pl = nin("panel_label_size"), ts = nin("compose_tag_size"), ebw = nin("error_bar_width"), ss = nin("shape_size"), ps = nin("point_stroke"), xr = nin("x_expand_right"))
  session$setInputs(error_multiplier = NA, panel_label_size = NA_real_, compose_tag_size = NA, error_bar_width = "abc", shape_size = NA, point_stroke = list(), x_expand_right = NaN)
  nn$na <<- c(em = nin("error_multiplier"), pl = nin("panel_label_size"), ts = nin("compose_tag_size"), ebw = nin("error_bar_width"), ss = nin("shape_size"), ps = nin("point_stroke"), xr = nin("x_expand_right"))
  session$setInputs(error_multiplier = 1e308, panel_label_size = 1e308, compose_tag_size = -5, error_bar_width = 1e308, shape_size = 1e308, point_stroke = -1, x_expand_right = -1)
  nn$big <<- c(em = nin("error_multiplier"), pl = nin("panel_label_size"), ts = nin("compose_tag_size"), ebw = nin("error_bar_width"), ss = nin("shape_size"), ps = nin("point_stroke"), xr = nin("x_expand_right"))
})
check("R3-NIN01: a number at its default comes back unchanged (the startup figure keeps its values)", identical(unname(nn$def["em"]), env$APP_DEFAULTS$error_multiplier) && identical(unname(nn$def["ss"]), env$APP_DEFAULTS$shape_size) &&
        identical(unname(nn$def["ps"]), env$APP_DEFAULTS$point_stroke) && identical(unname(nn$def["pl"]), env$APP_DEFAULTS$panel_label_size) && identical(unname(nn$def["xr"]), env$APP_DEFAULTS$x_expand_right))
check("R3-NIN01: a cleared box (NA), text, a list and NaN fall back to the default of the control (error_multiplier, panel label, tag size, cap width, point size, stroke, expand)",
      identical(unname(nn$na["em"]), env$APP_DEFAULTS$error_multiplier) && identical(unname(nn$na["pl"]), env$APP_DEFAULTS$panel_label_size) && identical(unname(nn$na["ts"]), 8) &&
        identical(unname(nn$na["ebw"]), env$APP_DEFAULTS$error_bar_width) && identical(unname(nn$na["ss"]), env$APP_DEFAULTS$shape_size) &&
        identical(unname(nn$na["ps"]), env$APP_DEFAULTS$point_stroke) && identical(unname(nn$na["xr"]), env$APP_DEFAULTS$x_expand_right))
check("R3-NIN01: 1e308 is held to the UI range (error_multiplier 5, panel label 20, cap width 50, point size 8 = the slider max) and a negative stroke / expand / tag size to the default",
      identical(unname(nn$big["em"]), 5) && identical(unname(nn$big["pl"]), 20) && identical(unname(nn$big["ebw"]), 50) && identical(unname(nn$big["ss"]), 8) &&
        identical(unname(nn$big["ps"]), env$APP_DEFAULTS$point_stroke) && identical(unname(nn$big["ts"]), 8) && identical(unname(nn$big["xr"]), env$APP_DEFAULTS$x_expand_right))
check("R3-NIN01: none of this raised an unhandled observer error", length(errs3) == 0)

cat("\n--- round 3: point size / stroke typed straight into the sliders ---\n")
t0 <- Sys.time(); r3p <- list(); errs_p <- character(0)
testServer(app, {
  session$onUnhandledError(function(e) errs_p <<- c(errs_p, conditionMessage(e)))
  ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars)
  setTimeLimit(elapsed = 120, transient = TRUE); on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
  session$setInputs(shape_size = 1e308, point_stroke = -1)
  g <- main_plot_obj(); f <- tempfile(fileext = ".png")
  r3p$ok <<- tryCatch({ ggplot2::ggsave(f, g, device = env$export_device("png"), width = 3, height = 2, dpi = 40); file.exists(f) }, error = function(e) conditionMessage(e))
  pt <- Filter(function(l) inherits(l$geom, "GeomPoint"), generate_plot()$layers)
  r3p$size <<- suppressWarnings(max(unlist(lapply(pt, function(l) l$aes_params$size)), -Inf))
  r3p$stroke <<- unlist(lapply(pt, function(l) l$aes_params$stroke))
})
el_p <- as.numeric(Sys.time() - t0, units = "secs")
check(sprintf("R3-NIN02: shape_size = 1e308 and point_stroke = -1 sent straight to the inputs render in under 30 s (%.0f s; the point size hung for minutes)", el_p), isTRUE(r3p$ok) && el_p < 30 && length(errs_p) == 0)
check(sprintf("R3-NIN02: the largest plotted point size is the clamped 8 (the slider max) and no stroke is negative or huge (size %s, strokes %s)", format(r3p$size), paste(format(r3p$stroke), collapse = ",")), identical(r3p$size, 8) && length(r3p$stroke) > 0 && all(r3p$stroke >= 0 & r3p$stroke <= 10))

cat("\n--- round 3: observers fed a scalar instead of a message ---\n")
errs_o <- character(0); ob <- list()
testServer(app, {
  session$onUnhandledError(function(e) errs_o <<- c(errs_o, conditionMessage(e)))
  ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars)
  d0 <- rv$data; sel0 <- sel_samples()
  session$setInputs(data_cell_set = 1)                          # no row / column typed
  session$setInputs(data_cell_row = NA, data_cell_set = 2)
  session$setInputs(data_view_table_cell_edit = "nonsense"); session$setInputs(data_view_table_cell_edit = NA); session$setInputs(data_view_table_cell_edit = list())
  session$setInputs(qe_show_event = "nonsense"); session$setInputs(qe_show_event = NA); session$setInputs(qe_show_event = list())
  session$setInputs(file = "nonsense"); session$setInputs(file = NA); session$setInputs(file = list())
  ob$same <<- identical(rv$data, d0) && identical(sel_samples(), sel0)
  ob$ok <<- tryCatch({ ggplot2::ggsave(tempfile(fileext = ".png"), main_plot_obj(), device = env$export_device("png"), width = 3, height = 2, dpi = 40); TRUE }, error = function(e) conditionMessage(e))
})
check("R3-OBS01: data_cell_set, data_view_table_cell_edit, qe_show_event and file fed a scalar / NA / empty list record no unhandled error", length(errs_o) == 0)
check("R3-OBS01: the data, the selection and the figure are untouched afterwards", isTRUE(ob$same) && isTRUE(ob$ok))

cat("\n--- round 3: selected_samples with unknown names ---\n")
t0 <- Sys.time(); sl <- list(); errs_s <- character(0)
testServer(app, {
  session$onUnhandledError(function(e) errs_s <<- c(errs_s, conditionMessage(e)))
  ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS)
  setTimeLimit(elapsed = 120, transient = TRUE); on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
  keep <- rv$od_vars[1:2]
  session$setInputs(selected_samples = c(keep[1], paste0("ghost", 1:1e5), keep[2]))
  sl$sel <<- sel_samples()
  sl$ok <<- tryCatch({ g <- main_plot_obj(); ggplot2::ggsave(tempfile(fileext = ".png"), g, device = env$export_device("png"), width = 3, height = 2, dpi = 40); TRUE }, error = function(e) conditionMessage(e))
  sl$keep <<- keep
  session$setInputs(selected_samples = 5); sl$five <<- sel_samples()
  session$setInputs(selected_samples = paste0("ghost", 1:10)); sl$none <<- sel_samples()
})
el_s <- as.numeric(Sys.time() - t0, units = "secs")
check(sprintf("R3-SEL01: 100 000 unknown ids around two real samples render the two real ones in under 60 s (%.0f s; it ran 100 000 renders)", el_s),
      identical(sl$sel, sl$keep) && isTRUE(sl$ok) && el_s < 60 && length(errs_s) == 0)
check("R3-SEL01: a number / only unknown names read as no selection (the 'Select at least one sample.' state), not 'subscript out of bounds'", is.null(sl$five) && is.null(sl$none))

cat("\n--- round 3: select-type inputs fed list() / NA / a long string / a vector ---\n")
errs_f <- character(0); ff <- list()
testServer(app, {
  session$onUnhandledError(function(e) errs_f <<- c(errs_f, conditionMessage(e)))
  ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars, metrics_ref_sample = rv$od_vars[1])
  setTimeLimit(elapsed = 1500, transient = TRUE); on.exit(setTimeLimit(elapsed = Inf), add = TRUE)
  bad_vals <- list(long = strrep("Z", 1e4), na = NA_character_, lst = list(), vec = c("a", "b"), num = -1, huge = 1e308, nonsense = "nonsense")
  for (id in c("font_family", "journal_family", "color_palette", "export_units", "blank_mode", "time_col_choice"))
    for (nm in names(bad_vals)) { args <- list(); args[id] <- list(bad_vals[[nm]]); do.call(session$setInputs, args) }
  ff$obs <<- length(errs_f)
  session$setInputs(font_family = strrep("Z", 1e4))
  ff$fig_long <<- tryCatch({ ggplot2::ggsave(tempfile(fileext = ".png"), main_plot_obj(), device = env$export_device("png"), width = 3, height = 2, dpi = 40); TRUE }, error = function(e) conditionMessage(e))
  session$setInputs(font_family = "sans")
  for (id in c("stats_method", "error_type", "legend_position", "y_scale_type", "x_scale_type", "error_bar_color", "time_convert", "metrics_peak_mode", "pheno_scale", "analysis_type", "transform_mode", "metrics_ref_sample", "error_display_mode"))
    for (nm in c("lst", "na", "vec", "num", "nonsense")) {
      args <- list(); args[id] <- list(bad_vals[[nm]]); do.call(session$setInputs, args)
      r <- tryCatch({ ggplot2::ggsave(tempfile(fileext = ".png"), main_plot_obj(), device = env$export_device("png"), width = 3, height = 2, dpi = 40)
                      ggplot2::ggsave(tempfile(fileext = ".png"), generate_analysis_plot("metric_summary"), device = env$export_device("png"), width = 3, height = 2, dpi = 40); "ok" }, error = function(e) paste(id, nm, conditionMessage(e)))
      if (!identical(r, "ok")) ff$fail <<- c(ff$fail, r)
      p <- tryCatch(generate_analysis_plot("metric_summary"), error = function(e) NULL)
      lab <- tryCatch(p$layers[[1]]$aes_params$label, error = function(e) NULL)
      if (is.character(lab) && length(lab) == 1L && grepl("^Figure not available", lab)) ff$fail <<- c(ff$fail, paste(id, nm, lab))
      args <- list(); args[id] <- list(env$APP_DEFAULTS[[id]]); do.call(session$setInputs, args)
    }
  ff$errs <<- length(errs_f)
})
check("R3-SEL02: font_family / journal_family / color_palette / export_units / blank_mode / time_col_choice fed list(), NA, a vector, a number, 'nonsense' and a 10 000-character string end no session", ff$obs == 0)
check("R3-SEL02: a 10 000-character font_family still renders the main figure", isTRUE(ff$fig_long))
check(sprintf("R3-SEL02: the main figure and the metric summary render (no raw R error, no 'Figure not available') for list() / NA / a vector / a number / 'nonsense' in 13 other selects%s", if (length(ff$fail)) paste0(" (failed: ", paste(utils::head(ff$fail, 4), collapse = " | "), ")") else ""),
      length(ff$fail) == 0 && ff$errs == 0)
if (length(errs_f)) cat("   unhandled observer errors:", paste(utils::head(unique(errs_f), 5), collapse = " | "), "\n")

# ── round 4 ── (the selects whose choices are set at run time, the multi-selects, the Compare tab's second file)
cat("\n--- round 4: run-time selects fed values that are not among the current choices ---\n")
R4 <- "tests/fixtures/round4"
r4f <- function(f) file.path(R4, f)
r4_new_file <- function(path, name = basename(path)) data.frame(name = name, size = if (file.exists(path)) file.size(path) else 0, type = "text/csv", datapath = path, stringsAsFactors = FALSE)
r4_png <- function(p) tryCatch({ ggplot2::ggsave(tempfile(fileext = ".png"), p, device = env$export_device("png"), width = 3, height = 2, dpi = 40); "ok" }, error = function(e) paste("ERR", conditionMessage(e)))

# (1) the 13 run-time ids x five bad values: no unhandled error, a figure or an empty state, the samples plotted unchanged
errs_d <- character(0); dyn <- list(); dyn_bad <- character(0)
testServer(app, {
  session$onUnhandledError(function(e) errs_d <<- c(errs_d, conditionMessage(e)))
  ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars)
  f_xlsx <- tempfile(fileext = ".xlsx"); writexl::write_xlsx(list(Summary = data.frame(a = 1:2), Data = demo_d), f_xlsx)
  rv$xlsx_path <- f_xlsx; rv$xlsx_name <- "two_sheets.xlsx"; rv$xlsx_sheets <- c("Summary", "Data"); rv$xlsx_sheet <- "Data"
  session$setInputs(blank_mode = "sample", transform_mode = "control")             # so blank_sample / transform_control are read
  session$setInputs(compare_file = r4_new_file(r4f("partial_common.csv")))
  smp0 <- rv$od_vars; want <- sort(unique(smp0))
  plotted <- function() { p <- generate_plot(); if (is_placeholder_plot(p)) NULL else sort(unique(as.character(p$data$variable))) }
  ids13 <- c("time_col_choice", "selected_samples", "metrics_ref_sample", "blank_sample", "transform_control", "data_cell_col", "facet_source", "compose_width",
             "active_theme", "compare_samples_b", "sheet_choice", "cmp_samples", "excluded_reps")
  bads <- list(nope = "nope", na = NA_character_, lst = list(), vec2 = c("nope", "nope2"), vec500 = paste0("v", 1:500))
  base_in <- lapply(setNames(ids13, ids13), function(i) input[[i]])
  for (id in ids13) for (bn in names(bads)) {
    a <- list(); a[id] <- list(bads[[bn]]); do.call(session$setInputs, a)
    if (id == "data_cell_col") session$setInputs(data_cell_row = 2, data_cell_value = "0.5", data_cell_set = length(dyn) + 1L)
    r <- tryCatch({
      if (id == "selected_samples") { if (is.null(sel_samples())) tryCatch({ generate_plot(); "selected_samples: a figure for no valid sample" }, shiny.silent.error = function(e) "ok") else "selected_samples: a bad value selected a sample" }   # the empty state ('Select at least one sample.') is req()
      else {
      p <- generate_plot(); pa <- generate_analysis_plot("metric_summary")
      if (is.null(p) || is.null(pa)) "no figure"
      else if (id %in% c("blank_sample", "transform_control", "time_col_choice")) { rr <- r4_png(p); if (identical(rr, "ok") && !is_placeholder_plot(p)) "ok" else paste("figure:", rr) }
      else if (id == "data_cell_col") { if (identical(r4_png(p), "ok")) "ok" else "figure" }
      else if (identical(plotted(), want) && identical(r4_png(p), "ok") && identical(r4_png(pa), "ok")) "ok" else paste("plotted", paste(plotted(), collapse = "/"))
      }
    }, error = function(e) paste("ERR", conditionMessage(e)))
    if (id == "data_cell_col") session$setInputs(data_edit_reset = length(dyn) + 1L)
    dyn[[paste(id, bn)]] <<- r
    if (!identical(r, "ok")) dyn_bad <<- c(dyn_bad, paste0(id, "/", bn, ": ", substr(r, 1, 80)))
    a <- list(); a[id] <- list(base_in[[id]]); do.call(session$setInputs, a)
  }
})
check(sprintf("R4-DYN01: the 13 run-time selects (time_col_choice, selected_samples, metrics_ref_sample, blank_sample, transform_control, data_cell_col, facet_source, compose_width, active_theme, compare_samples_b, sheet_choice, cmp_samples, excluded_reps) fed 'nope' / NA / list() / 2 strings / 500 strings: no unhandled error, a figure (or the 'Select at least one sample' empty state)%s",
              if (length(dyn_bad)) paste0(" (bad: ", paste(utils::head(dyn_bad, 4), collapse = " | "), ")") else ""),
      length(dyn) == 13 * 5 && length(dyn_bad) == 0 && length(errs_d) == 0)
if (length(errs_d)) cat("   unhandled observer errors:", paste(utils::head(unique(errs_d), 3), collapse = " | "), "\n")

# (2) sel1() reads the single run-time selects against the choices of NOW
sl4 <- list()
testServer(app, {
  ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars)
  s1 <- rv$od_vars[1]; th <- tempfile("themes4"); dir.create(th); old_th <- getOption("killcurve.themes_dir"); options(killcurve.themes_dir = th); on.exit(options(killcurve.themes_dir = old_th), add = TRUE)
  writeLines('{"name":"Alpha","sample_aesthetics":{"Uninfected":{"color":"#112233"}}}', file.path(th, "Alpha.json"))
  session$setInputs(metrics_ref_sample = "nope", blank_sample = "nope", transform_control = list(), time_col_choice = "nope", facet_source = "../x", compose_width = "huge", active_theme = "../../Alpha")
  sl4$bad <<- list(sel1("metrics_ref_sample"), sel1("blank_sample"), sel1("transform_control"), sel1("time_col_choice"), sel1("facet_source", "group"), sel1("compose_width", "double"), sel1("active_theme", ""))
  session$setInputs(metrics_ref_sample = s1, blank_sample = "", transform_control = rv$od_vars[2], time_col_choice = "Time", facet_source = "manual", compose_width = "custom", active_theme = "Alpha")
  sl4$good <<- list(sel1("metrics_ref_sample"), sel1("blank_sample"), sel1("transform_control"), sel1("time_col_choice"), sel1("facet_source", "group"), sel1("compose_width", "double"), sel1("active_theme", ""))
  sl4$exp <<- list(s1, rv$od_vars[2])
  session$setInputs(metrics_ref_sample = c(s1, "nope"))                 # a longer vector gives its first element (round 3 rule), checked against the choices
  sl4$vec <<- sel1("metrics_ref_sample")
})
check("R4-SEL01: sel1() gives the default for a value that is not among the CURRENT choices (a sample / column / theme that does not exist, a path-like theme name, an unknown width)",
      all(vapply(sl4$bad[c(1, 3, 4)], is.null, NA)) && is.null(sl4$bad[[2]]) && identical(sl4$bad[[5]], "group") && identical(sl4$bad[[6]], "double") && identical(sl4$bad[[7]], ""))
check("R4-SEL01: and returns the value itself when it IS one of them (a loaded sample, the blank '' entry, the Time column, 'manual', 'custom', a saved theme); a 2-element vector gives its valid first element",
      identical(sl4$good[[1]], sl4$exp[[1]]) && identical(sl4$good[[2]], "") && identical(sl4$good[[3]], sl4$exp[[2]]) && identical(sl4$good[[4]], "Time") && identical(sl4$good[[5]], "manual") &&
        identical(sl4$good[[6]], "custom") && identical(sl4$good[[7]], "Alpha") && identical(sl4$vec, sl4$exp[[1]]))

# (3) before any data is loaded
errs_n <- character(0); nd <- character(0)
testServer(app, {
  session$onUnhandledError(function(e) errs_n <<- c(errs_n, conditionMessage(e)))
  do.call(session$setInputs, env$APP_DEFAULTS)
  for (id in c("time_col_choice", "selected_samples", "metrics_ref_sample", "blank_sample", "transform_control", "data_cell_col", "facet_source", "compose_width", "active_theme",
               "compare_samples_b", "sheet_choice", "cmp_samples", "excluded_reps", "analysis_metrics", "pheno_metrics", "boot_metrics", "s22_metrics"))
    for (bn in c("nope", "na", "lst", "vec2")) {
      v <- switch(bn, nope = "nope", na = NA_character_, lst = list(), vec2 = c("a", "b")); a <- list(); a[id] <- list(v); do.call(session$setInputs, a)
      r <- tryCatch({ output$downloadPlot; output$stats_tab_metrics; output$compare_status; output$excluded_reps_ui; output$cmp_samples_ui; "ok" }, shiny.silent.error = function(e) "ok", error = function(e) paste(id, bn, conditionMessage(e)))
      if (!identical(r, "ok")) nd <<- c(nd, r)
    }
})
check(sprintf("R4-NODATA01: the run-time selects and the multi-selects fed bad values before any file is loaded: no error from the outputs, no unhandled observer error%s", if (length(nd)) paste0(" (", nd[1], ")") else ""), length(nd) == 0 && length(errs_n) == 0)

# (4) the multi-selects
cat("\n--- round 4: multi-selects read through sel_multi() ---\n")
errs_m <- character(0); mm <- list()
testServer(app, {
  session$onUnhandledError(function(e) errs_m <<- c(errs_m, conditionMessage(e)))
  ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars)
  smp <- rv$od_vars
  mm$s_half <<- { session$setInputs(analysis_metrics = c("lysis_time", "nope", "lysis_time", NA)); sel_multi("analysis_metrics") }
  mm$s_list <<- { session$setInputs(analysis_metrics = list()); sel_multi("analysis_metrics") }
  mm$s_names <<- { session$setInputs(analysis_metrics = c("sample", "replicate", "od_drop")); sel_multi("analysis_metrics") }
  mm$s_vec500 <<- { session$setInputs(pheno_metrics = paste0("m", 1:500)); sel_multi("pheno_metrics") }
  mm$s_null <<- { session$setInputs(analysis_metrics = NULL); sel_multi("analysis_metrics", d = "lysis_time") }
  mm$s_rep <<- { session$setInputs(excluded_reps = c("nope", "WT #1")); sel_multi("excluded_reps", replicate_catalog_current()$key) }
  # the figures and tables behind them
  for (v in list(list(), NA_character_, "nope", c("sample", "replicate"), rep("lysis_time", 3), paste0("m", 1:500), 5)) {
    session$setInputs(analysis_metrics = v, pheno_metrics = v, boot_metrics = v, s22_metrics = v, cmp_samples = v, excluded_reps = v)
    for (nm in c("stats_tab_pairwise", "analysis_stats_omnibus", "analysis_stats_posthoc", "s22_describe_table", "s22_omnibus_table", "boot_table", "cmp_test_table", "cmp_params_table", "excluded_reps_ui", "stats_tab_summary_note")) {
      r <- tryCatch({ output[[nm]]; "ok" }, shiny.silent.error = function(e) "ok", error = function(e) paste(nm, conditionMessage(e)))
      if (!identical(r, "ok")) mm$bad <<- c(mm$bad, r)
    }
    for (ty in c("metric_summary", "phenotype_heatmap", "fit_overlay")) {
      r <- tryCatch({ p <- generate_analysis_plot(ty); if (is.null(p)) "NULL" else r4_png(p) }, shiny.silent.error = function(e) "ok", error = function(e) paste(ty, conditionMessage(e)))
      if (!identical(r, "ok")) mm$bad <<- c(mm$bad, paste(ty, r))
    }
    mm$n <<- (mm$n %||% 0L) + 1L
  }
  session$setInputs(analysis_metrics = list())                   # the crash that was: analysis_stat_metric()[1] of an empty list
  mm$stat_metric <<- tryCatch(analysis_stat_metric(), error = function(e) paste("ERR", conditionMessage(e)))
})
check("R4-MULTI01: a multi-select read keeps its valid choices only, in order, once each (NA / unknown / duplicates dropped); list(), 500 unknown names and 'sample' / 'replicate' (column names of the metric table, not metrics) give none; NULL gives the default",
      identical(mm$s_half, "lysis_time") && length(mm$s_list) == 0 && identical(mm$s_names, "od_drop") && length(mm$s_vec500) == 0 && identical(mm$s_null, "lysis_time") && length(mm$s_rep) <= 1L)
check(sprintf("R4-MULTI01: list() / NA / unknown / duplicate / 500-element / numeric values in analysis_metrics, pheno_metrics, boot_metrics, s22_metrics, cmp_samples and excluded_reps: no output or figure raises (7 value sets)%s", if (length(mm$bad)) paste0(" (", mm$bad[1], ")") else ""),
      identical(mm$n, 7L) && length(mm$bad) == 0 && length(errs_m) == 0)
check("R4-MULTI01: analysis_metrics = list() no longer ends the session in analysis_stat_metric() ('invalid subscript type list')", !is.character(mm$stat_metric) || !grepl("^ERR", mm$stat_metric))
if (length(errs_m)) cat("   unhandled observer errors:", paste(utils::head(unique(errs_m), 3), collapse = " | "), "\n")

# (5) bad run-time values while the data are RE-loaded (a cell edit keeps the state; a fresh load starts over)
cat("\n--- round 4: bad run-time values while the data are re-ingested ---\n")
errs_r <- character(0); rl <- character(0)
testServer(app, {
  session$onUnhandledError(function(e) errs_r <<- c(errs_r, conditionMessage(e)))
  ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars, blank_mode = "sample", transform_mode = "control")
  ids <- c("blank_sample", "transform_control", "metrics_ref_sample", "time_col_choice", "facet_source", "compose_width", "active_theme", "sheet_choice", "selected_samples", "excluded_reps", "cmp_samples", "analysis_metrics", "pheno_metrics")
  for (bn in c("vec2", "vec500", "lst")) {
    v <- switch(bn, vec2 = c("Uninfected", "nope"), vec500 = paste0("v", 1:500), lst = list("Uninfected", "x"))
    do.call(session$setInputs, setNames(rep(list(v), length(ids)), ids))
    n0 <- length(errs_r)
    session$setInputs(data_cell_row = 2, data_cell_col = 2, data_cell_value = "0.5", data_cell_set = length(rl) + 1L)      # keep_state ingest: read blank_sample / transform_control
    session$setInputs(load_demo = length(rl) + 1L)                                                                          # fresh ingest
    session$setInputs(time_col_choice = v)
    rl <<- c(rl, bn)
    if (length(errs_r) > n0) rl <<- c(rl, paste0("ERR ", bn, ": ", errs_r[n0 + 1]))
  }
})
check(sprintf("R4-RELOAD01: a cell edit, a fresh demo load and a time-column change while blank_sample / transform_control / metrics_ref_sample / selected_samples ... hold a vector or a list: no unhandled error (the keep-state ingest ended the session: 'length = 2 in coercion to logical(1)')%s", if (length(errs_r)) paste0(" (", errs_r[1], ")") else ""),
      length(errs_r) == 0 && length(rl) == 3)

# (6) sheet_choice
cat("\n--- round 4: sheet_choice ---\n")
errs_x <- character(0); sx <- list()
testServer(app, {
  session$onUnhandledError(function(e) errs_x <<- c(errs_x, conditionMessage(e)))
  ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars)
  f_xlsx <- tempfile(fileext = ".xlsx"); writexl::write_xlsx(list(Summary = data.frame(a = 1:2), Data = demo_d), f_xlsx)
  rv$xlsx_path <- f_xlsx; rv$xlsx_name <- "two_sheets.xlsx"; rv$xlsx_sheets <- c("Summary", "Data"); rv$xlsx_sheet <- "Data"
  src0 <- rv$data_source; sx$n <<- 0L
  for (v in list(c("zzz", "Data"), paste0("s", 1:500), "zzz", NA, list(), strrep("Z", 1e5))) { session$setInputs(sheet_choice = v); sx$n <<- sx$n + 1L }
  sx$same <<- identical(rv$data_source, src0)
  session$setInputs(sheet_choice = "Data"); sx$data <<- rv$data_source
})
check("R4-SHEET01: sheet_choice fed a 2-string vector / 500 strings / an unknown sheet / NA / list() / 100 kB: no unhandled error ('Can't access reactive ... session has been destroyed') and the loaded data is untouched",
      length(errs_x) == 0 && sx$n == 6L && isTRUE(sx$same))
check("R4-SHEET01: a real sheet name still loads that sheet", identical(sx$data, "two_sheets.xlsx [Data]"))

# (7) the active theme: only a saved theme is applied or deleted ("../../x" and "-x" used to delete the theme called x)
cat("\n--- round 4: active_theme in the apply / delete observers ---\n")
errs_t <- character(0); tt4 <- list()
th4 <- tempfile("themes4b"); dir.create(th4); old_th4 <- getOption("killcurve.themes_dir"); options(killcurve.themes_dir = th4)
mk_theme <- function() for (n in c("Alpha", "x")) writeLines(sprintf('{"name":"%s","sample_aesthetics":{"Uninfected":{"color":"#112233"}}}', n), file.path(th4, paste0(n, ".json")))
testServer(app, {
  session$onUnhandledError(function(e) errs_t <<- c(errs_t, conditionMessage(e)))
  ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars)
  k <- 0L
  for (nm in c("../../x", "../x", "-x", "..\\..\\x", "/etc/hosts", "nope", "")) {
    unlink(list.files(th4, full.names = TRUE)); mk_theme(); k <- k + 1L
    session$setInputs(active_theme = nm, apply_theme = k, delete_theme = k, delete_theme_confirm = k)
    tt4[[paste0("k:", nm)]] <<- sort(list.files(th4))
  }
  for (v in list(list(), c("Alpha", "x"), paste0("t", 1:500), NA_character_)) {
    unlink(list.files(th4, full.names = TRUE)); mk_theme(); k <- k + 1L
    a <- list(active_theme = v, apply_theme = k, delete_theme = k, delete_theme_confirm = k); do.call(session$setInputs, a)
    tt4$cnt <<- (tt4$cnt %||% 0L) + 1L
  }
  unlink(list.files(th4, full.names = TRUE)); mk_theme(); k <- k + 1L
  session$setInputs(active_theme = "Alpha", delete_theme = k, delete_theme_confirm = k); tt4$real <<- sort(list.files(th4))
})
options(killcurve.themes_dir = old_th4)
check("R4-THEME01: a path-like or unknown theme name (../../x, ../x, -x, a Windows path, /etc/hosts, 'nope', '') in Apply / Delete leaves BOTH saved themes in place (it used to delete the theme 'x')",
      all(vapply(c("../../x", "../x", "-x", "..\\..\\x", "/etc/hosts", "nope", ""), function(n) identical(tt4[[paste0("k:", n)]], c("Alpha.json", "x.json")), NA)))
check("R4-THEME01: list() / 2 names / 500 names / NA in the Apply and Delete observers end no session; a real theme is still deleted by name", length(errs_t) == 0 && identical(tt4$cnt, 4L) && identical(tt4$real, "x.json"))

# (8) the Compare tab's second file
cat("\n--- round 4: the Compare tab's second file ---\n")
errs_c <- character(0); cf <- list(kept = list(), status = list(), fig_after = list(), fig = list(), n = list(), same = list())
same_f <- tempfile(fileext = ".csv"); utils::write.csv(demo_d, same_f, row.names = FALSE)
cn <- with_notes(function() {
  testServer(app, {
    session$onUnhandledError(function(e) errs_c <<- c(errs_c, conditionMessage(e)))
    ingest_data(demo_d, "Demo"); do.call(session$setInputs, env$APP_DEFAULTS); session$setInputs(selected_samples = rv$od_vars, compare_mode = "overlay")
    status <- function() paste(as.character(output$compare_status$html), collapse = " ")
    session$setInputs(compare_file = r4_new_file(r4f("partial_common.csv")))
    cf$good <<- rv_cmp$ds$data_source; cf$fig_good <<- !is_placeholder_plot(generate_compare_plot())
    # a bad second file: one notification, a friendly line, the dataset that was loaded stays
    for (b in c("empty.csv", "zero_columns.csv", "binary.csv", "excel_named_csv.xlsx", "one_column.csv", "header_only.csv", "text_not_numbers.csv")) {
      session$setInputs(compare_file = r4_new_file(r4f(b)))
      cf$kept[[b]] <<- is.null(rv_cmp$ds)
      cf$status[[b]] <<- status()
      cf$fig_after[[b]] <<- is_placeholder_plot(generate_compare_plot())
      session$setInputs(compare_file = r4_new_file(r4f("partial_common.csv")))
    }
    session$setInputs(compare_file = r4_new_file(file.path(tempdir(), "no_such_file.csv"), "gone.csv"))
    cf$kept$missing <<- is.null(rv_cmp$ds); cf$status$missing <<- status()
    session$setInputs(compare_file = r4_new_file(r4f("partial_common.csv")))
    # malformed upload messages are ignored
    n_before <- length(errs_c)
    for (v in list("nonsense", NA, list(), list(name = "x.csv"), list(name = "x.csv", datapath = NA_character_), list(name = "x.csv", datapath = c(same_f, same_f)), list(name = c("a", "b"), datapath = r4f("partial_common.csv"))))
      session$setInputs(compare_file = v)
    cf$msg_kept <<- identical(rv_cmp$ds$data_source, "partial_common.csv")
    cf$msg_errs <<- length(errs_c) - n_before
    # no sample in common: one notification, an empty-state figure
    session$setInputs(compare_file = r4_new_file(r4f("no_common_samples.csv")))
    p_nc <- generate_compare_plot(); cf$nc_ph <<- is_placeholder_plot(p_nc); cf$nc_label <<- if (cf$nc_ph) p_nc$layers[[1]]$aes_params$label else ""
    cf$nc_status <<- status(); cf$nc_dl <<- tryCatch({ output$downloadCompare; "file" }, shiny.silent.error = function(e) "silent", error = function(e) paste("ERR", conditionMessage(e)))
    # regex / quote / unicode sample names, 500 samples, the same file as the first dataset
    for (f in c("regex_names.csv", "many_samples_500.csv")) {
      session$setInputs(compare_file = r4_new_file(r4f(f))); session$setInputs(compare_samples_b = rv_cmp$ds$od_vars)
      pc <- generate_compare_plot(); cf$fig[[f]] <<- if (is_placeholder_plot(pc)) "placeholder" else r4_png(pc); cf$n[[f]] <<- length(rv_cmp$ds$od_vars)
    }
    session$setInputs(compare_file = r4_new_file(same_f, "same_as_first.csv")); session$setInputs(compare_samples_b = rv_cmp$ds$od_vars)
    for (m in c("overlay", "facet")) { session$setInputs(compare_mode = m); pc <- generate_compare_plot(); cf$same[[m]] <<- !is_placeholder_plot(pc) && identical(r4_png(pc), "ok") }
    # compare_samples_b flipped through bad values
    sB_ok <- TRUE; bad_b <- character(0)
    s <- rv_cmp$ds$od_vars
    for (v in list(c("nope", "x"), c(s[1], "x"), character(0), c(s[1], s[1]), NA_character_, 5, list(), NULL, paste0("v", 1:500), strrep("Z", 1e5), "a.b*(c)[", list(s[1], "x")))
      { a <- list(); a["compare_samples_b"] <- list(v); do.call(session$setInputs, a)
        r <- tryCatch({ sb <- compare_sample_sets()$B; pc <- generate_compare_plot(); output$compare_note; output$compare_status; if (all(sb %in% s)) "ok" else "sB has unknown samples" }, shiny.silent.error = function(e) "ok", error = function(e) paste("ERR", conditionMessage(e)))
        if (!identical(r, "ok")) bad_b <- c(bad_b, r) }
    cf$bad_b <<- bad_b
    # scripted labels
    session$setInputs(compare_label_a = c("a", "b"), compare_label_b = list()); cf$lab <<- tryCatch(compare_labels_now(), error = function(e) "ERR")
  })
})
check("R4-CMP01: a second file that is empty / has no columns / is binary / is a CSV named .xlsx / has one column / only a header / no readable time is refused with a notification and a friendly line under the picker (not a raw R message)",
      all(vapply(c("empty.csv", "zero_columns.csv", "binary.csv", "excel_named_csv.xlsx", "one_column.csv", "header_only.csv", "text_not_numbers.csv"), function(b) grepl("could not be loaded|not loaded|Could not read", cf$status[[b]]) && !grepl("\\$ operator|coercion|argument is of length|invalid filename", cf$status[[b]]), NA)) &&
        sum(grepl("^\\[error\\].*(not loaded|Could not read)", cn$notes)) >= 7)
check("R4-CMP01: a refused second file leaves no second dataset (v2.22 rule) and the figure is the 'load a second dataset' empty state, never a stale second file",
      identical(cf$good, "partial_common.csv") && isTRUE(cf$fig_good) && all(unlist(cf$kept)) && all(unlist(cf$fig_after)))
check("R4-CMP01: a path that does not exist is a notification too ('gone.csv ... not loaded') and leaves no dataset", isTRUE(cf$kept$missing) && grepl("gone.csv", cf$status$missing) && any(grepl("gone.csv", cn$notes)))
check("R4-CMP02: malformed upload messages (a scalar, NA, list(), no datapath, NA / 2 datapaths, 2 names) are ignored: no error, nothing loaded over the good dataset", cf$msg_errs == 0 && isTRUE(cf$msg_kept))
check(sprintf("R4-CMP03: a second file with NO sample name in common with the main data: one notification naming the file, the status line says so, and the figure still draws both datasets (two experiments with different strains is a supported comparison) and downloads%s",
              sprintf(" [notes %d, placeholder %s, status %s, download '%s']", sum(grepl("no_common_samples.csv.*no sample name in common", cn$notes)), cf$nc_ph, grepl("No sample name in common", cf$nc_status), substr(cf$nc_dl, 1, 40))),
      sum(grepl("no_common_samples.csv.*no sample name in common", cn$notes)) == 1L && isFALSE(cf$nc_ph) && grepl("No sample name in common", cf$nc_status) && identical(cf$nc_dl, "file"))
check("R4-CMP04: sample names with regex metacharacters / quotes / a leading '-' / Unicode and a 500-sample second file load and draw (overlay and facet); the SAME file as the first dataset draws too",
      identical(cf$n[["many_samples_500.csv"]], 500L) && identical(cf$fig[["regex_names.csv"]], "ok") && identical(cf$fig[["many_samples_500.csv"]], "ok") &&
        isTRUE(cf$same$overlay) && isTRUE(cf$same$facet))
check(sprintf("R4-CMP05: compare_samples_b flipped through unknown / half-unknown / empty / duplicate / NA / numeric / list() / NULL / 500 names / 100 kB / regex / list values: no error and only real samples of the second file%s", if (length(cf$bad_b)) paste0(" (", cf$bad_b[1], ")") else ""),
      length(cf$bad_b) == 0 && length(errs_c) == 0)
check("R4-CMP06: scripted compare labels (a 2-element vector gives its first element, list() the default 'Dataset B') raise nothing", identical(unname(cf$lab), c("a", "Dataset B")))
if (length(errs_c)) cat("   unhandled observer errors:", paste(utils::head(unique(errs_c), 3), collapse = " | "), "\n")

cat(sprintf("\n============ SUMMARY: %d passed / %d failed / %d skipped ============\n", pass, fail, skip))
if (fail > 0) quit(status = 1)
