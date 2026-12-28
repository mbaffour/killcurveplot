# ============================================================================
# v2.52.1: a sample's name clicked in the AUC figure or the metric summary drawn in the main figure's panels
#   - the name opens that sample's editor for the panel it is in, whether it stands under the panel, slanted or not, on
#     its left or in its key on any side: the page's own functions are run in node on what the server sends (the figure's
#     SVG and its data), so without node those checks are skipped
#   - a name given to a sample in one panel only opens that sample; a name on the axis is known as one in every panel
#   - so does a name wrapped onto lines on an axis
#   - with one legend for all the panels a panel's own colours and names are not drawn, as in the main figure
#   - the notice of a figure wider than its column names the keys beside the panels when they take the room too
# Synthetic data only.
# Run from the repository root:  Rscript tests/test_v2521_panel_clicks.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v2521_panel_clicks.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
options(killcurve.themes_dir = file.path(tempdir(), paste0("kc_pc_", Sys.getpid())))
pass <- 0L; fail <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
check("APP_VERSION is 2.52.1 or later", package_version(env$APP_VERSION) >= "2.52.1")
`%||%` <- function(a, b) if (is.null(a)) b else a
said <- character(0)
env$showNotification <- function(ui, ...) { said <<- c(said, paste(as.character(ui), collapse = " ")); invisible(NULL) }

synth <- function(nms) {
  set.seed(7); t <- seq(0, 180, by = 15)
  m <- do.call(cbind, lapply(seq_along(nms), function(i) replicate(3, pmax(1.4 / (1 + 27 * exp(-0.028 * t)) * (0.4 + 0.15 * i) * (1 + rnorm(length(t), 0, 0.03)), 0.01))))
  colnames(m) <- rep(nms, each = 3); cbind(data.frame(Time = t, check.names = FALSE), as.data.frame(m, check.names = FALSE))
}
NM <- c("Control A", "Phage X", "Phage Y", "Phage Z")
# two panels, the control in both; the control magenta and Phage Y under another name in the second only
sent <- list(); shared_rest <- each_rest <- NULL
suppressWarnings(testServer(app, {
  S <- session$setInputs; ingest_data(synth(NM), "Demo"); do.call(S, env$APP_DEFAULTS); v <- rv$od_vars
  S(selected_samples = v, main_tabs = "Analysis figures", analysis_type = "auc", analysis_metrics = "max_od", facet_by_group = TRUE, facet_source = "pick", facet_legends = "each", facet_n_panels = 2, analysis_panels = TRUE, panel_style_match = "own"); session$flushReact()
  S(panelpick_1_name = "Set 1", panelpick_1_samples = v[1:2], panelpick_2_name = "Set 2", panelpick_2_samples = v[c(1, 3, 4)]); session$flushReact()
  S(kc_panel_sample_edit = list(panel = "Set 2", sample = v[1], field = "color", value = "#C000C0", n = 1)); S(kc_panel_sample_edit = list(panel = "Set 2", sample = v[3], field = "name", value = "Lysate 3", n = 2)); session$flushReact()
  get_it <- function(k, ...) { S(...); session$flushReact(); h <- as.character(output$analysis_plot_svg$html)[1]
    grab <- function(p) { m <- regmatches(h, regexpr(p, h, perl = TRUE)); if (length(m)) m else "" }
    js <- sub("(?s)^<script[^>]*>(.*)</script>$", "\\1", grab("(?s)<script[^>]*id=\"kc_afig_data\"[^>]*>.*?</script>"), perl = TRUE)
    sent[[k]] <<- list(svg = grab("(?s)<svg.*</svg>"), data = if (nzchar(js)) js else "{}") }
  get_it("below", auc_orientation = "below")
  get_it("slanted", auc_orientation = "angled")
  get_it("left", auc_orientation = "left")
  get_it("key_inside", auc_orientation = "angled", analysis_key_on_axis_figure = TRUE)
  for (p in c("left", "right", "bottom", "top")) get_it(paste0("key_", p), afig_auc__legend = p)
  get_it("rows", afig_auc__legend = "", auc_orientation = "below", facet_ncol = 1)
  get_it("metric", facet_ncol = NA, analysis_type = "metric_summary")
  get_it("fit", analysis_type = "auc", panel_size_mode = "fit", panel_square = FALSE)
  get_it("shared", panel_size_mode = "fixed", panel_square = TRUE, analysis_key_on_axis_figure = FALSE, facet_legends = "shared")
  # what else is drawn or copied of one panel then: as the whole figure
  tab <- main_data_table(); one_p <- tryCatch(main_group_plots(2L)[["main_by_group:Set 2"]], error = function(e) NULL)
  shared_rest <<- list(table = unlist(lapply(tab, as.character)), alone = unique(unlist(lapply(ggplot2::ggplot_build(one_p)$data, function(d) toupper(d$colour)))))
  S(facet_legends = "each"); session$flushReact()
  each_rest <<- list(table = unlist(lapply(main_data_table(), as.character)), alone = unique(unlist(lapply(ggplot2::ggplot_build(main_group_plots(2L)[["main_by_group:Set 2"]])$data, function(d) toupper(d$colour)))))
  # one name for a different sample in each panel, and a name whose first line is another sample's name in its panel
  S(kc_panel_sample_edit = list(panel = "Set 1", sample = v[2], field = "name", value = "Treated with phage lysate", n = 3)); S(kc_panel_sample_edit = list(panel = "Set 2", sample = v[3], field = "name", value = "Treated with phage lysate", n = 4))
  get_it("same_name", auc_orientation = "below")
  get_it("same_name_key", analysis_key_on_axis_figure = TRUE); S(analysis_key_on_axis_figure = FALSE)
  S(kc_panel_sample_edit = list(panel = "Set 2", sample = v[3], field = "name", value = "Phage T7", n = 5)); S(kc_panel_sample_edit = list(panel = "Set 1", sample = v[2], field = "name", value = "", n = 8)); S(kc_panel_sample_edit = list(panel = "Set 2", sample = v[4], field = "name", value = "Phage T7 with MOI 0.01", n = 6))
  get_it("first_line")
  # a sample called, in its panel, what a sample of the other panel is called everywhere
  S(kc_panel_sample_edit = list(panel = "Set 2", sample = v[3], field = "name", value = "Phage X", n = 7))
  get_it("others_name")
  # each sample its own panel: the panel's title is the sample's name, also when the panel gives the sample another one
  S(kc_panel_sample_edit = list(panel = "Set 2", sample = v[3], field = "name", value = "", n = 9)); S(facet_source = "each"); session$flushReact()
  S(kc_panel_sample_edit = list(panel = "Phage Y", sample = v[3], field = "name", value = "Lysate 3", n = 10))
  get_it("titles")
  get_it("single", facet_by_group = FALSE)
}))
check("the figure and its data are sent in every case", length(sent) == 18L && all(vapply(sent, function(x) nchar(x$svg) > 1000 && nchar(x$data) > 10, NA)))

# ── one legend for all the panels: what the main figure draws ───────────────────────────────────────────────────────
has <- function(k, x) grepl(x, sent[[k]]$svg, ignore.case = TRUE)
check("a legend in each panel: the panel's own colour and name are drawn", has("below", "#C000C0") && has("below", ">Lysate 3<") && !has("below", ">Phage Y<"))
check("one legend for all the panels: they are not (the main figure does not draw them either)", !has("shared", "#C000C0") && !has("shared", ">Lysate 3<") && has("shared", ">Phage Y<"))

check("... nor does the panel alone or the copied data of the main figure draw or name them so; with a legend in each panel they do",
      !("#C000C0" %in% shared_rest$alone) && !("Lysate 3" %in% shared_rest$table) && "Phage Y" %in% shared_rest$table && "#C000C0" %in% each_rest$alone && "Lysate 3" %in% each_rest$table)

# ── the page's own functions on what was sent ───────────────────────────────────────────────────────────────────────
rt <- htmltools::renderTags(env$ui); h <- paste(rt$head, rt$html)
js_fun <- function(name) {
  at <- regexpr(paste0("function ", name, "("), h, fixed = TRUE); if (at < 0) return(NULL)
  ch <- strsplit(substr(h, at, min(nchar(h), at + 60000L)), "")[[1]]; depth <- 0L; seen <- FALSE
  for (i in seq_along(ch)) { if (ch[i] == "{") { depth <- depth + 1L; seen <- TRUE } else if (ch[i] == "}") depth <- depth - 1L
    if (seen && depth == 0L) return(paste(ch[seq_len(i)], collapse = "")) }
  NULL
}
# the rectangles and texts of an SVG in drawing order; a text's box where the page would put it before its own transform
nodes_of <- function(svg) {
  x <- xml2::xml_ns_strip(xml2::read_xml(svg)); num <- function(e, a) { v <- suppressWarnings(as.numeric(sub("px$", "", xml2::xml_attr(e, a)))); ifelse(is.na(v), 0, v) }
  e <- xml2::xml_find_all(x, ".//rect | .//text"); is_t <- xml2::xml_name(e) == "text"; st <- xml2::xml_attr(e, "style"); st[is.na(st)] <- ""
  fs <- suppressWarnings(as.numeric(sub(".*font-size: *([0-9.]+)px.*", "\\1", st))); fs[is.na(fs)] <- 8
  anchor <- xml2::xml_attr(e, "text-anchor"); w <- ifelse(is_t, 0.55 * fs * nchar(xml2::xml_text(e)), num(e, "width")); px <- num(e, "x"); tr <- xml2::xml_attr(e, "transform")
  list(box = as.numeric(strsplit(xml2::xml_attr(x, "viewBox"), "[ ,]+")[[1]]), spec = xml2::xml_attr(x, "data-kc-box"),
       el = data.frame(tag = xml2::xml_name(e), s = ifelse(is_t, xml2::xml_text(e), ""), x = ifelse(is_t & anchor %in% "middle", px - w / 2, ifelse(is_t & anchor %in% "end", px - w, px)), y = num(e, "y") - ifelse(is_t, fs * 0.8, 0),
                       w = w, h = ifelse(is_t, fs, num(e, "height")), ws = ifelse(is.na(xml2::xml_attr(e, "width")), "", xml2::xml_attr(e, "width")), tr = ifelse(is.na(tr), "", tr),
                       clip = vapply(e, function(z) length(xml2::xml_find_all(z, "ancestor::clipPath")) > 0L, NA), stringsAsFactors = FALSE))
}
funs <- c("kcNorm", "kcMarkWrapped", "kcRects", "kcMeasuredBoxes", "kcPanelAreas", "kcTextPanels", "kcMarkAfig"); src <- lapply(funs, js_fun)
node <- Sys.which("node"); if (!nzchar(node) && file.exists(path.expand("~/.local/bin/node"))) node <- path.expand("~/.local/bin/node")
if (!nzchar(node) || !requireNamespace("xml2", quietly = TRUE)) cat("SKIP: node or xml2 is not installed: the page functions are not run (18 checks)\n") else {
  js <- c(unlist(src), '
var CASES = JSON.parse(require("fs").readFileSync(process.argv[2], "utf8")), NOW = null, OUT = {};
function E(d) { var a = {x: d.x, y: d.y, width: d.ws, height: d.h, transform: d.tr || null}; return {tagName: d.tag, textContent: d.s, getAttribute: function(k) { return a[k] === undefined || a[k] === null ? null : String(a[k]); },
  setAttribute: function(k, v) { a[k] = v; }, removeAttribute: function(k) { delete a[k]; }, classList: {add: function() {}, remove: function() {}}, closest: function() { return d.clip ? {} : null; }, getBBox: function() { return {x: d.x, y: d.y, width: d.w, height: d.h}; }}; }
var document = {getElementById: function() { return NOW.host; }};
function kcAfigData() { return NOW.data; }
function kcSamples() { return NOW.samples; }
Object.keys(CASES).forEach(function(k) {
  var c = CASES[k], els = c.el.map(E), of = function(t) { return els.filter(function(e) { return e.tagName === t; }); };
  var svg = {viewBox: {baseVal: {width: c.box[2], height: c.box[3]}}, getAttribute: function() { return c.spec; }, querySelectorAll: function(q) {
    return q === "rect" ? of("rect") : q === "text" ? of("text") : q === "rect, text" ? els : of("text").filter(function(e) { return e.getAttribute("data-kc") === "sample"; }); }};
  NOW = {samples: c.samples, data: JSON.parse(c.data), host: {querySelector: function() { return svg; }, querySelectorAll: function() { return of("text"); }}};
  try { kcMarkAfig(); kcMarkAfig(); } catch (e) { OUT[k] = ["error " + e.message]; return; }
  OUT[k] = of("text").filter(function(e) { return e.getAttribute("data-kc") === "sample"; }).map(function(e) {
    return [e.textContent, e.getAttribute("data-kc-panel") || "-", e.getAttribute("data-kc-id"), e.getAttribute("data-kc-axis") ? "axis" : "-"].join("|"); });
});
// (kcMarkAfig runs again on the same figure whenever the page is idle: so it is run twice above)
// the main figure asks without panels: only lines that start at one place are one name there, as before
var two = [E({tag: "text", s: "Control", x: 100, y: 10, w: 40, h: 9}), E({tag: "text", s: "A", x: 117, y: 19, w: 6, h: 9}), E({tag: "text", s: "Phage", x: 200, y: 10, w: 40, h: 9}), E({tag: "text", s: "X", x: 200, y: 19, w: 6, h: 9})];
kcMarkWrapped({querySelectorAll: function() { return two; }}, [{name: "Control A", id: "c"}, {name: "Phage X", id: "x"}]);
OUT.main = two.map(function(e) { return e.getAttribute("data-kc-id") || "-"; });
console.log(JSON.stringify(OUT));')
  smp <- data.frame(name = NM, id = vapply(NM, env$safe_id, ""), sample = NM)
  f <- tempfile(fileext = ".js"); d <- tempfile(fileext = ".json"); writeLines(enc2utf8(js), f, useBytes = TRUE)
  writeLines(jsonlite::toJSON(lapply(sent, function(x) c(nodes_of(x$svg), list(data = jsonlite::unbox(x$data), samples = smp))), auto_unbox = FALSE, digits = 8, na = "null"), d, useBytes = TRUE)
  txt <- readLines(d, warn = FALSE); txt <- gsub("\"spec\":\\[([^]]*)\\]", "\"spec\":\\1", txt); writeLines(txt, d, useBytes = TRUE)
  res <- tryCatch(jsonlite::fromJSON(paste(system2(node, c(shQuote(f), shQuote(d)), stdout = TRUE, stderr = TRUE), collapse = "\n")), error = function(e) list())
  if (nzchar(Sys.getenv("KC_SHOW"))) print(res)
  id <- function(x) env$safe_id(x)
  # each name without its place on the axis: what each panel shows, `n` times (once on the axis, once more in a key)
  want <- function(n, p2 = c("Control A", "Lysate 3", "Phage Z")) sort(rep(c(paste("Control A", "Set 1", id("Control A"), sep = "|"), paste("Phage X", "Set 1", id("Phage X"), sep = "|"),
    paste(p2, "Set 2", c(id("Control A"), id("Phage Y"), id("Phage Z")), sep = "|")), n))
  bare <- function(k) sort(sub("\\|[^|]*$", "", res[[k]] %||% ""))
  axis <- function(k) sum(grepl("\\|axis$", res[[k]] %||% ""))
  check("names under the panels: each is its sample in its own panel, the renamed one included", identical(bare("below"), want(1)))
  check("... and known as a name on the axis in every panel, not only the first", axis("below") == 5L)
  check("slanted names: the same", identical(bare("slanted"), want(1)))
  check("names on the left: the same, and on the axis in every panel", identical(bare("left"), want(1)) && axis("left") == 5L)
  check("a key inside each panel: its names are that panel's too", identical(bare("key_inside"), want(2)))
  check("... and so with the key on the right, below and above", all(vapply(c("key_right", "key_bottom", "key_top"), function(k) identical(bare(k), want(2)), NA)))
  check("... and on the left, where the next panel's key stands nearer the panel before it", identical(bare("key_left"), want(2)))
  check("panels one under the other: the same, the names in the keys are not taken for names on an axis", identical(bare("rows"), want(2)) && axis("rows") == 5L)
  check("the metric summary: the same", identical(bare("metric"), want(2)))
  check("at the size of the export, without square boxes: the same", identical(bare("fit"), want(2)))
  none <- function(k) length(res[[k]]) > 0L && all(grepl("|-|", res[[k]], fixed = TRUE))
  check("a name wrapped onto two centred lines under the panel opens its sample from either line", grepl(">Control<", sent$single$svg) && identical(res$single[1:2], c("Control|-|Control_A|axis", "A|-|Control_A|axis")))
  ids_of <- function(k, s) sub("^[^|]*\\|([^|]*)\\|([^|]*)\\|.*$", "\\1:\\2", grep(paste0("^(", s, ")\\|"), res[[k]] %||% "", value = TRUE))
  mine <- c(paste0("Set 1:", id("Phage X")), paste0("Set 2:", id("Phage Y")))
  check("one name for a different sample in each panel, on two lines: each panel's own sample", grepl(">Treated with<", sent$same_name$svg) && identical(ids_of("same_name", "Treated with|phage lysate"), rep(mine, each = 2)))
  check("... in the keys too", identical(unique(ids_of("same_name_key", "Treated with.*|phage lysate")), mine))
  z <- res$first_line %||% ""; z <- z[grepl("Set 2", z, fixed = TRUE)]
  check("a name whose first line is another sample's whole name in that panel: both lines are the longer name's sample", length(z) == 4L && sum(grepl(paste0("|", id("Phage Z"), "|"), z, fixed = TRUE)) == 2L && sum(grepl(paste0("|", id("Phage Y"), "|"), z, fixed = TRUE)) == 1L)
  check("a sample called in its panel what another sample is called elsewhere: the panel's sample", identical(ids_of("others_name", "Phage X"), mine))
  check("each sample its own panel: the title opens the panel's sample, renamed in its panel or not", grepl(">Lysate 3<", sent$titles$svg) &&
          identical(ids_of("titles", "Phage Y"), paste0("Phage Y:", id("Phage Y"))) && identical(ids_of("titles", "Lysate 3"), paste0("Phage Y:", id("Phage Y"))) && length(ids_of("titles", "Phage X")) == 2L)
  check("the main figure joins only lines that start at one place, as before (a panel's name on two centred lines is not a key's entry)", identical(res$main, c("-", "-", "x", "x")))
  check("one legend for all the panels, or one panel: a name opens the sample as it is in every figure", none("shared") && none("single"))
}

# ── the notice of a figure wider than its column ────────────────────────────────────────────────────────────────────
told <- list()
suppressWarnings(testServer(app, {
  S <- session$setInputs; ingest_data(synth(paste("Sample", 1:6, "of a rather long display name")), "Demo"); do.call(S, env$APP_DEFAULTS); v <- rv$od_vars
  S(selected_samples = v, facet_by_group = TRUE, facet_source = "pick", facet_legends = "each", facet_n_panels = 3, facet_ncol = 3, facet_size_mode = "fit_single", analysis_panels = TRUE, auc_orientation = "angled"); session$flushReact()
  for (i in 1:3) do.call(S, stats::setNames(list(paste0("P", i), v[c(2 * i - 1, 2 * i)]), paste0("panelpick_", i, c("_name", "_samples")))); session$flushReact()
  for (k in c("plain", "keyed")) { if (k == "keyed") S(analysis_key_on_axis_figure = TRUE, afig_auc__legend = "right"); session$flushReact()
    said <<- character(0); rm(list = ls(guard_seen, all.names = TRUE), envir = guard_seen); fixed_figure(generate_analysis_plot("auc"), "auc"); told[[k]] <<- paste(said, collapse = " ") }
}))
check("names alone make the figure wider than the column: the notice is about the names", grepl("The sample names leave too little room", told$plain, fixed = TRUE) && !grepl("keys", told$plain))
check("keys beside the panels as well: the notice names both and says what helps", grepl("The sample names and the keys beside the panels leave too little room", told$keyed, fixed = TRUE) && grepl("Keys inside the panels", told$keyed, fixed = TRUE))
cat(sprintf("\nSummary: %d passed, %d failed\n", pass, fail))
if (fail > 0L) quit(status = 1L)
