# ============================================================================
# v2.50.1: the handle that drags a legend covers the legend only. A panel's title can be a sample's name too (each
# sample in its own panel); the page marked it as that sample (so a click renames it) and then sized the legend's
# handle, its entry count and its columns from the title as well.
# The page's own function (kcLegendEntries) is run in node on the geometry of real figures of the demo data, as the
# browser reported it; without node those checks are skipped and the checks of the page script remain.
# Run from the repository root:  Rscript tests/test_v2501_drag_handle.R
# ============================================================================
suppressPackageStartupMessages({
  library(shiny); library(tidyverse); library(ggpubr); library(scales)
  library(ggrepel); library(ggprism); library(svglite); library(jsonlite)
})
if (!file.exists("Lysis_Curve_App_v28.R")) stop("Run from the repository root: Rscript tests/test_v2501_drag_handle.R")
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style_here.json"))
pass <- 0L; fail <- 0L; skip <- 0L
check <- function(desc, cond) { if (isTRUE(cond)) { pass <<- pass + 1L; cat("PASS:", desc, "\n") } else { fail <<- fail + 1L; cat("FAIL:", desc, "\n") } }
env <- new.env(); app <- source("Lysis_Curve_App_v28.R", local = env)$value
check("APP_VERSION is 2.50.1 or later", package_version(env$APP_VERSION) >= "2.50.1")
rt <- htmltools::renderTags(env$ui); h <- paste(rt$head, rt$html)

# one function of the page script, cut out by its braces
js_fun <- function(name) {
  at <- regexpr(paste0("function ", name, "("), h, fixed = TRUE)
  if (at < 0) return(NULL)
  ch <- strsplit(substr(h, at, min(nchar(h), at + 60000L)), "")[[1]]
  depth <- 0L; seen <- FALSE
  for (i in seq_along(ch)) {
    if (ch[i] == "{") { depth <- depth + 1L; seen <- TRUE } else if (ch[i] == "}") depth <- depth - 1L
    if (seen && depth == 0L) return(paste(ch[seq_len(i)], collapse = ""))
  }
  NULL
}
entries <- js_fun("kcLegendEntries"); rects <- js_fun("kcRects"); wrapped <- js_fun("kcMarkWrapped"); count <- js_fun("kcEntryCount")
single <- js_fun("kcLegDrag"); panels <- js_fun("kcPanelLegDrag")
check("the page has kcLegendEntries, kcMarkWrapped and kcEntryCount", !is.null(entries) && !is.null(rects) && !is.null(wrapped) && !is.null(count))
check("the column grip counts the entries of the legend (a name wrapped onto lines is one), on both kinds of handle",
      !is.null(single) && grepl("kcLegGrip(host, ov, kcEntryCount(texts),", single, fixed = TRUE) &&
        !is.null(panels) && grepl("kcLegGrip(host, ov, kcEntryCount(texts),", panels, fixed = TRUE))
check("the lysis curve marks the lines of a wrapped name after the names themselves", grepl("kcMarkWrapped(host, ss);", js_fun("kcMark") %||% "", fixed = TRUE))
check("the one legend of a figure takes its entries from kcLegendEntries before its box, its grip and its drag",
      !is.null(single) && grepl("texts = kcLegendEntries(svg, texts, P, true);", single, fixed = TRUE) &&
        regexpr("texts = kcLegendEntries(svg, texts, P, true);", single, fixed = TRUE) < regexpr("kcLegendBox(svg, texts, P)", single, fixed = TRUE) &&
        regexpr("texts = kcLegendEntries(svg, texts, P, true);", single, fixed = TRUE) < regexpr("kcLegGrip(", single, fixed = TRUE))
check("each panel's legend takes its entries from kcLegendEntries before its box and its grip",
      !is.null(panels) && grepl("var texts = kcLegendEntries(svg, groups[i], P, hostId === 'od_plot_svg');", panels, fixed = TRUE) &&
        regexpr("var texts = kcLegendEntries(svg, groups[i], P, hostId === 'od_plot_svg');", panels, fixed = TRUE) < regexpr("kcLegendBox(svg, texts, P)", panels, fixed = TRUE))
check("a panel whose legend is off (or whose names are at the line ends) gets no handle on the lysis curve",
      !is.null(panels) && grepl("if (hostId === 'od_plot_svg' && (pos === 'none' || pos === 'direct')) return;", panels, fixed = TRUE))
check("a panel's title is still marked as its sample, so a click on it opens the editor (the marking is not filtered)",
      !is.null(panels) && grepl("t.setAttribute('data-kc-panel', list[hit].name)", panels, fixed = TRUE) &&
        regexpr("t.setAttribute('data-kc-panel', list[hit].name)", panels, fixed = TRUE) < regexpr("kcLegendEntries(", panels, fixed = TRUE))

node <- Sys.which("node")
if (!nzchar(node) && file.exists(path.expand("~/.local/bin/node"))) node <- path.expand("~/.local/bin/node")
if (!nzchar(node) || is.null(entries) || is.null(rects) || is.null(wrapped) || is.null(count)) {
  skip <- skip + 13L; cat("SKIP: node is not installed: the page functions are not run (13 checks)\n")
} else {
  # geometry in points, as the browser reported it for the demo data (three samples), panels of 184.25 pt
  js <- c(rects, entries, wrapped, count, '
function T(name, x, y, w, h) { return {name: name, y: y, getBBox: function() { return {x: x, y: y, width: w, height: h}; }}; }
function SVG(rs, box) {
  return {getAttribute: function(k) { return k === "data-kc-box" ? box : null; },
          querySelectorAll: function() { return rs.map(function(r) {
            return {closest: function() { return r[4] ? {} : null; },
                    getAttribute: function(k) { return String({x: r[0], y: r[1], width: r[2], height: r[3]}[k]); }}; }); }};
}
var BOX = "184.2520 184.2520", out = {};
function run(key, rs, texts, P) { out[key] = kcLegendEntries(SVG(rs, BOX), texts, P).map(function(t) { return t.name + "@" + t.y; }); }
var three = [[39.50,15.67,184.25,184.25],[228.24,15.67,184.25,184.25],[416.97,15.67,184.25,184.25]];
var strips = [[39.50,4.76,184.25,10.91,1],[228.24,4.76,184.25,10.91,1],[416.97,4.76,184.25,10.91,1]];
var canvas = [[0,0,606.39,228.74],[0.69,0.28,605.02,228.19]];
var block = {x: 39.50, y: 15.67, w: 561.72, h: 184.25};
var titles = [T("Uninfected",110,4,43,10), T("Phage MOI 10",291,4,58,10), T("Phage MOI 0.1",479,4,61,10)];
// one legend for the figure, inside the first panel
run("shared_inside", canvas.concat(three, strips, [[50.74,19.36,79.60,46.50],[53.72,20.35,16.14,14.17],[53.72,35.52,16.14,14.17],[53.72,50.69,16.14,14.17]]),
    titles.concat([T("Uninfected",75,23,38,9), T("Phage MOI 10",75,38,52,9), T("Phage MOI 0.1",75,54,54,9)]), block);
// ... beside the block of panels
run("shared_right", canvas.concat(three, strips, [[610.19,82.05,82.59,51.49],[614.67,86.54,16.14,14.17]]),
    titles.concat([T("Uninfected",636,89,38,9), T("Phage MOI 10",636,103,52,9), T("Phage MOI 0.1",636,117,54,9)]), block);
// ... above the panels: one row of names over the titles
var three2 = [[39.50,47.78,184.25,184.25],[228.24,47.78,184.25,184.25],[416.97,47.78,184.25,184.25]];
run("shared_top", [[0,0,606.39,260.85]].concat(three2, [[207.97,4.76,224.78,23.14],[212.45,9.24,16.14,14.17]]),
    [T("Uninfected",110,36,43,10), T("Phage MOI 10",291,36,58,10), T("Phage MOI 0.1",479,36,61,10),
     T("Uninfected",234,12,38,9), T("Phage MOI 10",301,12,52,9), T("Phage MOI 0.1",376,12,54,9)], {x: 39.50, y: 47.78, w: 561.72, h: 184.25});
// a legend in each panel: one panel of the assembled figure (its cell, its panel, its legend, its key)
var cell = [[0.69,0.33,227.13,232.10],[39.08,20.94,184.25,184.25],[42.76,24.63,67.60,16.17],[45.75,25.63,16.14,14.17]];
run("each_inside", cell, [T("Uninfected",67,28,38,9), T("Uninfected",107,3,48,11)], {x: 39.08, y: 20.94, w: 184.25, h: 184.25});
// ... with the legend above the panel, under the title
run("each_top", [[0.69,0.33,227.13,264.20],[39.08,53.05,184.25,184.25],[95.91,20.94,70.59,23.14],[100.40,25.43,16.14,14.17]],
    [T("Uninfected",122,28,38,9), T("Uninfected",107,3,48,11)], {x: 39.08, y: 53.05, w: 184.25, h: 184.25});
// a figure that is not split: every name is in the legend
run("single", [[0,0,228,217],[39.5,5.5,184.25,184.25],[43,9,80,46.5]],
    [T("Uninfected",67,12,38,9), T("Phage MOI 10",67,27,52,9), T("Phage MOI 0.1",67,43,54,9)], {x: 39.5, y: 5.5, w: 184.25, h: 184.25});
// a legend drawn without a background: nothing to tell the names apart by, all kept (as before)
run("no_background", canvas.concat(three, strips), titles.concat([T("Uninfected",636,89,38,9), T("Phage MOI 10",636,103,52,9)]), block);
// a square panel named only as square: the panel is not taken for the legend
out.square = kcLegendEntries(SVG([[0,0,300,300],[40,20,184.25,184.25],[44,60,82,32]], "square"),
    [T("Uninfected",68,63,38,9), T("Phage MOI 10",68,78,52,9), T("Uninfected",107,3,48,11)], null).map(function(t) { return t.name + "@" + t.y; });
// the lysis curve (strict): names in no box are no entries (a panel whose only marked name is its title)
out.strict_title = kcLegendEntries(SVG(cell, BOX), [T("Uninfected",107,3,48,11)], {x: 39.08, y: 20.94, w: 184.25, h: 184.25}, true).length;
out.loose_title = kcLegendEntries(SVG(cell, BOX), [T("Uninfected",107,3,48,11)], {x: 39.08, y: 20.94, w: 184.25, h: 184.25}).length;
// a name the browser draws wider than the box measured for it still belongs to the box it starts in
out.wide = kcLegendEntries(SVG(cell, BOX), [T("Uninfected",67,28,60,9), T("Uninfected",107,3,48,11)], {x: 39.08, y: 20.94, w: 184.25, h: 184.25}, true).map(function(t) { return t.name + "@" + t.y; });
// a name wrapped onto two lines in a key: both lines are marked as the sample, the second as a further line
function E(s, x, y, w, h) { var a = {}; return {textContent: s, a: a, getAttribute: function(k) { return a[k] === undefined ? null : a[k]; },
  setAttribute: function(k, v) { a[k] = v; }, classList: {add: function(c) { a.cls = c; }}, getBBox: function() { return {x: x, y: y, width: w, height: h}; }}; }
var els = [E("10",483,25,9,9), E("Phage MOI 1 + resistant",524,25,86,9), E("outgrowth (late)",524,33,56,9), E("Time (minutes)",558,220,60,11),
           E("Phage MOI 1",524,60,47,9), E("60",540,204,9,9)];
kcMarkWrapped({querySelectorAll: function() { return els; }}, [{name: "Phage MOI 1", id: "a"}, {name: "Phage MOI 1 + resistant outgrowth (late)", id: "b"}]);
out.wrap = els.map(function(e) { return [e.a["data-kc"] || "-", e.a["data-kc-id"] || "-", e.a["data-kc-more"] || "-"].join("/"); });
out.wrap_count = kcEntryCount([els[1], els[2]]);
// the first line of a wrapped name reads as the name of another sample: the two lines are still the longer name
var e2 = [E("Phage MOI 1",524,25,47,9), E("+ resistant",524,33,40,9), E("Uninfected",524,48,38,9), E("Phage MOI 1",524,63,47,9)];
e2[0].setAttribute("data-kc", "sample"); e2[0].setAttribute("data-kc-id", "a"); e2[2].setAttribute("data-kc", "sample"); e2[2].setAttribute("data-kc-id", "u");
e2[3].setAttribute("data-kc", "sample"); e2[3].setAttribute("data-kc-id", "a");
kcMarkWrapped({querySelectorAll: function() { return e2; }}, [{name: "Phage MOI 1", id: "a"}, {name: "Phage MOI 1 + resistant", id: "b"}, {name: "Uninfected", id: "u"}, {name: "Uninfected Phage MOI 1", id: "x"}]);
out.wrap2 = e2.map(function(e) { return [e.a["data-kc-id"] || "-", e.a["data-kc-more"] || "-"].join("/"); });
console.log(JSON.stringify(out));')
  f <- tempfile(fileext = ".js"); writeLines(enc2utf8(js), f, useBytes = TRUE)
  res <- tryCatch(jsonlite::fromJSON(paste(system2(node, shQuote(f), stdout = TRUE, stderr = TRUE), collapse = "\n")), error = function(e) NULL)
  check("the page function runs in node", is.list(res))
  if (nzchar(Sys.getenv("KC_SHOW"))) print(res)
  key3 <- function(ys) paste0(c("Uninfected", "Phage MOI 10", "Phage MOI 0.1"), "@", ys)
  check("one legend inside a panel: the three names of the legend, not the three panel titles", identical(res$shared_inside, key3(c(23, 38, 54))))
  check("one legend beside the panels: the same", identical(res$shared_right, key3(c(89, 103, 117))))
  check("one legend above the panels (a row of names over the titles): the legend's names", identical(res$shared_top, key3(c(12, 12, 12))))
  check("a legend in each panel: the legend's one name, not the panel's title (legend inside, and above the panel)",
        identical(res$each_inside, "Uninfected@28") && identical(res$each_top, "Uninfected@28"))
  check("a figure that is not split keeps every name", identical(res$single, key3(c(12, 27, 43))))
  check("a legend drawn without a background keeps every name, as before", length(res$no_background) == 5L)
  check("a square panel is not taken for the legend's box", identical(res$square, c("Uninfected@63", "Phage MOI 10@78")))
  check("on the lysis curve a name in no box is no entry (a panel whose legend holds no marked name gets no handle on its title); elsewhere it is kept",
        identical(as.integer(res$strict_title), 0L) && identical(as.integer(res$loose_title), 1L))
  check("a name drawn wider than its legend's box still belongs to it (it starts inside)", identical(res$wide, "Uninfected@28"))
  check("the lines of a wrapped name are marked as that sample, the second as a further line; other text is left alone",
        identical(res$wrap, c("-/-/-", "sample/b/-", "sample/b/1", "-/-/-", "-/-/-", "-/-/-")))
  check("a name wrapped onto two lines counts as one entry", identical(as.integer(res$wrap_count), 1L))
  check("a first line that reads as another sample's name belongs to the wrapped name; two whole names one under the other stay two",
        identical(res$wrap2, c("b/-", "b/1", "u/-", "a/-")))
}

cat(sprintf("\nSummary: %d passed, %d failed, %d skipped\n", pass, fail, skip))
if (fail > 0L) quit(status = 1L)
