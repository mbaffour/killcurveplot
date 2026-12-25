# User guide: lysis-curve figures and statistics

This guide is for finishing phage lysis-curve figures and their statistics for a thesis or paper. It is organised by task. Installation is in the [README](../README.md). Control names are the labels shown in the app.

## 1. What a session looks like

1. **Start the app** with `Run Lysis Curve Plotter.command` (macOS), `Run Lysis Curve Plotter.bat` (Windows) or `./run.sh` (Linux).
2. **Load data.** Click **Browse...** next to **Choose CSV or Excel file** (`.xlsx` / `.xls` need the readxl package), paste a table in the **Data** tab, or pick a scenario beside **Load Demo Data** (for example Lysis curve (3 samples) or MOI series (dose-response)). A scenario also sets the x-axis label and the reference sample.
3. **Check the data.** The green data summary box under the file picker states how many replicate columns were found for each sample. Below it, the QC flag list shows any of CEILING, NEGATIVE, GAP or FLAT_REFERENCE. Clean data shows nothing.
4. **Check the figure.** The app starts in the journal standard: a fixed 65 x 65 mm square panel, Arial with 9 pt axis titles and 8 pt tick and legend text (v2.33.0), 0.75 pt data lines, Okabe-Ito colours, no panel letter and SVG export.
5. **Adjust.** The **Quick edit** strip under the figure holds a name, a colour and a **show** box for each sample (the name you type there is used in the legend, every table, the CSV files and the reports; the CSV files keep the file's own column name in `sample_raw`), plus **X-axis label**, **Y-axis label** and **Legend position**. For writing the figure legend, open the **Legend text** tab: the legend draft (**Copy text**), a table of each sample's colour, marker and line in words, and the legend key (**Download legend key**, **Copy key**). The figure stays pinned to the top of the window while you scroll the sidebar, the sections open one at a time, and the **Jump to a section...** menu above them goes straight to one. Set colours for a whole palette in **Color Palettes** or per sample in **Variable Styling**, and error display in **Error Bars / Shadow**.
6. **Download.** In **Plot Dimensions & Export**, keep **Format:** as SVG and click **Download Image**.

## 2. Data formats the app reads

The layout is detected automatically. Check the data summary box after every load.

- **Wide, duplicate column names.** Give replicate columns the same name (`WT`, `WT`, `WT`). The app pools them for the mean, SD and n. Versions up to v2.7 used only the first column of a repeated name.
- **Wide, stacked time blocks.** If a plate export repeats the sample headers in a second block of rows, each block adds replicates. Confirm the replicate count in the summary matches what you expect.
- **Long format with a replicate column.** Use time, group and value columns. A column named `replicate`, `rep` or `well` gives explicit replicate IDs. Without one, the row order within each sample and time point is used, so each replicate's rows must keep the same relative order at every time.
- **HH:MM:SS times.** Times written as `H:MM:SS` or date-time are converted to minutes. Set the x-axis label in **Axis Settings** to match.
- **Instrument preambles.** Header lines above the table are skipped, and the separator (comma, semicolon or tab) is detected.
- **OVER, OVRFLW and #SAT cells.** A saturation marker in a numeric column becomes a missing value for that cell only. The column is kept, and a notification reports how many cells changed. A missing reading in a regular series is then flagged GAP.
- **Decimal commas.** Set **CSV format:** to **European (semicolon-separated, , decimal)**. Auto-detect, the default, handles most files.
- **Blank subtraction.** The app assumes the data are already blank-subtracted. If a media OD remains, enter it in **Subtract blank/media OD (optional):**. It is subtracted before plotting, statistics and metrics, and recorded in the report. Readings at or below zero are flagged NEGATIVE.
- **Which columns are samples.** In wide format every numeric column except the time column is a sample; a temperature column (`T° 600`, `Temp`, `37 °C`) and text columns are left out and listed in the data summary. If the wrong column is taken as time, choose the right one in **Time column:**. Excluding readings or replicates, blank sample / baseline, transforms, the **Data** tab and the replicate QC table are described in [DATA_TAB_AND_TRANSFORMS.md](DATA_TAB_AND_TRANSFORMS.md).

## 3. One figure for a paper

1. Expand **Journal Figure Preset**. Choose **Journal:** and **Width:** (Single column, 1.5 columns, Double column, or Half of a double column for one panel of two).
2. Set **Height (mm):** (65 by default), and a **Panel label (optional):** only if the figure needs one.
3. Click **Apply journal preset**. This sets the sizes, font, colours, legend, SVG export and true-size preview. **Legacy look (v2.9 defaults)** restores the old look.

**Fits indicator.** The size bar gives the panel and figure size and says whether the figure fits a single column, two across a double column, or three across. With the legend inside, a 65 mm panel gives a figure of about 75 mm, which fits a single column, and two such figures fit across a 183 mm double column.

**Legend inside or outside.** The preset selects **Inside: emptiest corner (auto)**, which places the key in the corner with the fewest plotted points. It moves to the right, outside the panel, when there are more than four entries or the corner still overlaps data. Other positions are under **Legend position:** in the Quick edit strip under the figure, or drag the legend on the figure (it becomes **Inside: custom**; the x / y boxes then fine-tune it). **Inside: a clear spot (never over the curves)** (v2.40.0) puts the legend inside the frame where it covers no curve, point or error bar, in more columns if that is what fits. Drag the small square at the legend's bottom-right corner to set its **columns** (the entries fill the space); an inside legend is never drawn wider than its panel. A dashed or dotted sample shows its pattern in the legend key. **Never over the curves (v2.49.0; the lysis curve split into panels since v2.50.0).** On an analysis figure, in each panel of a composed figure and in each panel of the lysis curve split into panels, the automatic key is measured against what the panel draws. A key that would cover a curve, a point, a bar or a label moves to a clear place inside the panel. In a composed figure the key stays inside its panel: it may take up to three columns, and a name too long for the panel is wrapped onto lines. A panel that is busy everywhere has no clear place: if another panel of the figure names the same samples in the same colours, the composed figure leaves that panel's key out (the samples are named once, where there is room); if none does, the key sits where it covers the least. The note under the composed figure says which panels. A panel downloaded alone keeps its key, and a corner chosen under Legend position shows the key in every panel. An analysis figure on its own has the key beside the panel when no place inside is clear. A corner you chose, a key you dragged and a figure's own legend setting are kept as they are.

**Subscripts.** With **Typeset wavelength as subscript** ticked (the default), `A550` and `OD600` in the y label are drawn as A₅₅₀ and OD₆₀₀. Untick it for plain text.

*Limitation:* the subscript digits are drawn by R's plotmath at 70 % of the axis-title size, 6.3 pt at the 9 pt default. At 7 pt (for Nature) it is 4.9 pt, just under Nature's 5 pt floor: use 7.2 pt or more, or untick the box if the journal checks.

**Panel letters** are drawn only when you set a **Panel label:**. Put the MOI, host and phage in the **Figure Legend Text**, not on the panel.

**File names** carry no timestamp. They use the export size and label, for example `lysis_curve_a_89x65mm.svg`, or `lysis_curve_main_89x65mm.svg` with no label. Every download first opens a **Save as:** box with that name selected (v2.40.0): type your own and press Enter; the extension is added for you.

**Transparent background** (v2.40.0): **Figure background: Transparent** (Plot Dimensions & Export) saves the figure, each panel on its own and the legend key with nothing behind them (SVG, PNG, PDF, TIFF; JPEG stays white). The legend is see-through with it.

**Editing on the figure.** Click a legend entry in the preview to rename it, recolour it or hide it, and click an axis title, the title or the subtitle to edit its text; press Apply (or Enter) to keep the change, Esc to drop it. Everything else (sizes, fonts, legend position, axis limits) still lives in the Quick edit strip and the sidebar. Untick **Edit labels on the figure** in the strip to get the plain image preview back; the exported file is the same either way.

**All the labels in one place.** Sample names, axis titles and units, the legend, end-of-line labels, panel letters, marker and threshold labels, significance marks and the legend text are walked through, with a demo-data tutorial and a checklist, in [How to label a figure](LABELLING_HOWTO.md).

**Quick save, the figure kit and Edit text** (v2.41-v2.44). The bar above each figure saves the image, its legend key
and its legend text in one click (also as one **Figure kit** ZIP, or **Every panel** as numbered folders), copies them
to the clipboard, and offers **SVG · Inkscape**, an SVG whose text keeps its point size when edited in Inkscape. On a
figure split into panels, choose the panel first: the key and text are then that panel's. **Edit text** gathers every
title, axis title, legend title, panel text and sample name in one dialog. See [Copy, save and edit figures](CANVAS_EXPORT.md).

**Square plotting boxes** (Axis Settings) keep every plotting box square in both size modes, so a main panel, an AUC
figure and a heatmap line up. The Legacy look, the N4 paper look, the Presentation slide and the PDF vector looks fill
their page instead, and a fit-mode file saved before v2.42 opens as it was drawn.

**Finishing in Inkscape**

1. Apply the preset, check the size bar and preview, then download the figure as SVG.
2. Open the SVG in Inkscape. *Document Properties* shows the width in mm (84 mm is 317.5 px at 96 dpi). Do not scale the drawing; if it must be narrower, re-export from the app.
3. Edit text by double-clicking. It is real Arial, not outlines.
4. Assemble multi-panel figures at 100 %, or use the Compose figure tab (section 4).
5. Use **File > Save a Copy** as Plain SVG (Nature accepts plain SVG, not Inkscape SVG) or as PDF with fonts embedded. For ASM, export TIFF at 600 dpi. Paste the **Figure Legend Text** into the manuscript and edit it.

### Using the paper style from CFU Plot Studio
If CFU Plot Studio saved a paper style (`paper_style.json`) beside this app, the font and sizes and the colour of every sample it names are applied when the app starts, so a strain has the same colour in every tool. Press **Reload paper style** (Save / Load Settings) after saving a new one. A colour you pick by hand still wins; the status line under the button says what was read. The app only reads the file.

**Colour map (CSV).** The Legend text tab downloads **Download colour map (CSV)**: `"Sample","Hex","Colour_Name"`, one row per drawn sample. **Load colour map (CSV)** (Save / Load Settings) reads that file, or one you write with the same Sample and Hex columns, and gives each named sample its colour; it beats the paper style, a colour you pick yourself still wins, and **Clear colour map** takes it away.

**Palettes and colour schemes on a coloured figure** (v2.44.3). Picking a palette under **Color Palettes** gives every sample the palette's colours in order, in every panel, replacing the colours the samples had (a colour scheme's, colours picked by hand, colours picked inside a panel); markers, lines and names stay. **Use on these samples** (a colour scheme) likewise replaces colours picked inside a panel. A palette that a settings file, a project or Clear & Reset sets does not recolour samples that have colours.

## 4. A multi-panel figure

**One dataset split into panels (v2.26.0).** Open **Panels** (after Axis Settings) and tick **Split the lysis curve into panels**.
1. **Each sample's panel comes from:** *Each sample its own panel* is the quickest; *Pick the samples for each panel* sets the **Number of panels** and, for each, a name and the samples it shows (a sample can be in several; one picked for none is left off the figure); or type a panel name per sample (*A panel name typed below*; a sample in two panels: `A; B`); or use the Groups typed in Variable Styling.
2. **Show in every panel:** pick the control so it is drawn in each panel next to its treatment.
3. **Panel letters:** A, B, C, a, b, c, 1, 2, 3 or i, ii, iii. **Panel names:** plain, boxed, or *None* (letters alone, or nothing). For one letter on the whole set (the set is panel A of a larger figure), type it as the **Panel label** (Figure Layout): it is drawn once, top-left, over parts lettered a, b, c or 1, 2, 3; or choose **A1, A2, A3** so each part carries it.
4. **Panel size:** *Fit a double column (page width)* makes the whole figure 183 mm wide (Nature; the width follows the journal family), however many panels; *Share the panel area* keeps the figure the size of one panel; *Each panel at the full panel size* lets it grow.
5. **Legends:** *One legend for all panels*, or *A legend in each panel*: every panel becomes a figure of its own, with its own legend, and each one can be set on its own under the panel's name below the menu: title, legend place and title, axis titles, x and y ranges, **Hide points / lines / error bars**, and under **Samples in this panel** one button per sample (drawn as it is in that panel): click one to set its name, colour (picker and swatches), marker, fill and line type in that panel only, or **As the figure** to undo. Clicking a sample's name in one panel's legend on the figure edits it in that panel.

Any number of panels works; with 3, 5 or 7 the last row has a gap. **Panels per row** sets the grid. The Legend text tab adds a sentence naming what each panel holds, the legend key lists every sample once, and the settings file keeps the every-panel samples and each panel's settings.

**In the app: the Compose figure tab** (after Dashboard).

- **Panels (composed in this order):** tick the main lysis curve and any analysis figures. They are laid out in the order listed.
- **Columns:** 1 or 2.
- **Figure width:** the double or single column of the journal chosen in Journal Figure Preset, or a custom width in mm.
- **Height of each panel row (mm):** 60 by default. The preview warns if the total exceeds the journal maximum.
- **Add panel letters** is on by default. Untick it for no letters, and set the letter size and case beside it.
- **Download composed figure** writes the file in the format chosen under **Format:**.
- **Split into panels (a legend in each)** (v2.39.0): under **Download Image**, **One panel on its own** + **Download this panel alone**, or **Every panel as its own file (ZIP)**. The panel picked has its own **legend key** download and legend text starter beside it, and the ZIP holds each panel with its legend key and legend text (v2.44.2).
- **Animated GIF** (v2.39.0): the order the samples appear in, each line whole or drawn along time, a hold at the end; split into panels, the whole figure or one panel, filled all at once or panel by panel. The GIF is as large as its largest frame, so a legend or end labels that widen later frames are never cut off; drawn along time cuts the replicate lines, points and bands too (v2.44.2).
- **One panel on its own** + **Download this panel alone** (v2.37.0) saves one panel of it (e.g. the AUC panel) by itself, at its composed size and without its letter.

Panels render at native size, so text stays at 6 to 8 pt. Apply the journal preset first. A panel that is not available for the selection, such as the dose-response with one MOI level, is left out and listed. The composer needs the `patchwork` package.

**In Inkscape instead.** Import each panel SVG at its native size and align them. Panels from one session share a panel size and align without resizing. Two "half of a double column" panels plus the 5 mm gutter fill a 183 mm double column exactly.

## 5. Analysis figures and what each shows

Open the **Analysis figures** tab, choose a **Figure:**, set its **Panel label:** if needed, and click **Download figure**. Analysis figures follow the sample order and colours of the main figure, and their error bars use the measure (SD, SEM or 95 % CI) chosen under **Error Bars / Shadow**. They are also composer panels and **Download all figures (.zip)** files.

- **Metric summary:** one facet per metric (**Metrics (one facet each):**). Open circles are replicates, the bar is the mean and whiskers are ± SD. **Whiskers:** can instead show the bootstrap 95 % interval of the mean-curve estimate, once the bootstrap has been run (metrics it lacks keep ± SD, with a notice). With a reference set and **Mark significance vs reference on the metric summary** ticked, Holm-adjusted stars appear.
- **Specific growth rate vs time:** μ(t) = d ln(OD)/dt per replicate, as a mean ± SD band. Lysis shows as a negative rate.
- **Normalized OD vs time:** each mean curve divided by the reference at every time point, or by its own t = 0 value (**Relative to:**).
- **Replicate overlay:** each replicate as a thin line with the mean in bold, showing the variance the error bars summarise.
- **Curve landmarks:** lag end, μmax window centre, peak, lysis onset, half of peak and trough on each mean curve, so reported numbers can be checked by eye.
- **MOI dose-response:** a metric against log10 MOI. MOI is read from names such as `Phage MOI 10`, or entered as `sample = MOI` lines in the MOI box. It needs at least two levels.
- **OD heatmap:** samples by time, for screens with many samples.
- **Metric explorer:** one metric against another, one point per sample (defaults: lysis onset and OD drop). Replicate values, labels and log axes are optional. Samples missing either metric are left out.
- **Curve phases:** the mean curves with each sample's phases shaded: lag, exponential, deceleration, stationary, lysis, recovery and post-lysis. With one sample the shading runs behind the curve. With several, each sample gets a thin strip at the top so the bands do not overlap. The phase key sits outside the panel, and the phase table is in section 6.
- **Separation from the reference:** each non-reference sample's curve minus the reference over time, shown as **Show:** Difference (OD) or log2 ratio, with a dashed zero line. An asterisk marks times where the Holm-adjusted p is below 0.05; untick **Mark times with p (Holm) < 0.05 with \*** to hide them. It needs a reference; first separation times are listed under the figure.
- **Phenotype heatmap:** samples (rows) by curve metrics (columns), chosen under **Metrics (columns):**. **Colour scale:** z-score (blue-white-red centred on zero), 0 to 1 range or raw values. Each cell can print its raw value. Undefined or constant metrics are left out and noted.
- **Fitted growth curves:** the mean curve with the models from the **Curve fitting** tab (section 6). The best model by AIC is solid; with **Draw:** All converged models, the others are thin and dashed.

**This figure's own settings (v2.34.0).** Under the panel label, *This figure's own settings* holds the title, axis titles, legend place and title, axis ranges and tick spacing, panel or figure size, point size, bar and cap widths and (AUC, time to threshold) the sample order of the figure on screen. Each figure keeps its own; blank means automatic. You can also click the title, an axis title or a sample name on the preview to edit it there, and drag the key to move it. *Reset this figure* clears them. They are saved with the project. **Time ticks (v2.48.1).** An analysis figure with time on its x axis is ticked as the main figure (its typed tick interval, else its automatic 0 / 60 / 120 rule), so the panels of a composed figure read alike; a tick step typed in the figure's own settings wins. The replicate small multiples keep three ticks per panel.

**Groups and facets.** In **Variable Styling**, give each sample a **Group** (for example the phage or medium). With two or more groups, tick **One panel per group (main figure)**. Samples without a group go to "Other".

**Per-sample time windows.** Under **Time Point Filtering**, the per-sample table gives each sample its own *from* and *to* time (blank means no limit). The windows apply to figures, statistics, metrics and exports, and are listed in the report and legend text.

## 6. Statistics and numbers for the text

**Where.** The **Statistics** tab has collapsible sections, each with its own CSV download: **Summary statistics** (mean, SD, n, SEM and 95 % CI half-width), **Curve metrics (mean curve)** with the definition of each metric, **Per-replicate metrics (mean ± SD)**, **Curve phases**, **Replicate comparison**, **OD at chosen times**, **Time to threshold**, **All-metrics comparison** and **Bootstrap intervals**. The methods text box comes last. The **Curve fitting** tab is separate, after Statistics.

**Curve metrics** are computed on the mean curve, giving one number per sample with no replicate uncertainty. The main definitions:

- **μmax:** the largest centred rolling-window slope of ln OD (5-point window by default). **Doubling time** is ln 2 / μmax.
- **Lag phase:** the first time the rolling slope reaches 10 % of μmax.
- **Lysis onset:** the interpolated time the mean falls below the peak by the threshold (5 % by default; **Lysis onset: decline from peak that counts as lysis (%)**).
- **OD drop** is the peak minus the post-peak minimum. **AUC** is the trapezoidal area.

Metrics that do not apply are reported as NA, never as an invented value.

**Per-replicate metrics** run the same engine on each replicate and report mean ± SD across replicates. These are not the same numbers as the mean-curve metrics, so state which one you report.

**Reference sample.** Set **Reference sample (infection metrics):** to your uninfected control to add relative growth, infection strength (1 − AUC ratio), relative μmax, relative max OD and lysis-onset Δ from lag.

**Peak-detection smoothing window** (off by default) locates the peak on a smoothed curve, which steadies the peak-anchored metrics against replicate noise.

**Replicate comparison.** Set **Statistics:** in the Analysis figures tab to Welch t / ANOVA + Tukey or Mann-Whitney / Kruskal-Wallis. Each sample is compared with the reference (all pairs if none is set), with Holm-adjusted p, Hedges' g and the 95 % CI of the difference. Groups with fewer than two values are excluded, and n < 3 is flagged. Three replicates give little power, so a non-significant result is not evidence of no difference. The **First separation from reference** table gives each sample's first time its replicates differ from the reference at Holm-adjusted p below 0.05, or "none".

**Curve phases.** The phases table gives each sample's phases with start, end, duration and the OD at both edges, to three significant digits. Its CSV is unformatted. The phases follow the metrics smoothing window, peak mode and lysis threshold.

**OD at chosen times and time to threshold.** **Times (comma separated):** (for example 30, 60, 120) gives each sample's OD at those times, interpolated or taken from the nearest reading (**Between readings:**). **Threshold (OD):** (0.5 by default) gives the first time the curve crosses it, upward or downward (**Crossing:**), searched from the start or from the peak (**Search from:**). Both give mean, SD, n, SEM and 95 % CI per sample, and follow the time filters, windows and blank.

**All-metrics comparison** runs the replicate comparison on every metric, with the current statistics method and reference. The across-test Benjamini-Hochberg column (`p_adj_bh_across`) is exploratory: use it to screen metrics, and report the per-metric Holm-adjusted values.

**Bootstrap intervals.** Choose the **Metrics:**, **Draws:** (200 to 5000, default 1000) and **Seed:**, then press **Run bootstrap**; nothing runs before that. Replicates are resampled and each mean-curve metric is recomputed per draw, giving a 95 % percentile interval. Changing the data, filters, windows, blank, samples or metric settings marks the result **out of date**, and the reports, bundle and metric summary ignore it until you run it again. At n = 3 the intervals are wide, coarse and can collapse to a point. Infection strength and other reference-relative metrics are not bootstrapped; the run says so.

**Curve fitting.** The **Curve fitting** tab fits the logistic, Gompertz and Baranyi models on ln(OD/OD0), per sample from the mean curve or per replicate (**Fit to:**). By default each fit runs from the first reading to the peak (**Fit:**; **Whole curve** fits every point). The table gives a tick on the best model by AIC, the parameters A and μmax, lag, doubling time, R², AIC and standard errors. **Lag (time units)** is measured from the first fitted point, not from time zero. Short curves give fits flagged **poorly determined** in bold; judge those against the drawn curve, because AIC can still prefer them. Compare models by AIC, not by μmax.

**Prism-style statistics and fits (v2.22).** The Statistics tab also has **Column statistics**, **Assumption checks** (with a Q-Q figure), **Post-hoc comparison (method)** (Holm-Welch, Tukey, Games-Howell, Dunn, Dunnett, Bonferroni, Sidak, with the omnibus tests above), **Time-course ANOVA**, **Area under the curve**, **Outliers** (flags only; exclude replicates in the Data tab) and **One-sample tests**; the Curve fitting tab adds fit statistics (95 % intervals, AICc, Akaike weights, residual checks and a residual figure), **Lysis models**, the **Exponential-growth window** and **Compare fits**, plus band / lysis / window overlays on the fit figure; the Analysis figures gain **Per-time comparisons vs reference**, **AUC per sample**, a correlation and straight-line fit on the metric explorer and a 4PL with the EC50 on the dose-response. What each shows, when to use which test and the Prism equivalents are in `STATISTICS_AND_FITTING_UI.md`.

**Methods text.** In the Statistics tab, **Draft from current settings** writes a methods paragraph. It fills only an empty box unless **replace existing text** is ticked. Edit it, then **Download methods (.txt)**. Once the Curve fitting tab or a bootstrap has been used, the draft also gains a sentence on the fitted models or the intervals.

**Limitations, stated plainly**

- **Lysis onset rule.** A single point 5 % below the peak is not lysis. Lysis is detected only when the decline exceeds both the threshold and three times the curve's noise, sustained over two consecutive points, so a noisy uninfected control reports NA. A curve that falls by more than half its peak is reported even with fewer than two points after the peak.
- **First-peak mode.** **Peak used for lysis metrics:** set to **First peak before a > 10 % decline** anchors the lysis metrics on the first peak, for regrowth and resistance curves. The 10 % threshold is deliberate, because plateau noise of about 4 % can look like a decline. Use a 3-point smoothing window with it. The `first_peak_od` metric uses a 5 %-of-range floor with no noise term, so a small early bump can qualify on noisy data.
- **Growth-model fits.** A fit is descriptive. Check it against the drawn curve before quoting its parameters, and remember that lag is measured from the first fitted point (t0), not from time zero.

## 7. Reports, notebook and bundles

- **HTML Report** is one self-contained file that opens in any browser. It holds the figure at export settings, the Experiment Notebook record, the summary and curve-metric tables with definitions, data provenance (file, format, time column, filters, error settings, blank value, per-sample windows), QC flags, key settings, and R and package versions. With **Include analysis figures and statistics** ticked, it adds the analysis figures, the replicate-statistics tables, and the curve fits, phases, separation (with a reference set), extracted values and current bootstrap intervals.
- **PDF Report** has the same content as a multi-page PDF, with no LaTeX or pandoc needed.
- **Experiment Notebook** fields cover experiment, host, phage, MOI, medium, temperature, passage, inducer and custom keys. **Download notebook (.txt)** writes the filled fields, the Figure Legend Text and the methods text. **Download notebook row (.csv)** writes one row for a master spreadsheet.
- **Download figure bundle (.zip)** packs the main figure as SVG and PDF, the composed figure, `settings.json`, `source_data_tidy.csv`, `summary_statistics.csv`, `curve_metrics.csv`, `figure_legend.txt`, `methods.txt`, `phases.csv`, `fits.csv`, `bootstrap.csv` (current results only), the extraction CSVs when they are set, and `README.txt`. The README records the app version, date, data source, figure size and fonts.
- **Filled or open markers** (v2.23.9): each sample has one **Shape** (circle, square, triangle up or down, diamond, cross, X, plus, star) and one **Filled (off = open marker)** box. An open marker is drawn hollow (white inside) in the main figure with any error display, in every analysis figure and in Compare, and the legend key, the legend key image and the legend words ("open squares") show the same thing. The cross, X, plus and star are line-drawn, so the box does not change them. Settings files that used the old *Open ...* shapes load as the base shape with Filled off.
- **Place the key on the figure** (Legend text tab, v2.25.1): one switch beside the legend key. On = the legend is drawn on the figure (where it last was; the emptiest corner if it was nowhere); off = no legend on the figure, the key is a separate image. It is the Legend position menu seen from the key's side, so the key on the figure and the downloaded key are always the same legend. **Download all figures** and the batch export carry the key too.
- **Every other figure tab** (Analysis, Curve fitting, Compose, Compare; v2.28.3) has the same three things next to its *Download legend key*: a **Place the key on the figure** switch and a **legend text starter** for that figure. Download all figures and the batch export write each figure's own key (`legend_key_<figure>.svg`). Figures that name their samples on an axis or above their panels (metric summary, AUC, time to threshold, per-time comparison, MOI dose-response, replicate small multiples) keep the key off the figure until the switch is ticked; with *Inside: the emptiest corner* the key then goes to a corner free of the figure's marks, or beside the panel when none is free (v2.48.0).
- **Download legend key** (every figure tab) writes the figure's own legend as a separate image in the Export format: each sample's colour, marker, fill and line type next to its display name, in the figure's font. Place it beside a panel or use it to write the legend; the **Figure Legend Text** names the same colours and markers in words ("MG1655 (black, filled circles)"). The figure bundle contains it as `legend_key.svg` / `legend_key.pdf`, and batch export has a *Legend key* output.
- **Slopes** (v2.46.0). *Statistics > Slopes* gives each sample's whole-curve slope (a straight line through each replicate's readings in a time window, with SE and R²) and the slope at each time point (centred difference, from the reading before, or the rolling regression of the dOD/dt figure), as mean, SD, SEM and 95 % CI over the replicates. The scale follows the y-axis (log10 on a log axis) or is set to linear, ln (specific rate) or log10. Each table has Copy table and a CSV download; all four are in the statistics archive. Definitions: `STATISTICS_REFERENCE.md` §7b.
- **Slopes compared with the control** (v2.47.0). In the same section, each sample's whole-curve slope inside your time window is compared with the control: difference with 95 % CI, change in steepness in %, Holm-adjusted p and the result in words (*falls faster*). The control and the test are those of *Treatment comparison*. The window does not cut the curve on the figure.
- **Slope fit figure** (v2.48.0). *Analysis figures > Slope fit* draws those lines on the curves, on the slope's scale; readings outside the window are faded and the legend text gives each slope.
- **How fast a sample lyses** (v2.48.0). Three metrics measure the fall itself, whatever the length of the tail after it: *Lysis rate, 10–90 % of the drop*, *Lysis duration, 10–90 %* and *Lysis rate constant* (ln 9 / duration; independent of the culture's density). They are in the metric tables, the metric summary figure and the Treatment comparison. The older *Lysis rate* (peak to lowest reading) depends on how long the run was.
- **Analysis figures layout** (v2.48.0). The figure is above its options and stays in view while you change them. *Statistics* has a *Find a section* box.
- **Copy data** (v2.45.0). *Data > View & edit > Copy data* copies the whole table as it is now; **Copy data** in a figure's Quick save bar copies the numbers that figure draws (means and error bars of the lysis curve; replicate areas and means of the AUC figure; the table behind any other figure); **Copy table** above any table copies it as shown. All are tab-separated text, so they paste into Excel, Prism or Sheets as columns.
- **AUC and metric figures in the main figure's panels** (v2.45.0). With the lysis curve split into panels, *Draw the main figure's panels* draws the AUC figure (and a metric summary of one metric) as the same panels, with one shared value axis. Quick save then offers the whole figure, one panel or every panel, each with its key and legend text. Sample names are laid out from their measured widths (wrapped or turned 45°, never staggered; the area stays on the y-axis), and the AUC axis starts at 0; *This figure's own settings* edits titles, ranges, tick steps and text sizes. The metric summary writes each metric's name on its value axis (a real y-axis title when there is one metric); untick *Metric name on its value axis* to put it above the panel.
- **Copy figure** (beside every figure's download button; **Copy key** for the legend key) puts the current preview on the clipboard as a PNG, ready to paste into a slide or document; Cmd/Ctrl+C while hovering a preview does the same. It is a screen-resolution copy: use **Download Image** for print.
- **Right-click the main figure** and choose the browser's **Copy Image** (or Save Image As): since v2.24.0 that copies the figure as a PNG too. **Drag the legend** on the figure to move it: it moves with the pointer, stays inside the frame and lands where you drop it; dropped outside the panel it goes above, below or beside it (the figure grows on that side, the panel keeps its size). The preview is drawn at one scale on every tab, whatever the legend position. A legend too long for its side wraps onto more rows or columns.
- **Floating labels** (v2.25.0): Legend position **Floating labels (drag each name)** replaces the legend box with the sample names themselves, each in its colour; drag each one where you want it. **Extra labels on the figure** (Axis Settings > Figure Layout) adds free labels, one per line (`*mltG*` gives an italic gene name), dragged the same way. Places are saved with Save Settings; **Put the labels back** returns them to the default column. **Each name with its line and marker** (v2.37.0) draws each name with its legend line and marker, so the legend can be placed one entry at a time. With the figure split into panels and a legend in each (v2.38.0), every panel's names are dragged within that panel, each panel keeping its own places. **Legend background: Transparent** (Figure Layout) lets the figure show through any legend, and the downloaded legend key has no white behind it.
- **Download all figures (.zip)** writes an SVG and a PNG of every figure that can be drawn for the current data, plus the composed figure, legend and methods. Figures that cannot be drawn are listed with reasons in `SKIPPED.txt`.

## 8. Reproducibility checklist

- [ ] Click **Save project** and keep the `.kcproj` with the figure: it holds the data and everything you did, and opens in the file picker with nothing else to upload (v2.27.0). Type a name in **Project file name** first to choose the file's name (blank = the data's name and the date); a project saved under its own name opens with that name in the box, so saving again keeps it (v2.35.0).
- [ ] Click **Save Settings** and keep the `.json` with the figure (**Settings file name** names it; blank = `plot_settings_` and the date). **Load Settings File** restores the style later.
- [ ] Keep the original CSV, the settings file and the report together.
- [ ] For submission, download the figure bundle and keep its `README.txt`.
- [ ] Check the report's provenance: blank value, filters, per-sample windows, lysis threshold, reference and error settings.
- [ ] Explain any QC flag in the methods (for example CEILING), or fix the data.
- [ ] Draft the methods text after the final settings, then edit it.
- [ ] Regenerate the report and figures after any change, since outputs reflect the current plot.
- [ ] Record the R and package versions from the HTML report.

## Where to look next

- [Illustrated tutorial](TUTORIAL.md): the whole app step by step, with screenshots.
- [README](../README.md): installation, quick start and the full control list.
- [How to label a figure](LABELLING_HOWTO.md): a tutorial on sample names, axis titles, legends, end labels, panel letters, marker labels, significance marks and the legend text.
- [Figure standards](FIGURE_STANDARDS.md): journal widths, sources and the Inkscape loop.
- [Metrics reference](METRICS_REFERENCE.md): formulas and detection rules for each curve metric.
- [Fits and extraction](FITS_AND_EXTRACTION.md): growth-model fits, time-to-OD and all-metrics statistics.
- [Phases and bootstrap](PHASES_AND_BOOTSTRAP.md): curve phases, bootstrap intervals and separation from the reference.
- [Ported from the Lysis Curve App](PORTED_FROM_LYSIS_CURVE_APP.md): engine and CSV-reader changes.
- [Changelog](../CHANGELOG.md): v2.10.0 to v2.20.0.
- [Gallery](gallery/gallery.png): every figure from the demo data.
