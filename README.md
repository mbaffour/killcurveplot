# Lysis Curve OD Visualization App — User Guide

**Edit figure text** — Choose **Edit text** beside Quick save on the main or analysis figure. Edit titles, axes, legend titles and available panel labels together. Sample names are shared across figures. Select characters and use x₂, x², Italic or Bold, also available when clicking a label on the figure. The editor shows formatting marks. Choose Revert for one field, Cancel for all drafts, or Apply changes (Cmd/Ctrl+Enter). Clear an analysis override to restore automatic text.

**Transparent legends** — New figures start with a clear legend. For a project saved with a white background, click Transparent legend in Quick save. Restore white in Figure Layout. Turn on Edit labels on the figure to drag a sample key. Use PNG or SVG for a separate transparent key. JPEG uses a white background.

**Formatting in v2.43** — Open Analysis figures → This figure’s own settings. Choose Open for left and bottom axes, adjust grid lines, ticks and type sizes, or use Match main plot box in fixed mode. Matching copies the current size once. Check the complete page width after adding labels and keys.

**Figure review in v2.42** — [Journal layouts, AUC, legends and checks by figure type](docs/figure-review-2.42.md).

**Quick save in v2.41** — [Copy a figure or one panel, save the matching legend, check statistics and edit SVG text in Inkscape](docs/CANVAS_EXPORT.md).

> **Docs:** [How to label a figure (tutorial)](docs/LABELLING_HOWTO.md) · [Metrics reference (formulas + sources)](docs/METRICS_REFERENCE.md) · [Changelog](CHANGELOG.md) · [Audit (2026-09)](AUDIT-2026-09.md) · Tests: `Rscript tests/test_v28.R` (101 checks), `Rscript tests/test_metrics_parity.R` (reference-free checks always run; reference-comparison checks need a compatible sibling clone of [lysis-curve-app](https://github.com/mbaffour/lysis-curve-app) — see [docs/METRICS_REFERENCE.md](docs/METRICS_REFERENCE.md#tests))
>
> **Looking for the full analysis platform** (Analysis tab, 30+ metrics, statistics, heatmaps, curve fitting, virulence metrics)? That's the companion app: [mbaffour/lysis-curve-app](https://github.com/mbaffour/lysis-curve-app). This repo is the lightweight plotter.

> **New to the app?** The [illustrated tutorial](docs/TUTORIAL.md) walks through every feature with screenshots (also in the app's Help tab).
>
> **Pick up where you left off:** **Save project** (Save / Load Settings, or the link under the file picker) keeps the data and everything you did with it in one `.kcproj` file; open it in the file picker and you are back where you were, without uploading the data again.

## Quick start — double-click to run (no command line)

If you have [R](https://cran.r-project.org/) installed, you don't need the terminal:

| OS | Double-click |
|----|--------------|
| **macOS** | **`Lysis Curve Plotter.app`** (the app with the curve icon): opens in your browser, no Terminal window |
| **Windows** | `Run Lysis Curve Plotter.bat` |
| **macOS** (with a Terminal window) | `Run Lysis Curve Plotter.command` |
| **Linux** | `./run.sh` |

**Lysis Curve Plotter.app** (v2.27.1): click it and the app opens in your default browser. Click it again while it runs
and the same page opens again (it always uses http://127.0.0.1:8765). It stops by itself about 15 seconds after you close
the last browser tab showing it. Drag it to the Dock to keep it one click away; after it has been opened once from this
folder, a copy in Applications works too. If macOS says it is from an unidentified developer (a copy downloaded as a
zip), right-click it and choose **Open** once. The log is `~/Library/Logs/LysisCurvePlotter.log`.

The **first run** installs the required R packages (a few minutes); after that the app opens in your web browser instantly. You can also run it directly with `Rscript run_app.R`.

## What This App Does

This is an interactive tool for visualizing Optical Density (OD) time-series data. You upload a CSV file containing your experimental measurements, and the app generates publication-quality plots with full control over colors, shapes, error bars, axis scales, labels, and more.

You can export your plots as PDF, PNG, JPEG, SVG, TIFF, PowerPoint, or animated GIF — and (new in v2.8) export the underlying summary statistics and curve metrics as CSV, or generate a complete single-file **HTML or PDF analysis report** containing the figure, statistics tables, metric definitions, data provenance, and session info.

Not sure where to start? Pick a scenario next to **"Load Demo Data"** under the file picker to explore the app with a built-in example dataset (every scenario has 3 replicates per sample). There are five:

| Scenario | What it shows |
|---|---|
| Lysis curve (3 samples) | Uninfected, Phage MOI 10 and Phage MOI 0.1: the basic growth-and-lysis curve (default) |
| MOI series (dose-response) | Uninfected plus MOI 0.01 to 100, with lysis onset and rate depending on MOI: the dose-response figure |
| Resistant regrowth | MOI 1 lyses and stays down; "+ resistant" lyses then regrows to about 60% of the control: lysis followed by regrowth |
| Time in hours | The lysis curve on a 0 to 8 h axis: the "Time (hours)" label and time-unit handling |
| Two phages x two MOIs | Phages A and B at MOI 1 and 10; B lyses later and less completely: comparing phages |

Loading a scenario also sets the x-axis label and the reference sample (the uninfected/control sample).

---

## Step 1: Install R and RStudio

You need two free programs. Install them in this order.

### Install R (the language)

1. Go to **https://cloud.r-project.org**
2. Click the link for your operating system:
   - **Windows**: Click "Download R for Windows" → "base" → "Download R-4.x.x for Windows". Run the installer and accept all defaults.
   - **Mac**: Click "Download R for macOS". Choose the `.pkg` file that matches your Mac (Apple Silicon or Intel). Open the file and follow the prompts.
3. You do not need to open R directly — RStudio will use it behind the scenes.

### Install RStudio (the interface)

1. Go to **https://posit.co/download/rstudio-desktop/**
2. Click the big "Download RStudio" button. It should auto-detect your operating system.
3. Run the installer and accept all defaults.
4. Open **RStudio** (not R). You should see a window with several panels.

---

## Step 2: Install Required Packages

Packages are add-ons that the app depends on. You only need to do this once.

1. Open **RStudio**.
2. In the bottom-left panel (called the **Console**), you'll see a blinking cursor next to a `>` symbol.
3. Copy and paste the following command into the Console, then press **Enter**:

```r
install.packages(c(
  "shiny", "tidyverse", "ggpubr", "scales",
  "ggrepel", "ggprism", "svglite", "jsonlite",
  "officer", "rvg", "gifski", "base64enc", "gridExtra", "ragg", "patchwork", "DT"
))
```

4. Wait for the installation to finish. This may take several minutes. You'll see lots of text scrolling by — that's normal. When it's done, you'll see the `>` cursor again.

If you see any errors mentioning a specific package, try installing that package individually:

```r
install.packages("package_name_here")
```

**Note:** The `officer`, `rvg`, `gifski`, `base64enc`, `gridExtra`, `ragg` and `DT` packages are optional. Without them, the PowerPoint, GIF, HTML-report and PDF-report buttons (respectively) will be disabled, PNG/TIFF exports fall back to R's built-in devices, and the Statistics tab shows a plain table instead of a searchable one; everything else works fine.

---

## Step 3: Run the App

1. In RStudio, go to **File → Open File** and navigate to the `Lysis_Curve_App_v28.R` file.
2. The file will open in the top-left editor panel.
3. Click the **"Run App"** button at the top-right of the editor panel. It has a green play icon and the text "Run App".
   - If you don't see "Run App", make sure the `.R` file is the active tab in the editor.
4. A new window will pop up with the app. If it opens in a small RStudio window, click **"Open in Browser"** at the top for a better experience.

**To stop the app**, click the red stop-sign icon in the RStudio Console, or press **Esc** in the Console.

---

## Step 4: Prepare Your Data

The app accepts **CSV files** (`.csv`). Your data should be structured in one of two formats.

### Wide Format (most common)

Each column is a different sample, and each row is a time point. The first column should be time.

| Time | Sample_A | Sample_B | Sample_C |
|------|----------|----------|----------|
| 0    | 0.05     | 0.06     | 0.04     |
| 30   | 0.12     | 0.15     | 0.10     |
| 60   | 0.35     | 0.40     | 0.28     |
| 90   | 0.70     | 0.82     | 0.61     |

If you have replicates, give them the same column name. The app will automatically calculate the mean and standard deviation.

> **Accuracy note (fixed in v2.8):** versions up to v2.7 silently used only the *first* column of each repeated name, so means were based on a single replicate and error bars disappeared. v2.8 pools all replicate columns correctly. After loading a file, check the green **data summary box** under the file picker — it shows exactly how many replicate columns were detected per sample, so you can confirm the app read your data the way you intended.

| Time | WT | WT | WT | Mutant | Mutant | Mutant |
|------|----|----|----|--------|--------|--------|
| 0    |0.05|0.06|0.04| 0.05   | 0.04   | 0.06   |
| 30   |0.12|0.15|0.10| 0.08   | 0.09   | 0.07   |

### Long Format

Three columns: time, a grouping column (e.g., "Sample" or "Condition"), and a value column.

| Time | Sample  | OD    |
|------|---------|-------|
| 0    | WT      | 0.05  |
| 0    | WT      | 0.06  |
| 0    | Mutant  | 0.04  |
| 30   | WT      | 0.12  |
| 30   | Mutant  | 0.08  |

The app auto-detects which format you're using.

### Blank / media OD

The app **assumes your data is already blank-subtracted** — it has no media-blank
handling of its own beyond the optional **"Subtract blank/media OD"** field in the
sidebar (0 = off, the default). If your CSV still has a constant media/blank OD baked
into every reading, enter that value there: it's subtracted from every reading before
plotting, statistics, and curve metrics, and the value used is recorded in the report
provenance. A small negative OD after subtraction is expected and handled correctly —
see the μmax note in [Stats & Reports](#stats--reports-new-in-v28) below.

### Decimal-comma / semicolon CSV exports

Some plate-reader software exports European-locale CSVs (`;`-separated, `,` as the
decimal mark, e.g. `1,5E+08`). Use the **"CSV format"** selector next to the file
picker — Auto-detect (the default, sniffed from the header line), US/UK, or European.

---

## Using the App

### Navigating the app (new in v2.21)

The **figure stays in view** while you scroll the settings: the figure column (size bar, tabs and the figure) is pinned to the top of the window, so you change a setting and see the effect without scrolling back up (untick **Keep the figure in view while I scroll the settings** at the top of the sidebar to get the old, scrolling layout; on a narrow window the columns stack and nothing is pinned). While the column is pinned the auto-fit preview also fits the window height, so the figure and the strip below it are in view together. The sidebar is an **accordion**: opening a section closes the other one, so only one is ever open; the **Jump to a section...** menu above them opens any section and scrolls it to the top (it takes keyboard focus too), and **Collapse all** closes them. Under the figure, the **Quick edit** strip has one row per loaded sample: a colour swatch and picker, the **name** shown in figures and tables, and a **show** box that adds or removes the sample from the figure; below the rows are the **X-axis label**, **Y-axis label** and **Legend position** (moved here from the sidebar, same settings). **Drag the legend** (v2.23.4): hover the legend on the figure and drag it; it becomes *Inside: custom* with the **Legend x / y** boxes holding the spot (dropped outside the panel it snaps to the nearest side). The **Legend text** tab (new in v2.23.3), beside *Lysis curve*, holds the legend draft with a **Copy text** button, a *Samples as drawn* table (colour, marker and line type of each sample in words) and the legend key (preview, **Download legend key**, **Copy key**). *Hide quick edit* collapses the strip.

**Edit on the figure (v2.22).** The preview of the main figure is the export SVG drawn inline, so you can **click a legend entry** to rename it, recolour it or hide it, and **click the x-axis title, the y-axis title, the title or the subtitle** to edit the text; Apply writes into the quick-edit strip and the sidebar boxes, so everything stays in step. Untick **Edit labels on the figure** (in the strip) for the PNG preview of earlier versions. The exported files are the same either way.

**Renaming a sample** (the name box in the strip) changes the name everywhere the sample is shown: the legends and labels of every figure, the tables of the Statistics tab and the Dashboard, the curve-metrics, per-replicate-metrics, statistics, extraction, phases, bootstrap and fit tables and their CSV downloads, the reports, the Figure Legend Text and the drafted methods text. The CSV files keep the file's own column name in a `sample_raw` column next to the display `sample` column (and `versus_raw` where a table has a `versus` column), the reports list the mapping "raw column name → display name" in the data provenance, and Save Settings stores the name per sample (the existing `legend_label` entry). The column name stays the key: Select Samples, the reference sample and the MOI override box use it (a sample whose column name carries no MOI but whose display name does, for example "Phage MOI 10", counts as that MOI). The raw source-data CSV in the figure bundle keeps the file's own names. A colour picked in the strip is the sample's colour; picking another colour for that sample in Variable Styling replaces it, and the strip's swatch follows the sidebar.

### Loading Data

Click **"Browse..."** next to "Choose CSV or Excel file" and select your file. The plot will appear automatically on the right side.
CSV / TSV / TXT and `.xlsx` / `.xls` (with a sheet selector) are accepted, and the **Data** tab has an *Enter data* box for text
pasted from Excel. The reader copes with UTF-8 / UTF-16 / Latin-1 encodings, plate-reader preambles, quoted thousands and
decimal commas, AM/PM and clock times, stacked replicate blocks and repeated header rows (v2.23). A file the app cannot use is
refused with one sentence that ends "The file was not loaded." and the previous data stay in place.

### Selecting Samples

Under **Variable Styling → Sample Selection**, use the dropdown to check or uncheck which samples appear on the plot, or untick **show** in the Quick edit strip under the figure.

### Adjusting the Plot

All settings are in the left sidebar, organized into collapsible sections. Click on any section header to expand it.

**Axis Settings** — Change between linear, logarithmic, square root, or reverse axis scales. Customize tick marks, fonts, and gridlines (the axis labels and the legend position are in the Quick edit strip under the figure). The default Y-axis is logarithmic (common for OD data). *Readings below the axis floor* (new in v2.17) decides what happens to a post-lysis reading that falls below the log-axis minimum: **Clip to the floor** (the default) draws it on the floor so the curve and its points stay visible, **Drop (legacy)** deletes it as earlier versions did (the Legacy look keeps this).

**Time Point Filtering** — Restrict the displayed time range or exclude specific time points (e.g., removing an outlier at time 0). New in v2.18: under the global filter, a **per-sample time window** table gives every selected sample its own *from* and *to* time (blank = no limit), for example to cut a sample at the point where it crashes or to drop a late contaminated reading of one well type. The windows are applied after the global filter (and also when it is off) to the figures, statistics, metrics and exports; they are saved with the settings and listed in the report provenance, the figure legend text and the methods text.

**Region Highlighting** — Add colored rectangular regions to highlight specific areas of the plot (e.g., a growth phase).

**Time Point Markers** — Add vertical lines at specific time points (e.g., when a treatment was added). New in v2.17: a horizontal **threshold line** at an OD value (for example the lysis threshold), with an optional label at the right end in the axis-text size, a colour and a line type; off by default.

**Color Palettes** — Choose from preset palettes (Viridis, Colorblind-friendly, Publication, etc.) or use custom colors per sample. For MOI series, the two dose-gradient palettes (v2.17), **Blues (dose gradient)** and **Blue to red (dose gradient)**, make the first sample (usually the uninfected control) black and run the other samples from low to high dose.

**Colour scheme for a paper (v2.29.0)** — Keep one set of colours across every experiment of a paper. In the Quick edit strip, click a sample's colour square to pick from the scheme's colours, then **Save colours to scheme**. The scheme remembers each sample's colour, marker, line and display name by sample name; it is applied by itself to the next file you load, and samples it has not seen take its next free colours. Saving again adds the new samples. A scheme can be downloaded and loaded as a file, and a project file (`.kcproj`) carries its scheme with it. See the tutorial, section 4.

**Line & Point Settings** — Control line thickness and point appearance. Toggle points on/off and adjust their size.

**Label Options** — Add labels at the end of each line to identify samples without needing the legend.

### How to label a figure

Every label on a figure has one place to set it; the tutorial [docs/LABELLING_HOWTO.md](docs/LABELLING_HOWTO.md) walks through all of them on the demo data. In short:

- **Sample names** (legend entries, tables, reports): the **name** box in the Quick edit strip, or click the legend entry on the figure. Name MOI samples `Phage MOI 10` so the dose-response can read the MOI.
- **Axis titles**: **X-axis label** and **Y-axis label** in the strip, or click the axis title. The unit word in the x label (`min`, `h`) sets the time unit of every metric label; `A550` and `OD600` are typeset as subscripts.
- **Legend**: **Legend position** in the strip (inside corners, automatic corner, outside, or **None** with **Show End-of-Line Labels** under *Label Options*).
- **Panel letters**: **Panel label** under *Figure Layout* or in the *Journal Figure Preset*; the Analysis figures tab and the Compose figure tab have their own.
- **Events and thresholds**: a labelled marker under *Time Point Markers*, and the threshold line's **Label**.
- **Significance marks and the caption**: stars on the metric summary vs the reference sample, and the drafted **Figure Legend Text** for everything that belongs under the figure rather than on it.

**Error Bars / Shadow** — Display variability as error bars (T-shaped or lines) or as a shaded ribbon around each line. Choose between SD, SEM, or 95% CI. If you only have one replicate per sample per time point, error bars will simply not appear (there's no variability to show). A bar shorter than its marker gets caps that reach past the marker, so tight replicates still show a bar (v2.28.1; *Show bars shorter than the marker*).

**Variable Styling** — Fine-tune each sample individually: set its color (from presets, HEX code, or RGB sliders), point shape (circle, square, triangle up or down, diamond, cross, X, plus, star) with one **Filled** box (off = open marker; an open marker is hollow in every figure, error display and legend key, v2.23.9), line type (solid, dashed, dotted, etc.); the sample's name is edited in the Quick edit strip under the figure. New in v2.18: a free-text **Group** per sample (for example the phage, host or medium). Tick **One panel per group (main figure)** and the lysis curve is split into one panel per group with shared axes and the group name above each panel (needs two or more different groups; samples without a group go to "Other"); with *fixed panel size* the panel area you set is divided among the panels. In **Compose figure**, the panel **Lysis curve, one panel per group** adds one separate single-group figure per group, lettered a, b, c in group order. Groups are saved with the settings.

### Saving and Loading Settings

Under **Save / Load Settings**, you can:

- **Save Settings** — Downloads a `.json` file containing all your visual settings (colors, shapes, line types, axis options, etc.). Does not save your data.
- **Load Settings** — Upload a previously saved `.json` file to restore your settings. If the sample names in the settings file match your current data, their colors/shapes/linetypes are applied automatically.
- **Clear & Reset** — Restores every visual setting and every sample's styling to the defaults, after asking (your data, sample selection and time filter are kept). Works whether or not a settings file was loaded.
- **Undo** — Clear & Reset, Load Settings, a colour palette or scheme, the journal preset and the one-click looks can each be taken back: the notice that says what was applied has an **Undo** link, and an **Undo** button stays under Clear & Reset. The last ten changes are kept for the session and are undone one at a time.

This is useful when you want to apply the same visual style to different datasets.

---

## Journal-ready figures (new in v2.10)

The app now **starts in the journal standard**: ASM single column
(84 mm wide, a 65 x 65 mm panel; Nature 89 mm before v2.33.0), Arial 9 / 8 pt (v2.33.0; 7 / 6 pt before), 0.75 / 0.5 pt lines, SVG, the "True export size"
preview (zoomed to fit the window) and no panel letter (set one under *Panel label* if you want it). A bar above the tabs
always shows what will be exported and warns when the settings are not
journal-standard. Sample colours come from the Okabe-Ito palette (the
Colorblind-friendly palette) unless you set a colour per sample. You only need
the preset below to change the journal or the width; **Legacy look (v2.9
defaults)** in the same section restores the old 10 x 8 in, 20 pt, PDF start,
and **Clear & Reset** returns to the journal standard.

### Subscript axis labels

The y-axis label is free text, and a wavelength in it is typeset as a subscript:
"A550" becomes A₅₅₀ and "OD600" becomes OD₆₀₀, also inside a longer label ("A550
relative to Uninfected", "log10 A550"). It applies to the main figure and to the
y labels of the analysis figures, the heatmap key and the dose-response axis.
Untick **Typeset wavelength as subscript** (Labels & Formatting) to keep plain
text; the **Legacy look** does. Metric facet titles, the Figure Legend Text and
the report captions always stay plain text, and a converted label is drawn in
plain face whatever *Italic axis labels* says.

### Square panels

The plotting panel now has a fixed size, 65 x 65 mm by default
(`panel_size_mode = "fixed"`, `panel_width_mm`, `panel_height_mm`,
`panel_square`). The figure's outer size is computed from that panel plus the
axes and the legend, so curve figures keep the same shape and size whatever the
journal width, and every panel in a composed figure matches. With the legend
inside the panel (the default, in the emptiest corner) the figure is about
75 mm wide; an outside legend adds 20-28 mm.

| Panel | Figure width, legend inside | Figure width, legend outside | Fits |
|---|---|---|---|
| 65 × 65 mm | ≈ 75 mm | ≈ 95 mm | single column; two across a 183 mm double column with inside legends |
| 60 × 60 mm | ≈ 70 mm | ≈ 90 mm | two across with inside legends; an outside legend is just over a single column |
| 55 × 55 mm | ≈ 65 mm | ≈ 85 mm | two across even with outside legends; three across does not fit |

The height per figure row is the panel height plus about 8 mm. The size bar
above the tabs shows the panel and figure sizes and a "fits" note, which says
which layouts (single column, two across, three across) the current figure
satisfies for the chosen journal family. **Legacy look** restores the old
behaviour, where the panel fills the export size (`panel_size_mode = "fit"`).

Make the figure at its final printed size and never rescale it afterwards.
Image downloads have stable, sized names without a timestamp
(`lysis_curve_a_89x65mm.svg`, `metric_summary_b_89x65mm.svg`,
`figure_composed_183x120mm.svg`). Expand **Journal Figure Preset**:

1. Pick the **Journal** family and the **Width** (single column, 1.5 columns,
   double column, or *half of a double column* for one panel of a two-panel
   figure). Nature is 89 / 120 / 183 mm; Cell Press 85 / 114 / 174; ASM 84 /
   175; PLOS 132; Science 55 / 120 / 183; or type a custom width in mm.
2. Set the **Height** (65 mm is a good single-column default; Nature's
   maximum is 170 mm) and, for multi-panel figures, the **Panel label**
   (`a`, `b`, ...).
3. Click **Apply journal preset**. The figure becomes Arial with 9 pt axis
   titles, 8 pt tick/legend text, size-2 markers and a 10 pt bold panel label (v2.33.0; Nature asks for
   5-7 pt, so for Nature set 7 / 6 pt under Labels & Formatting); 0.75 pt data
   lines and 0.5 pt axes/error bars; the Okabe-Ito colour-blind-safe palette;
   the legend inside the panel; trimmed log labels (0.1, not 0.10); export in
   mm as **SVG**. The preview switches to **True export size** so what you see
   is what Inkscape will open (use the zoom slider).
4. Adjust anything you like (every preset value is an ordinary control; the
   **Figure Layout** block in Axis Settings has the legend position, line
   widths in pt, tick length in mm and the panel label), then **Download
   Image**. The legend position **Inside: emptiest corner (auto)**, which the
   preset selects, puts the key in the corner of the panel with the fewest
   plotted points and moves it outside (right) when there are more than four
   entries or when even the emptiest corner still overlaps data. **Save Settings** keeps the result as a reusable style.
5. Copy the **Figure Legend Text** into the manuscript: it already states the
   measure, the curves, *n*, the error statistic, and the MOI / host / phage /
   medium you entered in the Experiment Notebook.

Then in **Inkscape**: open the SVG (Document Properties shows the width in
mm), edit text directly (it is real Arial text, not outlines), assemble panels
at native size, and *Save a Copy* as Plain SVG or PDF for submission.
The reasoning, the sources for each number and the full Inkscape loop are in
[docs/FIGURE_STANDARDS.md](docs/FIGURE_STANDARDS.md).

**Safety limits.** Raster images (previews, PNG/TIFF/JPEG, report figures, GIF
frames) are limited to 40 megapixels: if the size and DPI ask for more, the DPI
is reduced and a notification says so. Export sizes are limited to 60 in
(1524 mm) per side, zoom to 0.5-4x and absurd tick settings fall back to default
ticks. If a render still fails, the figure area shows the error (with a hint for
memory errors) and downloads report it instead of failing silently.

### Compose a figure in the app

The **Compose figure** tab (after Dashboard) assembles the finished multi-panel
figure for you, which replaces the Inkscape assembly step for standard layouts.
Tick the panels (the main lysis curve plus any analysis figures; they are laid
out in the order listed), choose 1 or 2 columns, the width (the double or
single column of the journal selected under *Journal Figure Preset*, or a
custom width in mm), the height of each panel row and the panel-label size and
case. The composer adds a, b, c letters (composing a multi-panel figure is an
explicit request); untick **Add panel letters** to leave them off. The tab shows the resulting size in mm (and warns when the height is more
than the journal allows), previews it at true size, and **Download composed
figure** writes it in the chosen export format (SVG for Inkscape, TIFF with
LZW, ...). Panels are rendered at their native size, so axis and legend text
stay 6-8 pt; apply the journal preset first. A panel whose figure is not
available for the current selection (for example the dose-response with one
MOI level) is left out and listed. With *Include analysis figures and
statistics* on, the HTML and PDF reports end with the composed figure. The
gallery script (`tools/render_gallery.R`) uses the same layout function, so its
output and the app's agree. Needs the `patchwork` package.

---

## Exporting Your Plot

Expand the **Plot Dimensions & Export** section.

### Image Export

1. **On-screen preview**: *True export size* (the default: the figure at its
   physical export size, rendered through the same pipeline as the download,
   zoomed to fit the window; untick the fit box for a fixed 0.5-4x zoom) or
   *Screen canvas* (a pixel width; the height keeps the figure's proportions).
2. Set the export **width and height** in inches or mm and, for raster
   formats, the **DPI**. A note shows the size in both units.
3. Choose a format: **SVG** (Inkscape-ready: real text, no `textLength`
   distortion when you edit labels), **PDF** (fonts embedded, as journals
   require), **TIFF** (LZW, 600 dpi for line art), **PNG** or **JPEG**.
4. Click **"Download Image"**.

**Figure bundle (new in v2.17).** **"Download figure bundle (.zip)"** (`figure_bundle_<W>x<H>mm.zip`) packs everything a figure submission needs: the main figure as SVG and PDF at the current size, the composed figure as SVG (when two or more panels are selected in the composer), `settings.json` (the same document as Save Settings), `source_data_tidy.csv` (time, sample, replicate, value), `summary_statistics.csv`, `curve_metrics.csv`, `figure_legend.txt`, `methods.txt` (when the Statistics tab's methods box has text) and a `README.txt` with the app version, date, data source, figure size and fonts. If neither the `zip` package nor a `zip` program is available it is written as a `.tar` instead.

**Legend key (new in v2.23.1).** Every figure has a **Download legend key** button that writes the figure's own legend as a separate image, in the Export format: each plotted sample with its exact colour, marker, fill and line type next to its display name, in the figure's font, on white. It is on the Lysis curve tab (in the Figure Legend Text section, with a small preview under the text), on the Analysis figures tab under **Download figure**, and next to the figure downloads of Curve fitting, Compose and Compare (`legend_key_<figure>.<ext>`). The figure bundle also contains `legend_key.svg` and `legend_key.pdf`, and batch export has a *Legend key* output. The Figure Legend Text now names each curve with its colour and marker ("Curves: MG1655 (black, filled circles); ..."), so the legend you write and the key you place agree.

**Copy figure (new in v2.23.2).** Every figure has a **Copy figure** button beside its download button (**Copy key** for the legend key preview) that puts the current preview on the clipboard as a PNG, and Cmd/Ctrl+C over a preview does the same. The clipboard holds a screen-resolution image; use **Download Image** for print.

**Right-click copy, legend drag, one preview scale (v2.24.0).** A right-click on the main figure offers the browser's own Copy Image and Save Image As. The legend is dragged as a live copy of itself and lands where it is dropped; outside the panel it snaps to that side and the figure grows there. The preview scale is the same on every tab and for every legend position. A legend title no longer doubles the key, a legend too long for its side wraps, and JPEG exports record their resolution, so every format opens at the same physical size.

**Floating labels (v2.25.0).** Choose **Floating labels (drag each name)** as the legend position and every sample name becomes its own label in the sample's colour: drag each one onto the figure, next to its curve. Under Label Options, **Extra labels on the figure** takes one label per line (a gene name as `*mltG*` for italics) and each is dragged the same way, with any legend position. The places are saved with Save Settings and appear in every export.

**Paper style (shared with CFU Plot Studio, lysis-curve-app, plaque-toolkit; new in v2.23.4).** If a `paper_style.json` from CFU Plot Studio sits beside the app (or at the path in the environment variable `CFU_PAPER_STYLE`), the app reads it at start and on **Reload paper style** (Save / Load Settings): the font family, title size and font size go to the font boxes, and each sample named in its `sample_palette` gets that colour. A colour you pick yourself (quick-edit strip or Variable Styling) always wins; the legend key and the legend text follow. Nothing else in the file is used, a missing or unreadable file changes nothing, and the app never writes it. A colour map (CSV: `Sample`, `Hex`, `Colour_Name`) can also be loaded from Save / Load Settings and downloaded from the Legend text tab; a loaded map beats the paper style for the same name, and a colour picked by hand still wins (v2.23.8).

**Download all figures (new in v2.18).** **"Download all figures (.zip)"** (`all_figures_<W>x<H>mm.zip`) writes one SVG and one PNG of the main figure, of every analysis figure that can be drawn for the current data and of the composed figure, each at the size it has in the app and under the same sized file names as the single downloads, plus `figure_legend.txt` and `methods.txt` (the Statistics tab's text, or the drafted paragraph when that box is empty). A figure that is not available (for example the normalized OD without a reference sample) is not written; `SKIPPED.txt` in the archive lists it with the reason.

Recommended settings: use the **Journal Figure Preset** above (column width
in mm, SVG) and finish in Inkscape. For a quick slide figure, PNG at 300 dpi
and the pixel canvas are fine.

### PowerPoint Export

Click **"Download PowerPoint (.pptx)"**. This creates a slide deck where each slide adds one more sample to the plot (a "cumulative build"), which is great for presentations where you want to walk through each sample one at a time. The final slide shows all samples together. After it comes a slide with the **legend key** (every sample with its colour, marker and line as drawn) and the **legend text** as an editable text box, so the deck names the samples even when the figure's own legend is off.

### Animated GIF Export

Set the frames per second and GIF dimensions, then click **"Download Animated GIF"**. Like the PowerPoint, each frame adds one more sample. The GIF loops automatically.

---

## Analysis figures and dashboard (new in v2.11)

The main panel has three tabs. **Lysis curve** is the figure described above.

**Analysis figures** draws the companion panels a lysis-curve paper usually
needs, in exactly the same style (fonts, line weights, legend, colours, export
size and journal preset) as the main figure, so they assemble in Inkscape
without rescaling. Pick a figure, set its panel label (empty by default; the file name then uses the figure type) and use
**Download figure**:

- **Metric summary** — one facet per chosen metric (lysis onset, OD drop,
  μmax, AUC, infection strength, ...); open circles are individual replicates,
  the bar is the mean, whiskers ± SD. With a reference sample set (Stats &
  Reports) and *Mark significance* ticked, Holm-adjusted stars appear above
  each sample. **Whiskers** (v2.20) can instead be the *Bootstrap 95 % CI of the
  mean-curve metric*: the bar is then the metric of the mean curve and the whiskers
  the percentile interval from the Statistics tab's *Bootstrap intervals* (run it
  first; a metric it does not hold keeps the replicate spread, with a notice).
- **Specific growth rate vs time** — μ(t) = d ln(OD)/dt per replicate by the
  same rolling regression as μmax, shown as mean ± SD band. Lysis is a
  negative rate, so onset and lysis rate are visible rather than inferred.
- **Normalized OD vs time** — each mean curve divided by the uninfected
  reference at every time point (the infection-strength metric drawn out), or
  by its own t = 0 value.
- **Replicate overlay** — every replicate curve (thin) with the mean (bold):
  the variance the error bars summarise, which reviewers ask to see at n = 3.
- **MOI dose-response** — a metric against log10 MOI, with replicates and
  mean ± SD. MOI is read from names like `Phage MOI 10`, or typed as
  `sample = MOI` lines in the box.
- **OD heatmap** — samples × time, for screens with many samples.
- **Curve landmarks** — lag end, μmax window centre, peak, lysis onset, half
  of peak and trough drawn on each mean curve, so every number in the Curve
  Metrics CSV can be checked by eye before it is reported.
- **Curve phases** (v2.20) — the mean curves with each sample's phases (lag,
  exponential, deceleration, stationary, lysis, recovery or post-lysis) shaded
  in a fixed colour-blind-safe palette, every edge read back from the curve
  metrics so it can be checked on the landmarks figure. One sample: full-height
  bands behind the curve; several: one thin labelled strip per sample at the top
  of the panel. The table is in the Statistics tab (*Curve phases*).
- **Separation from the reference** (v2.20) — each sample's mean curve minus the
  reference's (or the log2 ratio) against time, a dashed zero line, and an
  asterisk where the Holm-adjusted per-time Welch test is < 0.05; the first
  separation time of each sample is listed under the figure. Needs a reference
  sample; exploratory (one test per time point on a few readings).
- **Metric explorer** (v2.18) — any curve metric against any other (default
  lysis onset against OD drop), one point per sample: the mean with error bars
  in both directions (the main figure's error measure), and with *Per
  replicate* the replicate values as open circles. Optional sample-name labels
  at the points and a log x and / or y axis. Samples with no value for one of
  the metrics (a relative metric needs a reference sample) are left out.
- **Fitted growth curves** (v2.19) — the mean curve with the logistic, Gompertz
  and / or Baranyi fit drawn over it; the models, range and level are set on the
  **Curve fitting** tab (see [Curve fitting](#curve-fitting)).
- **Phenotype heatmap** (v2.19) — samples (rows) by curve metrics (columns),
  filled with each metric's z-score across the samples (or its 0-1 range, or the
  raw value) with the raw value printed in each cell. Choose the metrics and the
  scale in the controls; the default set is lysis onset, OD drop, lysis
  efficiency, μmax, AUC, infection strength, extinction time and time of first
  peak. A metric that is undefined or the same in every sample is left out (and
  named in a note), and the z-score is across the samples shown, so adding or
  removing a sample changes every cell of a column.
- **Metric summary styles and brackets** (v2.21) — the metric summary also as *Bar*
  (the mean with whiskers, replicates as open circles, y axis from 0), *Box plot* or
  *Violin*, each with the replicate points. Tick *Significance brackets* to draw a
  bracket and stars for every pair of samples with Holm-adjusted p < 0.05 (all pairs,
  at most 6 per panel, the most significant first); the stars against the reference
  are then hidden, and the low-n warning is shown in a note under the controls.
- **OD at chosen times** (v2.21) — grouped bars (or dots) of the mean OD at the times
  typed in the Statistics tab's *OD at chosen times* box, the samples side by side,
  whiskers as in Error Bars, replicate points optional; empty box: the first, middle
  and last time points. Log y when the main figure's y axis is log.
- **Time to an OD threshold** (v2.21) — per sample, when its replicates cross the
  threshold set in the Statistics tab (up or down, from the start or the peak): replicate
  circles, a bar at the mean, whiskers as in Error Bars. Samples that never cross are
  listed in the note.
- **Replicate small multiples** (v2.21) — one panel per sample with its replicate curves
  thin (three shades of the sample colour, readable in greyscale) and the mean bold, on a
  shared y axis.
- **Fraction of replicates lysed** (v2.21) — a step curve per sample from 0 to 1: the
  fraction of replicates that are past the sample's peak and below the threshold (half its
  peak OD by default, or an absolute OD), with the time half of them are lysed marked by a
  point.

All of these show the **same error measure as the main figure** (SD, SEM or
95% CI from the Error Bars panel) and the same sample order. A rendered set of
every figure from the demo data, through the journal preset, is in
[docs/gallery/gallery.png](docs/gallery/gallery.png)
(`Rscript tools/render_gallery.R` regenerates it, and also renders every demo scenario into `docs/gallery/<scenario>/`).

Below the figure, **Replicate statistics** compares the tested metric between
samples on the per-replicate values: Welch's t-test (or Mann-Whitney) for each
sample vs the reference (all pairs when no reference is set), Holm-adjusted
p, Hedges' g and the 95% CI of the difference; one-way ANOVA with Tukey HSD
(or Kruskal-Wallis) when there are three or more samples. Groups with fewer
than two values are excluded, and any n < 3 is flagged: three biological
replicates give little power, so a non-significant result is not evidence of
no difference. **Download statistics (CSV)** saves the tables with the metric,
method and reference recorded.

**Dashboard** shows the loaded experiment at a glance while you work: sample,
replicate and time-point counts, the error measure and reference, the current
figure size and font; key metrics per sample (± SD across replicates); the
lysis curve, growth rate, normalized OD (or replicate overlay) and metric
summary as small multiples; the statistics; and the Experiment Notebook
fields you have filled in.

### Curve fitting

The **Curve fitting** tab (after Statistics) fits the logistic and Gompertz models
(Zwietering et al. 1990) and the Baranyi-Roberts model (1994) to the growth phase of each
curve, by non-linear least squares on ln(OD/OD0) (details and formulas in
[docs/FITS_AND_EXTRACTION.md](docs/FITS_AND_EXTRACTION.md)). Controls: **Models**,
**Fit** (*Up to the peak*, the growth before lysis, or *Whole curve*), **Fit ln(OD/OD0)**,
**Fit to** (*Mean curve* or *Each replicate*) and **Draw** (*Best model by AIC*, or *All
converged models*).

- The **figure** shows the mean curve (points, whiskers = the main figure's error measure) with
  the fitted curve of each sample on a fine time grid: solid for the best model by AIC, thin and
  dashed for the others. Points after the peak are drawn in grey: they are not part of the fit.
  It follows the figure theme, the fixed square panel and the export settings, and is also
  available in Analysis figures, the composer and Download all figures.
- The **parameter table** lists sample, (replicate), model, best (✓), converged, A, mu_max,
  **Lag (time units)**, doubling time (ln 2 / mu_max), R², AIC, the standard errors and the
  engine's message, with 3 significant digits; **Parameters (CSV)** has every row. With *Each
  replicate*, a second table gives mean ± SD of A, mu_max and the lag per sample and model.
- **Lag convention**: the fit's lag is measured from the first fitted point, so the table's lag is
  the start time of the fit plus the fitted lag, an absolute time on the figure's axis.
- **Read the fit, not only the AIC.** AIC can prefer a poorly determined Baranyi fit on a short
  curve, and a lysis curve that peaks early leaves few points. Rows whose message says
  "poorly determined" are highlighted; judge every fit against the curve drawn over the data.
- The Methods draft (Statistics tab) names the fitted models and range once this tab has been
  used, and the HTML and PDF reports get a **Curve fits** section (figure and table) when
  *Include analysis figures and statistics* is on. The figure bundle adds `fits.csv`.

### Statistics tab

The **Statistics** tab (after Dashboard) puts the descriptive statistics where you
can read and download them without opening the sidebar. Each section collapses:
**Summary statistics** (time, sample, mean, SD, n, SEM, 95% CI half-width; with
the `DT` package installed the table is searchable and paged at 25 rows, and
`n` counts only non-missing replicate values), **Curve metrics (mean curve)** with
the definition of every metric below it, **Per-replicate metrics (mean ± SD)**, and
**Replicate comparison** (the same pairwise, omnibus and post-hoc tables as the
Analysis figures tab; method, reference and metric are set there). Every section
has its own CSV button. Three sections extract values (v2.19), all following the time filters, the
per-sample windows and the blank: **OD at chosen times** (type times such as `30, 60, 120`, choose
linear interpolation or the nearest reading; a table of mean, SD, n, SEM and CI95 per time and sample,
plus a per-replicate CSV; a time outside a curve's range is NA, never extrapolated), **Time to
threshold** (the first time each replicate crosses an OD going up or down, searching from the start
or from the peak, interpolated between readings; a per-sample summary and the per-replicate
crossings; clear the threshold box to leave it out of the reports) and **All-metrics comparison**
(every metric with finite replicate values compared with the reference sample by the current
statistics method, with its warnings and a CSV; `p_adj_bh_across` is a Benjamini-Hochberg
adjustment over the whole table and is exploratory: the metrics are correlated and three replicates
give little power, so use it to rank metrics for follow-up, not as a confirmatory result). Typed
times and a threshold also add the tables to the HTML / PDF reports and the figure bundle.
Three more sections (v2.20): **Curve phases** (the phases table: sample, phase,
start, end, duration, OD at the edges; CSV), **Bootstrap intervals** (choose the metrics,
the number of draws and the seed, press **Run bootstrap**: a percentile interval of each
metric of the mean curve from resampling the replicate curves with replacement; the result
is cached and marked out of date when the data, filters or metric settings change; wide and
coarse at n = 3; reference-relative metrics such as infection strength are not resampled; CSV)
and, inside **Replicate comparison**, **First separation from reference** (the first time each
sample's replicates differ from the reference's at p_adj_holm < 0.05). The phases table and a
current bootstrap are also in the HTML / PDF reports and the figure bundle (`phases.csv`,
`bootstrap.csv`); the report also shows the phases and separation figures.
**Methods text (editable)** starts empty: **Draft from
current settings** writes a methods paragraph (measurement, replicates and n,
how the mean and error statistic were computed, the μmax window, peak mode,
lysis threshold and smoothing, and the statistical tests) that you then edit
freely. It overwrites only an empty box unless **replace existing text** is
ticked. A non-empty text is included in the HTML and PDF reports as a **Methods**
section before the statistics, and **Download methods (.txt)** saves it.

---

## Stats & Reports (new in v2.8)

Expand the **Stats & Reports** section in the sidebar. Everything here reflects the *current* sample selection and time filtering — exactly what the plot shows.

### Statistics Export

- **Summary Statistics (CSV)** — per sample and time point: mean, SD, n, SEM, and the 95% CI half-width (computed as t₀.₉₇₅,ₙ₋₁ × SEM). `n` counts only non-missing replicate values.
- **Curve Metrics (CSV)** — per-sample growth & lysis metrics using the **same engine as the lysis-paper companion app** (verified to reproduce its numbers by an automated parity suite): initial/max/final OD and their times, the curve's global minimum, AUC (trapezoidal), **μmax** (centered rolling-window regression on ln OD; window adjustable, default 5 points; non-positive OD readings are excluded from a window rather than clamped), **doubling time**, **lag phase** (first time the rolling slope reaches 10% of μmax), **stationary-phase duration**, **lysis onset** (first post-peak decline > 5% of peak; the 5% is adjustable under *Lysis onset: decline from peak that counts as lysis (%)*), **lysis rate** (regression slope peak→trough), **OD drop**, **residual OD**, **recovery slope**, lysis efficiency, recovery ratio, fold change, % drop from max, time to half-max after peak, and steepest point-to-point decline. Metrics that don't apply (e.g. doubling time for a curve that never grows) are reported as `NA`, never fabricated. This runs on the *mean* curve — one number per sample, with no replicate-to-replicate uncertainty. An optional **peak-detection smoothing window** (off by default) stabilizes the peak-anchored metrics against replicate noise; see [docs/METRICS_REFERENCE.md](docs/METRICS_REFERENCE.md) for why that matters. The **Peak used for lysis metrics** control (default: global maximum) can instead use the first peak that is followed by a > 10 % decline, which is what regrowth / resistance curves need (the global maximum is the late regrowth there, so lysis onset and OD drop come out `NA`); a 3-point peak-detection smoothing window is recommended with it.
- **Dashboard and reports** — the dashboard's key-metrics table prints "—" alone when a mean-curve metric is `NA` (no "± SD" next to a missing value). The HTML and PDF reports (with *Include analysis figures and statistics*) now always include the **Curve landmarks** figure, and the **MOI dose-response** figure when the selected samples have at least two distinct positive MOI values.
- **Per-Replicate Metrics, mean ± SD (CSV)** — the *same* metrics engine run once per individual replicate curve, then reported as mean ± SD across replicates, alongside (not instead of) the mean-curve metrics above. These two are not interchangeable — see [docs/METRICS_REFERENCE.md](docs/METRICS_REFERENCE.md#per-replicate-metrics-optional-additive--per-replicate-metrics-mean--sd-csv).
- **Infection metrics** — pick your uninfected control in *Reference sample* to add the five reference-normalized metrics: relative growth (AUC ratio), infection strength (1 − AUC ratio), relative μmax, relative max OD, and lysis-onset Δ from lag. *(Note: the reference implementation in the companion app has an `ifelse()` recycling bug that assigns the first sample's relative values to every sample; this app computes each sample's own ratio correctly.)*

### Experiment Notebook

The **Experiment Notebook** sidebar section (modeled on the companion app's Experiment Notes tab) records the full experimental context: experiment ID, date, experimenter, project, lab; experiment type, host strain(s), phage/plasmid, MOI, replicate/batch; medium, temperature, time of infection, inducer; observations, issues, next steps, tags; plus three free key–value custom fields. Since v2.17 it also records passage number, inducer concentration and any other condition. Every non-empty field is embedded in the HTML and PDF reports automatically, so the report doubles as a complete lab-notebook record. **Download notebook (.txt)** writes every filled field as `key: value` lines followed by the Figure Legend Text and the methods text, and **Download notebook row (.csv)** writes one row with one column per filled field (custom keys become column names), ready to append to a master experiment spreadsheet.

### Data quality flags (new in v2.17)

The app checks the loaded data and lists problems as a compact warning list under the data summary, under the Dashboard cards, and as a **QC flags** section after the provenance in the HTML and PDF reports: **CEILING** (a replicate reading above the OD ceiling, default 2.5, adjustable under Curve Metrics; plate-reader linearity is lost at high OD), **NEGATIVE** (a reading at or below 0, typically blank over-subtraction), **GAP** (a time step at least twice the median step of that sample, i.e. a missing or excluded reading) and **FLAT_REFERENCE** (the reference sample's maximum OD is below twice its initial OD, so ratios to it are unreliable). Clean data show nothing.

### Analysis Report (single file)

Fill in an optional title, author, and notes, then click:

- **Figure legend in the reports** (v2.17) — the Figure Legend Text appears as a "Figure legend" paragraph right under the main figure in both the HTML and the PDF report.
- **HTML Report** — one self-contained `.html` file (openable in any browser, easily shared or printed to PDF) containing: the figure at export settings, the experiment notebook record, the summary statistics table, the curve metrics table *with the definition of every metric*, data provenance (file name, detected format, time column, filters applied, error settings), key visual settings, and the R/package versions used — everything needed to reproduce or defend the analysis. With **Include analysis figures and statistics** (on by default) it also carries the v2.11 analysis figures — metric summary, specific growth rate, normalized OD (or the replicate overlay when no reference sample is set) and, when any sample has an MOI, the dose-response — each at the export size, plus the replicate statistics (pairwise, omnibus and post-hoc tables, their warnings, and a definitions paragraph for Welch t / Holm / Hedges' g / ANOVA + Tukey / Mann-Whitney / Kruskal-Wallis); untick it for the figure-and-tables-only report.
- **PDF Report** — the same content as a multi-page PDF (title/provenance page, notebook page, figure page, one page per analysis figure, paginated tables, replicate statistics). No LaTeX or pandoc required.
- **Report base font size** — scales all report text and tables in both formats.

### Showing error honestly

The **Error Bars / Shadow** panel has, besides SD / SEM / 95% CI and bars vs
ribbon: *individual replicate values* as open circles behind the mean (what
reviewers ask for at n = 3), error colour (sample colour, black or grey), cap
width as a percentage of the x range, and, on a log axis, bars whose lower
bound crosses zero are drawn down to the axis minimum instead of vanishing.
Single-replicate points never get a bar (SD is undefined), and the caption /
legend text states the measure and n.

### Everything stays editable

All of this is live: change the Y-axis label (Quick edit strip under the figure), rename any legend entry (the name box in the Quick edit strip under the figure, which renames the sample in the tables and reports too), switch fonts and sizes (title, axis labels, axis text, and legend each have their own size control), recolor any sample, then re-download the figure or regenerate the report — the outputs always reflect the current state of the plot.

---

## Troubleshooting

**"Error: could not find function..."** — You're missing a package. Go back to Step 2 and install the missing package.

**The app opens but the plot is blank.** — Make sure you've uploaded a CSV file and that at least one sample is selected in the Sample Selection dropdown.

**The plot shows an error message in red text.** — This usually means something is wrong with the data or a setting combination. Try resetting settings with the "Clear & Reset" button. Check that your CSV has numeric values in the data columns and a proper time column.

**Error bars / shadow ribbon doesn't show.** — If you have only one replicate per sample per time point, the standard deviation is **undefined** (not zero — you cannot measure spread from a single value), so no bar is drawn at that point and the Summary Statistics CSV / report tables show `NA` for SD, SEM, and the 95% CI at that time point. This is expected behavior. You need at least two replicates for error bars — and for the exported statistics — to be meaningful.

**"... The file was not loaded."** — The app refused the file and says why (empty, binary, no data rows, only one column,
no readable time value, every reading OVER). Fix the file, or pick another sheet / time column, and load it again.

**"Figure not available: No data left after the current filters."** — Every row was removed by the time filter, the OD window,
the per-sample time windows or the replicate exclusions (Data tab). Relax one of them; downloads are refused until data are back.

**"Could not read the settings file ..." / "This is not a settings file ..." / "N settings were out of range and clamped."** — A
settings or theme file is checked key by key (v2.23): a value of the wrong type, or a choice that the control does not offer, is
ignored and a number outside its box's range is pulled into range, with one notification; a file that is not JSON or not a
settings object is refused and nothing changes.

**The app is slow or laggy.** — If you have a very large number of samples, the app may take a moment to update. The app debounces inputs (waits 400ms after you stop adjusting before redrawing), so slight delays are intentional.

**"Run App" button doesn't appear.** — Make sure the `.R` file is open and is the active tab in the editor. Also confirm that the `shiny` package is installed.

**I want to use this on another computer.** — Copy the `.R` file and repeat Steps 1 and 2 on the new computer. Your saved settings `.json` files are portable and can be shared with collaborators.

---

## Quick-Start Checklist

1. Install R from https://cloud.r-project.org
2. Install RStudio from https://posit.co/download/rstudio-desktop/
3. Open RStudio, paste the `install.packages(...)` command into the Console, press Enter
4. Open the `.R` file in RStudio → click "Run App"
5. Upload your CSV → adjust settings → export your plot

---

## License

This project is released under the [GNU General Public License v3.0](LICENSE) (GPL-3.0).

## Citation

Citation metadata is provided in [`CITATION.cff`](CITATION.cff). If you use this app in
published work, please cite it using that file's metadata (GitHub and Zenodo both read
`CITATION.cff` automatically to generate a formatted citation).

---

*Lysis Curve OD Visualization App v2.52.1 (2026-12-28) — Michael Baffour Awuah / Ramsey Lab*
