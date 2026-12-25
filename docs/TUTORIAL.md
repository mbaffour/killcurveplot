# killcurveplot: the illustrated tutorial

This guide walks through the whole app, from opening it to a finished, journal-ready figure with its legend text,
statistics and report. Every picture was taken from the app itself (v2.26.0) with the built-in demo data or a
twelve-sample example file, so what you see here is what you will see on your screen.

You can read it straight through the first time (about 30 minutes, with the app open beside it), or jump to the part
you need:

1. [Start the app](#1-start-the-app)
2. [Load your data](#2-load-your-data)
3. [A tour of the screen](#3-a-tour-of-the-screen)
4. [Name, colour and style each sample](#4-name-colour-and-style-each-sample)
5. [Axes, scales and transforms](#5-axes-scales-and-transforms)
6. [Error bars, bands and replicate curves](#6-error-bars-bands-and-replicate-curves)
7. [The legend, and labels you place by hand](#7-the-legend-and-labels-you-place-by-hand)
8. [The legend text, the legend key and the colour map](#8-the-legend-text-the-legend-key-and-the-colour-map)
9. [One dataset, several panels](#9-one-dataset-several-panels)
10. [Journal size and the size bar](#10-journal-size-and-the-size-bar)
11. [Export: images, bundles and batches](#11-export-images-bundles-and-batches)
12. [Save, reload and reset your settings](#12-save-reload-and-reset-your-settings)
13. [The Data tab: check and edit the numbers](#13-the-data-tab-check-and-edit-the-numbers)
14. [Analysis figures](#14-analysis-figures)
15. [Compose a multi-figure layout](#15-compose-a-multi-figure-layout)
16. [Compare two datasets](#16-compare-two-datasets)
17. [Dashboard, Statistics and Curve fitting](#17-dashboard-statistics-and-curve-fitting)
18. [Notebook, reports and slides](#18-notebook-reports-and-slides)
19. [Help inside the app](#19-help-inside-the-app)
20. [Recipes](#20-recipes)
21. [Troubleshooting](#21-troubleshooting)

---

## 1. Start the app

**The easy way (no command line).** With [R](https://cran.r-project.org/) installed, double-click the launcher in the
app folder:

| Computer | Double-click |
|---|---|
| Windows | `Run Lysis Curve Plotter.bat` |
| macOS | `Run Lysis Curve Plotter.command` |
| Linux | `./run.sh` |

The first start installs the R packages the app needs (a few minutes); after that the app opens in your web browser
within seconds.

**From RStudio.** Open `Lysis_Curve_App_v28.R` and click **Run App** (green arrow, top right of the editor), then
**Open in Browser**. From a terminal, `Rscript run_app.R` does the same.

When the app opens, the figure area is empty and says how to begin:

![The app at start, before any data is loaded](tutorial/01_start.jpg)

> **Tip.** The app keeps everything in your browser session. Nothing is uploaded anywhere; closing the tab ends the
> session. Use **Save project** (section 12) to keep the data and everything you did, or **Save Settings** to keep a style for next time.

---

## 2. Load your data

### Try the demo first

Click **Load Demo Data** (left column, under *Transform*). The menu beside it picks a demo: *Lysis curve (3 samples)*
is the one used throughout this guide. The figure appears at once, already in the journal standard (ASM single
column since v2.33.0, Arial, 8 to 9 pt text; the screenshots show the earlier Nature style at 6 to 7 pt):

![The demo data loaded: the figure, the size bar above it and the Quick edit strip below it](tutorial/02_demo_loaded.jpg)

### Load your own file

Click **Browse...** under **Choose CSV or Excel file** and pick your file. The app reads:

* **Wide format** (most plate readers): the first column is time, then one column per well. Replicate wells share a
  column name (`MG1655, MG1655, MG1655, MG1655 + WT, ...`), and the app averages them.
* **Long format**: one row per reading, with columns for time, sample, value (and optionally replicate).
* Excel `.xlsx` / `.xls` (pick the sheet), decimal-comma and semicolon CSV files, instrument preambles, `HH:MM:SS`
  times, and stacked time blocks are all detected.

![The top of the left column: file picker, time column, format, blank, transform and the demo button](tutorial/03_sidebar_top.jpg)

What each box does:

| Control | What it is for |
|---|---|
| **Time column** | Which column holds the time (guessed for you). |
| **CSV format** | *Auto-detect* is right for almost every file. |
| **Blank / baseline** | How the media blank is handled: a constant, or a blank sample in the file. |
| **Subtract blank/media OD** | A constant to subtract from every reading (0 = your data are already blanked). |
| **Transform** | Plot as measured, normalised to t = 0, relative to a control, % of each sample's maximum, or ln(OD). The y-axis title follows the transform. |

The green box under the demo button confirms what was read: the format, the time column, the number of time points and
each sample with its replicate count. Read it once for every new file.

---

## 3. A tour of the screen

* **Left column**: everything that changes the figure, in collapsible sections (*Axis Settings*, *Panels*,
  *Variable Styling*, *Plot Dimensions & Export* ...). **Jump to a section...** at the top opens one directly;
  **Collapse all** closes them. Only one section is open at a time.
* **Size bar** (above the tabs): the panel size, the figure size, whether it fits a journal column, the fonts, line
  weights and the export format. It turns yellow when the figure leaves the journal standard.

  ![The size bar](tutorial/05_size_bar.jpg)

* **Tabs**: *Lysis curve* (the main figure), *Legend text*, *Data*, *Analysis figures*, *Compose figure*, *Compare*,
  *Dashboard*, *Statistics*, *Curve fitting* and *Help*.
* **Quick edit strip** (under the figure): the name, colour and *show* box of every sample, the axis titles and the
  legend position. This is the fastest way to label a figure.

  ![The Quick edit strip under the figure](tutorial/04_quick_edit.jpg)

* **On the figure itself**: click a legend entry, an axis title or the title to rename it in place; drag the legend or a
  label to move it (section 7). Right-click the figure and choose **Copy Image** to paste it into a slide or document.

> **Keep the figure in view while I scroll the settings** (top of the left column) pins the figure so you can watch it
> change while you work far down the settings. **Night mode** darkens the page only; the figure stays as it will print.
> **Page text** (Small to Largest) and **Page font** set the size and font of the app itself (menus, boxes, notes); the
> figures keep their own font and sizes (Labels & Formatting). Both are kept in this browser, not in projects.

---

## 4. Name, colour and style each sample

**Names.** Type the display name in the Quick edit strip. It is used in the figure, the legend, every table, the CSV
files and the reports; the file's own column name stays the key underneath. Markup works everywhere a name appears:
`*mltG*` is italic, `**bold**`, `A_{550}` subscript, `x^{2}` superscript.

**Hide a sample without deleting it.** Untick **show** in the strip, or remove it from **Select Samples** (Variable
Styling).

**Colour, marker, fill and line type.** Open **Variable Styling**. Each sample has its own block:

![Variable Styling: sample selection, then one block per sample with line type, marker, fill and colour](tutorial/06_variable_styling.jpg)

* **Line Type**: solid, dashed, dotted, dot-dash, long-dash, two-dash. A dashed line gets a longer legend key so the
  pattern is visible.
* **Shape** and **Filled (off = open marker)**: one marker shape per sample, drawn filled or open. The legend shows the
  same marker, filled or open, as the curve.
* **Color**: a named colour, a HEX code, RGB sliders, or the swatch in the Quick edit strip.
* **Group**: a free-text group (used by *Panels*, section 9).

### One colour scheme for a whole paper

A paper has several experiments and one set of colours: the empty vector is black in every figure, a given construct
is always the same orange. A **colour scheme** keeps that for you. Everything is in the Quick edit strip under the
figure:

![The Quick edit strip: the colour scheme menu, its colours, and the box of colours opened from a sample's colour square](tutorial/44_colour_scheme.jpg)

1. **Pick colours from the scheme, not from a colour wheel.** Click a sample's **colour square**. A small box opens
   with the scheme's colours (with no scheme chosen: the colours of the palette in use). A dot marks a colour another
   shown sample already has; the sample's own colour is ringed. One click sets it. The colour box beside the square
   still gives any colour at all. From the keyboard: Tab to the square, Enter, arrows, Enter; Escape closes.
2. **Save colours to scheme.** The first time it asks for a name (the paper's short title). The scheme keeps each
   sample's colour, marker, fill, line type and display name **by sample name**, and the colours in use as *the
   scheme's colours*.
3. **Load the next experiment.** With the scheme chosen in **Colour scheme:** it is applied by itself: samples it
   knows by name get their colours back (capitals and spacing do not matter: `ev` is `EV`), and samples it has never
   seen take its **next free colours**, so a new strain never borrows the colour of a strain from another figure.
   **Use on these samples** applies it again at any time (it also puts back a colour you changed by hand, and a colour
   picked for a sample inside one panel, section 9, follows the scheme too; that panel's own marker, line and name stay).
4. **Save colours to scheme** again: the new samples are **added** to the scheme. After a few files it knows every
   sample of the paper.

The same controls, and three more, are in the sidebar under **Color Palettes → Colour scheme for a paper**:

* **Colours of the scheme**: type or paste the paper's colours in order (`#000000, #E69F00, skyblue ...`) and save.
  With no data loaded this makes a scheme of those colours alone, ready before the first experiment.
* **Download scheme** / **Load a scheme file**: one small file to send to a co-author or carry to another computer.
  A loaded file never replaces a scheme of the same name that is already there (it comes in as "name (imported)").
* **Auto-apply on data load** (on by default) and **Delete scheme**.

A **project file** (section 12) carries its scheme with it: opening the project on another computer brings the scheme
along. With matched panels (section 9.7) a sample in a later panel is drawn in the colour of its match in the first
panel; the colour box says so when you open it for such a sample. Schemes saved as *themes* before v2.29 keep working
as they did (they style the names they know and nothing else) until they are saved again.

**Whole palettes** are under **Color Palettes** (the default is the colour-blind-safe Okabe-Ito set). Picking a palette
there gives every sample its colours in order, in every panel, replacing the colours the samples had (a scheme's,
colours picked by hand or inside a panel); markers, lines and names stay. To keep the result for the paper, press
**Save colours to scheme** afterwards. **Line & Point
Settings** sets the line width, marker size and stroke for all samples, and **Hide lines** for points-only figures:

![Line & Point Settings](tutorial/08_line_point.jpg)

---

## 5. Axes, scales and transforms

Open **Axis Settings**:

![Axis Settings: titles, scales, limits, ticks, gridlines and the figure layout options](tutorial/07_axis_settings.jpg)

* **X / Y axis titles** (also in the Quick edit strip). The unit word in the x title (`min`, `h`) sets the time unit of
  every metric label. `A550` and `OD600` are typeset with subscripts automatically.
* **Y scale**: log10 (the default for OD) or linear. **Custom axis limits** and **tick intervals** for both axes.
* **Advanced ticks**: log decades and minor ticks. (The **axis frame**, box or L-shaped, is at the end of the **Panels** section.)
* **Figure Layout** (same section): legend box border, **Legend background** (transparent by default, so the figure shows
  through, or white; a file saved before the choice existed opens white, as it was), the sample order (legend, panels), the legend key size, the legend title and text style, and label wrapping.

**Transforms** (left column, top). For example *0-100 % of each sample's own maximum* puts every curve on the same
scale, on a linear axis with the title "A550 (% of maximum)":

![The demo data as % of each sample's maximum](tutorial/12_fig_transform_pct.jpg)

**Time Point Filtering**, **Region Highlighting** (a shaded time window) and **Time Point Markers** (a labelled vertical
line, e.g. "phage added") are their own sections. When the figure is split into panels, each marker has a **Show in
panels** box: pick the panels it belongs in (e.g. "phage added" only in the infected panels); blank draws it in every
panel. It works with a legend in each panel and with one legend for all panels, and the label goes with its line.
The choice is kept while the figure is not split, comes back from a settings file or project even when the panels
arrive after it, and follows a panel you rename under **Pick the samples for each panel**.

---

## 6. Error bars, bands and replicate curves

Open **Error Bars / Shadow**:

![Error Bars / Shadow: error type, display mode, multiplier, colour, bar style and size](tutorial/09_error_bars.jpg)

* **Error Type**: SD, SEM (default), 95 % CI, range (min-max) or IQR.
* **Display Mode**: error bars, a shaded band (*shadow*), the replicate curves themselves (*spaghetti*), quantile
  bands, jittered replicate points, or a combination.

| Shaded band | Replicate curves (spaghetti) |
|---|---|
| ![Shaded SEM band](tutorial/10_fig_shadow.jpg) | ![Every replicate curve drawn](tutorial/11_fig_spaghetti.jpg) |

* **Error Multiplier** (e.g. 2 x SEM), **Floor errors at zero**, **Error colour**, **Bar Style** (T-shaped or plain),
  **Cap width** and **Bar Thickness**.
* On a log axis, a bar that would cross zero is drawn down to the axis minimum (it used to vanish).
* **Show bars shorter than the marker** (on by default, v2.28.1): a bar shorter than its marker used to lie entirely
  under it, cap included (in the journal look the marker is about 2.9 pt wide and the cap 2.6 pt), so points with tight
  replicates showed no bar. Such a bar now gets caps that reach 1 pt past the marker on each side, at the bar's true ends.
  Bars that were visible are drawn exactly as before. Switch it off for the old look.
* With *Readings below the axis floor: drop*, a bar whose mean is on the axis but one end runs past a limit is drawn up to
  the frame (it used to be deleted whole).

The legend text (section 8) always says which measure the bars show and the n behind it.

---

## 7. The legend, and labels you place by hand

**Legend position** is in the Quick edit strip:

* **Outside**: right, top, bottom, left. A long legend wraps into rows or columns instead of being cut off.
  ![The legend outside, on the right](tutorial/13_fig_legend_right.jpg)
* **Inside**: a chosen corner, **the emptiest corner (auto)** (the default), **a clear spot (never over the curves)**,
  or **custom**: drag the legend on the figure and drop it where you want it. *A clear spot* measures where the curves,
  points and error bars are and puts the legend where it covers none of them, inside the frame; if one column does not
  fit anywhere it tries 2, 3 or 4 columns, and if nothing is clear it says so and puts the legend on the right.
* **Columns**: drag the small square at the legend's **bottom-right corner** sideways: a dashed box shows how wide it
  will be ("2 columns (3 rows)") and the entries fill the new columns when you let go. **Legend columns** in the Quick
  edit strip sets the same number. Inside the panel the legend is never wider than the panel: if the columns would
  not fit, fewer are drawn. With the figure split into panels (a legend in each), each panel's legend has its own
  corner and its own **Columns:** box under the panel's name.
* **Direct labels at line ends**: each curve named at its right end, in its colour, with nothing else beside it (the
  legend shows no extra letter for them). The figure makes room for the names, so none is cut off.
* **Floating labels (drag each name)**: every sample name becomes its own label in the sample's colour. Drag each one
  next to its curve; click a name (without dragging) to rename it. **Put the labels back** returns them to the starting
  column. Tick **Each name with its line and marker** to move the legend one entry at a time: every entry is drawn as in
  the legend (its line, marker and name) and the three move together. With the figure split into panels and a legend
  in each, every panel has its own names: drag each one within its panel (the same sample can sit in a different place
  in each panel). A name you have not dragged starts where it covers no curve (beside its usual place when that one
  is on a curve).
* **Matrix (grid) legend**: rows x columns, e.g. host x phage, set under Figure Layout.
* **None**.

**Extra labels on the figure** (Axis Settings > Figure Layout) adds free text, one label per line: a gene name, "lysis
onset", a strain. Each can be dragged into place, works with every legend position, and accepts the markup
(`*mltG*` is italic):

![The extra-labels box](tutorial/15_extra_labels.jpg)

Floating sample names and two extra labels (*mltG* and "lysis onset"), each dragged into place:

![Floating labels and extra labels on the figure](tutorial/14_fig_floating_labels.jpg)

The dragged places are stored as fractions of the panel, so they hold at any size, on a log axis and in every export,
and **Save Settings** keeps them.

---

## 8. The legend text, the legend key and the colour map

Open the **Legend text** tab:

![The Legend text tab: the figure legend draft, the samples as drawn, the legend key and its switch](tutorial/16_legend_text_tab.jpg)

* **Figure legend draft**: a paragraph ready to paste under the figure in the manuscript: what was measured, each curve
  with its colour and marker in words, n, the error measure, the axis scale, blank correction. It follows the current
  settings and the **Experiment Notebook** fields (host strain, phage, MOI, medium, temperature). **Copy text** puts it
  on the clipboard.
* **Samples as drawn**: name, colour (word and HEX), marker and line for each sample.
* **Legend key**: the legend as a separate image, with each sample's exact colour, marker, fill and line type. **Download
  legend key** saves it in the export format; **Copy key** copies it. Every figure tab has its own *Download legend
  key*, and the figure bundle, *Download all figures* and the batch export include it.
* **Place the key on the figure**: one switch. Off = no legend on the figure (keep the key as a separate image); on = the
  legend comes back where it was.
* **The other figure tabs** (Analysis, Curve fitting, Compose, Compare) have the same: *Download legend key*, *Place the
  key on the figure* and a legend text starter for that figure, and Download all figures writes every figure's own key.
  Each key and each text starter is read from the figure it belongs to (v2.29.0): a figure with no legend of its own,
  such as the metric summary, gets a key of the samples it draws with the symbol it draws them with; the Compose key is
  the composed panels' keys, one under each panel's letter; Compare side by side lists each file's samples under that
  file's name.
* **Figures that name their samples on the axis** (metric summary, AUC, time to threshold, per-time comparison) carry no
  key by default. For these figures *Place the key on the figure* is their own switch: tick it and the key is drawn inside
  the panel (v2.29.1). The downloaded key is that same legend either way. The replicate small multiples name each sample
  on its panel and keep a download-only key.
* **Many samples, legend at the bottom or top**: the figure wraps the legend into rows to fit; the downloaded key is laid
  out the same way (v2.29.1).
* **Legend text words**: colours that would share a word are told apart (*dark blue*, *medium-dark blue* ...), and beyond
  five of one word each carries its hex code.
* The Q-Q figure (Statistics) and the residual figure (Curve fitting) have their own *legend key* button and text starter.
  A report (HTML, PDF) shows the legend key under the figure legend when the figure itself carries no legend.
* **Download colour map (CSV)**: the colours as drawn (`"Sample","Hex","Colour_Name"`). **Load colour map** (Save / Load
  Settings) reads it back, so the same strain keeps the same colour across figures and projects.

---

## 9. One dataset, several panels

This is the part to read when one dataset should become a figure of several panels: one panel per phage with the
control in each, a set of panels lettered A, B, C, or the parts of one lettered panel.

For the pictures below, six samples of the twelve-sample example were selected (a control and five phages):

![The six samples on one panel](tutorial/30_fig_six_samples.jpg)

### 9.1 Split the figure

Open **Panels** and tick **Split the lysis curve into panels**. Then choose where each sample's panel comes from:

![The Panels section](tutorial/34_panels_controls.jpg)

| Source | Use it when |
|---|---|
| **Each sample its own panel** | One panel per sample (the quickest). |
| **Pick the samples for each panel** | You decide: set the **Number of panels**, name each one, and pick its samples from a list. |
| **A panel name typed below** | Type a panel name next to each sample; samples with the same name share a panel. A sample in two panels: `A; B`. |
| **The Group typed in Variable Styling** | Your samples already have groups. |
| **Column of the file** | A long-format file with a column such as `strain` or `phage`. |

**Show in every panel** draws a sample (usually the control) in each panel, beside its treatment.

Each phage in its own panel with the control in every panel, letters A to E:

![Five panels sharing one legend](tutorial/32_fig_panels_shared_share.jpg)

Any number of panels works. With 3, 5 or 7 the last row has a gap; **Panels per row** sets the grid (blank = automatic).
**Axis scales** can be shared (default) or free per panel.

### 9.2 Letters and names

* **Panel letters**: *A, B, C*, *a, b, c*, *1, 2, 3*, *i, ii, iii*, or *A1, A2, A3*. They are drawn in bold at the left
  of each panel's name.
* **Panel names**: plain, boxed, or **None**: with *None* only the letters show (or nothing at all, with letters off).

Letters only (names off):

![Letters only](tutorial/35_fig_panels_letters_only.jpg)

**One letter for the whole set.** When the whole multi-panel figure is itself panel A of a larger figure, type `A` as the
**Panel label** (Axis Settings > Figure Layout or Journal Figure Preset). It is drawn once, top-left, over parts
numbered 1, 2, 3 (or a, b, c):

![One letter (A) for the whole set, parts numbered 1 to 5](tutorial/36_fig_panels_whole_letter_parts.jpg)

Or choose **A1, A2, A3**: each part carries the figure's letter, and the separate letter is not drawn:

![Parts lettered A1 to A5](tutorial/37_fig_panels_prefixed.jpg)

> **One rule for every multi-panel figure** (v2.27.3): the split lysis curve, Compare side by side, the analysis figures
> with several panels and the Compose tab all give each panel the size of a single figure's panel (all equal; the figure
> grows), with each legend inside a panel. Fit a double column below is there when the figure must be page width.
>
> **The panels line up** (v2.29.3): the plotting areas of a row share their top edge and those of a column their left
> edge. Give one panel a legend on top or on the left, a title of its own or a wider y range, and its row or column
> neighbours move with it; every panel stays the same size.

### 9.3 Fit the figure to the page

**Panel size** (since v2.27.2 the default is the first one: split a figure and every panel looks like a single figure):

* **Each panel at the full panel size** (default): every panel is exactly the size of a single figure's panel
  (65 x 65 mm in the journal standard), all panels the same, and the figure grows to hold them (the size bar says when
  it is wider than the page).
* **Share the panel area**: the figure keeps the size of one panel and the panels divide it (small panels).
* **Fit one column / 1.5 columns / a double column (page width)**: the whole figure is exactly that journal width
  (183 mm for a Nature double column), however many panels, and stays under the journal's maximum height. The size
  bar shows the panel count and one panel's size.

The same figure fitted to a double column:

![Fitted to a double column, 183 mm wide](tutorial/33_fig_panels_fit_double.jpg)

### 9.4 A legend in each panel, and each panel set on its own

**Legends: A legend in each panel** (the default since v2.27.2) makes every panel a figure of its own, each with its own
legend listing only its samples, laid out on the grid with the panel letters. With the legend position *Inside:
emptiest corner (auto)* each panel's legend always stays inside its panel, in the corner with the least data (measured
against the axis, so the empty part of a log axis counts as free). *One legend for all panels* puts a single legend
in the block of panels instead.

**Keys clear of the curves (v2.50.0).** Each panel's key is measured against what the panel draws, at the size the
panel is drawn at. A key that would cover a curve, a point or an error bar moves to a clear place inside its panel, in
up to three columns, and a name too long for the panel is wrapped onto lines. A panel can be busy everywhere (six
curves on a linear axis). If another panel of the figure names the same samples, drawn the same way, the figure then
leaves that panel's key out, so the samples are named once, where there is room; if none does, the key stays where it
covers the least. A note under the figure says which panels. A panel downloaded on its own, the ZIP of every panel
and the downloaded key always keep every panel's key, and a legend place chosen in a panel's settings is kept as set.
With *One legend for all panels* the single key moves to a clear place inside the block of panels (in two or three
columns if that is what fits), never across two panels, and goes beside the block when no place inside is clear.

**Move a panel's legend by dragging it** (v2.27.4): each panel's legend has its own handle on the figure. Drop it where
you want it inside its panel (only that panel changes; its settings show *Inside: where dragged* with the x / y place),
or outside the panel to put it on that side.

![A legend in each panel](tutorial/38_fig_panels_legend_each.jpg)

Under the menu, each panel then has its own settings block (click a panel's name to open it). Blank always means "as
the whole figure":

![One panel's own settings, with its samples' styles below](tutorial/39_panel_settings_block.jpg)

* **Title**, **Legend** place (outside right / top / bottom, an inside corner, none) and **Legend title**.
* **X-axis label**, **Y-axis label**, and **X / Y min and max** (zoom one panel on its own time window or OD range).
* **Hide points**, **Hide lines**, **Hide error bars / bands**: what this panel shows.
* **Samples in this panel**: one button per sample, drawn as the sample is drawn in this panel (its colour, line and
  marker). Click a button to open that sample's editor: a **colour** picker with the figure's colours and the
  colour-blind-safe set as swatches (or type a code such as `grey50`), its **name**, **line**, **marker** and **fill**,
  in this panel only, e.g. the control as a grey dashed "Uninfected" curve in panel B. **As the figure** puts the
  sample back; a dot on the button marks a sample changed in this panel. On the figure, clicking a sample's name in
  one panel's legend opens a small editor for that sample in that panel (colour, line, marker, fill), and **More for
  this panel** opens the full editor in the sidebar.

Panel B with its own title (*lysB* mutant, italic), its legend at the bottom, and the control restyled as a grey dashed
"Uninfected" curve; the other panels are unchanged:

![Panel B customised](tutorial/40_fig_panels_custom.jpg)

### 9.5 Pick the samples of each panel

With **Pick the samples for each panel**, set **Number of panels**, then give each panel a name and pick its samples.
A sample can be in several panels; a sample picked for none is left off the figure, its legend key and the legend text.

![Two panels set up by picking](tutorial/41_pick_controls.jpg)

![Early and late lysis, each with the control](tutorial/42_fig_pick.jpg)

### 9.6 What the legend text and the key say

The **Legend text** tab adds a sentence naming what each panel holds, with the letters. A sample styled differently in a
panel is described in words there:

![The legend text of a figure in panels](tutorial/43_legend_text_panels.jpg)

With *A legend in each panel* and a sample styled in a panel, **Download legend key** gives each panel's key under its
letter and name, so the key matches every panel. Everything here (the picks, the every-panel samples, each panel's
settings and sample styles) is kept by **Save Settings**, cleared by **Clear & Reset**.

> **The Compose figure tab** has *Lysis curve, one panel per group*: the same panels, with the Compose tab's own a, b, c
> letters, to combine with analysis figures (section 15).

---

### 9.7 Panels that look alike (sample styles across panels)

When every panel holds the same set of strains under a different condition (without and with a drug, uninfected and
infected), **Sample styles across panels** (Panels section) makes the panels match, so a reader can go from one panel to
the next without relearning the colours:

* **Same in every panel, line type changes by panel** (the default since v2.28.2): the first sample of every panel looks like the first sample of
  panel 1, the second like the second, and so on; panel 1 is drawn with solid lines, panel 2 dashed, panel 3 dotted.
* **Each sample its own style**: every sample keeps the colour and marker it has in the sidebar (the look before
  v2.28.2).
* **Same in every panel, markers filled / open by panel**: as above, with filled markers in panel 1 and open markers in
  panel 2 (crosses, X, plus and stars have no open form).
* **Same in every panel**: the panels are drawn alike and only their names tell them apart.

Samples are matched by their place in the panel (in the order they are listed), not by name, so "EV" and
"EV + drug" or "pRE" and "pRE_phage" pair up however they are named. Change a sample's colour or marker in the first
panel and the matching sample of every panel follows. A sample shown in every panel (a control) keeps its own style; with one curve per panel (*Each sample its own
panel*) there is nothing to pair, so every sample keeps its own colour. A panel's own sample styles (9.4) still apply on top. The sidebar and saved settings keep each sample's own style, so
switching back to *Each sample its own style* brings it back. The legends, the legend key and the legend text follow
what is drawn.

## 10. Journal size and the size bar

Open **Journal Figure Preset**:

![Journal Figure Preset](tutorial/17_journal_preset.jpg)

1. **Journal**: Nature, Cell Press, ASM, PLOS, Science, or a custom width.
2. **Width**: single column, 1.5 columns, double column, or half of a double column.
3. **Height (mm)** and an optional **Panel label**.
4. **Apply journal preset**: export size, Arial 6 to 8 pt, 0.5 to 0.75 pt lines, the colour-blind-safe palette and the
   legend inside the panel. Everything it sets stays an ordinary control you can change.

The app starts in this standard. **Legacy look** and **N4 paper look** restore older looks; **Band style**,
**Presentation slide** and **PDF vector** are one-click styles for other uses.

The panel itself has a fixed size (65 x 65 mm by default), and the figure is sized around it, so the plotting area is
identical in every figure you make. The size bar reports the result and whether it fits a column.

---

## 11. Export: images, bundles and batches

Open **Plot Dimensions & Export**:

![Plot Dimensions & Export](tutorial/18_export.jpg)

* **Format**: SVG (editable in Inkscape or Illustrator), PDF, PNG, TIFF (LZW) or JPEG. **DPI** applies to PNG, TIFF and
  JPEG (600 by default); the file records it.
* **Figure background**: *White*, or *Transparent* so the figure (and its legend) can sit on a coloured slide or
  poster. It applies to SVG, PNG, PDF and TIFF, to each panel on its own and to the legend key; JPEG has no
  transparency and stays white.
* **Download Image**: the figure at its true size. The file name carries the size, e.g.
  `lysis_curve_main_77x74mm.svg`.
* **Name every file before it saves**: every download button opens a small **Save as:** box with the usual name
  selected. Type a name and press Enter (or Save); Esc or Cancel stops the download. The extension (`.svg`, `.zip`
  ...) is added for you, and characters a file name cannot hold are replaced. The name is used for that one download.
* **Copy figure** (or right-click the figure > **Copy Image**): paste straight into PowerPoint, Word or Slack.
* **Copy data** (in the same Quick save bar): the numbers the figure draws, tab-separated, ready to paste into Excel or
  Prism. On the **Data** tab, **Copy data** copies the whole table; above any statistics table, **Copy table** copies it.
* **Download figure bundle (.zip)**: everything a submission needs: the figure (SVG + PDF), the composed figure,
  the legend key, `settings.json`, the tidy source data, summary statistics, curve metrics, the legend text, the methods
  text and a README.
* **Download all figures (.zip)**: an SVG and a PNG of every figure the app can draw from your data, plus the legend
  key, the legend text and the methods.
* **Batch export** (same section): tick the outputs you want (figures, the legend key, CSV tables, notes) and one format
  and size for all.
* **Quick save** (the bar above the main figure, each analysis figure, the composed figure, Compare and the fit, Q-Q,
  area and residual views): **Image**, **Legend key** and **Legend TXT** in the format chosen there, **Copy image**,
  **Copy key** and **Copy legend text**, a **Figure kit (ZIP)** (the figure, its key and its legend text together) and
  **Every panel (ZIP)**. On a figure split into panels, pick **Whole figure** or one panel first: the image, key and
  text are then that panel's own. Quick downloads save straight away under the usual name; the download buttons in
  the sidebar still ask for a name. **Save to canvas** keeps a frozen copy (preview, caption, ZIP) for this session
  under **Saved on canvas**. Details: [Copy, save and edit figures](CANVAS_EXPORT.md).
* **SVG · Inkscape** (Quick save, when the R package xml2 is installed): an SVG whose text edits as text in Inkscape at
  the same point sizes; **SVG · standard** is the usual one.
* **Edit text** (beside Quick save): every title, axis title, legend title, panel label, panel text and sample name of
  the figure in one dialog. **Revert** undoes one field, **Cancel** all of them; **Apply changes** (or Cmd/Ctrl+Enter)
  sets them. Select characters and use the buttons (or Cmd/Ctrl+B, Cmd/Ctrl+I) for bold, italic, sub- and superscript.

**On-screen Preview**: *True export size* shows the figure exactly as it will print (recommended); *Fit the preview to
the panel width* scales it to the screen.

---

## 12. Save, reload and reset your settings

### Save the whole project (one file, no data upload next time)

![The Project box: Save project and Open project, with a project just opened](tutorial/43_project.jpg)

* **Save project** (top of *Save / Load Settings*, or the **Save the project** link under the file picker) writes one
  `.kcproj` file holding **the data and everything you did with it**: the data as loaded and as edited on the Data
  tab, the time column, the samples shown, excluded replicates and time points, the time filter, every setting and
  sample style (names, colours, markers, groups, panels and each panel's settings, label positions, notes), a loaded
  colour map and the Compare tab's second file.
* **Open project** (in the same box, or simply choose the `.kcproj` in the main **Choose CSV or Excel file** picker)
  restores all of it in one step: you do not upload the data again. A note says what was restored.
* The data stays inside the file exactly as it was (repeated replicate names, every digit), so **Revert to loaded**
  on the Data tab still goes back to the original numbers.
* Send a `.kcproj` to a colleague and they open the same figure, with the same data, in their copy of the app.

### Settings only

![Save / Load Settings](tutorial/21_save_load.jpg)

* **Save Settings** writes a `.json` file with every visual setting: axes, labels, error bars, fonts, legend, panels,
  dragged label positions, and each sample's colour, marker and line (by sample name).
* **Load Settings File** applies it to any dataset: samples with the same names get their styles back. Your data,
  sample selection and time filter are never touched. A settings file from the older lysis-curve-app also loads.
* **Clear & Reset** (asks first) returns everything to the journal standard.
* **Load colour map (CSV)** gives named samples fixed colours (see section 8).

> **Recipe.** Style one figure exactly as you want it, Save Settings, and load that file for every new experiment: the
> figures of a paper then match without any manual work.

---

## 13. The Data tab: check and edit the numbers

![The Data tab](tutorial/22_tab_data.jpg)

* **View & edit**: the data as loaded, one column per replicate. Double-click a cell to edit it, press Enter to apply;
  empty a cell to drop that single reading. Figures, statistics and metrics refresh at once. **Revert to loaded** undoes
  all edits; **Download current data (CSV)** saves the edited table.
* **Enter data**: paste or type a small dataset by hand.
* Replicates can be excluded (they stay visible as hollow grey circles when replicate points are shown, and no longer
  enter any mean).

---

## 14. Analysis figures

![The Analysis figures tab, metric summary](tutorial/23_tab_analysis.jpg)

**Figure** chooses one of about twenty figures from the same data: the metric summary (replicates and mean per
sample), the specific growth rate, normalised OD, the separation from a reference, replicate overlays, curve landmarks
and phases, the MOI dose-response, heatmaps, the metric explorer, OD at chosen times, time to an OD threshold, the
fraction lysed, per-time comparisons, AUC and the rate of OD change. **Download this figure alone** under the figure
saves the one shown (e.g. *AUC per sample*) on its own.

Since v2.48.0 the figure is right under the **Figure** menu and its options are below it; the figure stays in view
while you scroll through them (untick *Keep the figure in view* in the sidebar to turn that off). The picture above
shows the earlier layout, with the options first. **Slope fit** draws the lines of *Statistics > Slopes* on the curves.

**AUC per sample in your panels.** If the lysis curve is split into panels, the AUC figure is drawn as the same panels
(tick or untick *Draw the main figure's panels*): each panel shows its own samples, all panels share one area axis that
starts at 0, and the sample names are kept horizontal (a long name goes onto two lines; names that still do not fit are turned 45°).
In Quick save pick **Whole figure** or one panel, or **Every panel (ZIP)**. A metric summary of a single metric (for
example the peak OD or the time to lysis) follows the panels in the same way. To change the axis title, the range or
the tick step, open **This figure's own settings**, or click the title on the figure.

They share the main figure's fonts, colours and size, so panels from here line up with the main figure. Each has
**Copy figure**, **Download figure**, **Download legend key** and **Download statistics (CSV)**. For the metric summary:
pick the **Metrics**, the **Statistics** test (Welch t / ANOVA + Tukey and others), significance marks against the
reference sample, the style (dot plot, bars, box, violin) and optional significance brackets.

Each analysis figure has its own **frame** (open L, boxed, bottom only, left only or none, or the main figure's),
**grid** direction, **ticks** (direction, length, shown or not), axis and curve weights and text sizes; they apply to
that figure only. **Match main plot box** (fixed size) gives it the plotting box of one main panel, so it lines up in a
layout. **Square plotting boxes across figures** (Axis Settings) keeps every plotting box square, in either size mode.
The **AUC** figure starts with one dot per replicate, the mean and the interval (bars stay if a file saved them), keeps
its page at the journal size unless you untick **Keep the whole AUC figure at journal width and height**, and puts the
sample names on the left from six samples (**Sample labels**: Automatic, On the left, Below). When the sample names are
so long that the panel would get less than 40 % of its set size on that page, the figure is drawn larger than the page
and the panel keeps its size (a message says so); shorten the names or put them below to stay on the page. When a replicate's AUC window
is clipped (a time window you set runs past its readings, or it stops before the end of the run), the stars are hidden
and the note under the figure says which.

---

## 15. Compose a multi-figure layout

![The Compose figure tab](tutorial/24_tab_compose.jpg)

Tick the panels in the order you want them (the main curve, *one panel per group*, any analysis figure, the fitted
curves, the compare figure), pick 1 or 2 **Columns**, and **Download composed figure**. Text stays at 6 to 8 pt, and
the panels are lettered a, b, c (or A, B, C) automatically. **One panel on its own** picks one of them (e.g. "c. AUC per
sample") and **Download this panel alone** saves it at its size in the composed figure, without its letter.

Every composed panel is the size of the main figure's panel (65 x 65 mm in the journal standard) and the panels line
up: rows by their top edge, columns by their left edge, whatever kind of figure each one is (v2.29.3). Each key sits
inside its panel. Four figures are the exception, because a key inside would cover what they show: the curve
landmarks and growth phases (a long key with a second block of entries) and the two heatmaps (a colour bar) keep
theirs beside the panel. *OD at chosen times* puts its key inside when a corner is free of bars and beside the panel
when bars fill every corner.

**Keys clear of the curves (v2.49.0).** With the legend position *Inside: emptiest corner (auto)* or *a clear spot*, a
key that would cover what its panel draws moves to a clear place inside the panel, in up to three columns, and a name
too long for the panel is wrapped onto lines. A panel can be busy everywhere (six normalized curves; growth rates with
their bands). If another panel of the figure names the same samples in the same colours, the composed figure then
leaves that panel's key out, so the samples are named once, where there is room. If no other panel does, the key
stays where it covers the least. The note under the figure says which panels this happened in. A panel downloaded
alone keeps its key, and a corner chosen under **Legend position** shows the key in every panel.

---

## 16. Compare two datasets

![The Compare tab: a second dataset overlaid with dashed lines](tutorial/25_tab_compare.jpg)

Load a **Second dataset** (e.g. a repeat experiment), or type / paste it under *Or type / paste the second data* (the same table as Data > Enter data). Samples are matched by name; the yellow box lists which samples
are in one, the other or both. Draw them **Overlay** (one panel; the second dataset dashed or lighter) or **Facet** (one
panel per dataset), choose which samples of the second dataset to show, and name the two datasets. A second file with
no sample in common still draws (two different experiments).

---

## 17. Dashboard, Statistics and Curve fitting

**Dashboard**: four small figures at once (the lysis curve, the specific growth rate, normalised OD and the metric
summary), to see a dataset at a glance.

![The Dashboard tab](tutorial/26_tab_dashboard.jpg)

**Statistics**: everything the reports and CSV files contain, in one place: summary statistics per time point, curve
metrics (from the mean curve and per replicate), curve phases, replicate comparisons, OD at chosen times, time to a
threshold, the all-metrics comparison and bootstrap intervals. Each table downloads as CSV, and the **Methods**
paragraph for the reports is drafted and editable here.

![The Statistics tab](tutorial/27_tab_statistics.jpg)

**Is a treatment different from the control?** Open *Statistics > Treatment comparison* (the first section). Choose
the control (your untreated or uninfected sample; it is the same setting as the reference sample under Stats &
Reports) and what to compare: area under the curve (overall growth), peak OD (highest growth), time of peak (when the
OD starts to fall), lysis onset (the first drop after the peak), lysis complete (the time the OD falls below 0.1),
μmax and more. Each selected sample is compared with the control on the per-replicate values, and the section gives
one sentence per comparison, for example *"AUC: Phage MOI 10 lower than Uninfected by 86 % [Welch t, p (Holm) =
0.00074 \*\*\*]"*, with the significant ones in bold, and the table behind them (means ± SD, the difference and the % change
with 95 % confidence intervals, p and the Holm-adjusted p). *Treatment effects vs the control* under Analysis figures
draws it.

- A control that never lyses is not dropped: *Reached* says how many replicates got to the event, and the times are
  compared by an exact log-rank test that counts the others as not reached by the end of the run. With 3 replicates per
  sample that test cannot go below p = 0.1 (the sentence says so). When every treated replicate lyses and no control
  replicate does, choose *Compare with the end of the run when the control never gets there*: the treated times are
  tested against the end of the run (one-sample t), and the sentence gives the difference as a minimum ("by at least
  320 min"). Plan 4 or more replicates when you can.
- An uninfected culture near the reader's ceiling wobbles a few % below one high reading. Such a dip is not lysis: a drop
  must reach 20 % of the peak (*Lysis must fall at least this far below the peak*, Stats & Reports). The note under it
  names any sample it stops from being scored as lysing; type a lower value for a partial-lysis phenotype.
- Time of peak ("when the OD starts to fall") counts only on curves that fall; on a plateau it is "not reached".
- A sample whose readings stop after it lysed (later readings removed) has a short AUC. Tick *Carry a curve whose
  readings stop early at its last reading to the end of the run* to give it the same span as the others.
- The AUC is set once, under *Area under the curve* (baseline, time window): every table, figure and test uses it.
- *Mark significance vs the control* puts the comparison's stars on the metric summary and AUC figures (the same test
  and settings as the table), and "n.r." under a sample that never reached an event.

**Labelling a figure.** *Time Point Markers > Mark events on each curve* puts the time of peak (open down-triangle), lysis
onset (filled down-triangle) and lysis complete (filled up-triangle below the curve) on each mean curve in its colour; the
legend text says what they are. An extra label (Label Options) can point at something: `phage added -> 60, 0.5` draws an
arrow from the label to time 60, OD 0.5, and `lysis -> 120 on MOI 10` to that sample's curve at 120 min. Drag the label;
the arrow follows.
  When the samples were read for different lengths of time, a note says which ones: type a window, or tick *Same
  time range for every curve*, so every AUC covers the same span.

**How steep is a curve between two times?** Open *Statistics > Slopes*. Type *From time* and *To time* (leave both
empty for the whole curve) and choose the scale: *Linear* for OD per minute, *ln* for the specific rate, or the y-axis
scale. You get the slope of each replicate and each sample, and the slope at every time point. With a control chosen
under *Treatment comparison*, the first table compares each sample's slope with the control: the difference, the change
in steepness in %, the p-value and the result in words (*falls faster*). The window only chooses the readings the line
is fitted to; the curve on the figure is not cut.

**Curve fitting**: logistic, Gompertz and Baranyi growth models fitted up to the peak (or the whole curve) on the mean
curve or each replicate, with the best model by AIC drawn, confidence or prediction bands, lysis-decay fits, the
exponential-growth window and parameter intervals. Fit warnings (too few points, poorly determined parameters) are
listed above the figure.

![The Curve fitting tab](tutorial/28_tab_curve_fitting.jpg)

The full formulas and methods are in the *Metrics reference*, *Statistics reference* and *Fits and extraction* guides
(Help tab).

---

## 18. Notebook, reports and slides

**Experiment Notebook** records the experiment (ID, date, host strain, phage or plasmid, MOI, medium, temperature,
replicates). It feeds the legend text, the methods text and the reports, and downloads as text or a CSV row:

![Experiment Notebook](tutorial/19_notebook.jpg)

**Stats & Reports** downloads the statistics tables and builds the reports:

![Stats & Reports](tutorial/20_stats_reports.jpg)

* **HTML Report (single file)** and **PDF Report (multi-page)**: the figure, the legend text, the statistics, the curve
  metrics, the methods and the data-quality flags.
* **Download PowerPoint (.pptx)**: editable vector figures, one curve added per slide (for talks).
* **Download Animated GIF**: the samples appear one after another. Click them in **Order the samples appear in** (the
  rest follow in legend order); **Each line** appears whole or is drawn along time; **Hold the finished figure** pauses
  at the end. With the figure split into panels (a legend in each), the GIF is that figure as exported, or one panel of
  it, filled one sample at a time in every panel or panel by panel. The GIF is as large as its largest frame, so later
  frames are never cut off, and a line drawn along time takes its replicates with it. Each panel can also be downloaded
  on its own under **Download Image** (**One panel on its own**, with that panel's legend key and legend text starter
  beside it, or every panel as its own file in a ZIP that also holds each panel's key and legend text). GIF settings in
  a settings file or project are kept even if the GIF section has not been opened yet.

---

## 19. Help inside the app

![The Help tab](tutorial/29_tab_help.jpg)

The **Help** tab holds a one-screen summary of where every label is set, and all the guides, this tutorial included
(click a guide to open it). Most controls also carry a one-line note under them.

---

## 20. Recipes

**A journal figure in five minutes.**
1. Load the file; check the green summary box.
2. Rename the samples in the Quick edit strip (markup for gene names: `*mltG*`).
3. Choose colours and markers (Variable Styling), or load your colour map.
4. Set the error measure (Error Bars / Shadow).
5. Download Image as SVG, and copy the legend text from the Legend text tab.

**One panel per phage, each with the control, for a full-page figure.**
1. Panels > tick *Split the lysis curve into panels*.
2. *Each sample its own panel*; *Show in every panel*: the control.
3. *Panel letters*: A, B, C; *Panel size*: Fit a double column.
4. Download Image. The legend text lists each panel's samples.

**Panels that each look different.**
1. As above, then *Legends*: A legend in each panel.
2. Open a panel's block below the menu: title, legend place, axis ranges, hide error bars...
3. *Samples in this panel*: click a sample to restyle it in that panel only (or click its name in that panel's legend on the figure).

**The panels are panel A of a bigger figure.**
Type `A` as the Panel label and choose letters *1, 2, 3* (drawn as A, then 1, 2, 3), or choose *A1, A2, A3*.

**The same style for every experiment.**
Style once, Save Settings, then Load Settings File on each new dataset. For the colours, markers and names of the
samples, keep a colour scheme (section 4): it is applied by itself to every file you load.

**Figure + statistics for a paper.**
Download figure bundle (.zip): figure, legend key, legend text, methods, statistics and source data in one file.

---

## 21. Troubleshooting

| Problem | What to do |
|---|---|
| A sample is missing from the figure | Check *Select Samples* (Variable Styling), the *show* box in the strip, and, with *Pick the samples for each panel*, that it is picked for a panel. |
| Error bars are missing at some points | n = 1 at that time point (no spread); or the bar is shorter than the marker (keep *Show bars shorter than the marker* on, the default); or the bar fell below a log axis' floor (switch on *draw bars that cross zero*). |
| The figure is wider than the journal column | The size bar says so. Move the legend inside, shorten names, or for panels use *Panel size: Fit a double column*. |
| Text looks huge on screen | The preview shows the true print size scaled to the screen; the exported file is correct. Use *True export size* to check. |
| Two samples share a colour | Since v2.26.1 the palettes no longer repeat: samples past the eighth (twelfth for the default colours) get further distinct colours (purple, maroon, grey, olive, navy, magenta ...). Two samples that still look alike were most likely given the same colour by hand or by a colour map: set the colour in Variable Styling. Only Okabe-Ito's first eight colours are colour-blind safe, so with more samples give them different markers or line types too. |
| Floating labels or extra labels are not drawn | With *Split the lysis curve into panels* and *One legend for all panels*, the ordinary legend is used; a note under the menu says so. With a legend in each panel the names are dragged in each panel; extra labels are not drawn on panels. |
| A settings file reports "wrong type" settings | Those values could not apply to a control (e.g. from a much older version); everything else was applied. |
| The app does not start | Run it once from RStudio to see the message; usually a package is missing: `install.packages("name")`. |

More detail for every control is in the [User guide](USER_GUIDE.md), the
[labelling tutorial](LABELLING_HOWTO.md), [Figure styling and markup](STYLING_AND_MARKUP.md),
[Data tab and transforms](DATA_TAB_AND_TRANSFORMS.md), [Compare, presets, exports](COMPARE_PRESETS_EXPORTS.md) and the
[README](../README.md).
