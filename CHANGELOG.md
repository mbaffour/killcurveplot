# Changelog

## v2.52.1 — 2026-12-28

**Click a sample's name in a panel of the AUC figure or the metric summary and edit it for that panel.**

- **Fixed: the editor was about the wrong colour.** With a legend in each panel, a sample can have its own colour, marker
  or name in one panel. The main figure's names open that panel's settings. In the AUC figure and the metric summary the
  same click showed the sample's colour in all figures, and a change of colour changed it in every one. It now shows
  what this panel draws and changes this panel only, in both figures. This holds for names under a panel, slanted or
  not, on its left, and in its key on any side.
- **Fixed: a name given to a sample in one panel only could not be clicked in these two figures.**
- **Fixed: a name that stands on two lines on the axis could not be clicked** (metric summary, time to threshold and AUC
  figure, in panels or not).
- **Fixed: with one legend for all the panels, these two figures still used the colours and names set for single
  panels**, which the main figure does not draw then and whose boxes are off the page. They now look like the main figure.
  So do a panel of the main figure on its own (download, ZIP, animation, composed figure) and the copied data, which used
  the panel's own look when the figure did not (also *one panel per group* in a composed figure while the main figure is not
  split). The settings are kept and are back with a legend in each panel.
- The notice about a figure wider than its journal column blamed the sample names alone. When keys beside the panels take
  the room too, it says so and what helps.

## v2.52.0 — 2026-12-27

**Sample names and legends no longer cut off at the figure's edge; keys clear of the marks in the AUC figure and the
metric summary drawn in panels.**

- **Fixed: a slanted sample name was cut off at the figure's left edge.** When the names under a figure do not fit
  side by side they are slanted, and a long name under the first sample then reached past the left edge of the figure
  and lost its beginning, in the preview and in every export. This happened in the metric summary, time to threshold
  and the AUC figure with slanted names, on their own, as panels and in a composed figure. The figure now grows by what
  the name needs; the panel keeps its size. Of panels in a row only the first needs the room: the names of the others run
  under the panel on their left. Where the width is set, the panels give up the room instead: the AUC figure on the
  locked journal page keeps the page's size (the blank beside a square panel is used first), and panels fitted to a
  journal column keep the column's width. Such a panel gives up to 40 % of the size it has without the room, but never
  goes under 10 mm, nor so narrow that slanted names which stood apart lie on each other. Names that need more than that
  make the figure wider than the column, and a notice says so. A figure whose names end clear of its edge is as it
  was; one whose first name ended within about a millimetre of it is up to 2 mm wider, or its panel stands that much
  further right on the journal page. (With *fit the export size* the figure cannot grow and the name can still be cut.)
- **Fixed: names lying over each other under small panels.** The names under the AUC figure and the metric summary in
  panels fitted to a journal column were laid out for a panel of its full size (65 mm), so under the 28 mm panels of a
  column names of nine letters or more lay over one another. They are laid out for the size the column gives the panels
  now: on two lines, or slanted. Names on the left of the AUC panels, which can take most of a narrow column, are slanted
  under the panels instead when they would leave the panels less than 20 mm (with the names placed automatically). A
  figure's own tick text size counts too: the metric summary and time to threshold were laid out for the general size.
- **Fixed: a legend outside the panel could be cut off at the figure's edge.** A legend under, above or beside the
  panel is centred on the panel, and a panel is rarely in the middle of its figure, so the last names of a legend
  underneath could lie past the right edge, in the lysis curve and the analysis figures alike, also with short names.
  The legend, with the frame round it if it has one, now moves by what it needs to stay inside, to a millimetre from the
  edge; a legend that ends clear of the edge stays where it is (one that ended within a quarter of a millimetre of it
  moves by about a millimetre). One with a name longer than the figure starts at the
  figure's edge, so its keys and the start of the names are seen (the end is still cut). On the AUC figure's journal page
  a legend underneath kept its one or two rows however long they were; it now takes the rows the page's width holds, and
  the downloaded key has the same rows.
- **The AUC figure's journal page.** When whole names and the key leave the panel less than 40 % of its set width or
  height, the page is given up: the figure is drawn larger than the page with its panel at full size, and the notice says
  so. This was the rule for a square panel and now holds for one that is not square too; that one also gives the page up
  rather than get so narrow that names which stood apart lie on each other. The key is not taken off to make room for the
  names, and the notice that a key was moved off the page is given only when it was.
- **Fixed: empty rows under a key.** A key that no number of rows could make short enough, such as one with a long legend
  title beside its names, was given sixteen rows, most of them empty (5 cm of blank paper). It now takes at most one row
  for each name, and no more rows than make it shorter.
- **Fixed: a wide number at the right end of the time or value axis** lost its last digit at the edge of the figure.
- **AUC figure and metric summary in the main figure's panels: a panel's key clear of its marks.** With *Place the
  key on the figure* ticked and the legend inside (*emptiest corner* or *a clear spot*), a panel's key went to the
  corner holding the fewest marks, which could still lie over a mean bar or a sample's points. Now, as in the main
  figure's panels and in a composed figure:
  - the key moves to a place inside the panel that is clear of what the panel draws: anywhere clear in one column,
    then two or three columns, then its names on more lines (a long name wrapped; clicking either line still opens
    that sample's editor);
  - it is measured at the size the panel is drawn at, and a mean bar, a box or the caps of a whisker count over their
    whole width (the key used to be judged against the sample's centre only);
  - with no clear place the key goes where it covers the least, and a panel whose samples another panel names in its
    own key does not draw its key in the figure; downloaded on its own it keeps it. A note under the figure says
    which panels; there is no pop-up.
  - the downloaded key of each panel is the key that panel shows (columns and wrapped names included), and the legend
    text names every sample on one line.
  - Left as they were: the key switch off (the default), a legend beside or under the figure, a legend place set for
    the figure itself, and a panel of more than four samples (its key stays beside the panel).

**How it was checked.** Synthetic data. `tests/test_v252_auc_panel_keys.R` (36 checks): how far a name reaches past the
edge before and after, and that the panel and a figure with short names keep their size; in the panels, the marks under
each key before (more than none) and after (none), also in the drawn picture and for dots, boxes and violins, the size
the keys are measured at against the size the panels are drawn at, the downloaded key against the key on the panel, the
legend text, and what must not change. The rule for a panel with no clear place is checked on panels marked by hand: no
data with four samples or fewer was found that leaves a key no clear place in a panel of the usual size.
`tests/test_v252_real_figures.R` (36 checks) draws the real figures with long names (alone, on the locked page, fitted to
a column, at the size of the export, with the legend underneath, above and beside) and looks at the picture's edges for
anything cut off; it also covers what must stay as it was, keys in two columns in every style and the click on a wrapped
name. `tests/test_v252_fitted_panels.R` (22 checks) draws panels fitted to a journal column with short and long names,
one name or several under a panel: the figure as wide as the column, no name cut, covered or over another, the panels'
smallest size, and the notice when the names need more than the column.

Every figure of the five demo data sets was also exported from v2.51.0 and from this version in six set-ups (as it opens,
in panels, after the journal preset, with the legend underneath, with it beside the panel, at the size of the export):
528 of the 560 files are identical. The other 32 were looked at one by one: in each a legend or an axis number was cut off
at the figure's edge, and now it is whole with 0.9 mm or more blank beside it. Sixteen figures with long names or a legend
underneath were exported as PDF as well and measured in the same way.

Redrawing takes as long as before (a lysis curve 0.1 s, the AUC figure 0.2 s, four AUC panels 1.2 s, with a key in each
2.3 s), with one exception: where a key under the AUC figure now takes the figure off its journal page, on which it was
cut off before, the figure is drawn again at its own size (0.2 to 0.4 s before, 0.5 to 0.9 s now).

## v2.51.0 — 2026-12-26

**Undo for the changes one click makes, and the legend key in the PowerPoint.**

- **Undo.** *Clear & Reset*, *Load Settings File*, picking a colour palette, applying a colour scheme, the journal
  preset, the one-click looks (band, slide, PDF vector, legacy, N4), *fit to the journal target* and *reset label
  positions* each change many settings at once, and the only way back was a settings file saved beforehand. Each of
  them now keeps the settings as they were, and **Undo** puts them back: every setting, every sample's name, colour,
  marker and line (also of samples that are not on the figure at the moment), each panel's own settings and colours,
  each analysis figure's own settings, the picked panels, dragged labels and dragged legends, and what *Clear & Reset*
  takes with it: each sample's time window, night mode, a tick-box group with nothing ticked.
  - The notice that says what was applied has an **Undo** link, and an **Undo: <what>** button stays under *Save
    Settings / Clear & Reset* for later. The last ten changes are kept and are undone one at a time, newest first.
  - A change that did nothing (no scheme chosen, a settings file that could not be read, labels that were never
    dragged) leaves nothing to undo.
  - Undoing a palette pick puts the palette menu back as well as the colours.
  - A settings file that already shows a notice (an older format, values out of range or of the wrong type) still
    shows one notice: that notice carries the **Undo** link.
  - Settings that are not in use at the moment are left as they were: the picked panels while the figure is split
    another way, and the boxes of panels that are not shown.
  - Undoing a slide look also forgets the pre-slide style that look had taken, so *Restore pre-slide style* cannot
    bring back an older state afterwards.
  - It lasts for the session and is not written into settings or project files, and loading new data or a project
    empties it. Data, the sample selection and the time filter are not part of it: none of these changes touches them.
  - A settings file with a few values it could not use is applied all the same and can be undone; one that could not
    be read at all changed nothing and leaves nothing to undo.
  - One thing looks different afterwards and draws the same: in *Variable Styling* a sample's colour comes back as a
    custom colour with its hex code, also where a named colour had been chosen from the menu.
  - The reset dialog no longer tells you to save a copy first.
- **Fixed: per-panel settings lost when settings were read with Panels off.** A panel's own boxes (title, legend
  place, limits, each sample's style in that panel), the picked-panel boxes and an analysis figure's own boxes keep
  their value after they leave the page, and a box that exists wins over what is stored. So a settings or project file
  read while Panels was off (for one, straight after *Clear & Reset*) came back with the panels' earlier values, or
  blank ones, instead of the file's; and after *Clear & Reset* with Panels off, turning Panels on again brought the old
  per-panel settings back. Whenever the stored settings are replaced, what is stored now wins until a box is changed
  again. A settings file that names no picked panels still leaves the picked panels alone, as before.
- **Fixed: a colour picked inside a panel survived a palette or scheme with Panels off.** The notice counted it as
  cleared, and it came back when Panels was turned on again. It is cleared now.
- **PowerPoint: a legend key slide.** The deck had the figure building up sample by sample and nothing that named the
  samples when the figure's own legend was off, at the line ends or inside the panels. After the last figure slide
  there is now a slide with the **legend key** (every sample with its colour, marker, fill and line as drawn, in the
  figure's font, the same key as *Legend key*) and the **legend text starter** as an ordinary text box to edit (12 pt,
  smaller down to 8 pt for a long legend). The key keeps its own size and stays editable; a key larger than the slide
  goes in as a picture scaled to fit. It is there in Panels mode and with the legend off; the notes slide, when
  ticked, still comes last.

How Undo was checked: in the browser, on the demo data split into panels with a renamed sample, a picked colour, a
colour picked inside one panel, a panel title, a legend title and a dragged legend: each change was applied, Undo
pressed, and the figure compared with the one before. It was identical after *Clear & Reset*, a palette pick, the
journal preset and the band, slide, PDF and legacy looks, with *each sample its own panel* and with *pick the samples
for each panel*; two changes in a row were undone one at a time. With one sample taken off the figure, a time window
set and night mode on, *Clear & Reset* and a palette pick were undone, and the figure was identical again both
without that sample and after putting it back. Every control on the page was also compared before *Clear & Reset* and
after Undo, starting from the legacy look with those changes on top: of the 526, the reset changed 54 and Undo put all
of them back except the way a sample's colour is shown in *Variable Styling* (above).

Tests: `tests/test_v251_undo_pptx.R` (48 checks: the kept settings, the list of ten, what leaves nothing to undo, the
stored value winning over a box that left the page and a typed value counting again, the picked panels, a sample that
is not selected, panels that are not shown, where the key and text go on a slide, and the key slide of the deck with a
legend, without one and in Panels mode, each shape's place read from the slide). A test session has no page, so the
identical-figure check is the browser's; the file takes about ten minutes (every step redraws the whole app). `tests/test_v222_compare.R`: the deck has one more slide.

## v2.50.1 — 2026-12-26

**The handle that drags a legend covers the legend only.** With *each sample its own panel*, every panel's title is a
sample's name. The page marks such a title as that sample, so a click on it renames the sample, and it then took the
title for an entry of the legend as well.

- **One legend for the figure.** The handle reached from the legend up to the panel titles and across the figure, so a
  drag started far from the legend and the legend could land above the panels. The corner that sets the columns
  counted six entries for three samples. The handle is now the legend's own box, a drag puts the legend where it is
  dropped, and the corner counts the legend's entries.
- **A legend in each panel.** Each panel's handle covered its title as well as its legend. It is now the legend's box.
- **A panel with its legend switched off**, or with the names at the ends of the lines, had a handle on its title that
  moved nothing. It has no handle now.
- **A name wrapped onto lines in a legend** (a long name in a panel, since v2.49.0) was not recognised as that sample:
  a click on it did nothing, and a legend holding only wrapped names had no handle, so it could not be dragged. The
  lines are now that sample: a click on either line opens the sample's editor with the whole name, the legend has its
  handle, and the wrapped name counts as one entry for the columns.
- A click on a panel's title still opens that sample's editor.

How the page tells them apart: the legend's names are the ones that start inside the legend's own box; a title is in
none. On the lysis curve every legend has its box, so a name in no box is never an entry. An analysis figure's key can
be drawn without a background; every name is kept there, as before.

Tests: `tests/test_v2501_drag_handle.R` runs the page's own functions in node on the layouts of the demo data as the
browser reported them (skipped where node is not installed), and checks the page script uses them for both kinds of
legend. No figure changes: this is the page's script only.

## v2.50.0 — 2026-12-25

**Keys clear of the curves in the main figure's own Panels mode** (*Split the lysis curve into panels*). v2.49.0
checked the panels of a composed figure and the analysis figures; the lysis curve split into panels was left out.

- **A legend in each panel** (the default). With six samples in one panel the key sat in the corner with the least
  data and still covered curves. Each panel's key is now measured against what that panel draws, at the size the panel
  is drawn at (full size, a share of the panel area, fitted to a journal column, or fitted to the export size). A key
  that covers something moves to a clear place inside its panel, in up to three columns; a key wider than its panel has
  its names wrapped. A key that covers nothing is not moved. A panel with a legend place of its own (a corner, a side,
  a dragged key) or its own columns keeps them, one column included: the corner of a key dragged back to one column
  stays at one.
- **A panel with no clear place** (six curves on a linear axis). As in a composed figure: when another panel of the
  figure names the same samples, the figure leaves that panel's key out, and otherwise the key stays where it covers
  the least. Two panels of one figure are compared by the whole key entry (colour, marker, fill, line type), so a
  sample given another marker in one panel keeps both keys. A note under the figure says which panels (no pop-up).
  One panel downloaded on its own, the ZIP of every panel, the downloaded key and the legend text are unchanged: every
  panel keeps its key there.
- **GIF frames** of a panel take the finished panel's key place, columns and wrapping, and a frame of the whole figure
  leaves out the keys the finished figure leaves out, so nothing moves or appears between frames.
- **One legend for the figure.** The single key sits in a corner of the block of panels; the corner was chosen from a
  rough box. The real key is now measured against everything the block of panels draws. A key that covers nothing
  stays in its corner. If it covers something it goes to a clear place inside the block, in two or three columns when
  one does not fit; the key never lies across two panels. If no place inside is clear the key goes beside the block of
  panels, as it already did for a key of more than eight entries (at a fixed panel size the panels keep their size and
  the figure grows; fitted to the export size, the panels give up the room). A corner chosen under Legend position and
  a key that was dragged are kept. *Legend columns* at 1 still means automatic for this key, as since v2.40.0: set two
  or more to choose.
- **Lysis curve panels in a composed figure** get the same check, so the composed figure's note covers them too.
- **Redraw time.** Measuring each panel's key as drawn takes about 0.1 s a panel, more for a panel whose key has to
  move. To keep that from adding up, the finished panels are built once per change for everything that asks for them
  (the figure, the legend handles on the page, the keys, the legend text, a download) instead of once for each. A
  two-panel figure with a six-sample panel redraws in about 1.6 to 1.9 s after a change (v2.49.0: about 1.1 s).

Not changed: the AUC and metric summary figures split into panels name their samples on the axis and have no key
unless one is switched on; that key keeps the v2.48.0 rule (the corner holding the fewest marks).

Tests: `tests/test_v250_panel_keys.R` (27 checks, the demo data). Panels whose keys covered nothing render byte for
byte as before (checked on eight Panels mode figures). One older check changed with the behaviour
(`tests/test_v218_features.R`): two 30 mm panels sharing one key used to have the key's names drawn across the border
between them; the key is now beside the block, and the check that the one key sits inside the block uses panels with
room for it.

## v2.49.0 — 2026-12-24

**Crowding in figures.** Found by rendering every figure with six samples, with three, and with one long sample name.

- **A key over the curves** (legend positions *Inside: emptiest corner* and *a clear spot*). The key of a composed
  figure's panel always stayed inside it, in the corner with the least data, and with six samples that corner still
  held curves. The key is now measured against what the panel draws. When it covers something it moves to a place
  inside the panel that is clear, in up to three columns. A key wider than its panel (a long sample name) has the name
  wrapped onto lines of about one length; the downloaded key is wrapped the same and the legend text keeps the name on
  one line.
- **A panel with no clear place for its key** (busy everywhere: six normalized curves, growth rates with their bands).
  If another panel of the composed figure names the same samples in the same colours, the figure leaves that panel's
  key out, so the samples are named once, where there is room. Of several such panels with no clear one beside them,
  the one whose key covers the least keeps it. If no other panel names the samples, the key stays inside where it
  covers the least. The note under the composed figure says which panels (no pop-up). Each panel downloaded alone,
  the ZIP of every panel and the downloaded keys are unchanged: every panel keeps its key there. A corner chosen
  under Legend position shows the key in every panel. Panels keep their size.
- **The same check on an analysis figure on its own** (one column there): a clear place inside, else the key goes
  beside the panel, which keeps its size. A key that covers nothing is not moved, and a place you chose (a fixed
  corner, a dragged key, the figure's own legend setting) is kept.
- **Per-time comparison, long names.** A 38-character name took the whole panel for its end label and squeezed the
  curves into a sliver at the left edge, with the tick labels printed over each other. End labels now take at most
  45 % of the panel: a longer name is wrapped onto lines, and the labels are stacked by the lines each has.
- **Per-time comparison, stars.** Stars of several samples at one time point were printed over each other where the
  curves run together (lysed cultures at the floor). At each time point they are stacked, lowest curve first, clear of
  the markers of every curve at that time.
- **Separation from the reference.** Its asterisks are stacked the same way where curves coincide.

Tests: `tests/test_v249_crowding.R` (49 checks, the demo data). The other figures render byte for byte as before
(checked on 23 figures with six samples, 23 with three and 12 with a long name).

## v2.48.1 — 2026-12-24

**Figure fixes from the review of every figure.**

- **AUC with long sample names**: a 34-character name shrank the panel to a third of the page, and a longer one left no
  panel at all. When the names leave less than 40 % of the panel's set size on the journal page, the figure now grows
  instead and the panel keeps its size (a message says so). Short names stay on the journal page as before.
- **Time axes**: the analysis figures with time on the x axis (growth rate, dOD/dt, normalized, difference, replicate
  overlay, landmarks, phases, fitted curves, lysed fraction, per-time comparison, slope fit, OD heatmap) are ticked as the
  main figure: its typed tick interval, else its automatic rule (0 / 60 / 120 ...). They used ggplot's own ticks (0 / 50 /
  100), so the panels of a composed figure disagreed. A figure's own *tick step* still wins; the small multiples keep
  three ticks per panel.
- **Per-time comparison**: the end labels are stacked in the order of their curves' ends, at least one line apart (labels
  of curves that end together were printed over each other), following the figure's own panel height and y range. No tick
  is drawn past the last reading, with the main figure's step or the figure's own.
- **Phenotype heatmap**: turned column names are one line each (two-line names ran into each other). With more than four
  metrics the figure is about 6 mm taller for it.
- A short time axis with no multiple of the tick step inside it gets ggplot's own ticks. A typed step could stop such a
  figure with an error; the main figure's step is used only where it gives at least two ticks.

Tests: `tests/test_v2481_figure_fixes.R` (18 checks, the demo data). Two older legend-key tests follow v2.48.0's legend
text and its two new axis-named figures; the stored size of the phenotype heatmap in `tests/test_v222_hardening.R` is the new one.

## v2.48.0 — 2026-12-24

**An improvement round: the page, the figures and the metrics.** Found by a click-through and two reviews (figures, metrics).

*Metrics*
- **Lysis rate, 10–90 % of the drop** (`lysis_rate_10_90`): 0.8 × the OD drop / the time the curve takes to go from 10 % to
  90 % of the drop. The existing lysis rate is a line from the peak to the lowest later reading, so a long flat tail after
  lysis makes it smaller: the same lysis read for 300 or 720 min gave rates 11-fold apart, and the built-in MOI series was
  ranked backwards. The new rate does not move with the run length. A positive number (OD lost per time unit).
- **Lysis duration, 10–90 %** (`lysis_duration_10_90`) and **Lysis rate constant** (`lysis_rate_constant` = ln 9 /
  duration, per time unit): the constant equals k for an exponential fall and does not depend on the culture's density, so
  samples that lyse at different OD can be compared.
- All three are in the metric tables and CSVs, the metric summary figure and the Treatment comparison. The old `lysis_rate`
  is unchanged and still offered, labelled *peak to lowest reading (depends on the run length)*.
- The all-metrics comparison tests every numeric metric, so it gains three rows for samples that lyse; its
  Benjamini-Hochberg-adjusted p-values of the other rows can change slightly for that reason.

*Figures*
- **Slope fit** (Analysis figures): the lines of *Statistics > Slopes* drawn on the curves, on the slope's scale (linear, ln
  or log10). Readings outside the time window are faded, a typed window is marked, and the legend text gives each sample's
  slope. It has its legend key, legend text, own settings and Copy data like every analysis figure.
- **Metric summary**: a control that never reaches an event (marked *n.r.*) keeps its place in the sample order; it used to
  move to the right-hand end, behind the treatments.

*Legend keys and legend text* (a review of every figure's key, key on the figure and legend text)
- **Place the key on the figure** did nothing on the MOI dose-response and the replicate small multiples. Both now have a
  working switch (off until ticked, as for the other figures that name their samples on an axis or above their panels).
- The key of a **composed figure** cut off a panel heading longer than its entries; the key is now as wide as its widest
  heading.
- With its key on the figure, the **AUC**, **metric summary** and **time to threshold** figures put the key top left, over
  the first sample's points. The key now goes to a corner that holds none of the figure's marks, or beside the panel when
  no corner is free.
- **Legend text**: axis names keep their spaces (*A550 relative to Uninfected*, not *A550relative to*); the landmark figure
  names each marker and the phase figure each colour; a sample the figure draws no marker for is not given one; notes that
  point into the app (*No times typed under Statistics > ...*) stay on the page; one *n* when every heatmap cell has the
  same; the AUC baseline is named only when one is set.
- **Separation from the reference**: its asterisks are explained (in the note and the legend text) and sit clear of the
  markers.
- **Dose-response**: the line joining samples of different colours is grey (it took the first sample's colour).
- **Metric summary**: a sample with no value for a metric (the OD drop of a control that never lyses) is named in the note.
- On the Analysis tab, the fitted-curves figure says that its key follows the Curve fitting tab's switch.
- The main figure in panels: a sample given its own look in every panel is described per panel only.

*Statistics*
- Slopes compared with the control: a slope whose confidence interval includes 0 is called **flat** (*flat, the control
  falls*), with no % change of it; a warning when the lines were not fitted over the same readings.
- The sentence about the smallest p of a small Mann-Whitney or log-rank comparison now says it is the unadjusted p.
- Replicate statistics (Analysis figures, the all-metrics table): when some replicates of a sample never reached an event
  (lysed in 2 of 3), a note says they are left out of that test, which overstates the evidence, and points to the Treatment
  comparison, which counts them as not reached.

*The page*
- **Analysis figures**: the figure is now above its options and stays in view while they scroll (when *Keep the figure in
  view* is ticked and the figure leaves room). The options used to fill up to 1300 px above the figure.
- **Start**: *Choose a file* and *Load demo data* buttons where the figure will appear.
- **Dashboard**: the key-metrics rows follow the figure's sample order (the control first), with the new lysis rate and
  duration; the demo menu in the sidebar is no longer cut off.
- **Statistics**: *Find a section* by a word in its title, with *Open all* / *Close all*.

Tests: `tests/test_v248_improvements.R` (47 checks: hand-computed and known-truth curves, the demo data; every analysis
figure with its key switch on and off).

## v2.47.0 — 2026-12-24

**Slopes compared with the control (Statistics > Slopes).**
- **Whole-curve slope compared with the control**: each sample's per-replicate slopes, inside the *From time* / *To time*
  window and on the scale of the section, against the control. The control and the test (Welch's t or Mann-Whitney) are the
  ones chosen under *Treatment comparison*, so they are set once for the whole app; p is Holm-adjusted across the samples.
- The table gives the difference with its 95 % CI, the change in steepness in %, also for two falling curves, and the result
  in words: *falls faster*, *falls more slowly*, *rises faster* (a bare "lower" would be ambiguous for a falling curve).
- With 3 against 3 replicates the Mann-Whitney test cannot give p below 0.1; the note under the table says so.
- **Slope comparison (CSV)**, Copy table, the statistics archive, and a methods sentence once the section has been opened.
- The window only chooses the readings the line is fitted to: the curve on the figure is not cut.

Tests: `tests/test_v247_slope_compare.R` (against `t.test()`, `wilcox.test()` and `p.adjust()`).

## v2.46.0 — 2026-12-22

**Slopes: for each sample's whole curve, and at each time point (Statistics > Slopes).**

*Whole-curve slope*
- A least-squares straight line through every reading of each replicate curve inside a time window (*From time* / *To time*;
  blank = the whole curve), with the standard error of the slope, R², the intercept and the readings used. Per sample: n,
  mean, SD, SEM and the 95 % CI of the replicate slopes, and the mean R².
- Over a whole growth-and-lysis curve one line is a rough summary; set a window to measure one phase. From the peak to the
  trough it is the lysis rate.

*Slope at each time point*
- **Centred difference** (default): the readings either side, so every reading has a slope (the first and last use their only
  neighbour). **From the reading before**: the slope of the segment ending at that reading. **Rolling regression**: a line
  over the smoothing window centred on the reading, the same numbers the dOD/dt and specific-growth-rate figures draw.
- Per replicate, then mean, SD, SEM and 95 % CI across the replicates at each time.

*Scale*
- **As the y-axis** (default): log10 on a log y-axis, linear otherwise. Or **linear**, **ln** (the specific rate; ln 2 / slope
  is the doubling time) or **log10**. On a log scale a reading of 0 or below has no logarithm and is left out (said in the
  notes). The units are written under the tables.

*Exports*
- Four CSV files (per sample, per replicate, per time point, per time point and replicate); Copy table on each table; all
  four in **All tables (archive)**. The tables and a methods sentence join the reports and the methods draft once the Slopes
  section has been opened, so a session that never opens it is unchanged.
- The data stay as they were: no existing metric, figure or export changes.

Tests: `tests/test_v246_slopes.R` (slopes against `lm()`, hand-computed slopes on an uneven grid, and the engine's dOD/dt,
growth rate, steepest decline and lysis rate; the section, settings, CSV files, archive and methods sentence).

## v2.45.0 — 2026-12-17

**Copy the data; better labels on the AUC and metric figures; the AUC figure in the main figure's panels.**

*Copy to paste somewhere else*
- **Copy data** on Data > View & edit puts the whole table as it is now (every row, with your edits) on the clipboard,
  tab-separated: it pastes into Excel, Prism or Sheets as columns, and back into Data > Enter data as the same table.
- **Copy data** in every figure's Quick save bar copies the numbers that figure draws. The lysis curve: one row per sample
  and time point (and panel, when split) with the mean, SD, SEM, n and the ends of the error bar as drawn. The AUC
  figure: the area of every replicate, one column per sample (a Prism column table), and the mean with the error drawn.
  Any other figure: the table it is drawn from, with display names. With a panel picked, that panel's numbers.
- **Copy table** above every table on the page (Statistics, Analysis figures, Curve fitting, Dashboard) copies that table
  as shown. The descriptive summary copies every row, not only the page on screen.
- Computed numbers are copied at 6 significant digits; the data itself is copied as it is.

*Labels and axes (AUC per sample, metric summary, time to threshold)*
- **Sample names never run into each other and are never staggered onto two rows.** They are laid out from their measured
  widths: horizontal under the figure when they fit, a long name on two lines, and turned 45° when they still do not
  fit. The area (or the metric) stays on the y-axis. On the AUC figure, Automatic puts the names on the left only where
  it always did (six or more samples, or a name over 16 characters) and only when they do not fit below; **Sample
  names** also offers below, turned 45°, vertical and on the left.
- **The metric's name is on its value axis**, where a figure in a paper has it, not in a strip above the panel. A metric
  summary of one metric has a real y-axis title (click it on the figure to edit it, or type it under *Y-axis title*);
  with several metrics each name sits beside its own axis (below it for horizontal bars), written as an axis title is
  (A550 with its subscript). Untick *Metric name on its
  value axis* for the old strip.
- **The area axis of the AUC figure starts at 0** (an area has a true zero; a cut axis overstates differences). Untick
  *Start the area axis at 0* for the old look.
- A shortcut in the AUC box opens **This figure's own settings**, where the axis title, range, tick step, text sizes,
  frame, grid and sample order are edited; a title or axis title can still be clicked on the figure.
- The legend text no longer repeats the AUC window sentence.

*The AUC figure, and a metric summary of one metric, in the main figure's panels*
- With the lysis curve split into panels, **Draw the main figure's panels** (on by default) draws one panel of the figure
  for each: its samples under the names and colours they have in that panel, the panel's name as the title, and one
  value axis shared by every panel. The panels are laid out as the main figure's are (columns, letters, sizes).
- Quick save offers the **whole figure, one panel, or every panel (ZIP)**; each has its image, its legend key and its
  legend text, and Copy data follows the choice. The key of the whole figure lists each panel's samples under the
  panel's name.
- Stars are still the comparison with the control; when the control is drawn in another panel the figure note says so.
- As a panel of a composed figure, and in the reports, these figures stay one panel. A metric summary of several
  metrics keeps one facet per metric.
- Settings and projects saved before v2.45 keep the AUC figure's axis and single panel (axis not forced to 0, one panel).
  The sample-name layout and the metric names on the axis apply to every file: names that were staggered on two rows
  are now wrapped or turned 45°.

Sizes: with its metric names beside the axes the default metric summary is wider and less tall (the strip above the
panels is gone); the time-to-threshold figure is less tall (its names are on one row). The AUC figure keeps its page size.

Tests: `tests/test_v245_copy_and_auc.R` (46 checks); four older checks follow the new layout (stored sizes of those two
figures, a third A550 subscript in a composed figure, an axis name on two lines compared with its key, the unlocked AUC figure 3.1 mm less tall).

## v2.44.3 — 2026-12-14

**Colours apply to a figure whose samples already have colours.**
- **Picking a palette** in Color Palettes now gives every sample its colours, in order, in every panel. Before, a
  palette changed only samples that had never had a colour of their own: after a colour scheme, a colour picked by hand
  or a colour picked inside a panel, nothing happened. Markers, lines and names stay. A palette set by a settings file,
  a project or Clear & Reset changes nothing that had a colour, as before (only a palette picked from the menu
  recolours).
- **Use on these samples / Apply** (colour scheme): colours picked for a sample inside one panel ("A legend in each
  panel") now follow the scheme too; that panel's own marker, line and name stay. The message says how many panel
  colours changed. The automatic apply when a file is loaded keeps the colours a project picked inside its panels.
- So a palette picked, then **Save colours to scheme**, keeps the palette's colours for each sample (a scheme saved
  while the menu did nothing held the old colours, often all black, and applying it gave them back).
- `tests/test_v2443_colour_apply.R` (16 checks).

## v2.44.2 — 2026-12-13

**Review fixes for v2.35–v2.40.**
- **Animated GIF**: the GIF is as large as its largest frame, and every frame is drawn from the top-left corner (later
  frames that grew, with a panel's legend outside or end labels, lost their edges). "Is drawn along time" cuts the
  replicate lines, points and bands with the mean line. The hold time and the order stay when the controls redraw
  (unticking one sample kept nothing of the order). GIF settings in a settings file or project are kept when the GIF
  section has not been opened yet. Frame axes follow the finished figure (a panel hiding its error bars; range and IQR
  bars; replicates drawn). A progress bar shows while the frames are made, and each set of samples' replicates is
  read once per GIF rather than once per frame.
- **Panels with a legend in each**: a panel with its lines hidden and markers off keeps its legend (the error bars give
  the key a point). The standalone key is the panels' own keys when a panel has its own legend columns or a clear-spot
  legend, including panels that take the figure's "Inside: a clear spot". "Download this panel alone" has the panel's legend key and legend text starter beside it, and the panel ZIP
  holds each panel's legend key and legend text; panels whose names differ only in capitals no longer overwrite each
  other in the ZIP. In the composed figure's panel list, each panel of the split lysis curve is named by its panel.
- **Time point markers in some panels**: the panels chosen for a marker are kept while the figure is not split, come
  back from a file opened before its panels arrived, follow a picked panel that is renamed (a file whose panels come
  in another order is not taken as a rename; two panels renamed at once never swap markers), and no longer give a
  "wrong type" warning when blank. Clear & Reset puts every marker back in every panel.
- **Floating names**: a split figure that ends up with one panel keeps its names draggable; in a split figure a name is
  kept inside its own panel (its per-panel name and the panel's width); a name dragged over a curve stays there and the
  others avoid it; while a name drawn with its line and marker is dragged, the line and marker move with it; those
  entries are drawn as the key draws them (a see-through colour at full strength, a point when only error bars show).
  A name given in one panel only can be clicked on the figure to edit it.
- **Compare and slides**: Compare and the cumulative PowerPoint slides no longer move the main figure's floating names or
  its clear-spot legend. Each slide and GIF frame places its legend and end-of-line labels as the finished figure does:
  a legend that ends up outside (or in two columns) on the finished figure is outside (or in two columns) from the first
  slide, instead of jumping partway through the deck. Slides with the legend at the side, at the bottom or floating are
  unchanged.
- **Inside: a clear spot** with columns set (often dragged on a legend at the side) uses fewer columns inside before
  moving the legend outside. The legend's corner grip counts the columns actually drawn.
- **Composed figure**: see-through in "fit the export size" when Transparent is chosen (patchwork drew a white page).
- **Keys**: a white legend gives a white key for figures whose legend has no box (landmarks, phases, OD at times).
- **Save as**: when the app is busy for more than 4 seconds the typed name still names the file, and a late reply fills
  the open box instead of opening a second one.
- **Projects and older files**: new data clears the project name box (a browser's "… (1)" automatic name counts as
  automatic); a file saved before v2.37 opens with plain floating names.
- Tests: `tests/test_v2442_review_fixes.R`; `tests/test_v239_gif_panels.R` expects each panel's key and legend text in
  the ZIP.

## v2.44.1 — 2026-12-12

**Review fixes for v2.41–v2.44.**
- **Quick save**: the legend key (Legend key, Copy key, Figure kit, saved snapshots) is laid out as the legend on the
  figure, as the sidebar key is (a wrapped top/bottom legend was one long row). A panel that is no longer there (the
  picks changed) saves the whole figure instead of refusing every Quick save.
- **Fit-mode cells**: the outside key leaves a cell only when taking it away frees the side that is short of room (a key
  on the right stayed off stacked cells that were only short of height). A narrow cell keeps its minor ticks.
- **AUC**: when a replicate stops before the end of the run (no time window set), the note says so instead of telling
  you to check a common time window you never set; the stars stay hidden for any clipped window, as v2.42 decided.
- **Legend text starter**: leaves out where a setting is in the app ("(Statistics > Area under the curve)") and
  sentences telling you what to do in the app. A sample that never crosses the threshold no longer makes the caption
  say "n = 0–3 replicates".
- **Older files and presets keep their look**: a settings file or project saved before v2.37 opens with a white legend,
  one saved before v2.42 keeps its AUC layout (labels below, page not locked), and a fit-mode file from before v2.42
  keeps filling its page (square boxes off). The Legacy look, the N4 paper look, the Presentation slide and the PDF
  vector looks fill their page. New sessions keep square boxes and the transparent legend.
- **Edit text**: on a flipped analysis figure (the AUC with names on the left) the axis fields write the right title
  even with "Edit labels on the figure" off. The curve-fit download's file name gives the size it is saved at.
- **On the figure**: a long legend name in a panel's own legend belongs to the panel it starts in (it was given to the
  next panel); the drag handles are not redrawn while a dropped legend waits for its redraw; the drag preview reads the
  figure background's radio buttons (a transparent figure showed white behind a dragged legend).
- The comparison guide names the test the metric brackets use (Welch for "Welch + Wilcoxon side by side"); the size
  readout counts "sample-time points with n < 2"; the fit-mode main figure falls back to the plain figure if its panel
  grid fails.
- Tests: `tests/test_v2441_polish.R`; reference checks follow the intended v2.42/v2.43 defaults: the AUC page lock and
  the square phenotype heatmap (`test_v222_hardening.R`, `test_v2293_panel_alignment.R`), square boxes on a shared grid
  (`test_v222_styling.R` and `test_v218_features.R` measure their 60 x 60 area with them off), white and transparent keys
  each checked (`test_v223_legend_key.R`), a named journal size only for the selected journal (`test_v211_analysis.R`),
  the phenotype heatmap's row height with square boxes off (`test_v219_integration.R`), the per-time note's
  tested/skipped/significant count (`test_v222_integration.R`), notes shown exactly when a figure has them
  (`test_v221_figures.R`), the drag copy kept while its figure is on the page (`test_v224_canvas_ux.R`). Checks that went
  stale with v2.40.0 now follow it: the settings appended to APP_DEFAULTS (`test_v228`, `test_v2283`, `test_v231`), the
  dashed key of 9 to 30 mm (`test_v224`), the accordion check reads only its own handler (`test_v221_ui.R`).

## v2.44.0 — 2026-12-12

- Added Edit text beside Quick save for main and analysis figures, including blank labels, panel overrides and shared sample display names.
- Added per-field Revert, Cancel, Apply changes and Cmd/Ctrl+Enter. Changed fields are checked for conflicting updates before saving.
- Added selection formatting buttons to the dialog and on-figure editor. Cmd+B and Cmd+I now work alongside Ctrl+B and Ctrl+I.
- Corrected horizontal and vertical title editing on flipped analysis plots.
- Added a DOM regression test for editing, formatting, cancellation, stale drafts and both axis orientations.

## v2.43.2 — 2026-12-12

- Keep the label editor attached to its original canvas, panel and axis or key entry after a redraw. Identify the enclosing cell of each measured plot separately when legend widths differ. Use measured axes for floating labels where available.
- Ignore delayed analysis legend drops for a different figure type. Discard malformed panel coordinates and invalid sides instead of moving the legend to a default position.
- Hide analysis copy and download actions for unavailable figures. Refuse placeholder exports in the analysis download handlers and standalone Statistics AUC download.
- Use per-figure export dimensions in analysis filenames when fit mode overrides the global page size. Clarify the difference between plot size and page size in the analysis controls.
- Added simulated editor and unequal-panel pointer checks plus regression checks for stale drops, file dimensions and placeholder refusal. No changes to statistical calculations.

## v2.43.1 — 2026-12-12

- Default new legends to transparent, keep white available and honour saved choices. Added Transparent legend to Quick save on the main and analysis tabs. The command affects all figures in the session. The page background remains independent.
- Carry the background setting through generated fallback keys and clear the outer legend box. Transparent drag previews use label copies and an outline so a white rectangle and nearby plotted data do not travel with the legend.
- Supply measured plot dimensions to inline SVG previews. Use the axes for drop coordinates when identifiable, retain cell-based grouping of labels, exclude flipped axis labels and refresh drag handles on layout changes.
- Added simulated pointer and SVG geometry tests. Updated old fixtures to request white explicitly and check the existing panel column-count field alongside drag coordinates.

## v2.43.0 — 2026-12-11

- Added bottom-only and left-only axes alongside open L, boxed and frameless options. An analysis figure can inherit the global frame or override it.
- Added independent analysis settings for major grid direction, tick direction and visibility, tick length, axis and curve weights, and text sizes for ticks, titles, axes and legends. These use the existing per-type save, load and reset controls.
- Added Match main plot box in fixed mode. It copies the current measured dimensions of one main panel. Explicit sizes override the AUC page lock. Quick save reports the measured plot size and the outer dimensions against the journal target.
- Added regression checks for five frame choices, grid and tick controls, and per-type isolation.

## v2.42.1 — 2026-12-11

- Make the square plotting box control visible in both size modes. Apply it to analysis figures, heatmaps, diagnostics and main panels. Shared fixed grids use the smaller available dimension. Custom aspect ratios in fit mode and explicit analysis heights remain available.
- Keep the locked AUC plotting square within the selected page, reserving space for labels and a warning. Report pages too small to accommodate it. Check measured sides across sample counts and shared grids.
- Separate AUC replicate circles with deterministic offsets, keep them transparent, preserve top-to-bottom legend order, allow extra label clearance and put a clipped-window notice directly on affected plots.

## v2.42.0 — 2026-12-11

### Layout and project opening

- Measure outside legend space in fit-mode main and Compose grids and single-panel exports. When less than 24 × 18 mm would remain for plotting, move the key to a separate export, notify the user and thin overlapping time ticks in narrow main panels. Continuous heatmaps and matrix legends keep their scales. Cache the main grid, flag separate keys on its toolbar and label stacked panel keys.
- Restore journal selectors, size mode and units through their own control bindings. Count project style matches against the incoming file. Only show a named size match for the selected journal.
- Keep standalone AUC pages at journal width and height in fixed mode unless an AUC panel override or the unlock control is used. Fit mode retains export dimensions. Compose retains its own sizing.

### Analysis and legends

- Start new AUC figures with individual observations, mean marks and the configured interval. Retain saved bars. Offer automatic, left and lower labels. Scale the default dot-summary marks and jitter for sparse groups and adapt star placement for horizontal plots.
- Explain positive-area integration and omitted values. Flag clipped windows and suppress AUC figure stars for them. Clarify the distinction between shared sample windows and individual replicate coverage. Numeric calculations, tables and existing test selection remain unchanged.
- Check key availability on the Analysis tab, hide unsupported quick actions, reuse the active plot, describe direct labels, and include figure notes and plot-specific descriptions. Explain phenotype heatmap colour scaling separately from raw values.
- Drop the unused dose-response line scale and use explicit segments for standalone line keys.
- Add a cited guide and synthetic SVG, caption, hidden-key, unavailable-state, AUC and panel regression checks. Exercise legacy bar dimensions explicitly and batch the project test’s simulated browser restore messages.

## v2.41.0 — 2026-12-11

### Canvas and exports

- Added [Quick save and editing instructions](docs/CANVAS_EXPORT.md) and a README shortcut. Bumped APP_VERSION to 2.41.0.
- Added toolbars to the main curve, analysis, composition, comparison, fit, Q-Q, area summary and residual views. Existing download controls remain available.
- Added individual image, visual key and UTF-8 legend text downloads. PNG, TIFF with LZW, JPEG, PDF and SVG use the existing export devices, resolution limits and background rules. The quick format selector can override the sidebar. Quick downloads bypass the original name dialog.
- Added separate clipboard buttons for the exported PNG, PNG key and description. Clipboard writes require browser support. Existing figure-copy shortcuts respect a selected main or composed panel. The browser context menu still copies the visible preview.
- Added a whole-figure or panel selector on split main figures and compositions. Panel exports use standalone rendering, local styles, sample names and available uncertainty information. A panel without a standalone key does not borrow the full figure's key.
- Added Figure kit ZIP and Every panel ZIP. Panel folders are numbered to avoid duplicate names. The archive uses the zip package when available and the system ZIP fallback otherwise. Unavailable figures are refused and skipped composition entries are reported.
- Added a session-only shelf shared between views. Frozen ZIPs, thumbnails and descriptions stay independent of subsequent plot changes. Remove deletes the selected snapshot. Session end clears temporary files. Shelf state, helper actions and comparison guidance are excluded from project and settings serialization.
- Added a measured size readout, print and slide checks, and main-figure warnings for width and low observation counts. Fit journal target sets the outer page dimensions. Corrected the preset target and font message.
- Added a 16∶9 slide preset alongside 4∶3, clearing single-figure letters in both, with an action to restore the pre-slide controls. Added shortcuts for persistent sample identities across panels and matching global legend, strip and axis-title sizes to tick text.

### Editable SVG

- Added an Inkscape option to quick SVG exports, including keys and panel archives, when xml2 is installed. Standard SVG remains selectable. The launcher checks for xml2 and zip on startup. The original files from sidebar downloads are unchanged.
- Kept physical page dimensions and converted the drawing to 96 CSS units per inch. Rebased text positions and rotations, expressed font sizes in points, removed forced text lengths and scaled geometry separately. Prefixed generated clip identifiers to reduce collisions in assembled documents. Font installation, separate math text objects and nonuniform resizing in the editor remain user-controlled.
- Measured heatmap colour keys using a font-aware SVG device. Skipped unused scales when reading legend entries and limited summary scales to matching names. Removed unused scales from the metric scatter and selected-time views. Inch-based slide pages show their dimensions without a journal width warning.

### Statistics and visual correctness

- Added a question and study-design guide with navigation to the relevant section or figure. The guide explains pairing, technical replication, repeated observations, reference selection and the difference between post-hoc tables and annotation settings. No automatic test selection or new paired test.
- Added per-time tested, skipped and significant counts, row-level reasons, and adjustment scope. Zero usable tests now has its own message. Highlighted plain model fallback and clarified the interaction. Corrected small-group and missing-reference guidance, the assumption-check wording and statistics archive label.
- Split ribbons at observed rows with undefined uncertainty and removed singleton empirical bands. Captions distinguish shaded bands from bars. Kept mean points visible. A time absent from the input entirely is not automatically detected.
- Applied the selected asymmetric limits to fit and per-time overlays, area, threshold, selected-time, dose summary and metric scatter views. These log-axis overlays omit invalid whiskers with a note instead of raising valid positive bounds. The existing main-axis floor option remains separate.
- Clarified fixed SD bands on the rate-of-change view. The specific-rate view reports an unsupported range or IQR and omits that band instead of substituting SD.
- Based summary captions on contributing counts and actual bootstrap coverage. Disclosed partial or missing bootstrap results. Added heatmap scale and observation counts, diagnostic descriptions, and relevant figure notes to quick captions.
- Added synthetic regression coverage in tests/test_v241_canvas.R for rendering, ZIPs, panel isolation, shelf lifetime, interval endpoints, statistical guidance, clipboard sources and native SVG coordinates.

## v2.40.0 — 2026-12-11

**A legend that fits: columns by dragging, inside without covering the curves; names before saving; a transparent figure.**
- **Legend columns**: drag the small square at the legend's bottom-right corner sideways (a dashed box previews
  "k columns (r rows)") and the entries fill the new columns; **Legend columns** in the Quick edit strip sets the same.
  With a legend in each panel, every panel's legend has its own corner and its own **Columns:** box. An inside legend
  is never drawn wider than its panel (fewer columns are drawn if they would not fit, and the corner says so while
  you drag it).
- **Inside: a clear spot (never over the curves)**: a new legend position, for the figure and for each panel. The
  legend goes inside the frame where it covers no curve, point, error bar or marker line (measured on the figure as
  drawn), trying 1 to 4 columns; if nothing is clear it says so and puts the legend on the right.
- **Floating labels**: a name never dragged starts where it covers no curve or marker (a marker counts at its drawn
  size). With floating labels for the figure, a
  panel with its own legend place no longer draws its legend box over the names as well.
- **End-of-line labels** are the sample name only: the legend no longer shows an "a" beside each key, and the figure
  makes room for the names (with the legend on the right, the legend moves out by their width).
- **Line types in the legend**: a dashed or dotted sample now shows its pattern in the legend. The error bars drew a
  thin solid line in every key, under the sample's line, which filled the gaps; and the key is now as long as the
  pattern needs at the figure's line width (a full dash and gap each side of the marker).
- **Name every file before it saves**: every download opens a **Save as:** box with the usual name selected; type a
  name and press Enter (Esc cancels). The extension is added; the name is for that one download.
- **Figure background: Transparent** (Plot Dimensions & Export): the figure, each panel on its own, composed and batch
  figures and the legend key are saved with nothing behind them (SVG, PNG, PDF, TIFF; JPEG stays white). The legend is
  see-through with it. The preview on the page stays on white (readable in night mode).
- A settings file or project saved before this version opens with one legend column and a white background, not
  with what the session had.
- The panel-legend drag box no longer covers a whole panel when the page's text runs wider than R measured it.
- With nothing changed, figures are drawn as before, except that the error bars no longer add their line to the
  legend keys when the lines are drawn (it was hidden under solid lines).

## v2.39.0 — 2026-12-11

**Each panel on its own, and an animated GIF in your order, of the figure as it is exported.**
- **One panel on its own** (Plot Dimensions & Export, under Download Image; with the figure split into panels and a legend
  in each): pick a panel and *Download this panel alone*, at its size in the figure, or *Every panel as its own file
  (ZIP)*.
- **Animated GIF** (Stats & Reports > Animated GIF Export):
  - *Order the samples appear in*: click the samples in the order they should appear; the rest follow in legend order.
  - *Each line*: *appears whole*, or *is drawn along time* (in up to 8 steps).
  - *Hold the finished figure* for a few seconds at the end.
  - Split into panels (a legend in each), every frame is that figure as it is exported, the whole figure or *one panel*,
    and *How the panels fill*: *one sample at a time, in every panel it is in*, or *panel by panel* (a panel fills, then
    the next). The GIF is the chosen width; its height follows the figure.
  - Every frame keeps the finished figure's axes, legend place and key width, so nothing moves as samples appear.
- With nothing changed the GIF is made as before; figures and downloads are unchanged.

## v2.38.0 — 2026-12-10

**Floating labels, and the legend moved one entry at a time, in a figure split into panels.**
- With *Split the lysis curve into panels* and a legend in each panel, Legend position > *Floating labels* now gives
  every panel its own names (with *Each name with its line and marker*, its own entries): drag each one within its
  panel. A sample shown in two panels has a place in each, so it can sit differently in each one.
- Before, the names were drawn in each panel but could not be dragged, and a note wrongly said the ordinary legend was
  used. That note is now shown only with one legend for all panels (where floating labels still give the ordinary
  legend).
- No panel-legend drag box is drawn while the names float (it could take several names at once). A click on a name
  still opens that sample's editor for its panel.
- The places are kept in settings files and projects. Nothing changes for a single figure.

## v2.37.0 — 2026-12-10

**A see-through legend, the legend moved one entry at a time, thinner time markers, and figures on their own.**
- **Legend background** (Axis Settings > Figure Layout): *White* (as before) or *Transparent*, so the figure shows
  through the legend. Also the matrix legend's box, and the downloaded legend key (PNG / TIFF / SVG with nothing behind it).
- **Each name with its line and marker** (Legend position > Floating labels): every legend entry is drawn on its own,
  its line, marker and name exactly as in the legend (same key width, line width, dash, marker size, stroke and fill),
  and is dragged as one, so the legend can be placed one entry at a time. One figure (not split into panels).
- **Time point markers** can be thinner: the width goes down to 0.05 (was 0.1), in steps of 0.05.
- **Download this figure alone** under the analysis figure (e.g. *AUC per sample*): the download was only in the
  settings column.
- **Compose figure > One panel on its own > Download this panel alone**: one panel of the composed figure (e.g. the AUC
  panel) by itself, at its size there and without its letter.
- **The AUC figure from the Statistics tab**: *Download the AUC figure* in the Area under the curve section, whatever
  the Analysis tab shows.
- **Fix: a panel's legend could not be dragged** when one of its names ran a fraction of a point past the legend box in
  the browser (the browser's Arial is a little wider than R's): the whole panel was taken for the legend and the drop
  landed elsewhere. The box is now found with a small allowance.
- Nothing changes until one of these is used: figures, legend keys and floating labels are byte-identical to v2.36.0.

## v2.36.0 — 2026-12-10

**A time point marker can go in some panels only.**
- With the figure split into panels, each marker under Time Point Markers has a *Show in panels* box listing the panels.
  Pick the ones the marker belongs in (e.g. "phage added" only in the infected panels); its label goes with it. Blank
  draws it in every panel, as before, so figures with markers are unchanged until a panel is picked.
- Works with a legend in each panel (each panel its own figure) and with one legend for all panels (one figure of
  facets). With "Each sample its own panel" the choice follows the sample, so renaming it keeps the marker in place.
- Saved in settings files and projects. With the panels turned off the marker is drawn on the whole figure as before,
  and a note says the panel choice comes back when the figure is split again.

## v2.35.0 — 2026-12-10

**Easier sample styles under each panel, the app's own text size and font, and names for saved files.**
- Panels > each panel > *Samples in this panel* is now one button per sample, drawn as the sample is drawn in that
  panel (colour, line, marker; a dot marks one changed there). Click a button to open that sample's editor alone: a
  colour picker with swatches (the colours in the figure, each sample's own colour and the colour-blind-safe set) next
  to the colour box, the name, line, marker and fill, and *As the figure* to undo. The old list showed five boxes for
  every sample at once (about 3,500 px for two panels of two samples) and the colour could only be typed.
- On a figure with a legend in each panel, clicking a sample's name in one panel's legend opens a small editor for that
  sample in that panel (colour, line, marker, fill); *More for this panel* opens the full editor in the sidebar. The
  name box still renames the sample everywhere.
- The settings are the ones panels always had (saved under the panel in projects and settings files); blank is still
  "as the figure", so figures nobody touches are drawn byte for byte as before. The legend key and the legend text
  starter follow the panel's styles.
- *Page text* (Small, Normal, Large, Larger, Largest) and *Page font* (as the system, Arial, Helvetica, Verdana, Tahoma,
  Georgia, Times New Roman), under Night mode, set the size and font of the app itself. The figures keep their own
  font and sizes (Labels & Formatting). Kept in this browser, not saved in projects or settings files.
- *Project file name* and *Settings file name* (Save / Load Settings) name the files you save to open again later.
  Blank keeps the automatic names (the data's name and the date and time; `plot_settings_` and the date). A typed
  extension is dropped and characters a file name cannot hold become `_`. A project saved under its own name opens
  with that name in the box, so saving it again keeps the name (the browser adds " (1)" if the file is still there).

## v2.34.0 — 2026-12-09

**Every analysis figure can be edited on its own, and on the figure itself.**
- *This figure's own settings* (Analysis figures tab, under the panel label) holds, for the figure on screen only: a
  title, the x- and y-axis titles, the legend place (outside on any side, a corner inside, where dragged, or none) and
  its title, the axis ranges and tick spacing, the panel size (journal mode) or figure size (fit mode), the point size,
  the bar and whisker-cap widths, and the sample order (AUC, time to threshold). A control a figure cannot use is not
  shown (no y range on the metric summary, whose metrics each have their own y axis; no ranges on the heatmaps; no x
  range where the samples are on the x axis). Blank = automatic: a figure nobody has set is drawn byte for byte as before.
- A range that is set is exact: Y max 120 ends the axis at 120, and the panel clips at it. Tick spacing does nothing on
  a log axis, which keeps its decades.
- Click the title, an axis title or a sample name on the analysis preview to edit it, as on the main figure; drag the
  key to move it (into the panel = that place, outside = that side). Sample names under the bars rename the sample
  everywhere; the figure's titles write to its own boxes.
- Each figure keeps its own settings when you switch figures. They are saved in projects and settings files
  (`figure_settings`), used by the composed figure, Download all and the multi-figure export, and cleared by
  *Reset this figure* or Clear & Reset. The legend key and its text starter follow them.
- The figure's own panel size applies to each facet of a faceted figure (the figure grows, as everywhere); in a
  composed figure every panel keeps the main figure's panel size.

## v2.33.0 — 2026-12-09

**Larger text and markers by default, and ASM as the default journal.**
- The app starts in the ASM single column (84 mm; double column 175 mm) instead of Nature (89 mm). ASM asks for
  figures at final size (its older instructions also ask for no type smaller than 6 pt). The journal menu still offers Nature, Cell Press, PLOS,
  Science and a custom width.
- The journal style (the startup look and *Apply journal preset*) now uses 9 pt axis titles, 8 pt tick labels, legend
  and labels, a 10 pt title and panel letter, and markers of size 2 (were 7 / 6 / 8 / 8 pt and 1.2). The panel stays
  65 × 65 mm; a single figure with the key inside is about 81 mm wide and still fits a single column.
- The size header counts 5-12 pt as journal-standard (ASM's older instructions: at least 6 pt; PLOS: 8-12 pt) and says when the chosen
  journal asks for smaller text (Nature 5-7 pt, Cell Press 6-8 pt): set the sizes under Labels & Formatting for those.
- The key's corner is judged for the larger key: its size follows the legend text and key size, a line that runs
  through the corner for 4 % of the x range or more holds it (so a falling curve no longer passes behind the key), and
  the main figure's corners are measured against the axis as drawn. On the demo the growth-rate, normalized and
  fitted-growth figures now put their key beside the panel.
- Per-time figure: the end labels get room for their length at the larger size (they ran past the panel).
- Every point follows the default point size: the replicate circles on the AUC, metric summary, OD-at-times and
  explorer figures (were 0.6 of it), the points of the normalized, difference and per-time curves (0.7) and the
  residual plots (0.8).
- The AUC figure shows bars (mean ± error, replicates as circles, stars from the treatment comparison) by default;
  the dot plot is still under Analysis figures > Style.
- A saved project or settings file keeps the sizes it was saved with. To enlarge one, set the text sizes under Labels &
  Formatting and "Point Size" under Line & Point Settings > Point Options (*Apply journal preset* also takes them, but it resets the
  palette, legend and export size too).

## v2.32.0 — 2026-12-08

**Publication check of every figure, and a guide to which test to use.**
Every figure the app makes was exported on a real project and checked for size, fonts, line widths, labels and
legend text. PDF exports embed Arial; TIFF exports are 600 dpi, LZW, at print size.
- **Legend text starters say what is drawn.** The metric summary, AUC, time-to-threshold and OD-at-times figures now
  say what the bar (or line) is, what the whiskers are (the figure's error measure, or the bootstrap CI), n per sample
  (with the notebook's replicate words) and that the circles are the replicates. The treatment-effects text carries
  its "% change with the 95 % CI" note.
- **Missing stars are explained.** When a comparison's test cannot reach p < 0.05 with these replicates (log-rank or
  Mann-Whitney with 3 against 3), the metric summary and AUC figures say so in a note ("No stars: ...") instead of
  leaving an empty slot that reads as "no difference". The stars note names the end-of-run test only when an event is
  plotted.
- **The AUC time span is a fact, not a warning** (in the figure note, the Statistics notes, the findings download and
  the report): "The samples were not read over the same times (...): each AUC is
  the area over that sample's own readings."
- **No text below 6 pt** where it was 4.8-5.1 pt: the per-time and treatment-effects stars and the phenotype heatmap's
  cell values. (The A550 subscript stays at 0.7 of its label, as typeset.)
- **Fitted growth curves**: points outside the fitted range are drawn faded in their own colour (they were grey, the
  colour of an uninfected control), and the note and legend text say what they are.
- **Fraction lysed**: the legend's corner check follows the steps as drawn, so a rise to 1 is no longer hidden under
  the key. The lines at 0 and 1 usually fill the other corners, so with a rise in the left part of the run the key now
  goes beside the panel (the demo figure grows from 76 to 101 mm wide; pick a corner under Legend position to keep it
  inside). As a panel of a composed figure, where the key stays inside, the panel gets a band above 1 for the key (the
  axis still stops at 1).
- **Time to threshold**: the axis says what crosses the threshold ("Time to A550 0.5 (min)").
- **Page width**: the size header says "double column" for a figure between the single and double column widths and
  "wider than the page" beyond it; the Compose note warns when a composed figure is wider than the double column.
- **New guide** (Help, and `docs/WHICH_TEST.md`): which comparison and which test for lysis curves and AUC (Welch for
  AUC, peak and rates; log-rank or the run-end test for events not every replicate reaches; per-time stars as
  descriptive), what n is, Holm adjustment, how to report, and a publication checklist. The Statistics tab points to it.

## v2.31.0 — 2026-12-08

**The comparison's limits fixed or given a way round, and labels on the figures.**
- **Lysis needs a real drop.** A decline after the peak is lysis only if the curve falls at least 20 % of the peak below
  it at some later reading (*Lysis must fall at least this far below the peak*, Stats & Reports; 0 = the old rule). The
  peak for this test is a 3-point running median, so one high reading does not set it; the onset time is unchanged.
  Across the lab's 12 projects (276 replicate curves) plateaus and uninfected controls fall at most about 10 % below that
  peak and lysing cultures 25-96 %. A note names the samples the rule stops from being scored as lysing. The engine's own
  default is 0 (metrics parity unchanged); the app passes the setting, and the report's provenance lists it.
- **Events a control never reaches.** New choice *Compare with the end of the run when the control never gets there*:
  when every treated replicate reached the event and no control replicate did, the treated times are tested against the
  end of the run (one-sample t); the sentence gives the difference as a minimum ("by at least 320 min"). With replicates
  on both sides of the line the exact log-rank test is kept (and says why). Every log-rank sentence now says when its
  replicates cannot give p below 0.05 ("with these replicates p cannot go below 0.10"), and a warning names the ways out.
- **Mann-Whitney with 3 replicates.** 3 against 3 cannot give p below 0.1 whatever the data, so a 95 % lower AUC read
  "no significant difference". The sentence now says so and a warning points to Welch's t test or more replicates.
- **Times on a reading grid.** Three replicates that all peak at the same reading have no spread; the tests now floor a
  time group's spread at the reading interval / sqrt(12) (labelled "spread floored at the reading interval") instead of
  falling back to a permutation test that cannot go below p = 0.1.
- **Time of peak** ("when the OD starts to fall") counts only on curves scored as lysing; on a plateau it is "not
  reached" (it was the top of the noise). With the stars on, the metric summary draws it the same way ("n.r.", noted).
- **AUC of a curve read for less time.** *Carry a curve whose readings stop early at its last reading to the end of the
  run*: only a curve that had already fallen to half its peak (a lysed well no longer read); one cut off while growing is
  not carried and is named. The notes, the figure note, the downloads and the methods sentence say which were carried.
- **Stars from the comparison on the figures.** *Mark significance vs the control* now uses the Treatment comparison
  (its test, its handling of events never reached, its Holm family) on the metric summary, and also marks the AUC figure;
  a sample that never reached an event is marked "n.r." and named in the figure note. The legend text starter says what
  the stars and "n.r." mean.
- **Event marks on the curves** (*Time Point Markers > Mark events on each curve*): time of peak, lysis onset, lysis
  complete on each mean curve in its colour, at the mean time of the replicates; stacked so close events stay apart; the
  legend text says what they are.
- **Arrows from extra labels**: `text -> 60, 0.5` (to a point) or `text -> 120 on Sample` (to that sample's curve); the
  arrow follows the dragged label, on log axes too.
- **Compare: type or paste the second data** (*Or type / paste the second data* under *Second dataset*): the same table
  as Data > Enter data, loaded like a second file (paired by sample name, kept in a project file).
- Fix: a settings file saved with no event mark ticked loads without a "wrong type" warning.
- Tests: `tests/test_v231_stats_annotations.R` (31 checks); v2.30.0's time-of-peak checks follow the new rule.

## v2.30.0 — 2026-12-08

**Treatment comparison: is a treatment significantly different from the control? And one AUC everywhere.**
- **Statistics > Treatment comparison** (first on the tab, open): pick the control and the metrics, and every selected
  sample is compared with the control on its per-replicate values. One row per metric and treatment: mean ± SD of both,
  the difference with its 95 % CI, the change in % of the control mean with a 95 % CI (log ratio of the means, delta
  method), Welch t (default) or Mann-Whitney (no CI beside the mean difference: its interval is for a location shift and
  cannot reach 95 % with 3 vs 3), p and the Holm-adjusted p (across the treatments of each metric; a box
  adjusts across all the metrics too), stars, and one sentence per comparison ("AUC: Phage MOI 10 lower than Uninfected
  by 86 % [Welch t, p (Holm) = 0.00074 ***]"). The significant ones are in bold. CSV and text downloads; the table and
  its methods sentence go into the reports, the figure bundle and the all-tables archive.
- **The metrics in the lab's words**: area under the curve (overall growth), peak OD (highest growth), time of peak (when
  the OD starts to fall), lysis onset (first drop after the peak), lysis complete (time the OD falls below 0.1),
  μmax (fastest growth rate), and ten more (lag, doubling time, OD drop, lysis efficiency, lysis rate, time to half
  peak, residual OD, final OD, time of first peak, extinction time). Defaults: the first six.
- **A control that never lyses is not dropped here.** The replicate comparison under Analysis figures leaves out a sample
  whose curves never reach lysis and compares the other samples with each other instead (it says so in a note; unchanged).
  In the treatment comparison "Reached" says how many replicates
  got there (3 of 3 vs 0 of 3), and when some did not, the pair is compared by an **exact log-rank test** with those
  replicates counted as not reached by their last reading (censored). With 3 replicates per sample this test cannot give
  p below 0.1, whatever the data; 4 or more per sample can reach p < 0.05. The app says so next to the table.
- **No spread within either group** (every replicate peaks at the same reading, common for the time of peak): there is
  no t statistic, so those rows use the exact permutation test of the difference in means (3 vs 3: smallest p 0.1)
  instead of reporting "not possible".
- **One curve per sample**: the differences are given in words without p-values, and a note says a test needs the
  replicate wells under the same sample name.
- **The control is the reference sample**: the menu in the section and Stats & Reports > Reference sample are one
  setting, so every relative metric, star and table is against the same sample.
- **New figure: Treatment effects vs the control** (Analysis figures and Compose): one row per metric, one point per
  treatment at its % change with the 95 % CI, a dashed line at no change, stars from the table. It has its legend key,
  legend text starter and "Place the key on the figure" switch like every figure. Rows with no % change (an event the
  control never reached) are named under the figure, not drawn.
- **One AUC everywhere.** The baseline and time window set under Statistics > Area under the curve now give the AUC of
  the metric summary, the curve and per-replicate metrics, relative growth, infection strength, the all-metrics table
  and the treatment comparison, not only of that section (they could disagree before). At the default settings (no
  baseline, whole curve) the numbers are unchanged. The metric definitions in the
  CSV files and reports, and the metric summary's note, say which AUC was used.
- **AUCs over different time spans are flagged.** When the samples were not read over the same times, the AUC section,
  the treatment comparison and the AUC figure say which samples were read over a shorter span, since a curve read for
  longer gets more area for that alone, and offer the two fixes: type a window, or tick *Same time range for every
  curve* (the range all samples share; per sample, so one well missing a reading does not shorten it). That box is off
  by default: a sample whose readings stop once it has lysed (e.g. a fast-lysing sample read only to 40 min while the others run to 360) would
  otherwise cut every sample's AUC to that short span. The bootstrap AUC (whole mean curve) is labelled when the
  settings differ.

## v2.29.3 — 2026-11-30

**The panels of a multi-panel figure line up (the panel-alignment items left by the audit).**
- **Rows share their top edge and columns their left edge**, whatever one panel has in front of its plotting area. It
  used to take one panel with its legend on top or on the left, a title of its own, wider tick labels or facet strips
  for that panel's plotting area to sit lower or further right than its neighbours' (split lysis curve with *A legend
  in each panel*, Compose, Compare side by side). The neighbours of that row or column now move with it, so the
  plotting areas stay in line; every panel keeps its 65 x 65 mm. The alignment is worked out on the device that draws
  (measured in the SVG export and, to the pixel, in a 600 dpi PNG). A figure whose panels all have the same in front
  of them is unchanged, byte for byte.
- **Compose: one panel size.** Every composed panel is the size of the main figure's panel. The phenotype heatmap
  (whose height follows its rows) and a single large metric panel (1.5 x) were a different size from the panels beside
  them; on their own they keep their own size.
- **Compose: tops in line across figure kinds.** The lysis curve beside a growth-rate, metric-summary or heatmap panel
  sat 0.1 to 3 mm higher; they now start at the same height.
- **OD at chosen times in Compose**: its key goes inside its panel when a corner is free of bars (measured against the
  key's real size and the axes as drawn), or where the legend setting names a corner. With bars in every corner it
  stays beside the panel: a key over the data is worse than a key beside it.
- **Fit size mode (the figure keeps its typed size)**: the panels of a split figure, of Compose and of Compare side by
  side are now the same size and in line. They used to be laid out each on its own: a panel with its legend at the
  bottom came out 7 mm shorter than its neighbours, and a panel with its legend on the right of a narrow figure had no
  width at all. In this mode the panels share the typed figure size (they are equal, not 65 x 65 mm), so one panel
  that needs room beside it (a legend on the right, long row names on a heatmap) makes every panel of the figure
  narrower by the same amount, where it used to shrink alone. A split figure with nothing to line up looks as before.
- *Fit a column* with a legend or title on one panel: the figure still comes out at the column width.

Known and not changed: the landmark and phase figures (a second block of entries, 10 and more with four samples) and
the two heatmaps (a colour bar) keep their key beside their panel in Compose, because inside it would cover the
curves or the tiles; a panel with more than 8 legend entries still puts its legend beside it. The panels line up and
are the same size either way. In the fit size mode a figure too narrow for what its panels carry still leaves them no
room: three panels, each with its legend on the right, in an 89 mm figure have no width (type a wider figure, or use
the journal standard, where the figure grows).

`tests/test_v2293_panel_alignment.R` (40 checks; the positions are read from the exported SVG).

## v2.29.2 — 2026-11-30

**A sample's own line type works again in matched panels.** With *Sample styles across panels* on its default (*line
type changes by panel*), a line type set on a sample in Variable Styling did nothing: the panel's line type replaced it.
A line type set on a sample (anything but the default solid) now wins for that sample; samples left at solid keep the
panel's line type, and the matching sample in another panel is not dragged along. A panel's own sample styles (the
per-panel *Line* box) still apply on top. `tests/test_v228_panel_styles.R` (+2 checks).

## v2.29.1 — 2026-11-30

**The legend-key gaps left by the audit: every figure's key matches its figure, on the figure and as a file.**
- **Figures that name their samples on the axis** (metric summary, AUC, time to threshold, per-time comparison) can now
  carry their key. On the Analysis tab the one switch *Place the key on the figure* is, for these figures, their own: off
  by default, so they look exactly as before; ticked, the key is drawn inside the panel. The downloaded key is cut from
  that same legend whether or not it is on the figure, so the two are identical. Saved with the settings.
- **A legend wrapped to fit the figure** (many samples with the legend at the top or bottom): the standalone key is laid
  out as the figure wraps it, same rows, same reading order. It used to be 4 x 3 on the figure and 3 x 4 in the key.
- **Lines hidden**: the key no longer draws a disc under each marker (a diamond or triangle read as a disc); the marker
  alone is the key. A panel that hides its lines no longer shows a line through each marker in its own legend, and a
  panel that hides its points, lines or bars, or has a legend title of its own, is shown as such in the downloaded key.
- **Colour words** (legend text): a grey is called grey and a pale blue blue (the Grayscale palette read "pink" and
  "white", Blues "white", "pink" and "grey"). Four or five colours of one word are told apart (*dark, medium-dark,
  medium-light, light*; *very dark ... very light*); six or more carry their hex code, so two different colours never get
  the same wording. The same colour opaque and translucent reads "black" and "faded black". The words of the standard
  palettes (Okabe-Ito, Set1 and their extensions) are unchanged.
- **Q-Q and residual figures** have a *legend key* button and a legend text starter.
- **Reports**: when the main figure carries no legend (legend position none, direct labels or floating labels), the HTML
  and PDF reports show the legend key under the figure legend. With the legend on the figure nothing is added.
- Default figures are unchanged. `tests/test_v2291_legend_key_gaps.R` (30 checks).

Not changed: the replicate small multiples name each sample on its panel and keep a download-only key; the slide deck and
GIF carry no separate key; the panel-alignment items of the audit (a legend above or left of one panel, a title on one
panel, wider tick labels, the "fit" size mode, more than 8 entries in a panel) are a separate piece of work.

## v2.29.0 — 2026-11-25

**A colour scheme for a paper: pick from the paper's colours, and every experiment gets the same ones.**
- **Pick from the scheme's colours.** In the Quick edit strip, a sample's colour square is now a button: it opens the
  scheme's colours (with no scheme: the palette in use), marks the colours other shown samples have, and sets the
  colour with one click. Keyboard: Enter, arrows, Escape. The free colour box beside it is unchanged.
- **Scheme menu and two buttons in the strip**: *Colour scheme*, *Use on these samples*, *Save colours to scheme* (the
  first save asks for a name).
- **A scheme is a theme file that also holds its colours.** Saving now **adds** the loaded samples to the scheme; it
  used to replace the file, so the first experiment's samples were lost when the second was saved. Sample names match
  capitals and spacing aside. Samples the scheme does not know take its next free colours (never the colour of a
  sample it knows); when they run out, further distinct colours follow.
- **Sidebar (Color Palettes → Colour scheme for a paper)**: type the scheme's colours (hex codes or colour names),
  download a scheme, load a scheme file (checked and rewritten, never replacing a scheme of the same name).
- **Project files carry their scheme**: opening a project where the scheme is missing brings it back; a scheme that is
  already there is left as it is.
- Themes saved before v2.29 behave as before until saved again. With no scheme chosen every figure is byte-identical
  to v2.28.3. `tests/test_v229_colour_scheme.R` (33 checks).

**Fixes from a review of v2.27.0 to v2.28.3 and an audit of the legend-key rule** (three independent reviewers; every
finding reproduced by a script before it was fixed; `tests/test_v229_review_fixes.R`, 31 checks).

Wrong figures or numbers:
- **A typed x range could draw readings from beyond it.** Since v2.27.4 a reading within half an error-bar cap past the
  typed limit was moved onto the frame edge and drawn there with its own OD (dense plate-reader runs: 5-min readings over
  12 h with every default). Only readings inside the range are drawn; the last bar still keeps its cap.
- **Compare side by side** lost the first line segment of one curve in each panel.
- **Lysis complete** was reported before lysis began for a curve whose peak is already below the "complete" OD; such a
  curve now has no completion time.
- **"Drop readings outside the axis"**: a bar that lies entirely off the axis is left out (it was drawn as a dash on the
  frame), and a bar whose point is dropped is dropped with it.
- **Position "Dodge"**: bars standing beside their marker no longer get the caps meant for bars hidden under it.
- **A panel's inside legend** is placed against the panel as drawn: a typed x range, and for one legend over several
  panels the shared y axis. It could sit on the curves while an empty corner was free.

Projects and settings:
- A sample with no sidebar row yet (page 2 of Variable Styling, or a hidden sample) is drawn, and saved again, with the
  style the file gave it; it used to fall back to the defaults, so hidden samples lost their style on the next save.
- With one panel per sample and a renamed sample, that panel's settings were saved twice and the older copy won on open.
- Opening a project no longer keeps label places dragged in the previous work.
- **Excluded time points and the time unit**: a value that is a time point converts exactly (620 min, 10.3333333333 h,
  620 min again; it came back as 619.9998). A slow project open no longer converts the box a second time, and a settings
  file that changes the unit now converts the box (30 min was read as 30 h).
- A sample you had hidden is not shown again when it stops being the blank.
- The Mac app's auto-stop waits 15 s after the **last** tab closes (an older timer could stop it during a page reload).

Legend key and legend text (the legend-key rule):
- **Figures with no legend of their own** (metric summary, AUC, time to threshold, replicate small multiples) got the
  main figure's key: samples the figure had dropped, filled markers and lines it does not draw, another order. Each now
  gets a key made from what it draws, and that key is written in the zip exports too.
- **Compose**: the key is the composed panels' own keys (stacked under each panel's letter and name when they differ),
  the text starter describes each panel, and the composed figure's key is in every archive. Both used to be the main
  figure's, whatever was composed.
- **Legend text starter of analysis, fit and Compare figures** is read from the figure itself: renamed samples are no
  longer lost, a sample only in the second Compare file is named, open circles are called open circles, no marker is
  named where none is drawn, and the Compare overlay says which file is dashed.
- **Main figure**: the text starter and the samples table leave out a sample that has no reading left (time filter, its
  own window, every replicate excluded), as the key already did.
- Batch export: an analysis figure's key file is named after its own figure file.

Known and not changed here (from the same audit): panels placed as separate figures are not lined up when one of them has
its legend above or to the left, a title of its own, or wider tick labels; five analysis figure kinds keep their legend
outside the panel in Compose; a legend wrapped at the bottom of the figure and its standalone key use different rows and
columns; with lines hidden the key shows a disc under each marker; colour words can repeat with four similar colours;
the kept end cap is not applied on log, square-root or reversed x axes.

## v2.28.3 — 2026-11-24

**A five-tester click-through (data, figure, panels / Compose / Compare, analysis, accessibility): what did not work now does.**

*Lysis onset and lysis complete* (the lab's definitions). Onset stays the first sustained drop after the curve's high
point; the new metric **Lysis complete** (`lysis_complete_time`) is the time the OD falls below the *Lysis is complete at
OD* value (default 0.1; Curve metrics settings), NA when lysis never completes. *Count only complete lysis* (off by
default) scores a drop that never reaches that OD as no lysis, e.g. an uninfected control whose readings spike above the
reader's range and then dip. Both appended to APP_DEFAULTS; not applied after a transform.

*Accessibility (WCAG 2.1 AA).* `lang="en"`, one `<h1>`, a "Skip to the figure" link and a main landmark; every slider is
an ARIA slider named by its label (arrow keys already moved it); unnamed controls (Jump to a section, Demo data set, the
file boxes, the Help checklists) have names; notifications are announced (`role=status` / `alert`); dialogs are named
and give focus back to the button that opened them; scrollable tables take keyboard focus; the figure is an image whose
text is the figure legend text. Grey notes and links meet 4.5:1, links in text are underlined, night mode was given full
contrast (41 axe failures to 0 on the start page), and reduced motion turns transitions off.

*The legend-key rule on every figure tab.* Analysis, Curve fitting, Compose and Compare each have a "Place the key on
the figure" switch and a legend text starter next to their "Download legend key". Download all figures and the batch
export write a key for every figure (`legend_key_<figure>.svg`), not only the main one.

*Figure.* On a log time axis error-bar caps are a share of the log range (they were decades wide) and time 0 being left
out is said. Journal preset: a narrow column (Science single, 55 mm) gets a smaller panel so the figure fits, and the
message gives the real size. Ignored settings are now said, not silent: minimum above maximum, equal limits, a 0 limit on
a log axis, a threshold a log axis cannot show, a typed number outside its range, an inverted OD range or time window.
"Lines" error bars no longer add a bar glyph to the key; the default time-marker line is 0.5; #CC0066-like colours are
"crimson"; x tick labels print each on its own ("0.83", not "0.8333333").

*Data.* Changing the figure's time unit converts the numbers in Exclude time points (30 min becomes 0.5 h), so the same
readings stay excluded (they were re-read in the new unit); a word or a snapped value in the box is reported. Load Settings leaves the time filter
and the per-sample windows alone (a project restores them). A blank sample comes back when it stops being the blank.
Data-tab cells: "0,25" is 0.25 (it was 25), Escape cancels, text over a number is reported. A time column named in hours
sets "Time (hours)". The summary says "3 replicates: 3 stacked time blocks", not "(1 col)". Two samples with the same
display name are reported. Download methods writes the drafted paragraph when the box is empty.

*Panels, Compose, Compare.* Compose's lysis curve follows "A legend in each panel". Compare side by side draws each file
as its own panel with its own legend (only its samples) and the same axes. The samples-as-drawn table adds a row for a
sample restyled in one panel. Panel range boxes are two per row; the Panels help text is current; Compose says why a
panel was left out.

*Analysis.* Mann-Whitney p values are exact when there are no ties (3 vs 3 separated: 0.1, not 0.081). A p value below
1e-16 reads "< 1e-16" (it read "0" or a 100-digit decimal). AUC and other notes use the time unit the figure shows. The
growth-rate figures leave out a sample with no rate (and its legend entry) and say when the series is too short. The
"no comparison" note gives the real reason. Help: heading links with "&" work, and LICENSE / CITATION.cff / CHANGELOG
open. Methods text: no "n = 0", "AUC" capitalised.

`tests/test_v2283_ux_fixes.R` (17 checks). With the defaults, every reference figure is byte-identical to v2.28.2.

## v2.28.2 — 2026-11-24

**Matched panels by default.** *Sample styles across panels* now starts on *Same in every panel, line type changes by
panel*: in a figure split into panels, the k-th sample of every panel has the colour and marker of the k-th sample of
panel 1, panel 1 drawn with solid lines, panel 2 dashed, panel 3 dotted. *Each sample its own style* (the old look) is
one click away in the same menu. With one curve per panel (*Each sample its own panel*) nothing is paired and every
sample keeps its own colour. Figures without panels are unchanged (the startup figure is byte-identical); split
figures change as intended. Projects and settings files saved before v2.28.2 open with the new default.

## v2.28.1 — 2026-11-23

**Error bars that were there but could not be seen now show.**
- **Bars shorter than the marker**: a bar whose half-length is less than the marker's half-height, with a cap narrower
  than the marker, lay entirely under the marker. In the journal look the marker is about 2.9 pt wide and the cap 2.6 pt,
  so points with tight replicates had no visible bar (in the demo figure, all 39 bars). These bars now get caps
  that reach 1 pt past the marker on each side, at the bar's true ends. The test is made when the figure is drawn, in
  points, so the data, the axes and every bar that was already visible are unchanged; in the reference figures the only
  difference is the added caps. *Error Bars / Shadow → Show bars shorter than the marker* (on by default; off gives the
  old look byte for byte). Open (white-filled) markers count; capless bar styles and bands are not changed. Saved with
  settings and in project files.
- **"Drop readings outside the axis"** (*Readings below the axis floor: drop*) deleted a whole error bar when one end
  ran past an axis limit even though its mean was on the axis. Such a bar now runs to the frame. Readings (and bars) whose
  mean is off the axis are still left out.
- A panel's *Hide points* also removes these caps. `tests/test_v2281_error_bars.R` (14 checks).

## v2.28.0 — 2026-11-23

**Panels that look alike: one choice gives the matching samples of every panel the same colour and marker.**
- **Sample styles across panels** (Panels section): *Each sample its own style* (the default, unchanged), *Same in
  every panel, line type changes by panel* (solid, dashed, dotted ...), *Same in every panel, markers filled / open by
  panel*, or *Same in every panel*. The k-th sample of every panel takes the colour, marker, fill and line of the k-th
  sample of the first panel, so the panels differ by one thing only. Samples are matched by their place in the panel,
  not by name. A sample shown in every panel keeps its own style; a panel's own sample styles still apply on top.
- The sidebar, the quick-edit strip, saved settings, project files and the analysis figures keep each sample's own
  style; the lysis curve, its legends, the legend key, the legend text and the samples-as-drawn table follow the choice.
- With the default every figure is byte-identical to v2.27.4. `tests/test_v228_panel_styles.R` (24 checks).

## v2.27.4 — 2026-11-23

**Each panel's legend is moved on its own; the last error bar keeps its cap at the end of a typed x range.**
- **Drag a panel's legend** (a figure of panels with *A legend in each panel*): every panel's legend has its own handle on
  the figure. Dropped inside its panel it stays exactly there (that panel's Legend: *Inside: where dragged*, with
  *Legend x / y* in the panel's settings); dropped outside, it goes to that side of its panel (right, left, above, below).
  The other panels are not touched. Saved with Save Settings and in project files. The per-panel Legend menu also has
  *Left (outside)*.
- **Error bars at the end of a typed x range**: with Custom X range ending at a time point (0 to 120 with a reading at
  120), the last bar's cap reached half a cap past the end and the scale dropped it, so the cap vanished. It is now kept
  and cut at the frame. Readings beyond the range are still left out.
- `tests/test_v2274_panel_legend_drag.R` (14 checks). Checked live: dragging panel B's legend moves only panel B's.

## v2.27.3 — 2026-11-23

**The multi-panel agreement everywhere: every panel the size of a single figure's panel, all equal, legends inside.**
- **Analysis figures with several panels** (the metric summary split by metric, the replicate panels): each panel is now
  the full panel size (65 x 65 mm in the journal standard) and the figure grows; they used to share one panel's area.
- **One legend for all panels** (split lysis curve) and **Compare side by side**: the single legend sits inside the block
  of panels, in the corner of the emptiest panel (an empty cell of a short last row counts as free). A chosen inside
  corner or a dragged place is kept; it used to be moved outside. Floating labels still use an outside legend.
- **Compose**: every figure placed in a composition keeps its legend inside its own panel (the lysis curve used to fall
  back to an outside legend when its corners held data); the figures keep their panel sizes.
- Single figures are unchanged. `tests/test_v2273_panel_rule.R` (13 checks).

## v2.27.2 — 2026-11-23

**Panels that look like the single figure: the same size each, with the legend inside each one.**
- Splitting a figure into panels now gives, by default, **every panel the size of a single figure's panel** (65 x 65 mm in
  the journal standard; all panels identical, the figure grows) and **a legend in each panel** (Panel size: *Each panel at
  the full panel size*; Legends: *A legend in each panel*, both now first in their menus). The old default squeezed every
  panel into one journal column (6 panels of about 22 x 32 mm).
- With the legend position *Inside: emptiest corner (auto)*, a panel's legend always stays **inside** that panel, in the
  corner with the least data, and the corners are measured against the axis (a log axis from 0.01 to 10 with curves at
  0.2 to 3 has an empty bottom). It used to be pushed outside, between the panels, when the curves filled the data's own
  range. A single figure keeps its own rule (unchanged, byte-identical).
- The other sizes (share, fit one / 1.5 / double column) and *One legend for all panels* are unchanged.
- `tests/test_v2272_panel_layout.R` (10 checks).

## v2.27.1 — 2026-11-23

**A Mac app to open it: Lysis Curve Plotter.app.**
- Double-click **Lysis Curve Plotter.app** in the repository folder (or keep it in the Dock): the app opens in the default
  browser with no Terminal window. A second click while it runs reopens the same page (one port, 8765; a port in use by
  something else is skipped). The server stops by itself about 15 seconds after the last browser tab closes (a page
  reload reconnects in time). R is found as the `.command` launcher finds it (CRAN, Homebrew, conda); without R the app
  says so and opens CRAN. After one start from the folder, a copy in Applications works too.
- `run_app.R`: `KC_PORT` (a fixed port) and `KC_AUTO_STOP=1` (stop after the last tab), both set by the app; run as before
  without them. The `.command` / `.bat` / `run.sh` launchers are unchanged.
- `tests/test_v2271_launcher.R`.

## v2.27.0 — 2026-11-23

**Save the whole project in one file, and open it without uploading the data again.**
- **Save project** (top of *Save / Load Settings*, and a **Save the project** link under the file picker) writes one
  `.kcproj` file: the data as loaded and as edited on the Data tab, the time column, the samples shown, excluded
  replicates and time points, the time filter, every setting and sample style (the Save Settings document: names,
  colours, markers, groups, panels and each panel's settings, label positions, notes), a loaded colour map and the
  Compare tab's second file.
- **Open project** (the same box), or the main **Choose CSV or Excel file** picker, restores all of it in one step. The
  table is stored column by column with every digit (repeated replicate names survive; Revert to loaded still works).
- A panel source from a settings file ("Column of the file: Strain") now waits until the data offers it, instead of
  falling back to Groups; the exclusion list and the time-filter slider are drawn even while their sections are closed,
  so a project's exclusions and time window apply at once.
- `tests/test_v227_project.R` (29 checks: tables, save in one session and open in another, the figure data, legend text
  and styles identical, bad files refused, the file picker route). Checked live: save, reload the page, open the file.

## v2.26.1 — 2026-11-23

**Colours no longer repeat past the eighth sample, and the fixes from a full review.**
- **Palettes:** Okabe-Ito (the journal default), Publication and Set1 used to start again after 8 samples, and the
  default colour cycle after 12, so with twelve samples "Phage 8" was black like the control. Each now keeps its own
  colours first (figures with up to 8 / 12 samples are byte-identical) and continues with 8 further distinct colours,
  each with a legend word of its own (purple, maroon, grey, olive, navy, magenta, green, brown), then generated ones
  (`distinct_colours()`, CIEDE2000-spaced). The legend text has four more colour words: navy, olive, maroon, magenta.
  Only Okabe-Ito's own eight are colour-blind safe; the notification now says so instead of warning about repeats. The
  palette preview shows every sample's colour (up to 24). Clear & Reset and Clear colour map use the same colours.
- **Statistics:** Sidak post-hoc confidence intervals were computed at 1 - alpha^(1/m) (a 39% interval for 6 pairs)
  instead of (1 - alpha)^(1/m) (99.15%); p-values were right. The replicate-statistics CSV now keeps the Tukey rows'
  sample names, adjusted p and method. Dunnett without a reference says which sample it used. The replicate-curve
  outlier flag also needs the replicate to be more than 10% of the sample's level away from the median curve (with
  three replicates a 1% spread was flagged). Local virulence is NA for a curve that stops before t_stat (it was
  inflated). Compare fits keeps the peak time point when time is shown in hours.
- **Reading files:** date-times that read either way (dd/mm or mm/dd) take the order that reads more rows, then the
  shorter run: a run crossing midnight no longer jumps a month or loses rows. A column with "temp" in its name is a
  temperature trace only if its values look like one (15-60): "WT temp 30" holding OD readings is a sample.
- **Variable Styling and settings:** hiding a sample or turning a page of the sample list no longer resets every other
  sample's colour, marker and line type (the widgets are redrawn with what they hold; a settings file, theme, palette
  change or Clear & Reset still sets them). Save Settings writes samples past the first 20 as drawn (they were saved
  black, with no marker). Regions and time markers come back from a settings file even when their lists were closed.
  A panel's title no longer lands in its legend-title box on load. A sample entry with only "shape_filled" keeps the
  Filled box on. Sample names from a settings file are shown as text in the load status. Clear & Reset gives each
  sample its startup colour (the default palette), and the figure, the sidebar and Reset share one default marker
  cycle (a sample past the 7th no longer changes marker when the sidebar is opened).
- **Panels:** a panel typed "Other" plus a sample with no panel no longer breaks the figure (duplicated level). With
  "Each sample its own panel" a name containing ";" is one panel, a renamed sample keeps its panel's settings and a
  sample later given the old name does not inherit them; panel names that differ only in punctuation have boxes of
  their own. A per-panel Y (or X) min of 0 on a log axis is left automatic with a note instead of breaking the whole
  figure. Quantile bands of a sample shown in every panel are computed over its own replicates (they pooled its rows
  repeated once per panel).
- **Compare:** each file's own replicates feed its range / IQR error bars, replicate traces, quantile bands and replicate
  points (the second file's panel showed the first file's spread; in overlay, range bars were missing).
- **Exports and legends:** the batch export's main figure and the composed figure keep the matrix legend and "a legend in
  each panel", as the Download button does. Sample names with markup (`*E. coli*`) are drawn in the analysis figures'
  legends. The legend text says "Symbols show the mean" when lines are hidden, and the "Samples as drawn" table lists
  only the samples the figure draws (pick mode).
- `tests/test_v2261_fixes.R` (64 checks). Figures with up to 8 samples (12 with the default colours) are byte-identical
  to v2.26.0, except the quantile bands of a sample shown in every panel (fixed above).
- Found by a three-part review of the whole app with Claude Fable 5.2.

## v2.26.0 — 2026-11-23

**One dataset, several panels, each set on its own.** (Panels section, after Axis Settings.)
- **Split the lysis curve into panels** with a new source, **Each sample its own panel**, and **Show in every panel** for
  the control: it is drawn in each panel beside its treatment (every error display: bars, shadow, spaghetti, quantile
  bands, jitter, combo, replicate points). A sample typed into two panels is `A; B`.
- **Any number of panels**; with 3, 5 or 7 the last row has a gap. **Panels per row** sets the grid.
- **Panel letters** A, B, C, a, b, c, 1, 2, 3 or i, ii, iii, bold at the left of each panel's name; **Panel names: None**
  leaves the letters alone (or nothing). **One letter for the whole set**: the Panel label (Figure Layout) is drawn once,
  top-left of the whole figure, over parts lettered a, b, c / 1, 2, 3; or **A1, A2, A3**, the parts of panel A, which
  carry the figure's letter themselves.
- **Panel size:** shared (as before), **Fit one column / 1.5 columns / a double column** (the whole figure is the journal
  width, the panels share it, and the height stays under the journal's maximum), or full size each.
- **Legends: A legend in each panel.** Every panel becomes its own figure, with its own legend, laid out in the grid with
  the panel letters; each panel's title, legend place and title, axis titles and x / y ranges can be set on its own
  (blank = as the whole figure). The Compose tab's "Lysis curve, one panel per group" uses the same panels and settings.
- **Pick the samples for each panel:** a **Number of panels**, and for each a name and the samples it shows (a sample in
  several panels, or in none: then it is left off the figure, its key and the legend text).
- **Each panel set on its own** (A legend in each panel): **Hide points / lines / error bars** per panel, and under
  **Samples in this panel** a sample's name, colour, marker, fill and line type in that panel only. The legend key is then
  each panel's key under its letter and name, and the legend text describes such a sample ("Uninfected (grey, filled
  circles, dashed line)").
- The Legend text adds "Panels: (A) Phage 1: Control, Phage 1; ..."; the legend key lists every sample once; Save
  Settings keeps the every-panel samples (`panel_every`), the picked panels (`panel_picks`) and each panel's settings and
  sample styles (`panel_settings`); Clear & Reset clears them.
- Figures that do not use the new options are byte-identical to v2.25.1 (startup figure, faceted figures in every header
  style, the composed figure). `tests/test_v226_panels.R` (53 checks).
- **Illustrated tutorial** (`docs/TUTORIAL.md`, also the first guide in the Help tab): the whole app step by step, with 42
  screenshots taken from the app (`docs/tutorial/`), recipes and troubleshooting.
- Known: the default palette repeats after eight colours, so with twelve samples "Phage 8" is black like the first
  sample; set its colour (or load a colour map) when the control is drawn in every panel.

## v2.25.1 — 2026-11-19

**Fourth click-through round: floating labels crossed with every export, the other tabs, save / reset / load and odd
label text.** Exports in all five formats, both archives, a second dataset, every transform, facets and 34 labels at once
gave no error. What was wrong, or missing against the "every figure app ships a legend key" rule:
- **A settings file saved after a visit to the Statistics tab loads back cleanly.** The summary table there reports its
  rows, sort and search box as inputs; they were written into the file and came back as "7 settings had the wrong type and
  were ignored". A table's own state is no longer saved, and older files that carry it load without the warning.
- **The legend key is in every archive.** "Download all figures (.zip)" now has `legend_key.svg` and `legend_key.png`
  beside `figure_legend.txt` (the figure bundle already had it), and the batch export starts with **Legend key** ticked
  next to the main figure.
- **Place the key on the figure** (Legend text tab): one switch beside the key. On = the legend is drawn on the figure,
  where it last was (the emptiest corner if nowhere); off = no legend on the figure. It drives the Legend position menu
  and follows it, so the key on the figure and the downloaded key are the same legend. With floating labels or direct
  labels (names only) the switch is off and the downloaded key still has every marker, fill and line type.
- **Many labels start in columns.** More than nine floating names or eleven extra labels used to pile up on the bottom
  edge, one on top of the other; a full column now continues in the next one. The first column is where it was.
- **The key of a matrix (grid) legend is that grid.** The downloaded key used to be the plain one-column key while the
  figure showed the grid; it is now the grid as drawn, title, rows and columns included.
- Help: the labelling summary and guide describe floating labels, extra labels and the key switch; the styling guide no
  longer lists floating labels as "not ported".
- **One panel per group says why the labels are gone.** With facets the ordinary legend is drawn and extra labels are
  not; the note under the Floating labels menu still said "drag each one". A line under the menu and under the
  extra-labels box now says so, and that they come back when the option is unticked.
- The colour sliders send plain numbers (a named value was logged as a jsonlite warning on every colour change).
- `tests/test_v2251_legend_key_everywhere.R`. The default figure is unchanged.

## v2.25.0 — 2026-11-18

**Floating labels: names you drag onto the figure.** (The lysis-curve-app had this; it is now here too.)
- **Legend position > Floating labels (drag each name).** The legend box is replaced by the sample names themselves, each in
  its sample's colour, each its own label inside the panel. Drag a name where you want it (next to its curve, usually);
  click it without dragging to rename it. The figure keeps its size.
- **Extra labels on the figure** (Label Options): type one label per line (a gene name, "lysis onset") and drag each to its
  place. `*text*` is italic, `**text**` bold, `x_{2}` / `x^{2}` sub- and superscript, so a gene name is `*mltG*`. They work
  with every legend position, including an ordinary inside legend.
- Places are fractions of the panel, so they hold on a log axis, with custom limits, on screen and in every export. A label
  is kept whole inside the frame. A drop is exact (the page sends how far the label was moved; a second drag starts from
  where the label is).
- **Saved and restored.** Save Settings writes the places (`label_positions`); Clear & Reset and "Put the labels back"
  return them to the default column; a settings file from the old lysis-curve-app loads its `floating_labels`.
- With facets (one panel per group) the ordinary legend is used instead: a place inside "the panel" has no single meaning
  there. Dragging needs the on-canvas preview (the default); the exports always carry the labels.
- `tests/test_v225_floating_labels.R` (30 checks). Figures without floating or extra labels are unchanged.

## v2.24.2 — 2026-11-18

**Third click-through round: the Data tab, the transforms, Statistics and Curve fitting.** About 90 option states on the
Statistics and Curve fitting tabs (demo data and a real one-replicate-per-block file) gave no error and no raw R text;
wide tables scroll in their own box. Two things were wrong.
- **The y axis follows the Transform.** "0-100 % of each sample's own maximum" was drawn on the default log axis from
  0.01 to 10, so every curve was squashed against the top, still labelled A550. Now "% of own maximum" and "ln(OD)" are
  drawn on a linear axis whatever the scale menu says, a transform drops the fixed OD decades for automatic ticks, and the
  default y label says what is plotted ("A550 (% of maximum)", "ln A550", "A550 relative to t = 0", "A550 relative to
  <control>"); the legend text uses the same wording. A y label you typed is left alone; "control" with no control sample
  chosen changes nothing.
- **Enter applies an edit in the data table.** The table's editor saved only when the box lost focus, so pressing Enter
  appeared to do nothing. The hint above the table says so.
- `tests/test_v224_canvas_ux.R`: 62 checks.

## v2.24.1 — 2026-11-18

**Second click-through round: Compose, Compare, settings, window sizes.** No errors in 17 Compose / Compare option states or
at four window sizes; four things were wrong.
- **Clear & Reset resets.** It worked only after a settings *file* had been loaded: a figure styled by hand stayed as it was,
  with a status line ("No imported settings to clear.") that is usually scrolled out of view. It now always puts every
  visual setting and every sample's colour, marker, line type and display name back to the defaults, after asking (it
  cannot be undone; data, sample selection and time filter are kept).
- **A saved settings file loads back cleanly.** Loading a file the app had just written reported "8 settings had the wrong
  type and were ignored": the number boxes that were blank. A blank box is now read as blank (and clears a box filled in the
  meantime). Buttons and file pickers (Clear & Reset, Load Demo Data, the colour-map picker, Reload paper style) are no
  longer written into the file. Save, Reset, Load now reproduces the styled figure byte for byte.
- **Dashed and dotted lines show in the legend.** In the standard 4 mm key the marker covered the pattern, so a dashed and a
  solid sample looked the same in the legend (the Compare overlay draws the second dataset dashed). When a dashed, dotted
  or dot-dashed line is drawn, the keys are 9 mm long. Figures of solid lines are unchanged.
- **Night mode:** the Quick edit heading was dark on dark.
- `tests/test_v224_canvas_ux.R`: 52 checks.

## v2.24.0 — 2026-11-18

**The canvas as a user handles it.** Found by clicking through the app in a real (headless) browser, making figures on
every tab and measuring what came out.
- **Right-click > Copy Image.** The main figure is an inline SVG (its labels are clickable), and browsers offer no "Copy
  image" on that. A PNG of the figure (the Copy figure pixels) now lies invisibly over it and takes the right button only
  (and Ctrl+click on a Mac), so the browser's own menu has Copy Image and Save Image As. Every other click reaches the
  figure as before; the Copy figure button and Cmd/Ctrl+C still work.
- **Moving the legend.** The legend is dragged as a live copy of itself (its old place dims), it stays inside the frame,
  and it lands where it is dropped: the panel and the legend box are read off the figure's own rectangles (the old
  estimate landed about 34 px off). Dragged out of the panel, a label names the side it will go to and says the figure
  grows there. The copy stays until the redrawn figure arrives, so nothing jumps back. Clicking a legend name through the
  drag overlay opens the rename editor again (the page's click handler closed it at once).
- **One scale on screen.** The preview zoom is chosen for the figure without an outside legend, so moving the legend above
  / below / beside the panel no longer shrinks the whole preview (2x became 1.75x), and the analysis, fit, composed and
  compare previews use the main figure's zoom (they filled the column: up to 4x next to the main figure's 2x). A 65 mm
  panel is now the same size on screen on every tab. A figure too wide or tall for the window is still scaled to fit.
- **One legend.** A legend title, wrapped names or marked-up names split the key in two (a second, black list): the marker
  scales now carry the same title and labels as the colour scale.
- **Long legends wrap.** A legend above / below the panel that is wider than the figure goes onto more rows, and one beside
  the panel that is taller than the figure onto more columns; it used to be cut off at the figure's edge.
- **JPEG at its true size.** The JPEG carried no resolution, so a 77 mm figure at 600 dpi opened 640 mm wide while the PNG
  and TIFF opened at 77 mm. It is now written with a JFIF header that records the dpi: all five formats give the same
  physical size.
- **Small things.** Analysis downloads are named once (`auc_75x73mm.svg`, not `auc_auc_75x73mm.svg`; a typed panel label is
  still added). A download with nothing to write (the bootstrap table before a run, OD at times with no time chosen) says
  so in a notification. Before any data the figure area says how to start. No favicon request (a 404 in the console).
- `tests/test_v224_canvas_ux.R` (44 checks). The startup figure is byte-identical (styling suite 236 / 0).

## v2.23.9 — 2026-11-10

**Filled vs open markers: one rule, everywhere.** The per-sample **Shape** menu is now the base forms only (Circle, Square,
Triangle Up, Triangle Down, Diamond, Cross, X, Plus, Star) and one **Filled (off = open marker)** box decides filled or
open; the old "Open Circle / Open Square / Open Triangle / Open Diamond / Open Triangle Down" entries are gone (they fought
the box: "Open Circle" with Filled on drew a filled circle). An open marker is a hollow marker in every error display
(bars, shadow, combo, quantile bands: it used to be painted with the curve colour whenever a band was drawn) and in every
analysis figure that draws sample markers (normalised OD, dose-response, difference from reference, metric explorer, the
bar/dot summary, time to half lysed, over time with stars, curve fitting, residuals, Q-Q) and in Compare; a sample with
Filled off used to be solid in those figures. The legend key, the embedded legend, the legend key image and the legend
words ("open squares", "filled circles") read the same rule as the panel, so they match what is drawn (the key fill is
white for an open marker, the colour for a filled one). Old settings files, themes and N4 files with the old codes (21, 22,
24, 23, 1, 0, 2, 5, 6, 123, 125) load as the same look: the menu shows the base form and the box its value; saved files
now always hold the base codes. Startup figure and every styling scenario are unchanged byte for byte.

## v2.23.8 — 2026-11-10

**Load and download a colour map (CSV).** Save / Load Settings has **Load colour map (CSV)** (a status line and **Clear
colour map** under it); the Legend text tab has **Download colour map (CSV)** next to the legend key. The file is
`"Sample","Hex","Colour_Name"`, one row per drawn sample in legend order (display name, upper-case hex, the colour word the
legend text uses). On load, headers are matched case-insensitively (Sample / Name / Sample_name / Variable; Hex / Colour /
Color), a semicolon, a BOM or CRLF are fine, Colour_Name is ignored, bad rows (empty name, not #RRGGBB) are skipped and
counted, and the first row of a repeated name wins. A loaded map sits above the paper style and below any colour you pick
by hand or in the quick-edit strip; the figure, the legend key, the legend text and the Samples-as-drawn table follow. A map
loaded before the data applies when samples with those names appear. A map you download loads back unchanged. Nothing is
added to the saved settings.

## v2.23.7 — 2026-11-09

**Hardening round 4: run-time selects, multi-selects and the Compare tab's second file.** A fourth break-and-fix pass fuzzed
the 13 selects whose choices are set at run time (samples, columns, sheets, themes, facet sources, widths), the seven
multi-selects and the second-file picker with values a browser never sends (unknown names, vectors, lists, NA, 500 names,
100 kB strings, path-like theme names, malformed upload messages, empty / binary / zero-column / header-only files).
Sixty-one probes ended the session and forty-one gave silent wrong output; none hangs. Fixes:
- `sel1()` now also checks a run-time select against the choices of the moment (`dyn_choices()`), and a new `sel_multi()`
  reads every multi-select as the valid subset of its choices. A stale or scripted value is the default, never a sample,
  column, sheet or theme that does not exist.
- A cell edit or a time-column change while the blank or control sample held a vector no longer ends the session;
  `analysis_metrics = list()` no longer kills the analysis figure; a vector into the sheet picker no longer destroys the
  session; Apply / Delete theme with a path-like name ("../../x") no longer reaches another theme's file.
- The second file of the Compare tab has the first file's guards: a malformed upload message is ignored, a file that cannot
  be read is one notification plus a line under the picker (no raw R text), and a file whose sample names share nothing with
  the main data says so once (both datasets are still drawn; a sample is paired across files by its exact name).
- 20 new checks in `tests/test_v222_hardening.R` (343 total) with fixtures under `tests/fixtures/round4/`. Figures for
  valid inputs are unchanged (the styling byte test holds).

## v2.23.6 — 2026-11-09

**Shades in the legend words.** When two curves share a colour word (the paper style's #0072B2 and the default #56B4E9 are
both "blue"), the legend text and the Samples-as-drawn table now say "dark blue" and "light blue" (with three or more, the
darkest and the lightest are qualified and the middle keeps the plain word). Identical colours keep identical words; a lone
colour is unchanged (`colour_words()`; `colour_word()` for one colour is as before).

## v2.23.5 — 2026-11-09

**Paper style shared with CFU Plot Studio.** CFU Plot Studio 0.4.0 writes a `paper_style.json` (font, sizes, and a sample
name -> colour table); lysis-curve-app and plaque-toolkit already read it, and now this app does too, so one strain keeps
one colour and one font across the tools. Only CFU Plot Studio writes the file; this app only reads it.
- **Where it is looked for:** `CFU_PAPER_STYLE` (a path) if that environment variable is set, else `paper_style.json` in
  the app folder. It is read once at start (after the first page flush) and again on **Reload paper style** (Save / Load
  Settings section, under a status line: "Paper style: <path>, saved <date>; colours for N samples" or "No paper style").
- **Allowlist (nothing else is read):** `font_family` (+ `font_family_custom`) -> Font Family (a family not in the menu
  goes to the nearest entry, Sans Serif if nothing is close, and the style's `ignored` / `notes` record it);
  `title_size` -> Title Font Size; `font_size` -> Axis Label Size, and 0.8 x (rounded) -> Axis Text Size and Legend Font
  Size; `sample_palette` -> the colour of each sample by its name. `axis_color` and `axis_line_width` have no matching
  control here (no axis colour box; the axis line is in points) and are ignored, as are plot titles, legend position,
  angles, sizes, axis limits and every other key. The file never goes through Load Settings.
- **Colour precedence for a sample:** quick-edit colour > the colour picked in its own Variable Styling box > the paper
  style's colour for that name (raw or display name, exact match) > the colour palette > the default cycle. A colour set
  by hand always wins; legend keys, the legend text and every figure follow.
- A missing file changes nothing (the figure is byte-identical); an unreadable one (bad JSON, not an object, over 16 MB)
  says so in the status line and applies nothing. Values are type-checked and clamped to the controls' ranges.

## v2.23.4 — 2026-11-09

**Drag the legend on the figure.** New **Legend position: Inside: custom (drag it on the figure)** with **Legend x / y**
boxes (fractions of the panel, 0 = left/bottom, 1 = right/top). On the inline figure preview a faint dashed box appears
over the legend when you hover it: drag it where you want it. Dropped inside the panel it switches to the custom position
and fills x / y; dropped outside the panel it snaps to the nearest side (right / left / top / bottom). Clicking a legend
entry still renames it. The export uses the same theme, so the file matches the preview. The startup figure is unchanged.
## v2.23.3 — 2026-11-09

**A "Legend text" tab.** The drafted figure-legend text (with the colour words) and the legend key were in a sidebar section
about 3000 px down the page. They now have their own main tab beside Lysis curve: the legend draft with a **Copy text**
button, a **Samples as drawn** table (name, colour swatch with its word and hex, marker, line type, one row per plotted
sample, always as the figure is drawn), and the legend key with **Download legend key** and **Copy key**. The sidebar
section keeps a one-line pointer. Same outputs and files as before.

## v2.23.2 — 2026-11-09

**Copy figure to the clipboard.** Since v2.22.0 the Lysis curve preview is the export SVG drawn inline (so its labels
are clickable), and a browser offers no right-click "Copy image" on an inline SVG: the figure could no longer be copied
from the page.
- **Copy figure** button beside every figure's download button (Lysis curve, Analysis figures, Curve fitting, Compose,
  Compare) and **Copy key** by the legend key preview. The page draws the current preview to a PNG in the browser (the
  inline SVG through a canvas, the PNG previews redrawn) and writes it to the clipboard; a notification says it worked
  (with the size) or why it did not (no clipboard support, permission refused, no figure on the page).
- **Cmd/Ctrl+C** while the mouse is over a figure preview copies that figure (nothing happens while text is selected or a
  field has focus, so ordinary copying is untouched).
- The clipboard holds a screen-resolution PNG (at most 4000 px on the longer side); **Download Image** stays the path
  for print and journal files. No export path, the figure or the inlined SVG changed.
- The Lysis curve figure box shows a hint on hover pointing to Copy figure.

## v2.23.1 — 2026-11-08

**Legend key for every figure.** A one-click, colour-exact key to place beside a figure, and colour words in the legend
text, for the figure-preparation step: the legend you start writing from.
- **Legend key**: a separate image cut from the figure's own legend, so every plotted sample's colour, marker, fill, line
  type and display name are exactly as drawn, in the figure's font, white background, in the Export format (SVG, PDF,
  PNG, TIFF or JPEG). `legend_key_grob()` takes the legend of the figure (a hidden, inside or direct-label legend is
  rebuilt on the right) and `write_legend_key()` writes it, measured on an explicit `pdf(NULL)` device. A figure with no
  sample legend of its own (the metric summary, the time-to-threshold bars) gets the main figure's key: colours and names
  are by sample.
- **Where the buttons are**: *Lysis curve* tab, Figure Legend Text section, with a small preview under the legend text
  (`legend_key_main.<ext>`); *Analysis figures* tab under Download figure
  (`legend_key_<analysis type>.<ext>`); *Curve fitting* (`legend_key_fit`), *Compose* (`legend_key_compose`) and
  *Compare* (`legend_key_compare`) next to their figure downloads. With no data, or every point filtered away, a
  download is refused with a notification like the figure's own.
- The **figure bundle** adds `legend_key.svg` and `legend_key.pdf` (the main figure's key) and lists them in its README;
  **batch export** has a *Legend key* output (`legend_key_main.<format>`).
- **Legend text starter with colours**: "Curves: MG1655 (black, filled circles); MG1655 + WT (orange, filled squares);
  ..." from the colour, marker (only when points are drawn, filled or open as drawn) and line type (only when not solid)
  of each sample; `colour_word()` picks the nearest of twelve colour names.
- No new settings. The journal startup figure and the golden sizes are unchanged (`tests/test_v222_styling.R`,
  R2-REG01); new suite `tests/test_v223_legend_key.R`; the legend-text check of `tests/test_v210_figure_export.R` has the
  new sentence.

## v2.23.0 — 2026-11-04

**One tool instead of three, and a hardening pass.** The features of the N4-paper lysis-curve app and of the older
lysis-curve-app are now in this app (data tab, transforms, compare, presets, themes, notes, batch export, markup, error
modes, panels, matrix legend), with a statistics and curve-fitting layer comparable to GraphPad Prism. Then three rounds
of adversarial testing (about 20 000 server cells, 190 ingest files, 46 engine probes, 3 434 direct-input cells) and five
fixing passes. The
journal startup figure (Nature single column, 89 x 65 mm) is unchanged; see *Result changes* below for the four
numbers that moved on purpose.

### Data tab and ingest (`docs/DATA_TAB_AND_TRANSFORMS.md`, `tests/test_v222_data.R`)
- Detection: every non-time numeric column is a sample by position (replicate columns that share a name are pooled);
  only a temperature column (`T°`, `temp`, `°C`, whole-word match) or a non-numeric column is dropped, and the data
  summary names what was dropped and why. Long format recognises `strain` / `Strain`; wells are the samples when no
  other group column exists. `time_col_choice` overrides the time column without re-reading the file.
- *View & edit* (editable DT table, every edit goes through the ingest path, *Revert to loaded*, *Download current
  data*); *Enter data* (paste Excel / CSV text, separator auto-detected); `.xlsx` / `.xls` upload with a sheet selector.
- Exclusions that filter: OD-range exclusion on the raw readings; per-replicate exclusion (`excluded_reps`, drawn as
  hollow grey circles), applied in every mean, statistic, metric, fit and export and named in the provenance.
- Blank / baseline (`blank_mode`: constant, a blank sample, mean of the first k points) and transforms
  (`transform_mode`: t0, control sample, 0-100 % of own maximum, ln(OD)) in one place, `transform_frame()`.
- Replicate QC table (median / max CV %, high-CV flag), n = 1 warning, Samples All / None, extinction floor and
  t_stat override inputs. `run_app.R` installs `DT` and `readxl`.

### Statistics engine (`docs/STATISTICS_REFERENCE.md`, `tests/test_v222_stats.R`)
- Pure-function block `v2.22 stats engine`: column statistics (Prism-style skewness and kurtosis, geometric mean),
  `normality_table()`, `qq_frame()`, `variance_check()` (Brown-Forsythe, Bartlett), `omnibus_table()` (ANOVA with
  eta squared, Welch ANOVA, Kruskal-Wallis), `posthoc_table()` (Tukey, Holm-Welch, Games-Howell, Dunn, Dunnett,
  Bonferroni, Sidak), `two_way_time_anova()` (sample x time with wells as repeated-measures subject: `nlme::lme`
  with AR(1) errors, else `aov` with `Error(well)`), `per_time_comparisons()`, `outlier_tests()` (Grubbs, MAD, IQR;
  flags only), `auc_table()` / `auc_compare()` (trapezoid AUC above a baseline, relative AUC with a log-delta CI),
  `one_sample_tests()`, `correlation_table()`, `linear_fit_table()`, `stats_method_sentence()`.
- Every table carries a `note` column that is honest at n = 3; bad input returns NA rows with a note, never an error.
  `rstatix`, `car`, `nlme`, `mvtnorm` are optional (Dunnett falls back to Holm-Welch without `mvtnorm`, and says so).

### Fitting engine (`docs/FITS_V222.md`, `tests/test_v222_fits.R`)
- Block `v2.22 fits engine`: `fit_lysis_models()` (post-peak one-phase decay and decreasing 4PL: k, half-life, t50,
  plateau with profile / Wald intervals), `fit_quality()` (R2, adjusted R2, RMSE, AIC, AICc, BIC, runs test,
  Shapiro-Wilk), `akaike_weights()`, `fit_bands()` (delta-method confidence and prediction bands), `fit_growth_object()`,
  `fit_exponential_window()` (log-linear exponential phase, automatic window; vectorised, 5 000 points in 0.05 s),
  `compare_fits()` (Prism-style extra-sum-of-squares F test between samples), `fit_dose_response()` (4PL on log10 MOI,
  EC50 with interval), `fit_weights()`, `fit_residual_frame()`.

### Statistics and Curve fitting tabs (`docs/STATISTICS_AND_FITTING_UI.md`, `tests/test_v222_integration.R`)
- Statistics tab sections: column statistics, assumption checks with a Q-Q figure, post-hoc method selector with the
  omnibus table, time-course ANOVA with per-time comparisons, AUC, outliers, one-sample tests, an archive of all
  tables and a rectangular CSV for each (one long table per file, so `read.csv` and Excel open them).
- Analysis figures: *Per-time comparisons vs reference (stars)*, *AUC per sample*; metric-explorer correlation and
  straight-line fit with a band; MOI dose-response 4PL with its EC50.
- Curve fitting: fit statistics and Akaike weights for the growth fits, confidence / prediction bands, lysis models
  per sample or replicate with a weighting scheme, exponential-growth window, compare fits; a residual figure.
- Reports gain a "Statistics (v2.22)" section; the methods draft gains one sentence per section used; the dashboard
  gains AUC and exponential-window doubling-time cards.

### Figure styling (`docs/STYLING_AND_MARKUP.md`, `tests/test_v222_styling.R`)
- Text markup everywhere (`_{sub}`, `^{sup}`, `*italic*`, `**bold**`, `\*`) with buttons and Ctrl+= / Ctrl+Shift+= /
  Ctrl+I / Ctrl+B; the wavelength auto-subscript stays.
- Error display modes spaghetti, quantile bands, jitter, combo; error types Range and IQR (asymmetric).
- Panels section (panel source, panels per row, axis scales, header style), axis frame (Automatic / Box / L / None),
  legend title / style / wrap, direct labels at line ends, matrix (strain x MOI) legend, hide lines, open shapes.
- Linear / sqrt major and minor tick intervals with a guard against the zero-length-unit crash; minutes <-> hours
  conversion of plotted times and time metrics; `publication` palette is now Okabe-Ito (the old ColorBrewer set is
  `set1`; older settings files are migrated, `styling_schema`); Rate of OD change (dOD/dt) figure; metric-summary
  sort / horizontal / custom colours; heatmap colour scales; Band / Presentation / PDF-vector one-click looks.

### Compare, presets, themes, notes, batch export (`docs/COMPARE_PRESETS_EXPORTS.md`, `tests/test_v222_compare.R`)
- Compare tab: a second file through the same ingest code, overlay or facet, true-size preview, every export format,
  a composer panel.
- *N4 paper look* preset; the loader reads the N4 app's flat JSON and the lysis-curve-app structure and reports
  "N global, M sample settings applied, K ignored" with reasons.
- Project themes (named per-sample styles in `themes/`, auto-apply on load), notes caption and notes pages, batch
  export of any set of outputs with parity frames for PowerPoint and GIF, *Welch + Wilcoxon side by side*, night mode.

### Click-to-edit labels on the figure (v2.22.0) and Help tab (v2.22.1)
- See the two entries below; both are part of this release.

### Hardening (`tests/test_v222_hardening.R`, 320+ checks, fixtures in `tests/fixtures/`)
- **File load never ends the session.** The CSV branch of the file observer is wrapped like the Excel branch; empty,
  binary, UTF-16 (Excel "Unicode Text", SoftMax Pro), Latin-1 / cp1252 and gzip-renamed files either load (UTF-16,
  Latin-1) or refuse with a plain sentence ending "The file was not loaded." Header-only, time-only, one-column,
  all-OVER and no-readable-time files are refused with a specific message. Long files with `Time, Well, OD` load with
  the wells as samples. Quoted thousands / decimal commas, padded preambles, Excel merged titles and metadata blocks,
  empty first sheets, `write.csv` index columns, `Cycle` columns, AM/PM times, time-of-day clocks that cross midnight
  and Excel time cells that start at midnight are read correctly. A blank time cell between stacked blocks no longer
  hides the restart. The upload cap is 50 MB.
- **Nothing kills the R process.** Every export and preview size and dpi goes through one clamp (`safe_figure_size_in`),
  so a negative, zero or NA Compose size can no longer reach ragg / libjpeg; typed font sizes, thicknesses, tick length
  and counts are read through `num_or`; settings files are clamped to each box's range with a count in a notification.
- **No raw R text in the figure area.** Filters that leave no data show "No data left after the current filters ..."
  and every download refuses with a notification instead of writing the placeholder; cleared or reversed axis limits,
  log floors, single time points and non-finite tick intervals draw; deselecting every sample says so.
- **Right numbers.** Time-point exclusion matches within half the minimum time step (it used to swallow seven points on
  a seconds-scale run) and follows the displayed time unit; sample keys are exact (`A` and `A.4` no longer merge);
  Tukey with a reference reports group minus reference; Grubbs with ties gives NA with a note; zero within-group
  variance is "undefined", not p = 1e-61; MOI parsing needs the whole word; `safe_id` collisions get a hash suffix;
  the all-NA sample is dropped at load with a note; batch export of notes alone produces an archive.
- **No hangs.** `fit_exponential_window` is vectorised; the bootstrap has a run budget and a time budget
  (`n_boot_used` is shown); two-way ANOVA and post-hoc tables return a note above a size instead of running for
  minutes; `rolling_slope` is closed-form (a 96 x 150 plate select-all went from 98 s to 31 s CPU); time-limit stops are
  re-raised instead of swallowed.
- **Headless rendering** uses a null raster device: no "Arial not found" warning spam, no `Rplots.pdf`, no duplicated
  `override.aes` or "No shared levels" warnings. `shiny::validate` is called explicitly (jsonlite masks it).
- **Round 2 (after a second adversarial pass over the round-1 code).** Figure sizes are measured on an explicit
  `pdf(NULL)` device, so the journal startup figure is 217.94 x 210.21 pt whatever `options(device)` is (the null raster
  device had moved every figure by 1-3 pt; a golden-size test now pins all 20). Settings and theme files: every numeric
  key is type-checked and clamped to its own control's range (the ranges are collected from the UI), strings are capped
  at 10 000 characters, unknown keys are linear, and an unreadable or non-settings file is one plain sentence; `1e308`
  shape sizes / axis angles, 5 MB labels and 100 000-key files no longer hang. Ingest: odd-byte UTF-16, clocks before
  01:00 and "12:05 AM", a count of unreadable-time rows (a column that cannot be read is refused), one number
  convention per file, a one-line preamble, the Excel sheet selector before the first ingest, blank replicate headers
  filled from the left in upload and compare, blank group cells dropped with a count, the most distinct group column,
  a numeric dose-like long column labelled "MOI 0.1" and so on. Empty states: fit, QQ, residual, compare and analysis
  downloads refuse; replicate QC shows a sentence; no header-only CSV. Statistics and exports: the methods sentence
  gives the real wells per sample, extinction notes in every metrics table, bootstrap draws are equal across samples
  under the time budget and a clamped `boot_n` is noted, reversed per-sample windows are swapped, `MOI 1e400` is NA,
  no panel below 5 mm, one notification per distinct bad size, a one-time "may take a minute" note for large plates,
  and CSV cells that start with `=`, `+`, `-`, `@` or a tab are prefixed with a space (spreadsheet formula injection).
- **Round 3 (every input driven directly, 3 434 cells).** A scripted client or a settings file can send a select a value
  that is not one of its choices, a number box a word, a slider 1e308, or a custom-message handler a bare string; 31 of
  those ended the session (an unhandled observer error), one hung (a 1e308 point size) and 131 reached the figure area as
  raw R text. Now: the settings loader checks every static select and radio value against the control's choices (counted
  with the wrong-type keys); typed numbers are read through one clamp (the control's own range, the default when the box
  is empty or not a number); the point-size and stroke sliders are held to their ranges; the cell-edit, quick-edit and file
  observers ignore a malformed message; the sample selection keeps only samples of the loaded file; single selects are read
  as one string among the choices, else the default. A re-run of the 178 failing cells shows none left. The guard-message
  window is 20 s so a slow machine still shows a repeated guard once per cycle.

### Result changes (on purpose; all are visible in the tables and methods text)
- `extinction_time` is a crossing **from above** the floor. A curve that starts below 0.05 and never rises above it is
  NA with the note "starts below floor" (it used to report its first time point).
- Two-way time-course ANOVA uses `aov` with `Error(well)` above 12 samples or 1 500 readings (the AR(1) mixed model
  needs minutes there); the method text names the model actually used (`model_used`).
- Tukey with a reference sample reports group minus reference (the sign was reversed).
- Post-hoc and replicate-statistics CSVs are one rectangular long table per file (they were multi-section).
- A long-format file whose group column is numeric (`Time, MOI, OD`) now labels the samples `MOI 0`, `MOI 0.1`, ...
  instead of the bare numbers (a column named Sample / Group keeps its values).

## v2.22.1 — 2026-11-03

**A labelling tutorial and a Help tab.** Figures are unchanged.

- **How to label a figure** (`docs/LABELLING_HOWTO.md`): a ten-minute walkthrough on the demo data, then one
  section per kind of label: sample names and legend entries (and naming samples so the MOI is read), axis titles
  and the time unit taken from the x label, title and subtitle, legend position, end-of-line labels, panel letters
  (the four places that set one), marker / threshold / region labels, significance marks, point and dataset labels,
  the Figure Legend Text, a checklist before export and a table of common mistakes. The README gains a "How to label
  a figure" subsection under *Using the App*, and the user guide points to the tutorial. The two gallery renders it
  embeds (`docs/gallery/main.png`, `metric_summary.png`) are now tracked next to `gallery.png`, so they are there in
  a fresh clone (`tools/render_gallery.R` still regenerates them).
- **Help tab** (last main tab): the labelling summary, then every guide of `docs/` (the tutorial open by default,
  the user guide, figure standards, styling and markup, data tab, statistics and fitting, the references, phases
  and bootstrap, compare and presets) plus the README and the changelog, each a collapsible section. The files are
  read when a session first opens the tab (server output `help_guides`; `docs_dir_path()`: option
  `killcurve.docs_dir`, else `APP_DIR`, else `docs/` in the working directory) and rendered with commonmark (a
  plain `<pre>` without it), so no document text sits in the static page; images are served from the `kc_docs`
  resource path and a link between guides jumps to the other guide's section. A guide whose file is missing is
  skipped.
- Tests: `tests/test_v221_ui.R` checks the tab, its contents, the rewritten links and images.

## v2.22.0 — 2026-11-02

**Click-to-edit labels on the figure.** Renaming a legend entry or an axis title meant finding the box in the
quick-edit strip or the sidebar. The true-size preview of the main figure now is the export SVG, inline, and its
labels are clickable. The exported files are byte-for-byte unchanged (the export path is untouched).

- **Inline SVG preview.** With *Edit labels on the figure* ticked (`canvas_edit`, default on, saved with the
  settings, in the quick-edit strip's header) the Lysis curve preview is `output$od_plot_svg`: the file svglite
  writes for the export, with the `<?xml?>` prolog removed and the root width / height set to the preview size
  (`svg_inline_for_preview()`; the viewBox stays). It is literally the file Inkscape opens. Unticked, or in the
  pixel-canvas mode, the preview is the PNG as before; the Analysis, Compose and Curve fitting previews are
  unchanged. An SVG over 6 MB shows a note instead of the figure.
- **Click a label.** A legend entry opens a small popover with the name, a colour picker and a *show* box; the
  x-axis title, y-axis title, title and subtitle open a text box. Apply (or Enter) writes into the existing
  quick-edit / sidebar inputs (`qe_name_<id>`, `qe_color_<id>`, `x_axis_label`, ...), so renaming, recolouring
  and hiding behave exactly as in v2.21. Esc, a click outside or Close leaves everything as it was.
- **Limits.** Only the samples in the quick-edit strip (the first 96) are clickable; a hidden sample is
  re-shown from its *show* box in the strip. Tick labels, facet strips and the legend title are not editable on
  the figure. A label is matched by its text, so two samples with the same display name share the first match.

## v2.21.0 — 2026-11-01

**Sticky figure, accordion sidebar with a jump menu, quick-edit strip, rename samples everywhere.**
Three usability complaints: the figure scrolled out of view while a long sidebar was edited, renaming a sample
was buried in Variable Styling and only changed the legend, and finding a section in a sidebar of thirteen was
slow. The default main figure is unchanged (the v2.9 byte-identical check is unchanged); the two new inputs
have `APP_DEFAULTS` entries (placed right after `demo_scenario`).

- **Sticky figure.** The layout is now a flex row (`#kc_layout`, sidebar 25 %); the figure column
  (`#main_panel`: size bar, tabs, figure) is `position: sticky; top: 0; max-height: 100vh` with its own
  scrolling, so it stays in view while the sidebar scrolls. `sticky_figure` (checkbox at the top of the
  sidebar, default on, saved with the settings) removes the `kc-sticky` class in the browser; on a window
  narrower than 768 px the columns stack and nothing is pinned. While the column is pinned the auto-fit
  preview zoom also fits the window height (`sticky_viewport_height`, reported by the page; the main figure
  only; the quick-edit strip is reserved for while it is open), so the figure and the strip are in view
  together. Every existing input and output id is unchanged.
- **Accordion sidebar.** The thirteen sidebar sections are `kc_section()` details elements that close each
  other (one open at a time; native `<details>`, so Enter / Space on a summary still work). **Jump to a
  section...** (`sidebar_jump`, UI only, not saved) opens a section, scrolls it to the top of the window and
  focuses its summary; **Collapse all** closes them. The Statistics tab's sections stay independent.
- **Quick-edit strip** under the figure (Lysis curve tab; `quick_edit_open`, default on, *Hide quick edit*
  link). One row per loaded sample: a 12 px swatch, the name (`qe_name_<id>`), a colour picker
  (`qe_color_<id>`) and a **show** box (`qe_show_<id>`: a click removes / adds the sample in Select Samples,
  in plot order). The X- and Y-axis labels and the legend position were **moved** here from the sidebar
  (same input ids; a one-line note remains in Axis Settings and Figure Layout). A colour picked in the strip
  is the sample's colour (`rv$qe_colors`, read first by `resolve_aesthetics()`); the sidebar colour widgets
  follow it, a different colour chosen in the sidebar replaces it, and the swatches follow the sidebar.
- **Rename samples everywhere.** `rv$display_names` (raw column name -> display name) is fed by the name
  boxes. The legend labels read it (the Variable Styling "Legend Label" box is gone: one source of truth),
  and so do the tables of the Statistics tab and the Dashboard, the curve-metrics, per-replicate-metrics,
  statistics (`sample`, `versus`, Tukey `comparison`, warnings and notes), extraction, phases, bootstrap and
  fit tables, the all-metrics comparison, the QC flags, the reports (the data provenance lists
  "raw column name → display name"), the Figure Legend Text, the methods text and the PowerPoint slide titles.
  The CSV downloads and the bundle's tables carry `sample` (display) with `sample_raw` right after it (and
  `versus_raw`, `comparison_raw`). The raw column name stays the key in `rv$col_map`, `selected_samples`, the
  reference sample and the settings file (`sample_aesthetics` still keys by raw name; its `legend_label` is
  the display name, so older files load). MOI is read from the raw name; a display name fills in a sample
  whose raw name has no MOI. `curve_metrics_current()` gains a `sample_display` column while any sample is
  renamed. The bundle's `source_data_tidy.csv` keeps the file's own names.
- Tests: `tests/test_v221_ui.R`.

### More figures

**Four new analysis figures, and the metric summary gains three more styles and significance brackets.**
The default main figure and the default metric summary are unchanged; every new input has an
`APP_DEFAULTS` entry (the last entries of the base list) and is saved with the settings. The new figures are
analysis types, so they are also composer panels and files of *Download all figures*.

- **Metric summary styles** (`metric_style`): "Dot plot (replicates, mean bar)" (default, the v2.11 look),
  "Bar (mean ± error, replicates as points)", "Box plot" and "Violin".
  - Bar: columns in the sample colour (alpha 0.85, width 0.6), whiskers = the main error measure (drawn dark
    when the whisker colour follows the sample, since a same-coloured whisker vanishes inside its bar),
    replicates as open circles on top, and the y axis starts at 0 (a facet with negative values gets its own
    room below the axis).
  - Box plot: one box per sample (outliers as open circles) with the replicate points. Violin: untrimmed,
    equal-width densities (`trim = FALSE`, `scale = "width"`) with the replicate points and a mean bar.
- **Significance brackets** (`metric_brackets`, off by default): a bracket with its stars for every pair of
  samples that reaches Holm-adjusted p < 0.05 in `compare_replicate_metric()` (all pairs: no reference), stacked above
  what the facet draws (points, whiskers, box whiskers, violin tails), the narrowest lowest, at most 6 per
  facet (the most significant), stars at the axis-text size. Plain `geom_segment` + `geom_text` (no `ggsignif`).
  The stars against the reference are off while brackets are on. A sample needs 2 or more replicate values;
  groups with n < 3 add the low-power warning to the figure's note, and a facet with more than 6 significant
  pairs says so. The note appears under the Analysis tab's controls, never on the artwork.
- **OD at chosen times** (`od_at_times`): grouped bars (or dots with `extract_style` = "Dots") of the mean
  OD at the times typed in the Statistics tab's *OD at chosen times* box (`extract_times`, `extract_method`
  are shared); the samples sit side by side, whiskers = the main error measure, replicate points optional
  (`extract_points`). With no times typed it shows the first, middle and last time points and says so in the
  note. A log y axis (the main figure's scale) draws the bars from a floor below the data, since `geom_col`
  anchors a log bar at OD 1. A time outside a curve's range is left out (never extrapolated) and counted in the note.
- **Time to an OD threshold** (`time_to_threshold`): per sample, the time its replicates cross
  `extract_threshold` in `extract_direction` (from the start or, with `extract_after`, from the peak), in the
  dot-plot look of the metric summary: replicates as open circles, a bar at the mean, whiskers = the main error
  measure; y label "Time to 0.15 (min)". Samples that never cross keep their (empty) slot and are listed in the
  note; a threshold nothing crosses is "Figure not available" with the reason.
- **Replicate small multiples** (`replicate_facets`): one panel per sample sharing the panel area (the
  fixed 65 mm is split between the panels), each showing its replicate curves thin in three shades of the
  sample colour (so they differ in greyscale too) and the mean bold in the sample colour; y axis shared,
  log when `y_scale_type` is log.
- **Fraction of replicates lysed** (`lysed_fraction`): a step curve from 0 to 1 per sample, the fraction of
  its replicates lysed at each time, with the first time the fraction reaches 0.5 marked by a point on a
  dashed 0.5 line. A replicate is lysed at a time when it is after the sample's peak (the highest per-time
  mean), its OD is below the threshold, and it had reached that threshold before, so the lag and growth phase and a
  threshold the curve never reached are not lysis. `lysed_mode` "relative" (default): `lysed_threshold` (0.5)
  × the sample's peak OD; "absolute": an OD. `lysed_fraction_curves()` and `lysed_fraction_t50()` are tested
  directly (on the demo Uninfected stays at 0 and Phage MOI 10 reaches 1 by 105 min).
- **Gallery**: the lysis panel list gains "Fraction of replicates lysed" and "OD at chosen times" after the
  dose-response, and the phenotype heatmap no longer prints its cell values in the composite
  (`pheno_values = FALSE` in `tools/render_gallery.R`; the cells are too narrow).
- Tests: `tests/test_v221_figures.R` (helpers, every style, brackets, the four figures, the fixed panel
  and the composer).

## v2.20.0 — 2026-10-20

**Curve phases figure, bootstrap intervals, separation from the reference, gallery update.**
The v2.20 engine functions (`curve_phases_by_sample`, `bootstrap_metrics`, `curve_difference`,
`first_separation_time`) now have a user interface. The default main figure is unchanged (the v2.9
byte-identical check is unchanged); every new input has an `APP_DEFAULTS` entry and is saved with
the settings (the Run bootstrap button is not).

- **Curve phases** (analysis type `phases`; also in the Analysis figures select, the composer and
  Download all figures). The mean curves of the landmarks figure (same colours, `y_scale_type` for the
  y axis) with each sample's phases shaded: lag grey, exponential green, deceleration yellow-green,
  stationary blue, lysis vermillion, recovery purple, post-lysis grey-blue (a fixed, muted,
  colour-blind-safe palette; phase key outside right). One sample: full-height translucent bands
  (alpha 0.12) behind its curve. Several samples: bands would overlap, so each sample gets a thin
  strip (6 % of the panel height, one row per sample, stacked at the top, labelled on the left in the
  sample's colour at the axis-text size) and the curves sit below; strips are drawn at alpha 0.55
  because 0.12 is unreadable on a strip. The phases follow the metrics smoothing window, peak mode and
  lysis threshold (not the peak-detection smoothing window, which `curve_phases()` does not take).
  - **Statistics tab, "Curve phases"**: the phases table (sample, phase, start, end, duration, OD
    start, OD end; 3 significant digits) and a CSV (unformatted). `phases.csv` goes into the figure
    bundle; the HTML and PDF reports show the figure and the table right after the landmarks figure.
- **Bootstrap intervals** (Statistics tab section). `boot_metrics` (multi-select, default lysis onset,
  OD drop, μmax, AUC, infection strength), `boot_n` (200-5000, default 1000), `boot_seed` (default 1) and
  a **Run bootstrap** button. The bootstrap is computed only when the button is pressed and cached
  (with a signature of the replicate data and the metric settings); a change to the data, the filters or
  windows, the blank, the sample selection or the metrics settings marks it **out of date** with a notice
  (the table stays visible; the metric summary, the reports and the bundle ignore it until it is run
  again). The table: sample, metric, estimate, CI low, CI high, n replicates, n ok draws; CSV; a note
  that it is a percentile interval from replicate-level resampling and is wide / degenerate at n = 3.
  `infection_strength` (and the other reference-relative metrics) are not bootstrapped: they are not
  produced by `compute_one_curve_metrics()`, which `bootstrap_metrics()` resamples, so a run drops them
  and says so in the note.
  - **Metric summary error source**: `metric_error_source` = "Replicate spread (SD/SEM/CI as in Error
    Bars)" (default) or "Bootstrap 95 % CI of the mean-curve metric": the bar is then the mean-curve
    estimate and the whiskers the bootstrap interval. A metric missing from the cached bootstrap (or no
    current cache) keeps the replicate spread, with a notification. The report caption follows.
  - Reports and bundle: a **Bootstrap intervals** section and `bootstrap.csv` when a current bootstrap is
    cached; the drafted methods text gains a sentence.
- **Separation from the reference** (analysis type `difference`, needs a reference sample; the
  placeholder says so without one). `diff_mode` ("Difference (OD)" or "log2 ratio") and `diff_mark`
  (default on). Each non-reference sample's `curve_difference()` against time, a dashed zero line, the
  figure's colours, shapes and theme, and an asterisk marker above the curve where
  `p_adj_holm < 0.05`. Under the figure (Analysis tab) and in the Statistics tab's Replicate comparison
  section ("First separation from reference"): `first_separation_time()` per sample (the reference is
  left out; "none" when never reached). Reports: the figure and the table when a reference is set.
- **Gallery**: `tools/render_gallery.R` draws phases, difference, fit_overlay and phenotype_heatmap too
  (order: main, landmarks, phases, replicate_overlay, growth_rate, normalized, difference,
  metric_summary, dose_response, fit_overlay, phenotype_heatmap, heatmap) and, with more than 8 panels,
  composes three columns at 183 mm with 55 mm per panel row (two columns as before up to 8).
  `docs/gallery/gallery.png` is regenerated.
- Tests: `tests/test_v220_integration.R`; the report image counts in `tests/test_v219_integration.R`
  rose by two (the phases and the separation figure).

## v2.19.0 — 2026-10-20

**Curve fitting tab, phenotype heatmap, extraction tables and the all-metrics comparison.**
The v2.18 engine functions (`fit_growth_models`, `phenotype_matrix`, `compare_all_metrics`,
`od_at_times`, `time_to_od`, ...) now have a user interface. Nothing changes the default
main figure (the v2.9 byte-identical check is unchanged); every new input has an
`APP_DEFAULTS` entry and is saved with the settings.

- **Curve fitting tab** (new, after Statistics). Inputs: `fit_models` (Logistic / Gompertz /
  Baranyi, all by default), `fit_until` ("Up to the peak" or "Whole curve"), `fit_log` (fit
  ln(OD/OD0)), `fit_level` ("Mean curve" or "Each replicate"), `fit_show` ("Best model by
  AIC" or "All converged models"). One reactive, `fit_results()`, holds the fit table, so the
  figure, the tables, the reports, the bundle and the methods sentence share one computation,
  made only when the fit inputs or the data change.
  - **Figure** (analysis type `fit_overlay`; also in the Analysis figures select, the composer
    and Download all figures): the mean curve as points with the main figure's error measure
    as whiskers, the fitted curve of each sample on a 200-point time grid from
    `predict_growth_model()` (solid = best model by AIC; with "All converged models" the others
    are thin and dashed; at replicate level one thin curve per replicate), the sample colours
    and shapes of the main figure, `y_scale_type` for the y axis, points after the peak in grey
    when the fit stops there. Same theme, fixed square panel and export as every analysis
    figure; its own preview and download on the tab.
  - **Parameter table**: sample, (replicate), model, best (a tick), converged, points, A, mu_max,
    "Lag (time units)" = the fit's start time + its `lag` (the fit lag is relative to the first
    fitted point), doubling time = ln 2 / mu_max (none when the fit is not on the ln scale), R²,
    AIC, the three standard errors and the engine's `message`, at 3 significant digits, with
    the poorly determined fits highlighted. CSV button (all rows, unformatted). At replicate
    level a second table gives mean ± SD of A, mu_max and the absolute lag per sample and model
    over the converged replicates, with its own CSV.
  - **Notes** under the controls: the fit range, the ln-scale meaning of mu_max, the lag
    convention, how to read AIC on short curves, and every row that carries a `message`
    ("only 5 points: parameters are poorly determined" in bold).
- **Phenotype heatmap** (analysis type `phenotype_heatmap`): `phenotype_matrix()` on the curve
  metrics, samples (rows, sample order) by metrics (columns). `pheno_metrics` (multi-select over
  every metric label plus the other numeric columns of the metrics table; default lysis onset,
  OD drop, lysis efficiency, μmax, AUC, infection strength, extinction time, time of first
  peak), `pheno_scale` (z-score / 0-1 range / raw), `pheno_values` (print the raw value in
  each cell, axis-text size). z-scores use a blue-white-red scale centred at 0, the other
  scales viridis; the legend title is "z-score", "scaled" or the unit. The panel is not forced
  square (a non-curve kind, like the OD heatmap). Metrics that are undefined or constant across
  the samples are left out and listed in a note.
- **Extraction** (Statistics tab, before Methods text). **OD at chosen times**: `extract_times`
  ("30, 60, 120"), `extract_method` (interpolate / nearest), a table of time, sample, mean, SD, n,
  SEM and CI95, and per-replicate and summary downloads. **Time to threshold**:
  `extract_threshold` (0.5), `extract_direction` (up / down), `extract_after` (start / peak),
  the per-sample summary and the per-replicate crossings. Both use `prepare_replicate_data()`,
  so they follow the filters, per-sample windows and blank. **All-metrics comparison**:
  `compare_all_metrics()` over every metric with finite replicate values, with the current
  statistics method and reference, its warnings, a CSV, and the note that `p_adj_bh_across` is
  exploratory.
- **Reports and bundle**: with "Include analysis figures and statistics" on, the HTML and PDF
  reports gain a **Curve fits** section (the fit figure at export size, the parameter table,
  the notes and warnings), the **Phenotype heatmap** figure, and **Extracted values** (the OD-at-times
  table when times are typed, the time-to-threshold table while the threshold box is not empty).
  The figure bundle adds `fits.csv` and the configured extraction CSVs. The drafted methods text
  gains a sentence on the fitted models and range once the Curve fitting tab has been used.
- Tests: `tests/test_v219_integration.R`; the report image counts in `tests/test_v211_analysis.R`
  rose by two (the heatmap and the fit figure).

## v2.18.0 — 2026-10-20

**Per-sample time windows, sample groups and facets, metric explorer, download all figures.**

- **Per-sample time windows**: Time Point Filtering has a table under the global filter
  with a *from* and a *to* box per selected sample (`tw_min_<id>`, `tw_max_<id>`; blank =
  no limit). `apply_time_windows_inputs(df)` drops the rows of each sample outside its
  window in `prepare_plot_data()` and `prepare_replicate_data()`, right after the global
  time filter (and also when the global filter is off), keeping the `variable` and `time`
  columns, so every figure, statistic, metric and export follows. The windows are saved in
  Save Settings (per sample, like the legend label; a blank limit is simply not written),
  restored by Load Settings, reset by Clear, and listed in the report provenance, the
  Figure Legend Text and the drafted methods.
- **Sample groups and facets**: a per-sample **Group** text box in Variable Styling
  (`group_<id>`, saved and loaded like the legend label). New checkbox `facet_by_group`
  (off; the Legacy look and the journal preset both set it off): with at least two distinct
  non-empty groups the main figure becomes `facet_wrap(~ group, scales = "fixed")`, the
  strip text is the group name at the axis-title size without a strip background, samples
  with an empty group go to a panel called "Other", and the legend stays outside. With the
  fixed panel size, `fixed_panel_grob()` already divided the panel area among the panel
  rows and columns of a facet figure, so the panel area you set is shared by the facets
  (unchanged). The composer has a new panel **Lysis curve, one panel per group**
  (`main_by_group`): one single-group main figure per group, titled with the group name, in
  group order with "Other" last and tagged a, b, c in that order; it is left out (and
  listed) when no sample has a group.
- **Metric explorer** (analysis figure `metric_explorer`): `explorer_x` and `explorer_y`
  choose any two metrics (defaults lysis onset and OD drop), `explorer_level` ("Per
  replicate" / "Per sample mean ± error") whether the replicate values are drawn as open
  circles, `explorer_labels` adds text labels at the points (`geom_text`, axis-text size),
  `explorer_logx` / `explorer_logy` log10 axes. One point per sample, the mean with error
  bars in both directions from the main figure's error measure (`error_half_width()`),
  sample colours and shapes from the per-sample styling, axis labels from
  `metric_axis_label()`. It uses the shared journal theme and, in fixed-panel mode, a square
  panel. Also available in the composer.
- **Download all figures (.zip)** (Plot Dimensions & Export): `all_figures_<W>x<H>mm.zip` with
  an SVG and a PNG of the main figure, of every analysis figure that renders for the current
  data and of the composed figure (the existing sized names), `figure_legend.txt` and
  `methods.txt`; figures that return the "not available" placeholder are listed with their
  reason in `SKIPPED.txt`. Same archive code as the figure bundle (`zip::zip`, else
  `utils::zip`, else a `.tar`).
- `fixed_panel_grob()` builds its grob on a scratch device when the plain build fails: a
  figure with a plotmath colour-bar title (the heatmap) used to fail with "failed to find or
  load PDF CID font" in fixed-panel mode when no graphics device was open.
- Tests: `tests/test_v218_features.R`; `tests/test_v211_analysis.R` now expects the composer's
  new `main_by_group` choice.

## v2.17.0 — 2026-10-19

**Log-axis clipping, QC flags, notebook exports, figure bundle, threshold line, gradient palettes.**

- **Log-axis clipping**: a post-lysis reading below the log-axis floor
  (10^`y_log_min_exponent`) used to be deleted by ggplot's default `oob` (censor), so
  the lysed curve lost its points. New input `y_oob` ("Readings below the axis
  floor"): **Clip to the floor (recommended)** = `scales::squish`, the default and the
  journal preset's value, or **Drop (legacy)** = `censor`, which the Legacy look sets
  so the v2.9 output stays byte-identical. Applied to every y scale in the main
  figure and to the log y scales of the replicate overlay and the landmarks figures.
- **QC flags**: `qc_flags(rep_pd, pd, ref_sample, ceiling = 2.5)` returns
  (sample, flag, detail) rows for CEILING (a reading above the ceiling), NEGATIVE
  (a reading <= 0), GAP (a time step of at least 2x the median step; "at least" so that
  one missing reading in a regular series is caught) and FLAT_REFERENCE (reference max
  OD < 2x its initial OD). Shown as a warning list under the sidebar data summary,
  beside the non-positive-OD warning, on the Dashboard, and as a "QC flags" section
  after the provenance in the HTML and PDF reports (the PDF gets a page only when a
  flag was raised, and a "QC flags: none" line otherwise). New input `qc_od_ceiling`.
- **Legend text in the reports**: the Figure Legend Text (now `figure_legend_string()`)
  is a "Figure legend" paragraph right under the main figure in the HTML and PDF
  reports.
- **Notebook downloads**: "Download notebook (.txt)" (filled fields as `key: value`,
  then the legend and methods text) and "Download notebook row (.csv)" (one row, one
  column per filled field, custom keys as column names). New notebook fields
  `nb_passage` (Passage #), `nb_inducer_conc` (Inducer concentration) and
  `nb_other_condition` (Other condition), in the reports and both downloads; the
  "Inducer (+ conc.)" label is now "Inducer".
- **Figure bundle**: "Download figure bundle (.zip)" writes the main figure (SVG +
  PDF), the composed figure (SVG, with two or more panels), `settings.json`,
  `source_data_tidy.csv`, `summary_statistics.csv`, `curve_metrics.csv`,
  `figure_legend.txt`, `methods.txt` and `README.txt` as
  `figure_bundle_<W>x<H>mm.zip` (`zip::zip`, else `utils::zip`, else a `.tar`).
- **Threshold line**: `enable_threshold`, `threshold_value`, `threshold_label`,
  `threshold_color`, `threshold_linetype` (Time Point Markers section): a horizontal
  `geom_hline` with an optional label at the right end in the axis-text size. Off by
  default and cleared by the journal preset and the Legacy look.
- **Gradient palettes**: "Blues (dose gradient)" and "Blue to red (dose gradient)"
  for MOI series: the first sample (the control) black, the others a ramp
  (`colorRampPalette` over #c6dbef-#08306b, or #2166ac-#b2182b). `get_palette_colors()`
  moved out of the server so it can be tested.
- **Robustness**: when the selected samples match no loaded column (for a moment when
  a new file replaces the old one), `prepare_plot_data()` and
  `prepare_replicate_data()` return zero-row frames with their usual columns instead of
  erroring, so the Statistics tab and the stats notes no longer fail in that moment.
- Dashboard hint now points to the Statistics tab; `.claude/` is git-ignored; the README
  gallery was regenerated.

## v2.16.0 — 2026-10-19

**Subscript axis labels and a Statistics tab.** The wavelength in the y label is
typeset as a subscript (A₅₅₀, OD₆₀₀), and the descriptive statistics and an
editable methods paragraph have a tab of their own.

- **Subscripts**: `label_with_subscripts()` turns a label containing `A<digits>`
  or `OD<digits>` ("A550", "OD600", "A550 relative to Uninfected", "log10 A550")
  into a plotmath expression with the digits as a subscript; a label without such
  a token is returned unchanged, so nothing else changes. New checkbox
  `axis_subscripts` ("Typeset wavelength as subscript"), on by default and set by
  the journal preset; the **Legacy look** turns it off, which keeps the v2.9 output
  byte-identical. It applies to the main figure, the analysis figures' y labels,
  the heatmap key and the dose-response axis. Metric facet strips, the Figure
  Legend Text and the report captions stay plain text ("A550"). Plotmath ignores
  the *Italic axis labels* setting for a converted label.
- **Statistics tab** (after Dashboard), one collapsible section each: summary
  statistics (time, sample, mean, SD, n, SEM, 95% CI half-width; searchable with
  25 rows per page when the `DT` package is installed, a striped table otherwise;
  capped at 2000 rows on screen, the CSV has all), curve metrics with the metric
  definitions, per-replicate metrics, and the replicate comparison (the same
  pairwise, omnibus and post-hoc tables as the Analysis tab, with the notes). Each
  has its own CSV button (`downloadStatsCSV_tab`, `downloadMetricsCSV_tab`,
  `downloadReplicateMetricsCSV_tab`, `downloadAnalysisStatsCSV_tab`) sharing the
  content function of the sidebar button.
- **Methods text**: `methods_text` box (6 rows, empty by default). **Draft from
  current settings** writes a paragraph from the settings: measurement and time
  unit, n, how the mean and the error statistic were computed, the metric
  definitions (μmax window, peak mode and smoothing, lysis threshold), and the
  statistical tests (method, Holm, reference). It overwrites only an empty box,
  or when **replace existing text** is ticked. The text is yours to edit; when
  non-empty it appears as a **Methods** section before the statistics in the
  HTML and PDF reports, and **Download methods (.txt)** saves it. New defaults:
  `axis_subscripts`, `methods_text`, `methods_replace`. New optional package: `DT`.
- **No panel letter unless you set one**: `panel_label` and `analysis_panel_label`
  now start empty (the journal preset sets a label only from its own *Panel label*
  field, empty by default), so the startup figures carry no "a" / "b". The Figure
  Legend Text then has no "(a) " prefix, and the sized file names use "main" /
  the figure type (`lysis_curve_main_...`, `metric_summary_metric_summary_...`).
  The composer keeps its a, b, c letters (composing is an explicit request); the
  new checkbox `compose_tags` ("Add panel letters", on by default) turns them off,
  and the report caption then says "N panels" instead of "Panels a-N".
- Tests: `tests/test_v211_analysis.R` covers the subscript helper, the SVG text
  elements (a smaller "550" next to "A" with the checkbox on, a single "A550"
  with it off), the Statistics tab outputs, `draft_methods_text()` and the
  Methods section of the reports.

## v2.15.0 — 2026-10-19

**Square panels.** The plotting panel is now a fixed size and the figure is
sized around it, so curve figures keep the same shape whatever the journal
width. The default panel is 65 x 65 mm; the figure's outer size comes from the
panel plus the axes and the legend. **Legacy look** restores the v2.14 behaviour.

- **Fixed panel**: new inputs `panel_size_mode` ("fixed" or "fit"),
  `panel_width_mm`, `panel_height_mm` and `panel_square`. The default is a fixed
  65 x 65 mm square.
- **Computed figure size**: `fixed_panel_grob()` builds the figure from the panel
  plus the axis and legend space. With the legend inside the panel (the default,
  in the emptiest corner) the figure is about 75 mm wide; an outside legend adds
  20-28 mm.
- **Size bar fits text**: "Panel 65 x 65 mm · figure W x H mm · ... fits: single
  column · two across double column" uses the chosen journal family's widths:
  single column if W <= single; two across if 2W + 5 <= double; three across if
  3W + 10 <= double.
- **Square curve figures**: the main lysis curve, growth rate, normalized OD,
  replicate overlay, curve landmarks and dose-response are square when
  `panel_square` is on. The metric summary shares the panel area across its
  facets, and the heatmap may be non-square.
- **Legacy look**: the "Legacy look" preset sets `panel_size_mode = "fit"`, so the
  panel fills the export size as before.
- **Composer**: the Compose figure tab uses the fixed-panel grobs, so every cell
  has the same panel size. Height per figure row is about the panel height plus
  8 mm.

## v2.14.1 — 2026-10-19

Hardening after a "vector memory limit reached" report. No change to normal output.

- **One raster guard**: `safe_raster_dpi(width_in, height_in, dpi, max_pixels = 40e6)`
  returns the largest dpi (floored, at least 36) that keeps the image within 40
  megapixels, with attribute `capped`. It is used by every raster render: the
  true-size preview (`renderImage`), PNG/TIFF/JPEG downloads of the main,
  analysis and composed figures, the report PNGs and the GIF frames. A
  notification says when the dpi was reduced.
- **Size and zoom clamps**: `export_size_in()` limits each side to 60 in
  (1524 mm) with a notification and falls back to 89 x 65 mm for an emptied or
  zero box; the preview zoom is clamped to 0.5-4 and the page width to 200-8000
  px; GIF and canvas sizes are bounded. (`ggsave(limitsize = FALSE)`: the app's
  own limit governs.)
- **Tick-count guards**: a manual x tick interval, or a time range, that would
  draw more than 500 major or minor ticks falls back to ggplot's default breaks
  (the break vectors are counted before they are built), and an exponent range
  over 20 decades (or reversed) on the log axis uses default minor breaks; each
  shows a notification.
- **Graceful failures**: preview and dashboard renders show the error figure
  instead of failing; every download (images, reports, CSV, PPTX, GIF) fails with
  a readable message and an error notification. Memory errors get the hint
  "Reduce DPI, export size, zoom or the number of points."
- **Data-size sanity**: more than 5,000 time points or 200 samples adds a
  persistent warning to the data summary; the dashboard's four figures are
  skipped (with a note) above 2,000,000 values (time points x samples x
  replicates).
- **Memory diagnostics**: the report's key-settings table has the R vector
  memory limit (`mem.maxVSize()`) and the figure raster sizes used.
- Tests: raster guard values, size clamps, tick guards (manual interval 0.001),
  a wrong-unit (89 x 65 in) preview and download, data-size warnings, report rows.

## v2.14.0 — 2026-10-19

**Change of default output.** The app now starts in the journal standard instead
of the old 10 x 8 in / 20 pt / PDF state. Everything the journal preset sets is
the start value (`APP_DEFAULTS = journal_preset_settings(89, 65, "a")`): Nature
single column 89 x 65 mm, Arial 7 / 6 pt, 0.75 / 0.5 pt lines, Okabe-Ito
palette, legend in the emptiest corner, trimmed log labels, SVG at 600 dpi,
panel label "a", true-size preview. Non-visual defaults (metrics, notebook,
analysis, compose, demo scenario) are unchanged.

- **Legacy look**: the button "Legacy look (v2.9 defaults)" in Journal Figure
  Preset restores the old values (`legacy_preset_settings()`); the v2.9
  byte-identical test now applies it. **Clear & Reset** returns to the journal
  standard. Preset, Legacy look and Reset share one update loop
  (`apply_settings()`), which also keeps the unit bookkeeping (mm / in) right.
- **True-size previews everywhere**: the zoom fits the main panel width
  (checkbox "Fit the preview to the panel width", on by default; rounded down to
  0.25, 0.5-4x; the slider applies when it is off). In canvas mode the height
  now follows the export aspect ratio instead of a fixed 600 px (the canvas
  height input is gone). The composer preview uses the same path.
- **Figure size bar** above the tabs: "Export: 89 x 65 mm · Nature single
  column · Arial 7 / 6 pt · lines 0.75 / 0.5 pt · SVG"; in warning style with an
  inline "Apply journal preset" button when units are not mm, text is outside
  5-8 pt, the font is not Arial/Helvetica/sans or data lines exceed 1.5 pt. On
  the Compose tab it also shows the composed size.
- **Sized file names without timestamps**: `lysis_curve_<label>_<W>x<H>mm.<ext>`,
  `<type>_<label>_<W>x<H>mm.<ext>`, `figure_composed_<W>x<H>mm.<ext>` (inches with
  one decimal when the units are inches). Reports, settings and GIF/PPTX files
  keep their timestamps.
- **PDF report**: opens the font-embedding device the image export uses, since
  `grDevices::pdf()` cannot draw Arial (now the default font).
- Widget start values come from `APP_DEFAULTS`; the font-size inputs accept 5 pt.
- Tests: `test_v210` applies `legacy_preset_settings()` for the v2.9 byte
  comparison and checks the startup state (UI HTML attributes and an 89 mm,
  6-8 pt Arial SVG from a session with only `APP_DEFAULTS`); the new section
  covers file names, the bar, zoom and canvas aspect.

## v2.13.0 — 2026-10-19

A multi-panel figure composer, so a complete journal figure can be assembled
inside the app. Opt-in: the default main figure is byte-identical to v2.9.0.

- **Compose figure tab** (after Dashboard): tick the main lysis curve and any
  analysis figures (same labels as the Analysis tab), choose 1 or 2 columns,
  the figure width (double or single column of the journal chosen under Journal
  Figure Preset, or a custom width in mm), the height of each panel row, and
  the panel-label size and case (a, b, c or A, B, C). Panels are composed in
  checkbox order at their native size, so text stays 6-8 pt. A note shows the
  resulting size in mm and warns when the height exceeds the journal maximum.
  The preview uses the same true-export-size and canvas mechanics as the other
  figures; **Download composed figure** writes the file at width x rows x panel
  height in the Export format (TIFF stays LZW).
- Panels whose figure is "not available" (e.g. the dose-response with one MOI
  level) are left out and listed in the note and in a notification.
- `compose_figure(panels, ncol, tag_size, font, tag_case)` is the single layout
  function (patchwork, `free()` panels, own tags removed). `tools/render_gallery.R`
  now calls it, so the gallery and the app agree.
- **Reports**: with "Include analysis figures and statistics" the HTML and PDF
  reports end with the "Composed figure" (when at least two panels are
  selected), at its own size and aspect ratio.
- Settings: the new inputs are in `APP_DEFAULTS`; Save/Load and Reset now handle
  the checkbox group `compose_panels` (and the compose radio buttons).
- Tests: composed SVG at 183 x 120 mm (518.74 pt wide, bold 8 pt tags a-d, all
  text 6-8 pt), 1 column, widths per journal, skipped panels, download, and the
  composed figure in the HTML and PDF reports.

## v2.12.4 — 2026-10-19

Review round 4. Default main-figure output unchanged; new behaviour is opt-in
except the dashboard and report changes below.

- **Dashboard NA formatting**: "Key metrics per sample" printed "— ± 32" when
  the mean-curve value was NA but replicates had an SD. It now prints "—"
  alone; "value ± sd" only for a finite mean-curve value.
- **Adjustable lysis-onset threshold**: new Stats & Reports input "Lysis onset:
  decline from peak that counts as lysis (%)" (`metrics_lysis_threshold_pct`,
  default 5, 1 to 50), passed as `lysis_threshold = pct / 100` through
  `compute_one_curve_metrics()`, `compute_curve_metrics()`,
  `compute_replicate_metrics()` and `compute_replicate_metric_rows()`.
  Default output is unchanged. The report key-settings table has a
  "Lysis-onset threshold (%)" row; definitions, METRICS_REFERENCE and README
  updated.
- **Reports**: the HTML and PDF reports (with "Include analysis figures and
  statistics") always embed the Curve landmarks figure, and the MOI
  dose-response figure only when the selected samples have at least two
  distinct positive MOI values (previously any positive MOI, which embedded a
  "Figure not available" note for a single level). A dose-response figure that
  fails to build is skipped silently.
- Tests: dashboard "— ±" regression on the resistance demo, lysis-threshold
  default/6 % plateau dip, report image counts for the lysis and resistance
  scenarios, PDF page count.

## v2.12.3 — 2026-10-19

Review round 3. Default main-figure output unchanged; everything is opt-in.

- **Legend fallback**: `inside-auto` now falls back to a right legend above
  4 entries (was 5) and also when the emptiest corner box still holds the
  equivalent of 2 or more data points. Points are counted along the lines
  (8 interpolated points per segment, divided back to data-point equivalents),
  so a steep segment crossing the corner between two sparse points counts.
  Corner box: 9 % of the panel height per entry, 22 % + 1.7 % per label
  character of the width.
- **First-peak threshold**: peak mode `first_local` needs a decline of more
  than 10 % (was 5 %); 4 % plateau noise no longer counts as a peak followed
  by lysis. Label, definitions, README and METRICS_REFERENCE updated; a 3-point
  peak-detection smoothing window is recommended with it (the gallery sets it
  for `resistance`). A replicate whose own plateau maximum is followed by a
  > 5 % dip still reports the engine's lysis onset: peak mode chooses the
  peak, not the lysis definition.
- **Gallery alignment**: every panel is wrapped in `patchwork::free()`, so the
  45-degree labels of the metric summary no longer open a gap under the x axis
  of the panels beside it, and outside-legend panels no longer squeeze the
  panels beside them.
- **docs**: METRICS_REFERENCE notes that μmax is the maximum rolling slope
  anywhere on the curve (on a regrowth curve it can come from the regrowth).
- Tests: collision fallback, interpolation, 5-entry fallback, 6 % vs 15 %
  plateau dip, replicate peaks on the resistance demo with smoothing.

## v2.12.2 — 2026-10-19

Review round on the gallery figures. All changes are opt-in or limited to
analysis figures; the default main figure is byte-identical to v2.9.0.

- **Auto legend corner**: new legend position "Inside: emptiest corner
  (auto)" (`inside-auto`, used by the journal preset). The panel is split into
  quadrants at the x midpoint and the y midpoint (log10 when the y axis is
  log), and the key goes in the corner with the fewest plotted points (ties:
  top-left, top-right). The figures count points inside a legend-sized corner
  box (sized from the number of entries and the label length) rather than the whole
  quadrant, because a quadrant can look empty while a thin band of data along
  its edge (a lysis trough) is exactly where the legend lands; the quadrant
  rule is `auto_legend_corner(box = NULL)`. More than 5 legend entries fall back to a right
  legend. All inside placements now use a compact key
  (`legend.key.spacing.y` 1 pt, `legend.margin` 1/3/1/3 pt). Default stays
  "right".
- **Metric summary labels**: facet titles shortened ("OD drop", "Lysis
  efficiency", "Lysis rate", "Time to half peak", ...) and wrapped at 18
  characters; 5 or more samples use 45-degree x labels instead of staggered
  rows (3-4 names still stagger unless one is over 16 characters, which
  would overlap in a 44 mm facet, so those angle too); figure error messages
  are wrapped to fit the panel; rate metrics read "(OD per min)".
- **Dose-response axis**: MOI labels print as 0.01, 0.1, 1, 10, 100, not 1e-02.
- **Dose-response with one MOI level** shows "Dose-response needs at least two
  MOI levels; this selection has one." instead of a degenerate axis.
- **Dose-response series**: one connecting line per phage (the MOI token is
  removed from the sample label), in the colour of the series' first sample,
  with the phage name written at the end of each line when there is more than
  one series.
- **Peak mode** (Stats & Reports, "Peak used for lysis metrics"):
  `first_local` anchors the lysis metrics on the first peak followed by a
  > 5 % decline, so regrowth / resistance curves get a lysis onset, OD drop and
  half-peak time. The landmarks figure follows the same peak. Default
  "global" is unchanged. The rule also requires that the curve has not risen
  above the candidate before the decline; without it t = 0 counts as the
  peak on ordinary lysis curves (see docs/METRICS_REFERENCE.md).
- Tests: auto corner on synthetic clouds, inside-auto fallback, label and
  guide checks, one-MOI message, two-series dose-response, peak mode on a
  synthetic regrowth curve and the resistance demo.

## v2.12.1 — 2026-10-19

Five demo scenarios, so every figure has a meaningful example. The default
demo (and `make_demo_data()` with no argument) is unchanged.

- **Demo scenarios**: `make_demo_data(scenario)` and a picker next to
  **Load Demo Data**. `lysis` (the original 3 samples), `moi_series`
  (uninfected plus MOI 0.01 to 100, lysis onset 150 to 45 min, rate rising
  with MOI: feeds the dose-response), `resistance` (MOI 1 lyses at 90 min and
  stays down; "+ resistant" regrows from 150 min to about 60% of the
  uninfected plateau), `hours` (the lysis shapes on a 0 to 8 h axis, to
  exercise the time-unit logic) and `two_phages` (phages A and B at MOI 1 and
  10; B lyses later and less completely). Loading a scenario also sets the
  x-axis label ("Time (hours)" for `hours`, otherwise "Time (minutes)") and
  the reference sample to the uninfected/control sample.
- **Per-scenario gallery**: `tools/render_gallery.R` now renders all five
  scenarios into `<out_dir>/<scenario>/` (8 SVG + 8 PNG, `gallery.png`,
  `gallery.svg`, `legend_and_stats.txt` each) and still copies the `lysis`
  gallery to `docs/gallery/gallery.png` for the README.
- Tests: every scenario's shape, MOI parsing and the dose-response figure on
  the MOI series.

## v2.12.0 — 2026-10-19

Error display, sample order and a landmarks figure. Default main-figure
output is still byte-identical to v2.9.0 except where noted (log floor).

- **Error display** (Error Bars panel): individual replicate values as
  open circles behind the mean; error colour (sample / black / grey); cap
  width as % of the x range so caps look the same at any time scale; and
  on a log axis a bar whose lower bound crosses zero is now drawn down to
  the axis minimum instead of being dropped silently (switchable).
- **Analysis figures show the main figure's error measure** (SD / SEM /
  95% CI, with the multiplier): metric-summary whiskers, growth-rate band,
  dose-response whiskers. "None" draws no whiskers.
- **Sample order** control (Figure Layout): alphabetical (legacy) or as
  selected / as in the file, applied to the legend, every analysis panel
  and the facets, so a multi-panel figure reads in one order. The journal
  preset uses the file order (control first) and relative caps.
- **Curve landmarks** figure: lag end, μmax window centre, peak, lysis
  onset, half of peak and trough drawn on each mean curve, to audit the
  Curve Metrics by eye before reporting them.
- `tools/render_gallery.R` renders every figure from the demo data with the
  journal preset (one SVG + PNG each and a 183 mm two-column gallery) through
  the real app code; `docs/gallery/gallery.png` is its output.
- Figure Legend Text mentions the replicate points when shown.

## v2.11.1 — 2026-10-19

The HTML and PDF reports now double as a complete record of the v2.11
analysis.

- **Reports carry the analysis figures and replicate statistics.** After the
  main figure, both reports embed the metric summary, the specific growth
  rate, the normalized OD (or the replicate overlay when no reference sample
  is set) and, when any sample has an MOI, the dose-response figure, each
  rendered at the export size through the same PNG device as the main figure
  (one page each in the PDF), with a caption. A "Replicate statistics"
  section follows with the pairwise, omnibus and post-hoc tables from the
  Analysis figures tab, their warnings (excluded groups, n < 3, no usable
  reference, constant values), and a definitions paragraph (Welch t, Holm,
  Hedges' g, ANOVA + Tukey HSD, Mann-Whitney, Kruskal-Wallis). A figure that
  cannot be built is recorded as a one-line note rather than a placeholder
  image.
- **Include analysis figures and statistics** checkbox (Stats & Reports,
  on by default, in `APP_DEFAULTS`). Off, both reports are exactly what
  they were in v2.11.0.
- Internal: `build_html_report()` / `build_pdf_report()` take an optional
  `analysis` argument (NULL = v2.11.0 output); the report bodies are
  `html_report_string()` / `pdf_report_file()` in the server so the tests
  reach them. `tests/test_v211_analysis.R` gains 13 checks: headings, image
  count, figure choice with and without a reference, ANOVA + Tukey tables,
  PDF page count, and the off-path HTML being identical to the v2.11.0
  output for the same inputs.

## v2.11.0 — 2026-10-18 (in progress; code and tests complete, docs pending)

Analysis figures, replicate statistics and a dashboard. All new figures use
the main figure's theme (fonts, line weights, legend, journal preset) through
one shared `figure_theme_layers()`, so panels assemble without rescaling.
Default main-figure output remains byte-identical to v2.9.0.

- **Analysis figures** tab: metric summary (per-replicate points, mean ± SD,
  faceted by metric, significance marks vs the reference), specific growth
  rate μ(t) vs time (same rolling regression as μmax), normalized OD (vs the
  reference or t0), replicate overlay, MOI dose-response (MOI read from sample
  names or a `sample = MOI` box), OD heatmap. Own panel label; same export
  devices and size as the main figure.
- **Replicate statistics**: Welch t (or Mann-Whitney) per pair or vs the
  reference, Holm-adjusted p, Hedges' g, 95% CI; one-way ANOVA + Tukey (or
  Kruskal-Wallis) for ≥ 3 groups; explicit low-n warnings; CSV export.
- **Dashboard** tab: data cards, key metrics per sample (± SD across
  replicates), four small-multiple figures, statistics, notebook summary.
- Internal: `compute_replicate_metric_rows()` (per-replicate rows, with
  reference-normalised metrics), `compute_growth_rate_curves()`,
  `compute_normalized_curves()`, `compare_replicate_metric()`, `parse_moi()`.
  New suite `tests/test_v211_analysis.R` (63 checks).

## v2.10.0 — 2026-10-18

Journal-standard figure export. Opt-in: a figure made with the default
settings is byte-identical to v2.9.0 (checked by the test suite).

### New
- **Journal Figure Preset** (sidebar). Pick a journal family and column
  (Nature 89 / 120 / 183 mm, Cell Press 85 / 114 / 174, ASM 84 / 175,
  PLOS 132, Science 55 / 120 / 183, half of a double column for two-panel
  figures, or a custom mm width), a height and an optional panel label, then
  **Apply**. It sets the export size in mm, Arial, 7 pt axis titles / 6 pt
  tick and legend text / 8 pt bold panel label, 0.75 pt data lines, 0.5 pt
  axes and error bars, 1.2 mm ticks, the Okabe-Ito colour-blind palette, the
  legend inside the panel, trimmed log tick labels (0.1 not 0.10), 7 pt
  theme spacing, SVG export and 600 dpi. Every value stays an ordinary
  control afterwards and is captured by Save Settings.
  Rationale and sources: `docs/FIGURE_STANDARDS.md`.
- **Figure Legend Text** box: a drafted legend paragraph (measure, curves,
  n, error statistic, MOI / host / phage / medium / temperature from the
  Experiment Notebook, log-axis and blank-correction notes) to paste into
  the manuscript. The preset turns the on-artwork error caption off and
  relies on this instead; the default figure still carries the caption
  (KC-6).
- **Figure Layout** controls (Axis Settings): legend position including
  the four inside corners, legend box border, legend key size (mm),
  axis / tick line width in pt, tick length in mm, panel label and size,
  theme spacing base size, Y tick-label style (as is / trim zeros / powers
  of ten). Defaults reproduce the previous hard-coded look.
- **Export size in mm or inches**, with a live "= W x H mm" note. Reports,
  PPTX and the preview all read the same size.
- **True export size preview**: the on-screen plot is rendered through the
  same ggsave pipeline as the download, at the physical export size, shown
  at 1-4x zoom, so fonts and line weights look exactly as Inkscape will
  open them. The pixel canvas mode is unchanged and still the default.
- Explicit **Arial** and **Helvetica** entries in the font list, and a
  warning when a chosen font is not installed (exports would substitute).
- Warning when the Colorblind / Publication palette (8 colours) is used
  with more than 8 samples (colours repeat) - the deferred item from
  `PUBLICATION_QUALITY_NOTES.md`.

### Fixed
- **PDF export now embeds fonts.** `grDevices::pdf()` never embedded them
  (journals require it) and crashed with "invalid font type" for Arial,
  Helvetica Neue, Garamond and Palatino. PDF now goes through
  `quartz(type = "pdf")` on macOS and `cairo_pdf` elsewhere.
- **SVG export is Inkscape-safe.** svglite's default `textLength`
  attribute made Inkscape stretch or squash a label as soon as it was
  edited; the app now writes SVG with `fix_text_size = FALSE`.
- PNG / TIFF / JPEG use `ragg` when installed (TIFF keeps LZW).
- The report provenance table records the export size with its units.

### Internal
- `APP_DEFAULTS` is now the single source of UI defaults (used by Reset
  and by the tests). `pt2lw()` / `lw2pt()` convert between pt and ggplot2
  linewidth units (1 unit = 2.134 pt). `export_device()` resolves the
  device for each format in one place.
- New suite `tests/test_v210_figure_export.R` (74 checks): every format x
  every font family through the real server, PDF font embedding, SVG
  physical size / no textLength / Arial / 6-8 pt / 0.25-1 pt strokes,
  legend text, layout inputs, Inkscape CLI round trip when Inkscape is
  installed, and the byte-identical default-figure check against v2.9.0.

## v2.9.0 — 2026-09-14

Fixes from a read-only external audit (see [AUDIT-2026-09.md](AUDIT-2026-09.md)
for the full findings list, KC-1…KC-11, and what was fixed vs. deferred vs.
won't-fix).

> **Statistics/metrics from earlier versions are not directly comparable to
> this version** for any file where one of the following applied: a sample
> had exactly one replicate at some time point (SD/SEM/95% CI now export as
> `NA` there instead of a false `0` — KC-1); a curve had a non-positive OD
> reading (μmax/doubling_time/lag_phase now exclude the affected rolling
> window instead of clamping it, which had been inflating μmax — KC-2); or
> your Curve Metrics CSV read the `min_od`/`time_min_od` columns, now named
> `global_min_od`/`time_global_min_od` (KC-10). Re-export affected files to
> get corrected numbers.

### Fixes (P0/P1)
- **KC-1 (P0).** `n = 1` now exports SD/SEM/95% CI as `NA` (undefined),
  never a false `0`, in the plot, the Summary Statistics CSV, and both
  report formats. Corrected the README troubleshooting note that endorsed
  the old zero behaviour.
- **KC-2 (P1).** A non-positive OD reading (routine after blank
  subtraction) is now excluded from the μmax rolling-window regression
  instead of being clamped to `1e-9` before `log()`, which had inflated
  μmax by several-fold on an affected curve. The count of non-positive
  readings is reported as a new `n_nonpositive_od` column and a sidebar
  warning names the affected sample.

### Additive features (P2)
- **KC-3.** Optional peak-detection smoothing (a documented centered
  moving average), off by default, to stabilize the peak-anchored lysis
  metrics against replicate noise.
- **KC-4.** New "Per-Replicate Metrics, mean ± SD (CSV)" export: the same
  metrics engine run once per individual replicate curve, reported as
  mean ± SD across replicates — additive alongside the existing mean-curve
  Curve Metrics CSV, not a replacement for it (the two numbers are
  generally not equal; see docs/METRICS_REFERENCE.md).
- **KC-5.** `tests/test_metrics_parity.R` no longer silently exits 0 when
  its reference clone is missing or incompatible; it now fails by default
  (or skips visibly with `ALLOW_SKIP=1`), and its reference-free checks
  always run.
- **KC-6.** The error-bar caption (states SD/SEM/95% CI and n explicitly)
  now defaults to on, so a default SEM-bar figure is never unlabelled.
- **KC-7.** Optional "Subtract blank/media OD" field, off by default.

### Fixes (P3)
- **KC-8.** Saved settings JSON and the HTML report footer now stamp the
  real app version instead of a stale `"2.5"`.
- **KC-9.** Added `CITATION.cff` and a License/Citation section to
  README.md.
- **KC-10.** `min_od`/`time_min_od` renamed to `global_min_od`/
  `time_global_min_od` in the Curve Metrics export to disambiguate from
  the post-lysis floor (`residual_od`).
- **KC-11.** Decimal-comma / semicolon CSV exports (European locale) are
  now supported via a new "CSV format" selector (Auto-detect / US-UK /
  European).

### Tests
- `tests/test_v28.R` grew from 52 to 101 checks covering every fix above.

## v2.8 — 2026-08-19

### Accuracy fixes (verified by `tests/test_v28.R`)
- **CRITICAL — replicate columns pooled correctly.** Wide files with
  replicate columns sharing one name (the documented workflow) were
  silently collapsed to the *first* column of each name: means came from a
  single replicate and error bars vanished. Columns are now resolved by
  position, and every replicate contributes to mean/SD/SEM/CI.
- `n` counts only non-missing replicate values, so SEM/CI are not
  understated when readings are missing (wide and long formats).
- Settings save/load no longer drops `shape_size` and `color_palette`
  (per-sample prefix collision).
- `rgb_to_hex` no longer appends a spurious `FF` alpha channel.
- Format detection: a numeric flat/constant column can no longer flip a
  small wide file into long format (grouping candidates must be
  non-numeric).

### Metrics engine (verified by `tests/test_metrics_parity.R`)
- Growth/lysis metrics ported from the lysis-paper companion app
  (mbaffour/lysis-curve-app) and proven to reproduce its numbers exactly:
  μmax via centered rolling ln-regression, doubling time, lag phase,
  stationary duration, lysis onset/rate, OD drop, residual OD, recovery
  slope — 27 metrics per sample, plus 5 reference-normalized infection
  metrics. Two deliberate corrections vs the reference are documented in
  the source (per-sample ratios; flat-curve μmax epsilon).

### Features
- Data summary box (detected format, time column, replicate structure).
- Load Demo Data button (3 samples × 3 replicates).
- Summary-statistics CSV and curve-metrics CSV exports.
- Single-file **HTML report** and multi-page **PDF report**: figure,
  experiment notebook, statistics, metrics with definitions, provenance,
  session info. No pandoc/LaTeX.
- Experiment Notebook sidebar section feeding the reports.
- Legend font size control; report base font size control.
- TIFF export uses lossless LZW compression.

### Docs & tests
- `docs/METRICS_REFERENCE.md`, this changelog, and versioned test suites
  in `tests/`.

## v2.7 and earlier
See the header changelog inside `Lysis_Curve_App_v28.R`.
