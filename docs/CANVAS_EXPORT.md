# Copy, save and edit figures

## Pick what to export

Start with **Quick save** above the figure. On a multi-panel main plot or a composition, choose **Whole figure** or a named panel. The selector changes the export target and leaves the assembled preview in place. A single panel is drawn again as a standalone figure without the set's panel letter. Its axes and legend can therefore occupy different positions from a crop of the assembled page.

| Goal | Action |
| --- | --- |
| Paste into a slide | Choose **Copy image**. The clipboard receives a PNG even when the file format is SVG. |
| Paste the visual legend separately | Choose **Copy key**. It uses the selected figure or panel's own key. |
| Draft a manuscript caption | Choose **Copy legend text** or **Legend TXT**. Check the labels, independent sample size, uncertainty, and actual tests. |
| Save a single file | Choose a format, then **Image** or **Legend key**. Quick downloads skip the naming dialog. The original download buttons still offer it. |
| Keep the matching files together | **Figure kit (ZIP)** contains the figure, available key and UTF-8 description. |
| Export a whole set for assembly | **Every panel (ZIP)** makes numbered folders so even similar panel names stay separate. It exports available panels from the main or composed figure. |
| Keep a version while trying different styling | Choose **Save to canvas**, then open **Saved on canvas**. Select a snapshot to inspect its preview, read its caption, download the frozen ZIP or remove it. |

The shelf is shared across canvases in the current Shiny session. It does not restore settings or survive a session close. Download the ZIP for permanent files. Save the project separately if you need to edit it later. A browser may require localhost or HTTPS and clipboard permission. If pasting fails, download the image or text instead.

The quick format selection belongs to the toolbar where you made it. **Current format** follows the sidebar. Choose PNG, JPEG, TIFF, PDF or SVG. JPEG has a white background. Export settings still control raster resolution and size limits. A missing key does not get replaced with a different figure's key. A caption is a draft and may be brief for a figure without discrete series.

## Keep sizes consistent

- For print, set the journal and column. The **whole figure** size includes axes and legends. A fixed data panel can make the page wider than the target. **Fit journal target** switches the main figure to the target page width and height. Check for crowding afterward.
- For matched data regions across panels, use fixed panel sizing. For a fixed outer page, use fit mode. Keep the same font family and point sizes throughout. Use **Match legend, headers and axis titles to tick size** under font settings to equalize these three global settings. Individual overrides, tags, annotations and mathematical subscripts can still differ.
- For different identities across panels, use **Keep each sample’s style across panels**. When matching by position is meaningful, keep the existing panel style and explain it in the caption.
- For slides, use **Presentation slide** for 4∶3 or **Slide 16:9** for a wide page. Both clear the individual figure letters. **Restore pre-slide style** restores the controls captured before the first slide preset in this session. Inspect the resulting plot and adjust any per-figure overrides.

## Edit in Inkscape

Use **SVG · Inkscape** in Quick save for the figure and the standalone key. This is also the quick SVG default when the R package xml2 is available. **SVG · standard** retains the original svglite export. Without xml2, only standard SVG is offered. The original sidebar and existing batch downloads still use standard SVG.

1. Open the SVG as a document or import it as editable objects. Keep the same font installed on both computers. The SVG names the font and does not embed it.
2. Use the Text tool to edit a label. Edit its point size in the toolbar. Dragging a side handle with the Selector can stretch all glyphs. Lock width and height together for proportional resizing.
3. Keep figure and key at their native size when combining them. Scaling a whole figure also scales its fonts. For a new page size with the same text sizes, re-export at the target dimensions.
4. Long replacement labels need room. Reposition them or edit them in the app before export. Markup and mathematical subscripts can create several text objects. For a single editable label, use plain text and turn off automatic subscripts.
5. Keep the editable SVG as the master. Check the submitted PDF or raster at final placement size.

The original exporter already disables forced text widths. The Inkscape option uses [CSS's physical unit conversion](https://www.w3.org/TR/css-values-3/#absolute-lengths), a 96-unit-per-inch viewBox, explicit point sizes, unscaled label ancestors and separate geometry scaling. It preserves the physical page. See [svglite's text handling](https://svglite.r-lib.org/reference/svglite.html).

## Review statistics before sharing

**Statistics → Choose a comparison** asks what you want to compare and what is independent. It explains the design implications, then links to the relevant section or figure. It never changes a test for you. Technical repeats and paired measurements need explicit treatment. The app does not infer subject identities or add a paired test. A diagnostic plot cannot establish independence.

Check the reference, included units, effect estimates, interval definition, and multiple-comparison family. In particular, the post-hoc table and the annotations on metric or area figures have separate settings. A missing p-value means no result. Check the note column and skipped count. The per-time adjustment covers time points within each sample comparison, and the confidence intervals are pointwise. If the displayed model ignores repeated observations, review the design before interpreting it. See [R's t-test documentation](https://stat.ethz.ch/R-manual/R-devel/library/stats/html/t.test.html) and [the comparison guide](WHICH_TEST.md).

The Q-Q plot, area summary and fit residuals have quick controls too. A missing fit cannot produce a residual figure. For smaller analysis plots, check the scale and figure notes before using the generated caption.

## Verification on macOS

During development, seven existing suites recorded 441 passing checks, no failures and four skips. These were the export, styling, clipboard, launcher, publication, legend-entry and legend-fit suites. The skipped comparisons needed two historical app versions, Garamond and the R png package. The suites ran at different stages. The focused test on the final code is `Rscript tests/test_v241_canvas.R` from the repository root.

- Synthetic data included unequal observation counts, a single observation in the middle of a band and skewed replicate values. The test writes kits in all five formats, checks each panel folder, exercises the session shelf, and checks asymmetric intervals and editable SVG text.
- Headless Chrome exercised downloads, switching targets, retrieving a saved ZIP, opening related statistics figures, applying and restoring the slide preset, and fitting a journal page. A test clipboard inspected the PNG and text payloads without replacing the system clipboard. Paste into a native presentation program was not tested.
- Inkscape 1.4.3 rendered the standard and new SVG versions of a six-series plot, a two-panel plot, a heatmap and a slide at 1,000 pixels wide. Each pair had matching dimensions. The largest mean absolute difference across colour channels was below 0.001 on a 0–255 scale.
- In the figure and separate key, changing the same 8 pt Arial SVG label from B to BBBB left Inkscape's measured ink height at 7.63542 pixels. Both widths grew from about 5.77 to 27.11 pixels. This exercise changed the SVG text before measuring it with the Inkscape command line. It does not identify the cause of distortion in an existing edited document.
