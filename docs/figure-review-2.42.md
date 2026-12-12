# Figure review for 2.42

The plotting checks below cover the twenty Analysis choices and the main, Compare, Compose and diagnostic views. The recommendations adapt published examples by chart family. They do not certify a particular dataset or journal submission.

## Page and panel choices

[Nature’s figure guide](https://research-figure-guide.nature.com/figures/building-and-exporting-figure-panels/) gives 89 and 183 mm column widths and a 170 mm height limit. The 65 mm example height is an app choice. Use the target journal’s current requirements.

For a pair of six-series panels, start at double column with a key beside each panel. At single column, save the Figure kit so the outside key can travel separately. Keep labels, symbols and error definitions consistent between panels. Check all letters and names at actual size. Direct labels can reduce lookups, as discussed by [Rougier and colleagues](https://journals.plos.org/ploscompbiol/article?id=10.1371/journal.pcbi.1003833).

For talks, use the slide preset, larger labels and fewer simultaneous traces. Copy image gives a raster snapshot. Keep an editable SVG and the legend TXT for revision. A key identifies encodings. A caption also needs the unit of analysis, sample sizes, transformations, exclusions, interval definition and any comparison procedure.

## Matching square plots

Under Axis Settings, enable **Square plotting boxes across figures**. For an exact match use fixed size and the same width on each panel. A width of 46 mm matches the default locked AUC square on an 89 × 65 mm page when labels fit. Set the grid to use the full width per panel. Fitting to a journal target can change the side length. The page can be rectangular because it includes margins and keys. A custom ratio or explicit analysis dimensions can override the default.

## Review by figure

| View | What to check before export |
|---|---|
| Main, Compare and Compose | Match limits and units when comparing magnitudes. Confirm which key belongs to each panel. Check the entire page and each standalone export. |
| Replicate overlay and replicate small multiples | Preserve individual trajectories. Use small multiples when line crossings obscure differences. Check that repeated measurements stay together. See [longitudinal displays](https://www.tandfonline.com/doi/full/10.1080/10618600.2015.1105749). |
| Metric summary and OD at chosen times | Show observations for small samples. Distinguish interpolation from observations. Name the centre, interval and independent n. See [Weissgerber et al.](https://journals.plos.org/plosbiology/article?id=10.1371/journal.pbio.1002128) and [Cumming et al.](https://pubmed.ncbi.nlm.nih.gov/17420288/). |
| AUC | One dot per replicate curve. Explicitly state baseline, positive-area convention, actual time interval and units. Verify independence before testing. A replicate column may be a technical repeat. [Matthews et al.](https://www.bmj.com/content/300/6719/230) discuss summary measures per experimental unit. |
| Specific growth rate and rate of OD change | Name the transformation, time units and smoothing window. A derivative sign alone cannot establish a mechanism. Check edge effects. |
| Normalized and difference curves | State the denominator or reference and whether values are ratios, log ratios or differences. Check the neutral line and missing denominators. |
| Landmarks and phases | Separate derived annotations from observed values. Label the inference rules and avoid implying precise observed transitions. |
| Dose response and metric explorer | State axis transforms. Distinguish observations, summaries and fits. Explain confidence versus prediction bands and which observations are independent. |
| Fitted curves, residuals and normal Q–Q | Identify the fitted range. Look for time structure and changing spread in residuals. A straight Q–Q pattern does not establish independence. |
| OD and phenotype heatmaps | Export a numeric colour scale. Explain log transformation, within-column scaling, missing values and raw cell labels. Check grayscale and colour vision accessibility following [Crameri et al.](https://www.nature.com/articles/s41467-020-19160-7). |
| Time to threshold and fraction over time | State denominators and incomplete observations. Means over observed crossings describe only those that crossed. Identify the handling of censoring. |
| Per-time comparisons | Identify the reference and correction family. Repeated pointwise comparisons do not test a whole trajectory. Report effect sizes as well as adjusted p-values. |
| Treatment effects | Centre intervals on estimates and identify the no-change line. Check for unstable percentage changes near a zero reference. See [the BMJ forest plot example](https://www.bmj.com/content/322/7300/1479). |

## Limits and checks

The AUC display suppresses stars if the integration routine reports clipped windows. It does not change the numerical tables or other tests. A common sample range can still leave individual replicates short. Check imputation, missing internal points, and matched or nested designs separately. Use a paired analysis when observations are matched. Connecting unrelated replicates would imply a pairing that does not exist.

Run `Rscript tests/test_v242_figures.R` from the repository root. The synthetic checks exercise every Analysis renderer and legend extraction, ordinary and hidden legends, clipped windows, the narrow two-panel case and three sample counts. Inspect saved files for label collisions, font substitution, colour contrast and alignment. Neither an SVG that renders nor a nonempty caption proves scientific validity.
