# Which comparison, which test: lysis curves and the area under the curve

A short guide to choosing the comparison and the test for growth and lysis curves, and to reporting them in a paper.
The examples use the demo samples (Uninfected, Phage MOI 0.1, Phage MOI 10). Every test named here is in the app,
under **Statistics > Treatment comparison** unless another place is given.

## 1. First decide the question

Each comparison answers one question. Choose the control for the question, not the other way round.

| Question | Compare | In the app |
|---|---|---|
| Does the phage (or drug) change growth? | each treated sample against the untreated / uninfected culture | control = Uninfected; stars vs the control on the figures |
| Does a mutant phage behave differently from the wild type? | mutant against wild type | control = the wild-type phage sample |
| Several groups, every pair of interest | all pairs, adjusted together | *Significance brackets for every pair* (metric summary) |

Comparing infected cultures with an uninfected one is nearly always significant (uninfected cells keep growing).
When the paper is about a mutant, the comparison that carries the claim is mutant against wild type: set that sample
as the control, or show the brackets.

## 2. What counts as n

*n* is the number of **independent biological replicates**: separate cultures, ideally started on different days.
Several wells filled from one culture are technical replicates. They measure pipetting and the plate reader, not the
biology, so average them into one value before testing (the statistics carry a warning when the file's replicate column names wells or technical replicates). Say which
in the legend: "n = 3 biological replicates". The words typed in *Experiment Notebook > Replicate / Batch* go into the legend
text.

## 3. Which test for which measurement

Every test runs on **one value per replicate curve** (its AUC, its peak, its onset time ...), never on the individual
readings.

| Measurement | What it shows | Test to use | Notes |
|---|---|---|---|
| **Area under the curve (AUC)** | overall growth over the run | **Welch's t test** | Report the change in % of the control with its 95 % CI. The AUC is the area over each curve's own readings: a culture that lysed early has the smaller area it had. If samples were read over different times, the note says so; state it in the legend. |
| **Peak OD** ("highest growth") | how far the culture grew | Welch's t test | |
| **Maximum growth rate (μmax)** | how fast it grew | Welch's t test | |
| **Lysis rate, 10–90 % of the drop; lysis duration; lysis rate constant** (v2.48.0) | how fast it lysed | Welch's t test | Use these, not the peak-to-lowest-reading *Lysis rate*, which depends on how long the run was. The rate constant does not depend on the culture's density. The control must lyse too: an uninfected control has no value. |
| **Time of peak, lysis onset, lysis complete** (event times), every replicate reached it | when it happened | Welch's t test | Times read every 10 min are only known to the reading interval: when three replicates share a reading, the spread is floored at interval / √12 (labelled). |
| Event times, **some replicates never got there** | whether and when | **exact log-rank test** (the default) | A replicate that never reached the event counts as "not reached by its last reading", not as missing. With 3 against 3 it cannot go below p = 0.1, so plan **4 or more replicates** for any event a group may not reach (4 vs 4: smallest p 0.029; 5 vs 5: 0.008). |
| Event times, **every treated replicate reached it and no control replicate did** | earlier than the end of the run | *Compare with the end of the run when the control never gets there* (one-sample t test of the treated times against the run end) | The difference is a minimum ("at least 180 min earlier"). Always give the counts with it ("3 of 3 vs 0 of 3 by 300 min"). The test is against a fixed time, not a second group. With n = 3 it rests on the spread of three times, so a reviewer may ask for more replicates; the counts are the plain result. |
| **Whole growth curves** | lag, rate and yield together | **Curve fitting** tab, *Compare fits*: growth rate, lag or asymptote between samples (F test) | Use when the claim is about the growth model itself. |
| **Each time point** (stars along the curves) | where the curves separate | Welch's t test at each time, adjusted across the time points | **Descriptive only.** Neighbouring time points are not independent, so use these to show where the curves part, not as the main result. The main result is one of the summary measurements above. |

### Welch or Mann-Whitney?

Use **Welch's t test**. It does not assume the two groups have the same spread, which matters when one sample is
near zero and the other is large. The Mann-Whitney test ranks the values: with 3 against 3 the smallest p it can give
is 0.1, so it can never be significant, however large the effect (a 99 % drop in AUC reads "no significant
difference"). It needs 4 or more replicates per group (4 vs 4: smallest p 0.029) and is useful from about 5 per group
when a value is far out. The app says so in the findings and warns.

## 4. Several comparisons at once

Every p-value is **Holm-adjusted** across the treatments compared with the control for each measurement. When you
claim that *any* of several measurements differs (AUC, peak, onset ...), tick *Also adjust p across all the metrics compared*, so the
whole set is one family. Choose the measurements before looking at the results; adding the one that came out
significant afterwards is not a test.

## 5. What to report

A sentence per comparison, with the size of the effect, its interval, the test, the adjusted p and n:

> The AUC of Phage MOI 10 was 68 % lower than that of the uninfected culture (95 % CI 59-75 %; Welch's t test,
> Holm-adjusted p = 0.002; n = 3 biological replicates).

> Lysis began in 3 of 3 Phage MOI 10 cultures (mean 95 min) and in none of the 3 uninfected cultures by the end of
> the 300-min run (one-sample t test against the run end, p = 0.001; at least 180 min earlier).

The **Findings** box writes these sentences, **Treatment comparison (CSV)** and **Findings (text)** download the table and the
sentences, and the methods sentence is in the Methods paragraph of the reports. Stars on a figure are a pointer to the table, not the result.

## 6. Avoid

- Counting wells from one culture as replicates.
- Mann-Whitney with 3 replicates per group.
- Picking the test, the control or the measurements after seeing the p-values.
- Reporting stars without the effect size and n.
- Calling a run-end result "p < 0.001, n = 3" without the counts and the word "at least".

## 7. Publication-ready figures: a checklist

The app starts in a journal style (Arial, 9 pt axis titles, 8 pt tick labels and legend, 0.5-0.75 pt lines, a 65 × 65 mm panel;
see *Journal figure standards*). Before submitting:

1. **Size**: export at the final printed size with the Journal Figure Preset for your journal, and do not rescale the
   file afterwards (fonts and lines shrink with it). The header above the lysis curve says which column width it
   fits, and the Compose tab's note says when a composed figure is wider than the journal's double column. A
   multi-panel figure grows with its panels (each keeps the single figure's panel size): when it is wider than the
   page, use fewer panels or metrics per figure. The file name of every download carries its size in mm.
2. **Format**: PDF or SVG (vector, fonts embedded) for line art; TIFF (600 dpi, LZW) when the journal asks for it.
3. **Legend**: start from the legend text starter under each figure. It names the samples with their colours and
   markers, what the bars, whiskers and circles are, n, and the test. Check it and add the biology.
4. **Names**: use the display names (Quick edit), the same in every figure, and units on every axis.
5. **Colours**: one colour per sample across all figures (*Colour scheme for a paper*, under Color Palettes). The default palette is
   colour-blind safe.
6. **Every figure gets its key**: the legend key download (and *Place the key on the figure*) matches the figure exactly.
7. **Statistics on the figure**: stars only for comparisons you report, with the test and adjustment in the legend
   (the legend text starter includes the stars note). An empty slot or "n.r." is explained in the note.
