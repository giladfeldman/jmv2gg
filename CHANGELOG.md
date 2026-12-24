# jmv2gg 0.2.10

**Corrects numbers that figures of earlier versions could show. If your figure is one of these,
convert the source again.** Confirmed in 0.2.9; treat figures from earlier versions the same way.
Only the ggplot2 figures are affected; the BetterGG figures follow the source or are refused with
a reason. The values are examples from tests.

| Source | Shown before | Correct, or shown now |
|---|---|---|
| `contTables()`, `ggbarstats()`, two-way `ggpiestats()`, statistics on, a bar with no cases in one category | counts 10, 10, 0: *p* > .999 | *p* = .007 |
| `ggcoefstats()` of a mixed model from 'lmerTest', statistics on | *t*(116) = 19.08, *p* > .999 | source: *t* = 3.73, *p* < .001; the ggplot2 figure is refused |
| `ggcorrmat(partial = TRUE)` | ordinary correlation, *r* = .51 | partial *r* = -.01; the ggplot2 figure is refused |
| `ggpiestats()` / `ggbarstats()` with unequal `ratio =`, statistics on | *p* < .001 (test of equal shares) | *p* = 1; no statistics are drawn |
| `gghistostats(alternative = "greater")`, statistics on | two-sided *p* = .874 | *p* = .56 |
| `ggcoefstats()` with `vcov =` or `ci_method =` | the model's ordinary interval, -5.17 to -2.58 | robust interval -5.45 to -2.31; the ggplot2 figure is refused |
| `contTables(counts = )` on data that also carry case weights | 80% | 57% |

- Uses BetterGG 0.2.7 (tag v0.2.7; native R and the browser package), which holds the first two
  corrections and keeps titles with braces ("Study {pilot}") as text.

- A one-sided `ggstatsplot::gghistostats()` source (`alternative = "greater"` or `"less"`) is drawn
  one-sided by the ggplot2 figure, and the robust test's `tr` is passed on. Before, the ggplot2
  figure printed the two-sided *p* (for one example .874 where the source plot shows .56) and
  trimmed 20% whatever the source said. The BetterGG figure was already one-sided.
- `jmv::contTables()` with a `counts` variable on data that also carry jamovi case weights: the
  figure uses the counts alone, as jamovi does. Before, it multiplied the two, which changed the
  percentages. (`contTablesPaired()` and `propTestN()` multiply them in jamovi and in the figure.)
  A `counts` argument given by name now wins over the left side of a formula, as in jamovi.
- `ggstatsplot::ggcorrmat(partial = TRUE)` is no longer drawn by the ggplot2 matrix, which showed
  ordinary correlations instead of partial ones; the BetterGG figure draws them.
- `ggstatsplot::ggcoefstats()` with an argument it passes on to the coefficient table (`vcov =` for
  robust standard errors, `ci_method =`): the ggplot2 figure is refused, since it showed the
  model's ordinary intervals; the BetterGG figure follows the source.
- `ggstatsplot::ggbarstats()` / `ggpiestats()` with unequal expected shares (`ratio =`): the ggplot2
  figure draws no statistics and says so. Before, it printed a test of equal shares.
- `conf.level`, `title`, `legend.title` and `xlab` of `ggbarstats()` / `ggpiestats()`, `title` of
  `ggcorrmat()`, `tr` of `ggscatterstats()` and the titles of `ggcoefstats()` reach the ggplot2
  figure. Before, for example, a one-way `ggpiestats(conf.level = 0.99)` got a 95% interval. (The
  interval of an effect size of a two-way table stays at BetterGG's 90%, as labelled on the figure.)
- A title or axis title that the source computes (`title = my_title`) no longer stops the
  conversion: the ggplot2 figure keeps its default title and a note names the option.
- `miss = "listwise"` with several outcomes (t-tests, one-way ANOVA) is named as a difference:
  each figure uses every case complete for its own outcome, jamovi's table only the cases
  complete for all of them.
- Source options that were dropped without a note are now reported:
  an unnamed argument past the ones read by position (a third unnamed argument of
  `descriptives()`) stops that analysis with the reason; `emMeans` for some factors only,
  a contingency table's continuity-corrected, likelihood-ratio or Fisher test (or
  `chiSq = FALSE`), a t-test call with every test switched off (the figure then shows no
  statistics), a second test the figure does not show, jAMM's `bca` interval (drawn as lavaan's
  `bca.simple`) and a one-sided correlation hypothesis on the BetterGG matrix each get a note.
- A jAMM formula without an intercept is refused, as the other mediation and moderation
  sources already were.
- A variable named only in `modelTerms` or `blocks` is checked against the data like every other
  column, so a misspelt name stops the figure instead of being looked up outside the data.
- Two columns whose names give the same file name ("a b" and "a-b") get numbered figure files;
  an analysis column named like a column the figure code adds (`<name>_case_weight`, the
  "a / b" panel column) is refused.
- Text taken from the source stays text: comment lines, captions and figure notes are written
  on one line, and figure notes in a converted document carry no raw HTML.
- The browser preview's check of a report covers chunk options too and follows each chunk's own
  fence; its message about outside requests names what the page allows, and the page says to
  preview only reports you trust.
- `convert_rmd()` lists figure labels in its manifest like `convert_code()`; `level_text` that
  gives two categories one label is refused; label options that name no figure column are
  reported.

# jmv2gg 0.2.9

- Uses BetterGG 0.2.6 (tag v0.2.6; native R and the browser package). Generated BetterGG figures
  get its figure fixes: proportion intervals drawn as black capped error bars under filled markers;
  combined figures with black panel letters in the margin, a caption shared by every panel printed
  once and a repeated legend shown once; mediation path estimates beside their arrows; crowded
  y-axis numbers in a short panel thinned at save time (both ends kept); axis labels never printed
  on top of each other. Every statistic is unchanged; only the drawing moves.

# jmv2gg 0.2.8

- Uses BetterGG 0.2.5 (tag v0.2.5; native R and the browser package). Generated BetterGG figures
  get its new defaults: rain and scatter points jittered sideways and, for tied values, a little up
  and down (never past the scale's ends), with a small note under the figure; effect-size
  intervals in the statistics subtitles (two-sided 90% for eta and omega squared and Cramer's V,
  95% for d, g and r); factorial subtitles with partial eta squared and its interval. Every
  statistic is unchanged; only the drawing moves.
- New analyses, drawn with BetterGG only and recognized only when the call names its package:
  `medmod::med()` -> `ggmediation()` (the same lavaan model and intervals as medmod);
  `medmod::mod()` -> `ggmoderation()` (refitted with `lm()`; medmod's lavaan standard errors and
  simple slopes differ slightly, and the figure's note says so); `jamm::jammGLM()` -> `ggmediation()`
  for simple, parallel and full serial mediation of numeric variables (one figure per predictor
  that enters every equation) and `ggcondindirect()` for one mediator moderated on its first,
  second or both stages, at jAMM's moderator values (standard errors use the normal likelihood,
  jAMM's the Wishart likelihood; noted); `GAMLj3::gamlj_lm()` with one two-way interaction ->
  `ggmoderation()` at GAMLj's moderator values. Any other model structure, categorical predictors,
  rescaled variables, robust standard errors, intercept-free models, an interval type BetterGG
  lacks, fewer than 100 bootstrap resamples, or weighted data for GAMLj is refused with the reason;
  a formula variable that is categorical in the data stops that figure when the code runs. Rows are
  dropped as the module drops them (a missing value in any variable the call names). The source
  analysis is kept.
- Browser report preview: a report that runs a medmod analysis now installs medmod (added to the
  pinned in-browser package list). jAMM and GAMLj3 have no build for the R in the browser, so a
  report that runs them stops at once with that reason and points to local R, instead of failing
  after the package installs. The preview allows 600 nested evaluations instead of WebR's 400,
  which a medmod analysis exceeded inside knitr ("evaluation nested too deeply").

# jmv2gg 0.2.7

- Uses BetterGG 0.2.4 (native R and the browser package). Generated
  raincloud code places the labels of the group centres in a row under the data, pairwise
  brackets in rows above it, and draws dots of one size. Bounded statistics (p, r, Cramér's V,
  ...) print without a leading zero (".07"). A nonzero value is never printed as 0.00: the
  generated code's `figure_number()` adds decimals where two would round it to zero.
- Licence: AGPL-3.0-only (was MIT; versions before 2026-12-06 stay MIT). CITATION.cff and an About section
  in the web app give the citation. New option `jmv2gg.styler` sets the default of `style$styler` (TRUE
  unless set); the tests turn it off and ask for styling explicitly.

# jmv2gg 0.2.6

- Figure labels. Titles, axis and legend titles, statistics lines and category names show
  readable labels instead of column names: by default a tidied name (`trust_score` becomes
  "Trust score"). The generated code starts with one editable block, `figure_labels` (column
  = label) and `figure_level_labels` (column = c(category = label)); `figure_relabel()` puts
  them into each finished figure just before it is shown and saved, and changes only drawn
  text, never the data or results; this includes column names in the tick labels of a
  category axis (correlation matrices, coefficient terms such as "group: b vs a"). Option `style$labels = "names"` keeps the column names;
  `style$label_text` and `style$level_text` supply labels. In the web app, a "Titles and
  legends" option and a Figure labels view edit the block without converting again. jamovi
  itself labels its plots with the column names, so this is a change from the jamovi output.
  Statistical notation is never relabelled: a column named like a statistic symbol (p, t, F,
  d, n, df, ...) is replaced only before ":", "×" or " / " or at the end of the text, so
  "p = .04", "F(1, 20)", "Cohen's d" and "t-test" stay as they are; any other column name
  followed by an operator, a bracket or a dash is left alone too.
  Not relabelled: BetterGG-engine statistics subtitles (drawn as R expressions) and combined
  multi-panel (patchwork) figures.
- Uses BetterGG 0.2.3. Descriptives figures choose a chart by the data: a 0/1 variable is
  drawn as the proportion of 1s with Wilson score 95% intervals (one bar per split group)
  instead of a two-spike histogram; a categorical variable that is ordered, has more than 8
  categories or a category name over 40 characters is drawn as percentage bars (horizontal
  and sorted by count when unordered) instead of a pie; other variables keep the histogram,
  pie or stacked bars. Factorial rainclouds of outcomes with few values (e.g. 1-7 ratings)
  jitter their points vertically too, instead of drawing flat lines. Stacked bar and pie
  segments under 5% have no percentage label (the legend names them); long category names
  wrap at 40 characters; ordered categories with up to 11 levels (rating scales) are
  coloured in scale order, while a longer ordered variable (e.g. 51 states stored as
  ordinal) is drawn as unordered. The BetterGG engine's bar and pie charts with more than
  8 unordered categories no longer stop with a palette error.
- A saved horizontal bar chart with more than 20 categories is taller: 0.15 in per bar, at most
  9 in (a journal page), so the category names do not overlap. `figure_save()` takes
  `height = NULL` (automatic) by default; give a height to fix it.
- Category labels keep a figure's colours: a colour given by category name follows its
  renamed category (before, the renamed category was drawn grey).

# jmv2gg 0.2.5

- Uses BetterGG 0.2.2. Generated figure code changes accordingly (statistics unchanged):
  many or long category names are angled instead of overlapping; faceted histograms put the
  mean label beside its line with whole-number count axes; reliability figures keep a
  constant item and label it "not estimable" (0.2.1 dropped it without a word), with
  labels near the panel edge no longer cut off; non-significant correlation crosses are grey
  and drawn under the coefficient; raincloud dots are filled with their outline colour;
  pie charts have no empty axes. Bayesian rainclouds with three or more groups draw a bar
  per pair with its Bayes factor, and a grouping column named `g` no longer stops them.
- The report preview installs jmv only when the report uses it (49 instead of about 175
  packages for a report without jmv).
- The workbench starts a fresh R session after the browser R engine aborts, so the next
  request no longer hangs.
- The browser build reuses the published BetterGG and websocket binaries while their source
  is unchanged (the manifest records a line-ending-independent source fingerprint).
- Tests: the non-ASCII column-name cases of the argument matrix run in their own test that
  skips, with a reason, outside a UTF-8 R session (R in a C locale cannot form such names).

# jmv2gg 0.2.4

- Figure previews on simulated data printed "F(0, 98) = NA, p NA" for factorial designs:
  every simulated factor had the same A/B pattern, so the factors were confounded. Simulated
  factors are now fully crossed (every cell observed), scores share a common component (so
  correlations, reliability and paired differences are neither zero nor perfect), repeated
  and paired measures are simulated (they were refused), and so are split-by, layer and
  grouping variables; a logistic outcome is random instead of determined by a factor, and
  simulated factors and outcomes use the reference levels the source names ("'ref' must be
  an existing level" before).
- Simulated previews of logistic regressions and contingency tables always failed ("could
  not find function family", "object 'na.pass' not found"): the preview ran the figure code
  without R's standard packages attached. It now runs as a report does.
- Figure statistics never show NA (BetterGG 0.2.1): a test that cannot be computed from the
  data (an empty cell, a confounded term, no variation) reads "not estimable from these
  data", with a warning that names it.
- Repeated-measures figures with a within-subject level containing a space or other
  non-name characters ("High Control") were not drawn: afex renames such levels
  ("High.Control"), so the model means did not match the data. The data's own level names
  are now restored.
- The browser report preview no longer writes the figure export files (PNG/PDF/TIFF at the
  chosen dpi), which nobody receives there; the page shows every figure, and the files are
  written when the report is knitted in R.
- The browser report preview stops after a limit chosen before rendering (15, 30, 60 or
  120 minutes; 60 is suggested for reports with more than 40 chunks or figures, which are
  named as large, with the native R command). R's own limit inside the render, a fixed
  10 minutes, now equals the chosen limit.
- Contingency-table figures printed the bias-corrected Cramer's V of ggbarstats (for
  example .00 where jamovi reports .16). The ggplot2 figure now prints Cramer's V as jamovi
  computes it, sqrt(chi-squared / (n (k - 1))) from the same test and without an interval
  (jamovi gives none); the BetterGG figure keeps ggbarstats' bias-corrected V, and its note
  says so.
- Browser conversions and figure previews with statistics on could take many minutes and
  then fail ("A non-local transfer of control occurred during evaluation"), leaving R busy:
  styler, which tidied the generated code in the browser, took 36-57 s per figure block of
  the bundled complex example in WebR. The browser no longer runs or installs styler; it
  keeps jmv2gg's own code layout, with a note on how to tidy it (the R package still runs
  styler).
- A repeated-measures analysis that maps a measure to a cell that is not one of the declared
  levels (left over after a level was removed) failed to draw. jamovi ignores such a measure
  (checked against jmv::anovaRM); the figure now does too, with a note naming it.
- The contingency-table note about case weights no longer reads as "statistics not shown"
  for unweighted data: it applies only when the data carry jamovi case weights.

# jmv2gg 0.2.3

- Figure chunks with many figures were not run: their header (`fig.cap=c(...)`) was
  split over two lines, so knitr showed the chunk as text and drew none of its figures,
  without a warning (a descriptives analysis of 7 variables with both engines). Chunk
  headers are now always one line.
- Converting long documents is faster: the name scan that took up to 82 s on one
  replication report now takes well under a second, with identical output.
- The web app shows conversion progress: each R chunk as it is read, then each part of
  the generated code as styler tidies it, with a time estimate.
- In the browser, generated code over 2,000 lines keeps jmv2gg's own layout instead of
  being tidied with styler, which would take minutes there; a note says so and how to
  tidy it in R. Native R is unchanged.

# jmv2gg 0.2.2

- The 0.2.1 fallback for jmvcore 28.3 was missing from converted reports whenever the
  generated code was formatted with styler (the default, including the web app): the
  formatter kept only the first part of a setup chunk built from several parts. It now
  formats the whole piece, and the setup chunk is passed as one text. (A report with
  jamovi analyses and no figures kept only the block's first comment line.) Tested with
  styler on and off; no earlier generated code was affected (every other piece was
  already one text).

# jmv2gg 0.2.1

- Converted R Markdown reports with jamovi analyses now knit with the current CRAN
  jmvcore (28.3). Its HTML printer fails on some results (`jmv::reliability`:
  "invalid argument type") and stopped the whole knit, original jamovi reports
  included. The generated setup chunk now has a commented fallback that prints such a
  result as plain text, as in the R console, under a note saying so (shown even where
  the report turns warnings off);
  results that print correctly are unchanged. Re-running the setup chunk in the same R
  session is safe (found in review: the first version then printed every jamovi result
  as text). The browser preview labels its own text fallback the same way. Checked by knitting the bundled complex report with jmvcore 28.3 and
  jmv 2.8.0 (reliability printed as text, all 27 figures embedded), and by a test
  that runs the generated block against a failing printer.

# jmv2gg 0.2.0

Figures
- The ggplot2 figures now follow the BetterGG design for each test and are written by
  BetterGG's code recipes (BetterGG >= 0.2.0 is now required to convert): rainclouds for
  group comparisons, factorial rainclouds with the model's estimated marginal means for
  factorial designs and covariates, within-subject rainclouds, ggcorrmat-style
  correlation matrices, stacked percentage bars and pies, histograms, odds-ratio and
  coefficient forests, and a new reliability figure. The generated code still runs
  without BetterGG.
- Statistics on figures (`style = list(stats = TRUE)`, off by default). Each printed
  statistic is computed in the generated code and tested to equal jmv's own table
  (ANOVA and ANCOVA type III F, means and intervals; Student/Welch/one-sided t-tests;
  Welch/Fisher/Kruskal-Wallis; repeated measures with Greenhouse-Geisser; Pearson,
  Spearman, Kendall and partial correlations, one-sided hypotheses, exact small-sample
  rank tests; chi-squared and McNemar; odds ratios with jamovi's Wald intervals; linear
  regression; Cronbach's alpha and item-rest correlations). Where a figure could not
  match the source, no statistics are drawn and a note says why.
- Exports: PNG and LZW TIFF at the chosen dpi and vector PDF with embedded fonts;
  journal sizes `size = "single"` (3.5 in) and `"double"` (7.2 in); palettes NEJM,
  Okabe-Ito, grey and viridis.

Readable output
- One setup block (packages with versions, the figure style written out, export
  settings, helpers) and, per analysis, a commented block with readable names
  (`anova_1_input`, `anova_1_model`, `anova_1_plot`) saying what it mirrors, what is
  plotted and how it differs from jamovi. Code is formatted with styler.
- R Markdown: one setup chunk, `fig.cap` for every figure, optional headings one level
  below the document's (`style = list(headings = TRUE)`), YAML edited in place so
  comments are kept.

Coverage
- New: linear regression, reliability, one-way ANOVA (Welch/Fisher), Kruskal-Wallis,
  partial correlations, Kendall's tau, several pairs in paired t-tests, several variables
  in t-tests and proportion tests, t-test formulas, contingency-table layers, factorial
  repeated measures, grouped ggstatsplot calls (BetterGG figure).

Fixed
- jmv's ANOVA and ANCOVA do not apply case weights; 0.1.0 weighted their models, so the
  plotted means could differ from jamovi's. The figures now use the unweighted model.
- emmeans::joint_tests() stores F rounded to three decimals; F tests now use drop1().
- `logRegBin` with several `blocks` fits the cumulative model, as jmv does.
- `ancova(formula = ...)` treats numeric predictors as covariates, as jmv does.
- YAML tags such as `!r` or `!expr` are kept verbatim.
- SPSS (haven) value labels name the groups.
- BetterGG's ggstatsplot tests are always Welch; 0.1.0 passed `var.equal = TRUE` as if
  they were not. The notes now say so, and the ggplot2 figures use Student's test when
  the source does.

Changed
- A figure that cannot be drawn produces a visible warning naming the figure and the
  reason; the other figures and the report still run.
- Style options `show_violin`, `show_jitter`, `jitter_width` and `jitter_height` are
  retired (accepted with a note; they no longer change the figures).

Browser
- Report previews install a clearly labelled placeholder for the `websocket` package (no
  WebR build exists) so jamovi contingency tables can run; it opens no connections and
  errors on use. Render errors name the chunk; YAML `params` work; a jmv result whose
  HTML printing fails is printed as text; outside image addresses are removed from the
  preview.
- A progress panel shows the current step, counted package installs, elapsed time and an
  estimate for installs, conversion, previews and report rendering.
- In-browser report rendering (knitr + markdown in a fresh WebR worker) with a risk scan
  and confirmation, refusal of other languages, child documents and page access,
  sanitised HTML in a script-free sandboxed frame, a time limit, Cancel, and an
  adversarial test set.
- Complex R and R Markdown examples on a bundled synthetic replication-study dataset.
- The app's interface was split into components; the CSS is readable again.

# jmv2gg 0.1.0

- Added structural conversion without evaluating input expressions.
- Added assigned-call support and metadata-preserving Rmd conversion.
- Added editable model-based figures, explicit PNG exports, and separate BetterGG calls.
- Added browser-local workbench, diagnostics, simulations, and data previews.
- Added numerical regression tests and a private native-report validation harness.

See README for the tested execution boundaries. Full HTML rendering and BetterGG
previews use native R; browser conversion and supported ggplot2 previews use WebR.
BetterGG is pinned to the public, tested 0.1.0 source commit.
