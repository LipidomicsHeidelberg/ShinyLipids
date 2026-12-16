# ShinyLipids (development version)

## New features

* New option "Log2 transform amounts" on the Data tab. Amounts are log2
  transformed after the lipids of each replicate are summed, so a difference
  of 1 means a 2-fold change. Means, error bars, t-tests, the PCA and the
  heatmap all use the log2 values.
  * Values of 0 have no log2 and are left out, so n can be smaller.
  * It can't be combined with a baseline sample, and works only with the bar
    stacking "Side by side by amount".
  * The log1p options of the main plot and the heatmap are ignored while log2
    is on, with a caption that says so.
* New replicate filter on the Data tab: "Minimum replicates per lipid" keeps
  only lipids detected (value above 0) in at least that many replicates of a
  sample. "Count replicates" decides how many samples have to reach it:
  * "In at least one sample" keeps lipids found under only one condition.
  * "In every sample" keeps only lipids found reliably in all samples.
  * Only the selected samples and replicates count, technical replicates count
    once, and "Show proportion of total" uses only the lipids that pass.
  * The default of 1 keeps every measured lipid, so nothing changes unless the
    number is raised.
* New "Bar stacking" menu on the Features → Plot tab with five modes: side by
  side by amount, stacked by amount, side by side or stacked by proportion
  within a group, and the proportion of the total of all classes.
* New filter "Remove classes" to leave out single lipid classes.
* Help buttons (?) on the Data tab and the Features → Plot tab explain every
  option and which combinations the heatmap, PCA and t-tests need.
* Share links: opening the app with `?shared=1&dataset=<id>` shows only that
  dataset and starts on the main plot.
* A Home button in the header links to the Lipidomics Heidelberg website.
* Selected items in the filter fields can be removed with a small × button.

## Bug fixes

* SEM was calculated as SD / n instead of SD / √n, so SEM and 95% CI error
  bars were too small.
* "Show proportion of total" now divides each value by the total of its own
  replicate. Before, the bars were shifted and the error bars too large.
* Error bars, points and labels now match their bars in all proportion modes,
  and stacked proportions are labelled 0-100% instead of 0-1%.
* Proportions are no longer offered after subtracting a baseline sample, where
  the values add up to about zero.
* Standardising to 100% within a lipid feature (for example class) now
  normalises each measurement on its own.
* Pairwise t-tests no longer crash when no test is possible; they show an
  empty table or a message instead.
* The PCA no longer fails when some features have missing values: features
  missing in any replicate are left out. It shows a message when fewer than 2
  features remain.
* The number of principal components can't exceed what the data allows, and
  the "% explained variation" plot works with "Center" or "Scale" unticked.
* Using the same feature for facet rows and columns, or for x, colour and
  facets, no longer causes an error in the main plot or the heatmap.
* The heatmap shows a message instead of an error when no colour feature is
  selected.
* "Swap x- and y-axis" also swaps the facets, and works with zoom and the
  log1p scale.
* With the log1p scale, error bars no longer break below 0. Stacked bars stay
  linear, with a caption explaining why.
* Numeric features (double bonds, hydroxylation, chain length) are shown as
  categories on the x-axis.
* "n=" labels no longer overlap the labels of the means.
* The PDF downloads of the heatmap and PCA plots no longer crash, and the PCA
  loadings .rds file has the right name.
* "Reset everything" also resets the bar stacking.
* Filter dropdowns no longer stay empty after the dataset changes.
* The app tries to reconnect after a short connection loss, and one user
  closing the app no longer stops it for everyone on shiny-server.

## Changes for R users

* Functions and options use British spelling and consistent camelCase names.
  Code calling the old names must be updated:
  * `standardizeWithin()` → `standardiseWithin()`
  * `standardizeWithinTechnicalReplicatesIf()` →
    `standardiseWithinTechnicalReplicatesIf()`
  * `createQueryForID()` → `createQueryForId()`
  * In `defaultInput()`: `aesColor` → `aesColour`, `heatColor` →
    `heatColour`, `pcaCenter` → `pcaCentre`, `standardizationFeatures` →
    `standardisationFeatures`, `standardizeWithinTechnicalReplicate` →
    `standardiseWithinTechnicalReplicate`.
* New exported functions: `log2TransformIf()` and `standardiseToTotal()`.
* The code follows a lintr style; see `.lintr`.

## Deployment

* `app.R` reads the database user and password from a `.env` file on the
  server and falls back to a local SQLite file for development.

# ShinyLipids 2.0.0

* Initial public release

# ShinyLipids 1.0.0

* Internal prototype