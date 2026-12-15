# Stage-wise estimation of numbers at age or length (landings)

Estimates numbers, mean weight and mean length at age or at length per
domain (for example year x quarter x area x métier). The samples are
raised within the sample, then stage by stage (vessels, trips, hauls in
hierarchy 1, trips and hauls in hierarchy 2, onshore events, landing
events and optionally trips in hierarchy 5) with the method chosen for
each stage in a
[`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md),
and finally to the totals of the DE stratum.

## Usage

``` r
doRatioEstimation(
  RDBESDataObj,
  species,
  raising,
  target = c("Age", "Length"),
  domainVars = c("year", "quarter", "area", "metier6"),
  catchCat = "Lan",
  areaLookup = NULL,
  lengthType = "LengthTotal",
  classWidth = NULL,
  ageRoute = c("sample", "sampleFillPooled"),
  externalALK = NULL,
  gutToLive = NULL,
  useWeights = TRUE,
  plusGroup = NULL,
  checkCodes = TRUE,
  strict = TRUE,
  verbose = FALSE
)
```

## Arguments

- RDBESDataObj:

  A valid `RDBESDataObject` of one upper hierarchy.

- species:

  Species to estimate, as AphiaID(s) (WoRMS), matched to `SAspeCode`,
  for example `127143` for plaice. Several values are allowed. FAO
  3-alpha codes are not accepted: rows added by
  [`generateZerosUsingSL()`](https://ices-tools-dev.github.io/RDBEScore/reference/generateZerosUsingSL.md)
  and
  [`generateNAsUsingSL()`](https://ices-tools-dev.github.io/RDBEScore/reference/generateNAsUsingSL.md)
  carry the AphiaID only.

- raising:

  A stage-wise raising scheme from
  [`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md).

- target:

  `"Age"` or `"Length"`.

- domainVars:

  Domain variables: any of `"year"`, `"quarter"`, `"month"`, `"area"`,
  `"statRect"` and `"metier6"`. Default
  `c("year", "quarter", "area", "metier6")`.

- catchCat:

  Catch category (`SAcatchCat`). Only `"Lan"` is supported in this
  version. Default `"Lan"`.

- areaLookup:

  Optional `data.frame` with columns `from` and `to` to recode areas
  before defining domains.

- lengthType:

  Length measurement type (ICES `BiologicalMeasurementType`) used in FM
  and BV. Default `"LengthTotal"`.

- classWidth:

  Length class width in mm. Default `NULL` uses the widest FM accuracy,
  or 10 mm when there is no FM.

- ageRoute:

  `"sample"` (default) or `"sampleFillPooled"`, see Details.

- externalALK:

  Optional `data.frame` for lower hierarchy B with columns `lengthClass`
  (mm, lower bound on the `classWidth` grid), `age`, `prop` (proportion
  at age within the length class) and optionally `meanWeight` (g, live)
  and `meanLength` (mm).

- gutToLive:

  Optional numeric factor converting BV `WeightGutted` to live weight.

- useWeights:

  Logical. If `FALSE` individual weights are ignored and mean weights
  are not estimated. Default `TRUE`.

- plusGroup:

  Optional plus group age.

- checkCodes:

  Logical. Run
  [`checkRDBESCodes()`](https://ices-tools-dev.github.io/RDBEScore/reference/checkRDBESCodes.md)
  against the ICES code lists packaged with RDBEScore. Values not in the
  lists give a warning and are returned in `codeCheck`. They never stop
  the estimation, because the ICES lists can change after the data were
  uploaded. Default `TRUE`.

- strict:

  Passed to
  [`filterRDBESDataObject()`](https://ices-tools-dev.github.io/RDBEScore/reference/filterRDBESDataObject.md),
  which validates the object. Default `TRUE`.

- verbose:

  Logical. Print log entries as messages. Default `FALSE`.

## Value

An object of class `RDBESRatioEstimate`, a list. Each element is named
by what one row of it is:

- `estimates`: one row per domain and age (or length class), from
  [`summariseRatioEstimates()`](https://ices-tools-dev.github.io/RDBEScore/reference/summariseRatioEstimates.md).
  The result.

- `domains`: one row per domain, from
  [`summariseRatioDomains()`](https://ices-tools-dev.github.io/RDBEScore/reference/summariseRatioDomains.md):
  estimated live weight, the factor applied, SOP and sample counts.

- `ratios`: a list with `DE` (one row per DE stratum) and `totals` (one
  row per totals stratum, `NULL` without totals), from
  [`raiseToDE()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToDE.md)
  and
  [`raiseToTotals()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToTotals.md).

- `samples`: one row per lowest-level SA, from
  [`getStageWeights()`](https://ices-tools-dev.github.io/RDBEScore/reference/getStageWeights.md):
  ids, domain, inclusion, the factors and `wStages` first, the design
  columns copied from the data last.

- `stageUnits`: a list with one table per stage, one row per sampled
  unit with its factor, from
  [`getStageWeights()`](https://ices-tools-dev.github.io/RDBEScore/reference/getStageWeights.md).

- `fishBySample`: one row per sample and class, the fish of each sample
  scaled to its catch fraction, from
  [`expandWithinSample()`](https://ices-tools-dev.github.io/RDBEScore/reference/expandWithinSample.md).

- `byStratum`: one row per domain, DE stratum and class, the raised fish
  before the strata are summed, from
  [`raiseToDE()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToDE.md).
  With totals one row per domain and class, from
  [`raiseToTotals()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToTotals.md).

- `codeCheck`, `log` and `settings`.

[`ratioOutputGuide()`](https://ices-tools-dev.github.io/RDBEScore/reference/ratioOutputGuide.md)
explains every column.

## Details

This wrapper runs the steps below in order. Every step is exported and
can be run on its own to inspect the intermediate tables, which are all
returned in the result:

1.  [`checkRDBESCodes()`](https://ices-tools-dev.github.io/RDBEScore/reference/checkRDBESCodes.md):
    coded fields against the ICES code lists packaged with RDBEScore
    (optional).

2.  [`getSampleUnits()`](https://ices-tools-dev.github.io/RDBEScore/reference/getSampleUnits.md):
    one row per lowest-level SA with its path, design classes, domain,
    within-sample factor `fSample` and live weight `xSample`.

3.  [`expandWithinSample()`](https://ices-tools-dev.github.io/RDBEScore/reference/expandWithinSample.md):
    FM/BV composition expanded to the sampled catch fraction (lower
    hierarchies A, B and C).

4.  [`getStageWeights()`](https://ices-tools-dev.github.io/RDBEScore/reference/getStageWeights.md):
    the factor of every stage and the weight `wStages` of each
    lowest-level SA.

5.  [`raiseToDE()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToDE.md):
    weighted sums per DE stratum and domain, with the DE ratio
    (optional).

6.  [`raiseToTotals()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToTotals.md):
    only when the scheme has `totals`. The ratio to your own totals, and
    the sums per domain again.

7.  [`summariseRatioEstimates()`](https://ices-tools-dev.github.io/RDBEScore/reference/summariseRatioEstimates.md)
    and
    [`summariseRatioDomains()`](https://ices-tools-dev.github.io/RDBEScore/reference/summariseRatioDomains.md):
    the estimates per domain and class, and per domain (SOP, sample
    counts).

Selection methods are not used to compute weights. Non-probabilistic
designs are logged as assumptions.

Implemented for all upper hierarchies (1 to 13). The scheme must be made
for the hierarchy of the data (`raisingScheme(..., hierarchy = 5)`).

Not in this version: variance, discards.

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope:

## See also

[`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md),
[`getSampleUnits()`](https://ices-tools-dev.github.io/RDBEScore/reference/getSampleUnits.md),
[`expandWithinSample()`](https://ices-tools-dev.github.io/RDBEScore/reference/expandWithinSample.md),
[`getStageWeights()`](https://ices-tools-dev.github.io/RDBEScore/reference/getStageWeights.md),
[`raiseToDE()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToDE.md),
[`raiseToTotals()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToTotals.md),
[`summariseRatioEstimates()`](https://ices-tools-dev.github.io/RDBEScore/reference/summariseRatioEstimates.md)

## Examples

``` r
if (FALSE) { # \dontrun{
scheme <- raisingScheme(FO = stageRaising("count"),
                        DE = deRaising("ratio"))
res <- doRatioEstimation(myH1Object, species = 127143, raising = scheme,
                         target = "Age", plusGroup = 10)
res
res$estimates
res$log
} # }
```
