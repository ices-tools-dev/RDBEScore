# Raise the weighted samples to the DE stratum

Raising step of stage-wise raising (see
[`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md)),
after
[`getStageWeights()`](https://ices-tools-dev.github.io/RDBEScore/reference/getStageWeights.md).
Each expanded sample from
[`expandWithinSample()`](https://ices-tools-dev.github.io/RDBEScore/reference/expandWithinSample.md)
is multiplied by its stage weight `wStages`, and summed per DE stratum,
domain and class: \$\$\hat N\_{d,a} = r_h \sum\_{i \in d} w_i
y\_{i,a}\$\$ With DE `"none"`, \\r_h = 1\\. With DE `"ratio"`, \\r_h =
T_h / \sum\_{j \in h} w_j x_j\\ per DE stratum \\h\\, where \\T_h\\ is
`DEauxVarTot` (or an external total) and \\x_j\\ the auxiliary value of
the sampled units of the stage given by `at`, weighted by their
cumulative stage weight. When `at` is not `"SA"`, sampled units without
the species stay in the sum.

## Usage

``` r
raiseToDE(
  expanded,
  stageWeights,
  RDBESDataObj,
  scheme = attr(stageWeights, "scheme"),
  domainVars = c("year", "quarter", "area", "metier6"),
  verbose = FALSE
)
```

## Arguments

- expanded:

  Output of
  [`expandWithinSample()`](https://ices-tools-dev.github.io/RDBEScore/reference/expandWithinSample.md).

- stageWeights:

  Output of
  [`getStageWeights()`](https://ices-tools-dev.github.io/RDBEScore/reference/getStageWeights.md).

- RDBESDataObj:

  The `RDBESDataObject` (for DE totals and the unit tables of `at`).

- scheme:

  The scheme from
  [`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md).
  Default: the one stored in `stageWeights`. Its `totals` are not used
  here, see
  [`raiseToTotals()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToTotals.md).

- domainVars:

  Domain variables. Default `c("year", "quarter", "area", "metier6")`.

- verbose:

  Logical. Print log entries as messages. Default `FALSE`.

## Value

A `data.table` with one row per domain, DE stratum and class: the domain
variables, `DEstratumName`, `class`, the raised `N`, `NW` (numbers with
a weight), `W_g`, `NL` (numbers with a length), `L_mm`, `nFish`, and
`liveWeightSampled_kg` (sum of `wStages * xSample`, before the ratio),
`liveWeightEst_kg` (after the ratio) and `rApplied` (the DE ratio, 1 for
`"none"`). Attributes:

- `"deRatios"`: one row per DE stratum, with `DEstratumName`, `rDE`,
  `total` (the DE total) and `xWeightedStratum` (sum of w x over the
  stratum). Only `DEstratumName` and `rDE` for DE `"none"`.

- `"sampleRatios"`: one row per sample, with `SAid` and `rDE`. Used by
  [`raiseToTotals()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToTotals.md).

- `"domainSummary"`, `"target"`, `"domainVars"` and `"ratioLog"`.

## Details

The ratio is formed per DE stratum and shared by all domains (quarter,
area, métier, ...) of that stratum.

Totals you supply
([`totalsRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/totalsRaising.md))
are applied by the next step,
[`raiseToTotals()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToTotals.md),
which takes the output of this function.

`liveWeightEst_kg` is the **estimated** live weight of the species per
domain, \\r_h \sum w x\\ with x the sampled live weight (`xSample`). The
SOP check in
[`summariseRatioDomains()`](https://ices-tools-dev.github.io/RDBEScore/reference/summariseRatioDomains.md)
then compares the raised fish weights with the raised sample weights.

## Development review

- AI-assisted: Yes

- Review: pending

- Notes/scope:

## See also

[`getStageWeights()`](https://ices-tools-dev.github.io/RDBEScore/reference/getStageWeights.md),
[`raiseToTotals()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToTotals.md),
[`summariseRatioEstimates()`](https://ices-tools-dev.github.io/RDBEScore/reference/summariseRatioEstimates.md)
