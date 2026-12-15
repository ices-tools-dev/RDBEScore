# Raise to totals you supply

Optional raising step after
[`raiseToDE()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToDE.md),
when the scheme has `totals`
([`totalsRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/totalsRaising.md)).
Per totals stratum \\g\\ it forms \$\$r_g = T_g / \sum\_{j \in g} w_j
r\_{h(j)} x_j\$\$ with \\T_g\\ from your table, \\w_j r\_{h(j)}\\ the
weight of unit \\j\\ after the stages and the DE ratio, and \\x_j\\ the
same quantity as \\T_g\\ measured on it. Each sample is then multiplied
by \\r_h r_g\\, and the fish are summed again per domain and class.

## Usage

``` r
raiseToTotals(
  raised,
  expanded,
  stageWeights,
  RDBESDataObj,
  scheme = attr(stageWeights, "scheme"),
  verbose = FALSE
)
```

## Arguments

- raised:

  Output of
  [`raiseToDE()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToDE.md).

- expanded:

  Output of
  [`expandWithinSample()`](https://ices-tools-dev.github.io/RDBEScore/reference/expandWithinSample.md),
  the same as given to
  [`raiseToDE()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToDE.md).

- stageWeights:

  Output of
  [`getStageWeights()`](https://ices-tools-dev.github.io/RDBEScore/reference/getStageWeights.md),
  the same as given to
  [`raiseToDE()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToDE.md).

- RDBESDataObj:

  The `RDBESDataObject` (for the strata and the unit tables of `at`).

- scheme:

  The scheme from
  [`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md),
  with `totals`. Default: the one stored in `stageWeights`.

- verbose:

  Logical. Print log entries as messages. Default `FALSE`.

## Value

A `data.table` with one row per domain and class (no DE stratum, because
totals strata can cut across DE strata), with the same columns as
[`raiseToDE()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToDE.md)
except `DEstratumName`. `rApplied` is the combined factor
`liveWeightEst_kg / liveWeightSampled_kg` of the domain. Attributes:
`"deRatios"` (from
[`raiseToDE()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToDE.md)),
`"totalsRatios"` (one row per totals stratum, with the strata columns,
`rTotals`, `total`, `xWeightedStratum` and `nUnits`), `"sampleRatios"`
(`SAid`, `rDE`, `rTotals`), `"domainSummary"`, `"target"`,
`"domainVars"` and `"ratioLog"` (the log of
[`raiseToDE()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToDE.md)
followed by this step).

## Details

The totals ratio is applied per sample, before the sums per domain,
because a totals stratum can cut across domains and DE strata. That is
why this step takes the samples (`expanded`, `stageWeights`) as well as
the output of
[`raiseToDE()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToDE.md).

A totals stratum with sampled units but no total stops the run (usually
codes that do not match). A total without sampled units is logged as a
warning and not raised.

## Development review

- AI-assisted: Yes

- Review: pending

- Notes/scope:

## See also

[`raiseToDE()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToDE.md),
[`totalsRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/totalsRaising.md),
[`summariseRatioEstimates()`](https://ices-tools-dev.github.io/RDBEScore/reference/summariseRatioEstimates.md)
