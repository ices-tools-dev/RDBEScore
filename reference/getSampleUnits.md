# Build the table of sample units for ratio estimation

First step of the ratio estimation workflow (see
[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md)).
It returns one row per **lowest-level Sample (SA) record** of the
requested species and catch category, with everything later steps need
and nothing hidden. A lowest-level SA is one with no sub-sample below
it: the SA itself when there is no sub-sampling, otherwise the smallest
sub-samples, where the fish were measured. Parent SA records are used
only for their weights.

## Usage

``` r
getSampleUnits(
  RDBESDataObj,
  species,
  catchCat = "Lan",
  areaLookup = NULL,
  strict = TRUE,
  withinSample = sampleRaising("weight"),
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

- catchCat:

  Catch category (`SAcatchCat`). Only `"Lan"` is supported in this
  version. Default `"Lan"`.

- areaLookup:

  Optional `data.frame` with columns `from` and `to` to recode areas
  before defining domains.

- strict:

  Passed to
  [`filterRDBESDataObject()`](https://ices-tools-dev.github.io/RDBEScore/reference/filterRDBESDataObject.md),
  which validates the object. Default `TRUE`.

- withinSample:

  The within-sample raising, made with
  [`sampleRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/sampleRaising.md).
  Default `sampleRaising("weight")`. It must be the same as `SA` in the
  scheme used later.

- verbose:

  Logical. Print log entries as messages. Default `FALSE`.

## Value

A `data.table`, one row per lowest-level SA. The assumptions and
exclusions log is attached as attribute `"ratioLog"`. The attributes
`"species"`, `"catchCat"`, `"hierarchy"` and `"withinSample"` hold the
selection.

## Details

- the path through the upper hierarchy (`VSid`, `FTid`, `FOid`, `SSid`
  in hierarchy 1, `FTid`, `FOid` and `SSid` in hierarchy 2, `OSid`,
  `LEid`, optionally `FTid`, and `SSid` in hierarchy 5) with the
  selection method, its design class
  ([`classifySelectionMethod()`](https://ices-tools-dev.github.io/RDBEScore/reference/classifySelectionMethod.md)),
  stratum, `numTotal` and `numSamp` of every stage,

- the SA sub-sample tree: `topSAid`, `SAlevel` and `fSample`, the
  product of the within-sample factors from the lowest-level SA up to
  the top SA (see `withinSample`),

- the domain variables `year`, `quarter`, `month`, `area`, `statRect`
  and `metier6`,

- `xSample`, the live weight (kg) of the catch fraction the lowest-level
  SA represents: the sampled live weight times `fSample`. This is the
  default auxiliary variable of the ratio estimators.

- `include` and `excludeReason`.

**Within-sample factor.** With `sampleRaising("weight")` (default) each
SA record gives `SAtotalWtMes / SAsampWtMes`, with `"count"`
`SAnumTotal / SAnumSamp`, and with `"none"` 1. With `"weight"`,
`xSample` is the live total weight of the top-level SA fraction. With
`"count"` and `"none"`, `xSample` is `fSample` times the live sampled
weight of the lowest-level SA (`SAsampWtMes`), and may be missing when
that is not filled. It is only needed when the DE or totals ratio uses
`"speciesLiveWeight"`.

**Live weight.** `SAtotalWtLive` is used when present, otherwise
`SAtotalWtMes * SAconFacMeasLive`. A missing conversion factor is taken
as 1 and logged. A presentation other than `WHL` with a factor of 1 is
logged as suspicious.

**Domain variables.** Date in hierarchies 1, 2, 3, 10 and 13:
`FOendDate`, else `FOstartDate`, else `FTarvDate` (not in 13). In
hierarchies 4 and 5: `LEdate`, else `FTarvDate` (in 5 when FT is used),
else `OSsamDate`. In hierarchy 7: `LEdate`, else `OSsamDate`. In
hierarchies 8, 9 and 12: `LEdate`. In hierarchy 11: `LEdate`, else
`FTarvDate`. Area, rectangle and métier: the SA value when filled, else
the FO value (hierarchies 1, 2, 3, 10 and 13) or the LE value (all
others). TE (temporal event) and LO (location) give no domain.

In hierarchies 7 and 9, LE is not a sampling unit but describes the
sampled landing. In hierarchy 7 it links to SS (`LE$SSid`). In hierarchy
9 it links to the sample (`LE$SAid`, the lowest-level SA or its
top-level SA), else to SS. More than one LE per SS is logged and the
first is used. Without LE, area and métier come from SA only, and in
hierarchy 9 there is no date: quarter and month are NA and logged, and
the year comes from DE. `areaLookup` recodes areas (for example
divisions to sub-areas).

**Recorded zeros.** An SA with a total or sampled weight of 0 records
that the species was looked for and not found.
[`generateZerosUsingSL()`](https://ices-tools-dev.github.io/RDBEScore/reference/generateZerosUsingSL.md)
writes such rows: since RDBEScore 0.4.0 with a sampled weight of 0 and
no total weight, before that with a total weight of 0. Both are read as
zeros. The rows of
[`generateNAsUsingSL()`](https://ices-tools-dev.github.io/RDBEScore/reference/generateNAsUsingSL.md)
have no weights and are not zeros. A zero is flagged `include = FALSE`
with `excludeReason = "recorded zero (weight 0)"` and logged as
information: its haul (or landing event) counts as sampled with zero
catch.

**Exclusions.** Samples not sampled (`SAsamp == "N"`, also inherited
from a parent SA), lower hierarchy D, samples without the weights needed
for raising, and samples without fish records (no FM for lower hierarchy
A or B, no BV for C) are flagged `include = FALSE`. They add nothing to
the estimate. A haul whose samples of the species are all excluded is
treated as not sampled (non-response) by
[`getStageWeights()`](https://ices-tools-dev.github.io/RDBEScore/reference/getStageWeights.md).

All upper hierarchies (1 to 13) are implemented. The object must hold
one hierarchy. Clustering (`XXclustering` other than `"N"`) is logged.
It does not affect the point estimates.

## Development review

- AI-assisted: Yes

- Review: pending

- Notes/scope:

## See also

[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md),
[`expandWithinSample()`](https://ices-tools-dev.github.io/RDBEScore/reference/expandWithinSample.md)
