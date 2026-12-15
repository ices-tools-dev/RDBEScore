# Stage-wise raising scheme

Combines the raising method of every sampling stage and of the DE step
into one scheme for
[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md).
Every stage gives each sampled unit a factor. The factors are multiplied
along the path, so each lowest-level SA gets one weight `wStages`.
Estimates are \\\sum w y\\, optionally followed by the DE ratio.

## Usage

``` r
raisingScheme(
  ...,
  SA = sampleRaising("weight"),
  DE = deRaising("none"),
  totals = NULL,
  hierarchy = 1
)
```

## Arguments

- ...:

  Stage raising methods, named by stage (see Details), each made with
  [`stageRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/stageRaising.md).

- SA:

  The raising within the sample, made with
  [`sampleRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/sampleRaising.md).
  Default `sampleRaising("weight")`.

- DE:

  The raising to the DE stratum, made with
  [`deRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/deRaising.md).

- totals:

  Optional raising to totals you supply, made with
  [`totalsRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/totalsRaising.md).
  Applied after the DE step. Default `NULL` (none).

- hierarchy:

  The RDBES upper hierarchy, `1` (default) to `13`. It must match
  `DEhierarchy` in the data.

## Value

An object of class `RDBESRaisingScheme`: a list with `SA`, `stages` (one
resolved entry per stage, with the actual column names), `DE` and
`totals`.

## Details

Stages not given are `"none"` (pooled). The species selection (SS) is
always 1: a species list with more species gets no extra weight.

All hierarchies are implemented. The stages, from the top:

- hierarchy 1: VS, FT, FO

- hierarchy 2: FT, FO (trips sampled directly)

- hierarchy 3: TE (temporal event), VS, FT, FO

- hierarchy 4: OS (onshore event), FT, LE (landing event)

- hierarchy 5: OS, LE, and FT under LE as an optional stage: name it
  (`FT = stageRaising(...)`) when the SS records of the data link to FT.
  If the data use FT and the scheme does not name it, FT is `"none"`.

- hierarchy 6: OS, FT, FO (one fishing operation per trip, at trip
  level). LE is optional under FT and not a sampling unit.

- hierarchy 7: OS

- hierarchy 8: TE, VS, LE

- hierarchy 9: LO (location), TE

- hierarchy 10: VS, TE, FT, FO

- hierarchy 11: LO, TE, FT. LE lies between FT and SS but is not a
  sampling unit: it is not raised (factor 1) and naming it stops.

- hierarchy 12: LO, TE, LE

- hierarchy 13: FO (hauls sampled directly)

When the DE ratio or the totals ratio measures x on a stage (`at`),
every stage below it must be raised. Otherwise x covers whole units
while the numbers cover only their sampled part.

## Development review

- AI-assisted: Yes

- Review: pending

- Notes/scope:

## See also

[`stageRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/stageRaising.md),
[`deRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/deRaising.md),
[`externalAux()`](https://ices-tools-dev.github.io/RDBEScore/reference/externalAux.md)

## Examples

``` r
raisingScheme(FO = stageRaising("count"),
              FT = stageRaising("count"),
              DE = deRaising("ratio", value = "speciesLiveWeight"))
#> RDBES raising scheme (hierarchy 1)
#>   SA (within sample): weight
#>   SS: always 1
#>   VS: none
#>   FT: count | total: FTnumTotal | value: 1 | strata: FTstratumName
#>   FO: count | total: FOnumTotal | value: 1 | strata: FOstratumName
#>   DE: ratio | total: DEauxVarTot | value: speciesLiveWeight at SA | strata: DEstratumName
# Hierarchy 5: auction days counted, landings raised by landed weight
raisingScheme(OS = stageRaising("count"), LE = stageRaising("aux"),
              DE = deRaising("ratio"), hierarchy = 5)
#> RDBES raising scheme (hierarchy 5)
#>   SA (within sample): weight
#>   SS: always 1
#>   OS: count | total: OSnumTotal | value: 1 | strata: OSstratumName
#>   LE: aux | total: LEauxVarTot | value: LEauxVarValue | strata: LEstratumName
#>   DE: ratio | total: DEauxVarTot | value: speciesLiveWeight at SA | strata: DEstratumName
```
