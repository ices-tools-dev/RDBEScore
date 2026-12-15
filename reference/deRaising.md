# Raising to the DE stratum

Says how the weighted sample is raised to the whole DE stratum, the
sampling frame of the design. Given as `DE = ` in
[`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md).
`"none"` takes the weighted sum as the estimate, so every stage must be
raised to its population. `"ratio"` multiplies by \\T / \sum w x\\ per
DE stratum, where \\T\\ is `DEauxVarTot` (or an external total per DE
stratum) and \\x\\ the same quantity measured on the sampled units.

## Usage

``` r
deRaising(
  method = c("none", "ratio"),
  total = "DEauxVarTot",
  value = "speciesLiveWeight",
  at = "SA",
  strata = "DEstratumName"
)
```

## Arguments

- method:

  `"none"` or `"ratio"`.

- total:

  Total per DE stratum: a DE column (default `"DEauxVarTot"`) or an
  [`externalAux()`](https://ices-tools-dev.github.io/RDBEScore/reference/externalAux.md)
  object keyed by `DEstratumName` or `DEid`.

- value:

  The quantity x measured on the sampled units. With `at = "SA"`:

  - `"speciesLiveWeight"` (default): the live weight of the species in
    the catch fraction of each lowest-level SA, i.e. the sampled live
    weight times the factor of
    [`sampleRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/sampleRaising.md),

  - `"fishWeight"`: the summed live weight (kg) of the fish counted in
    the numbers at age or length, from
    [`expandWithinSample()`](https://ices-tools-dev.github.io/RDBEScore/reference/expandWithinSample.md).
    Fish without a weight get the mean weight of the weighed fish of
    their sample (logged),

  - `"fishCount"`: the number of fish counted, from
    [`expandWithinSample()`](https://ices-tools-dev.github.io/RDBEScore/reference/expandWithinSample.md),

  - an SA column or a function of the sample table.

  Otherwise a column name of the stage table given by `at`, a function
  of that table, or an
  [`externalAux()`](https://ices-tools-dev.github.io/RDBEScore/reference/externalAux.md)
  object.

- at:

  Stage on which `value` is measured: `"SA"` or a stage of the hierarchy
  (`"VS"`, `"FT"` or `"FO"` in hierarchy 1, `"FT"` or `"FO"` in
  hierarchy 2, `"OS"`, `"LE"` or `"FT"` in hierarchy 5).
  [`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md)
  checks it against the hierarchy. When it is not `"SA"`, sampled units
  without the species stay in the sum of x.

- strata:

  DE column that defines the DE strata. Default `"DEstratumName"`.

## Value

An object of class `RDBESDERaising`.

## Development review

- AI-assisted: Yes

- Review: pending

- Notes/scope:

## See also

[`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md)

## Examples

``` r
deRaising("ratio", value = "speciesLiveWeight", at = "SA")
#> $method
#> [1] "ratio"
#> 
#> $total
#> [1] "DEauxVarTot"
#> 
#> $value
#> [1] "speciesLiveWeight"
#> 
#> $at
#> [1] "SA"
#> 
#> $strata
#> [1] "DEstratumName"
#> 
#> attr(,"class")
#> [1] "RDBESDERaising"
```
