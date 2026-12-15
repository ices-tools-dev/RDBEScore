# Raising to totals you supply

An optional last step, after the DE step: the estimate is raised to
totals from outside the sampling design, for example landings from CL,
effort from CE or national statistics. Given as `totals = ` in
[`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md).
Per totals stratum \\g\\ the factor is \$\$r_g = T_g / \sum\_{i \in g}
w_i r\_{DE,i} x_i\$\$ where \\w_i r\_{DE,i}\\ is the weight of unit
\\i\\ after the stages and the DE step, and \\x_i\\ the same quantity as
\\T_g\\ measured on it. The strata are chosen freely: any column the
samples carry.

## Usage

``` r
totalsRaising(total, strata = NULL, value = "speciesLiveWeight", at = "SA")
```

## Arguments

- total:

  An
  [`externalAux()`](https://ices-tools-dev.github.io/RDBEScore/reference/externalAux.md)
  table with one row per totals stratum. Its key columns (`by`) are the
  strata.

- strata:

  Columns that define the totals strata. Default: the key columns of
  `total`. Allowed: the domain variables (`"year"`, `"quarter"`,
  `"month"`, `"area"`, `"statRect"`, `"metier6"`, derived as in
  [`getSampleUnits()`](https://ices-tools-dev.github.io/RDBEScore/reference/getSampleUnits.md)),
  any SA column (for example `"SAcommCat"`, only with `at = "SA"`), or
  any column of a stage table or DE.

- value:

  The quantity x measured on the sampled units, as in
  [`deRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/deRaising.md):
  `"speciesLiveWeight"` (default), `"fishWeight"`, `"fishCount"`, or a
  column or function of the table given by `at`.

- at:

  `"SA"` or a stage of the hierarchy. With a stage, sampled units
  without the species stay in the sum of x (needed when x is effort).

## Value

An object of class `RDBESTotalsRaising`.

## Details

With the same x in the DE step and here, and every totals stratum inside
one DE stratum, the DE ratio cancels: the result equals raising to the
totals alone. It matters when a totals stratum spans several DE strata.

## Development review

- AI-assisted: Yes

- Review: pending

- Notes/scope:

## See also

[`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md),
[`deRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/deRaising.md)

## Examples

``` r
landings <- data.frame(quarter = 1:4, metier6 = "OTB_DEF_70-99_0_0",
                       kg = c(1200, 900, 1500, 1100))
totalsRaising(externalAux(landings, by = c("quarter", "metier6"),
                          col = "kg"))
#> $method
#> [1] "ratio"
#> 
#> $total
#> $data
#>    quarter           metier6    kg
#>      <int>            <char> <num>
#> 1:       1 OTB_DEF_70-99_0_0  1200
#> 2:       2 OTB_DEF_70-99_0_0   900
#> 3:       3 OTB_DEF_70-99_0_0  1500
#> 4:       4 OTB_DEF_70-99_0_0  1100
#> 
#> $by
#> [1] "quarter" "metier6"
#> 
#> $col
#> [1] "kg"
#> 
#> attr(,"class")
#> [1] "RDBESExternalAux"
#> 
#> $strata
#> [1] "quarter" "metier6"
#> 
#> $value
#> [1] "speciesLiveWeight"
#> 
#> $at
#> [1] "SA"
#> 
#> attr(,"class")
#> [1] "RDBESTotalsRaising"
```
