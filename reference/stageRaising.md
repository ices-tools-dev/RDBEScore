# Raising method for one sampling stage

Says how the sampled units of one stage (for example hauls, FO) are
raised to their parent unit (for example the trip, FT). Used in
[`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md).

## Usage

``` r
stageRaising(
  method = c("none", "count", "aux", "ratio", "external", "prob"),
  total = NULL,
  value = NULL,
  strata = "design"
)
```

## Arguments

- method:

  One of `"none"`, `"count"`, `"aux"`, `"ratio"`, `"external"` or
  `"prob"`.

- total:

  Total \\T\\ per parent x stratum: a column name of the stage table, or
  an
  [`externalAux()`](https://ices-tools-dev.github.io/RDBEScore/reference/externalAux.md)
  object. Defaults depend on `method`.

- value:

  Value \\v\\ per sampled unit: a column name of the stage table, `1`, a
  function that takes the unit table and returns a numeric vector, or an
  [`externalAux()`](https://ices-tools-dev.github.io/RDBEScore/reference/externalAux.md)
  object. Defaults depend on `method`.

- strata:

  Column that defines the strata within each parent. `"design"`
  (default) uses the design stratum of the stage (`XXstratumName`).
  `NULL` means one group per parent.

## Value

An object of class `RDBESStageRaising`.

## Details

Almost every method gives each sampled unit the factor \\T_h / \sum\_{i
\in s_h} v_i\\, computed within parent x stratum \\h\\: a total \\T\\
divided by the sum of a value \\v\\ over the sampled units. The methods
are presets of that one formula:

|  |  |  |  |
|----|----|----|----|
| method | total | value | factor |
| `"none"` |  |  | 1 (units pooled) |
| `"count"` | `XXnumTotal` | 1 | N / n |
| `"aux"` | `XXauxVarTot` | `XXauxVarValue` | aux total / sum of aux |
| `"ratio"` | any column | any column or function | total / sum of value |
| `"external"` | user table or column | user table or column | total / sum of value |
| `"prob"` |  | `XXincProb` | 1 / inclusion probability |

`XX` is the stage prefix, filled in by
[`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md).
The selection method (`XXselectMeth`) is never used to compute a factor.

## Development review

- AI-assisted: Yes

- Review: pending

- Notes/scope:

## See also

[`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md),
[`deRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/deRaising.md),
[`externalAux()`](https://ices-tools-dev.github.io/RDBEScore/reference/externalAux.md)

## Examples

``` r
stageRaising("count")
#> $method
#> [1] "count"
#> 
#> $total
#> NULL
#> 
#> $value
#> NULL
#> 
#> $strata
#> [1] "design"
#> 
#> attr(,"class")
#> [1] "RDBESStageRaising"
stageRaising("ratio", total = "FTauxVarTot", value = "FTauxVarValue")
#> $method
#> [1] "ratio"
#> 
#> $total
#> [1] "FTauxVarTot"
#> 
#> $value
#> [1] "FTauxVarValue"
#> 
#> $strata
#> [1] "design"
#> 
#> attr(,"class")
#> [1] "RDBESStageRaising"
```
