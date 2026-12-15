# Raising factors of the sampled units of one stage

The engine behind stage-wise raising (see
[`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md)).
Works on a plain table with one row per unit, so it can be used and
tested without RDBES data. For every group (parent x stratum, given by
`by`) it computes \\factor = T / \sum\_{i \in s} v_i\\, where \\T\\ is
the total of the group and the sum runs over its sampled units. With
`method = "prob"` the factor is \\1 / v_i\\, with `method = "none"` it
is 1.

## Usage

``` r
computeStageFactors(
  units,
  id,
  by = NULL,
  total = NULL,
  value = NULL,
  method = c("ratio", "prob", "none"),
  sampled = NULL,
  numSamp = NULL,
  step = "computeStageFactors",
  verbose = FALSE
)
```

## Arguments

- units:

  A `data.frame` with one row per unit.

- id:

  Name of the unit id column.

- by:

  Names of the grouping columns (parent id and stratum). `NULL` means
  one group.

- total:

  Name of the column with the group total \\T\\. Needed unless `method`
  is `"none"` or `"prob"`.

- value:

  Name of the column with the value \\v\\, or `NULL` for 1 (counting
  units). For `method = "prob"`, the inclusion probability.

- method:

  `"ratio"` (default, covers count, aux and external), `"prob"` or
  `"none"`.

- sampled:

  Optional name of a logical column: `TRUE` for units that were sampled.
  Default: all units are sampled.

- numSamp:

  Optional name of a column with the reported number of sampled units of
  the group, compared with the observed number.

- step:

  Label used in the log. Default `"computeStageFactors"`.

- verbose:

  Logical. Print log entries as messages. Default `FALSE`.

## Value

A `data.table` with one row per sampled unit: `id`, the `by` columns,
`n` (sampled units in the group), `total`, `sumValue` and `fStage`. The
log is attached as attribute `"ratioLog"`.

## Details

Checks, each of which stops the run with the groups concerned:

- the total is missing, or differs between units of the same group (the
  chosen strata do not match how the totals were reported),

- a value of a sampled unit is missing,

- a group has a positive total but no sampled unit, or a sum of values
  of 0,

- an inclusion probability outside (0, 1\].

Logged: groups whose number of sampled units differs from `numSamp`, and
groups whose total is smaller than the sum of the values.

## Development review

- AI-assisted: Yes

- Review: pending

- Notes/scope:

## See also

[`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md),
[`getRatioLog()`](https://ices-tools-dev.github.io/RDBEScore/reference/getRatioLog.md)

## Examples

``` r
hauls <- data.frame(FOid = 1:5, FTid = c(1, 1, 1, 2, 2),
                    FOnumTotal = c(6, 6, 6, 4, 4))
computeStageFactors(hauls, id = "FOid", by = "FTid", total = "FOnumTotal")
#> Key: <FTid>
#>     FOid  FTid     n total sumValue fStage
#>    <int> <num> <int> <num>    <num>  <num>
#> 1:     1     1     3     6        3      2
#> 2:     2     1     3     6        3      2
#> 3:     3     1     3     6        3      2
#> 4:     4     2     2     4        2      2
#> 5:     5     2     2     4        2      2
```
