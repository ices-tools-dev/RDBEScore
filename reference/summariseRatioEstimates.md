# Summarise raised ratio estimates per domain and class

Last step of the ratio estimation workflow (see
[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md)).
Sums the raised quantities from
[`raiseToDE()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToDE.md)
or
[`raiseToTotals()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToTotals.md)
over strata, applies an optional plus group and derives the means. Mean
weight and mean length are ratios of raised totals, never averages of
sample means.

## Usage

``` r
summariseRatioEstimates(raised, plusGroup = NULL)
```

## Arguments

- raised:

  Output of
  [`raiseToDE()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToDE.md)
  or
  [`raiseToTotals()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToTotals.md).

- plusGroup:

  Optional age. Ages greater than or equal to it are combined. Only for
  `target = "Age"`.

## Value

A `data.table` with one row per domain and class: the domain variables,
`age` or `lengthClass_mm` (lower bound of the class), `N` (numbers),
`meanWeight_g` (live), `meanLength_mm`, `totalWeight_kg` (`N` times
`meanWeight_g`) and `nFish` (fish measured or aged).

## Details

The values that belong to a whole domain (estimated live weight, SOP,
sample counts) are in
[`summariseRatioDomains()`](https://ices-tools-dev.github.io/RDBEScore/reference/summariseRatioDomains.md).

## Development review

- AI-assisted: Yes

- Review: pending

- Notes/scope:

## See also

[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md),
[`summariseRatioDomains()`](https://ices-tools-dev.github.io/RDBEScore/reference/summariseRatioDomains.md)
