# Get the log of a ratio estimation step

Every step of
[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md)
attaches a log of its assumptions, exclusions, warnings and information
to its output. This returns it.

## Usage

``` r
getRatioLog(x)
```

## Arguments

- x:

  The output of
  [`getSampleUnits()`](https://ices-tools-dev.github.io/RDBEScore/reference/getSampleUnits.md),
  [`expandWithinSample()`](https://ices-tools-dev.github.io/RDBEScore/reference/expandWithinSample.md),
  [`getStageWeights()`](https://ices-tools-dev.github.io/RDBEScore/reference/getStageWeights.md),
  [`raiseToDE()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToDE.md)
  or
  [`raiseToTotals()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToTotals.md).

## Value

A `data.table` with columns `step`, `level` (`"info"`, `"assumption"`,
`"exclusion"` or `"warning"`), `message` and `n` (number of records
concerned). Empty if `x` has no log.

## Development review

- AI-assisted: Yes

- Review: pending

- Notes/scope:

## See also

[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md),
whose result holds all logs in `$log`.

## Examples

``` r
if (FALSE) { # \dontrun{
su <- getSampleUnits(myH1Object, species = 127143)
getRatioLog(su)
} # }
```
