# Run basic checks on selection methods and probabilities

This function runs some basic checks on selection methods and and
probabilities of the different sampling tables of a hierarchy. It should
be run ahead of generateProbs to secure its correct execution and for
that reason it is included in the wrapper applyGenerateProbs.

## Usage

``` r
runChecksOnSelectionAndProbs(x, verbose = FALSE, strict = TRUE)
```

## Arguments

- x:

  - RDBES raw object

- verbose:

  - If TRUE prints the issue behind the stop

- strict:

  (Optional) This function validates its input data - should the
  validation be strict? The default is TRUE.

## Value

nothing

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope: examples only

## See also

[`applyGenerateProbs`](https://ices-tools-dev.github.io/RDBEScore/reference/applyGenerateProbs.md)
[`generateProbs`](https://ices-tools-dev.github.io/RDBEScore/reference/generateProbs.md)

## Examples

``` r
H1DataObj <- Pckg_survey_apistrat_H1
# Suppress per-record progress messages. Invalid designs still stop.
invisible(capture.output(runChecksOnSelectionAndProbs(H1DataObj)))
```
