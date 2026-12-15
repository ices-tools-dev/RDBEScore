# Generate probabilities missing from RDBES Data

Wrapper to generate probabilities. The wrapper calls
runChecksOnSelectionAndProbs which main tests need to be passed before
probabilities can be calculated. The it calls generateProbs for each
sample in each sampling level of the hierarchy.

## Usage

``` r
applyGenerateProbs(
  x,
  probType,
  overwrite,
  runInitialProbChecks = TRUE,
  verbose = FALSE,
  strict = TRUE
)
```

## Arguments

- x:

  - RDBES data object

- probType:

  - string. Can be set to "selection" (only selection probabilities are
    calculated), "inclusion" (only inclusion probabilities are
    calculated) or "both" (both types of probabilities are calculated)

- overwrite:

  - if TRUE will overwrite probabilities already existing for SRSWR and
    SRSWOR

- runInitialProbChecks:

  - if TRUE runs runChecksOnSelectionAndProbs

- verbose:

  (Optional) Set to TRUE if you want informative text printed out, or
  FALSE if you don't. The default is FALSE.

- strict:

  (Optional) This function validates its input data - should the
  validation be strict? The default is TRUE.

## Value

a list of all the RDBES data tables with probabilites calculated

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope: examples only

## See also

[`runChecksOnSelectionAndProbs`](https://ices-tools-dev.github.io/RDBEScore/reference/runChecksOnSelectionAndProbs.md)
[`generateProbs`](https://ices-tools-dev.github.io/RDBEScore/reference/generateProbs.md)

## Examples

``` r
H1DataObj <- Pckg_survey_apistrat_H1
# Suppress the per-record progress messages
invisible(capture.output(
  H1DataObjWithProbs <- applyGenerateProbs(H1DataObj, probType = "inclusion")
))
head(H1DataObjWithProbs$VS[, c("VSstratumName", "VSincProb")])
#>    VSstratumName  VSincProb
#>           <char>      <num>
#> 1:             E 0.02261932
#> 2:             E 0.02261932
#> 3:             E 0.02261932
#> 4:             E 0.02261932
#> 5:             M 0.06622517
#> 6:             H 0.04911591
```
