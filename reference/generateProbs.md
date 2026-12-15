# Generate vector of selection or inclusion probabilities

Generate vector of selection or inclusion probabilities

## Usage

``` r
generateProbs(x, probType, verbose = FALSE)
```

## Arguments

- x:

  RDBES data object

- probType:

  "selection" or "inclusion" for selection and inclusion probabilities
  respectively

- verbose:

  (Optional) Set to TRUE if you want informative text printed out, or
  FALSE if you don't. The default is FALSE.

## Value

A data.table with the requested probability column updated.

## Details

When the selection method is SRSWR selection probabilities are
calculated as \\1 / N\\ and inclusion probabilities as \\1 - (1 - 1 /
N)^n\\. When the selection method is SRSWOR selection probabilities are
not currently implemented. Inclusion probabilities are calculated as
\\n/N\\. When the selection method is CENSUS both types of probabilities
are set to 1. Probabilities for selection methods UPSWR and UPSWOR are
not calculated (they need to be supplied by the user). The same happens
with regards to non-probabilistic methods

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope:

## Examples

``` r
H1DataObj <- Pckg_SDAResources_agstrat_H1
# Inclusion probabilities for stratified sampling without replacement
VSWithProbs <- generateProbs(data.table::copy(H1DataObj$VS), "inclusion")
#> [1] "SRSWOR"
head(VSWithProbs$VSincProb)
#> [1] 0.09772296 0.09772296 0.09772296 0.09772296 0.09772296 0.09772296

# Selection probabilities for sampling with replacement
units <- data.table::data.table(VSselectMeth = "SRSWR",
                                VSnumSamp = 2, VSnumTotal = 10,
                                VSselProb = NA_real_)
generateProbs(units, "selection")$VSselProb
#> [1] "SRSWR"
#> [1] 0.1
```
