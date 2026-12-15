# Estimate totals and means, and try to generate samples variances for all strata in an RDBESEstObject

Estimate totals and means, and try to generate samples variances for all
strata in an RDBESEstObject

## Usage

``` r
doEstimationForAllStrata(RDBESEstObjectForEstim, targetValue, verbose = FALSE)
```

## Arguments

- RDBESEstObjectForEstim:

  The RDBESEstObject to generate estimates for

- targetValue:

  The field to estimate for, for example "SAsampWtLive"

- verbose:

  (Optional) If set to TRUE more detailed text will be printed out by
  the function. Default is FALSE

## Value

A data frame containing estimates for all strata

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope: examples only

## Examples

``` r
H1DataObj <- Pckg_survey_apistrat_H1
H1EstObj <- createRDBESEstObject(H1DataObj, 1, stopTable = "SA")
estimates <- doEstimationForAllStrata(H1EstObj, targetValue = "SAsampWtMes")
# Show estimates at the vessel-selection level
estimates[estimates$recType == "VS",
          c("recType", "stratumName", "est.total", "var.total")]
#>     recType stratumName est.total  var.total
#> 801      VS           E 1842584.4 5268050347
#> 802      VS           H 1344472.6 8875515475
#> 803      VS           M  628522.4 1663969097
```
