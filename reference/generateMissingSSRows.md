# Generate any missing SS rows. When FOcatchReg=="All" it is expected that SScatchFraction is either "Catch" OR "Lan"+"Dis". In the latter case, if one is missing the other is to be assumed 0. This function generates SS rows for any missing catch fractions.

Generate any missing SS rows. When FOcatchReg=="All" it is expected that
SScatchFraction is either "Catch" OR "Lan"+"Dis". In the latter case, if
one is missing the other is to be assumed 0. This function generates SS
rows for any missing catch fractions.

## Usage

``` r
generateMissingSSRows(
  RDBESDataObject,
  speciesListName,
  verbose = FALSE,
  strict = TRUE
)
```

## Arguments

- RDBESDataObject:

  A valid RDBESDataObject

- speciesListName:

  The name of the Species List you want to use for any SS rows that are
  created.

- verbose:

  (Optional) Set to TRUE if you want informative text printed out, or
  FALSE if you don't. The default is FALSE.

- strict:

  (Optional) This function validates its input data - should the
  validation be strict? The default is TRUE.

## Value

A data table of SS data with any missing rows added

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope: examples only

## Examples

``` r
H1DataObj <- data.table::copy(Pckg_survey_apistrat_H1)
# Simulate operations reporting all catch with only landing selections present
H1DataObj$FO$FOcatReg <- "All"
SSWithMissingRows <- generateMissingSSRows(H1DataObj, H1DataObj$SL$SLspeclistName[1])
head(SSWithMissingRows[, c("SSid", "FOid", "SScatchFra")])
#> Key: <SSid>
#>      SSid   FOid SScatchFra
#>     <int>  <int>     <char>
#> 1: 452616 268343        Lan
#> 2: 452617 268344        Lan
#> 3: 452618 268345        Lan
#> 4: 452619 268346        Lan
#> 5: 452620 268347        Lan
#> 6: 452621 268348        Lan
```
