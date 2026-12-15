# Remove SS rows with broken species-list links

A species-list link matches the list name, catch fraction, design year
and sampling country against the SL table.

## Usage

``` r
removeBrokenSpeciesListLinks(objectToCheck, verbose = FALSE, strict = TRUE)
```

## Arguments

- objectToCheck:

  an RDBESDataObject.

- verbose:

  (Optional) If set to TRUE more detailed text will be printed out by
  the function. Default is FALSE.

- strict:

  (Optional) This function validates its input data - should the
  validation be strict? The default is TRUE.

## Value

an RDBESDataObject with SS rows without a matching SL record removed.

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope:

## Examples

``` r
H1DataObj <- H1Example
# Retain one species list, leaving selections linked to other lists
H1DataObjFiltered <- filterRDBESDataObject(
  H1DataObj, "SLspeclistName", "ZW_1965_SpeciesList2"
)
H1DataObjCleaned <- removeBrokenSpeciesListLinks(H1DataObjFiltered)
c(before = nrow(H1DataObjFiltered$SS), after = nrow(H1DataObjCleaned$SS))
#> before  after 
#>   1916      0 
```
