# Filter an RDBESEstObject

The returned object will include all rows which include the field names
and have one of the allowed values in `valuesToFilter`.

## Usage

``` r
filterRDBESEstObject(
  RDBESEstObjectToFilter,
  fieldsToFilter,
  valuesToFilter,
  verbose = FALSE
)
```

## Arguments

- RDBESEstObjectToFilter:

  The `RDBESEstObject` to filter

- fieldsToFilter:

  A vector of the field names you wish to check

- valuesToFilter:

  A vector of the field values you wish to filter for

- verbose:

  (Optional) Set to TRUE if you want informative text printed out, or
  FALSE if you don't. The default is FALSE.

## Value

the filtered input object of the same class as `RDBESEstObjectToFilter`

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope: examples only

## Examples

``` r
H1DataObj <- Pckg_survey_apistrat_H1
H1EstObj <- createRDBESEstObject(H1DataObj, 1, stopTable = "SA")
# Select the elementary-school stratum
H1EstObjFiltered <- filterRDBESEstObject(H1EstObj, "VSstratumName", "E")
#> Warning: The following fields were not found in the RDBESEstObject: VSstratumName
dim(H1EstObjFiltered)
#> [1] 200 250
```
