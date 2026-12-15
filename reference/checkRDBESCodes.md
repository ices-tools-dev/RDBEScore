# Check coded RDBES fields against the ICES code lists

Compares the values of the coded fields used in estimation (selection
methods, lower hierarchy, catch category, presentation, state of
processing, sampling unit, measurement type, accuracy, unit or scale and
yes/no fields) with the ICES code lists from
[`getRDBESCodeList()`](https://ices-tools-dev.github.io/RDBEScore/reference/getRDBESCodeList.md).
By default these are the lists packaged with RDBEScore, so no internet
connection is needed.

## Usage

``` r
checkRDBESCodes(
  RDBESDataObj,
  tables = NULL,
  fields = NULL,
  strict = TRUE,
  verbose = FALSE,
  refresh = FALSE
)
```

## Arguments

- RDBESDataObj:

  A valid `RDBESDataObject`.

- tables:

  Optional character vector of table names (e.g. `c("SA", "BV")`) to
  restrict the check to. Default `NULL` checks all.

- fields:

  Optional character vector of R field names to restrict the check to.
  Default `NULL` checks all supported fields.

- strict:

  Passed to
  [`validateRDBESDataObject()`](https://ices-tools-dev.github.io/RDBEScore/reference/validateRDBESDataObject.md).
  Default `TRUE`.

- verbose:

  Logical. If `TRUE` a message lists the invalid values.

- refresh:

  Logical. Passed to
  [`getRDBESCodeList()`](https://ices-tools-dev.github.io/RDBEScore/reference/getRDBESCodeList.md):
  if `TRUE` the code lists are downloaded from vocab.ices.dk instead of
  using the packaged snapshot. Default `FALSE`.

## Value

A `data.table` with one row per table, field and distinct value:
`table`, `field`, `codeType`, `value`, `n` (number of records), `valid`
(value is in the ICES code list), `deprecated`, and `source` and
`retrieved` of the code list used (see
[`getRDBESCodeList()`](https://ices-tools-dev.github.io/RDBEScore/reference/getRDBESCodeList.md)).

## Details

The ICES code lists can change between data upload and estimation. A
value that is not in the lists is reported, but the data are not changed
and
[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md)
only gives a warning.

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope:

## See also

[`getRDBESCodeList()`](https://ices-tools-dev.github.io/RDBEScore/reference/getRDBESCodeList.md)

## Examples

``` r
H1DataObj <- H1Example
codeCheck <- checkRDBESCodes(H1DataObj)
head(codeCheck)
#>     table            field                  codeType   value     n  valid
#>    <char>           <char>                    <char>  <char> <int> <lgcl>
#> 1:     BV           BVpres       ProductPresentation     CBF 14580   TRUE
#> 2:     BV     BVselectMeth           SelectionMethod   SRSWR 14580   TRUE
#> 3:     BV    BVstateOfProc         StateOfProcessing     BAF 14580   TRUE
#> 4:     BV BVstratification               YesNoFields       N 14580   TRUE
#> 5:     BV       BVtypeMeas BiologicalMeasurementType     Age 14580   TRUE
#> 6:     BV   BVvalUnitScale          ValueUnitOrScale Ageyear 14580   TRUE
#>    deprecated           source  retrieved
#>        <lgcl>           <char>     <Date>
#> 1:      FALSE package snapshot 2026-11-06
#> 2:      FALSE package snapshot 2026-11-06
#> 3:      FALSE package snapshot 2026-11-06
#> 4:      FALSE package snapshot 2026-11-06
#> 5:      FALSE package snapshot 2026-11-06
#> 6:      FALSE package snapshot 2026-11-06
# Values that are not in the packaged ICES code lists (none here)
codeCheck[valid == FALSE]
#> Empty data.table (0 rows and 9 cols): table,field,codeType,value,n,valid...
```
