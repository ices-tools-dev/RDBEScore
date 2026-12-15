# Filter an RDBESDataObject

The returned object will include all rows which either: a) do not
included any of the field names in `fieldsToFilter`, or b) do include
the field names and have one of the allowed values in `valuesToFilter`.
If you want to filter for a id field like `DEid`, `FTid` etc, the
filtering works only on the table where the id field is its key. For
example, if you try to filter on `FOid` it does not look `FOid` in other
tables like `FT`, although the field `FOid` exists in `FT` table.

## Usage

``` r
filterRDBESDataObject(
  RDBESDataObjectToFilter,
  fieldsToFilter,
  valuesToFilter,
  killOrphans = TRUE,
  verbose = FALSE,
  strict = TRUE
)
```

## Arguments

- RDBESDataObjectToFilter:

  The `RDBESDataObject` to filter

- fieldsToFilter:

  A vector of the field names you wish to check

- valuesToFilter:

  A vector of the field values you wish to filter for

- killOrphans:

  Controls if orphan rows are removed. Default is `TRUE`.

- verbose:

  (Optional) Set to TRUE if you want informative text printed out, or
  FALSE if you don't. The default is FALSE.

- strict:

  (Optional) This function validates its input data - should the
  validation be strict? The default is TRUE.

## Value

the filtered input object of the same class as `RDBESDataObjectToFilter`

## Details

Orphaned rows are removed by default. Set `killOrphans = FALSE` to
retain them. Cleanup proceeds downstream and does not remove parent rows
when a child is filtered out. Broken vessel and species-list links
require the separate functions
[`removeBrokenVesselLinks()`](https://ices-tools-dev.github.io/RDBEScore/reference/removeBrokenVesselLinks.md)
and
[`removeBrokenSpeciesListLinks()`](https://ices-tools-dev.github.io/RDBEScore/reference/removeBrokenSpeciesListLinks.md).
Filtering VD or SL does not automatically remove sampling rows whose
vessel or species-list links no longer match. Filtering sampling tables
does not automatically trim unused VD or SL rows.

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope:

## Examples

``` r
H1DataObj <- H1Example
# Select one named design together with its linked sampling records
H1DataObjFiltered <- filterRDBESDataObject(
  H1DataObj, fieldsToFilter = "DEstratumName",
  valuesToFilter = "Pckg_SDAResources_agstrat_H1"
)
summary(H1DataObjFiltered)
#> $hierarchy
#> [1] 1
#> 
#> $data
#> $data$DE
#> $data$DE$design
#>   year
#> 1 1965
#> 
#> $data$DE$rows
#> [1] 1
#> 
#> 
#> $data$SD
#> $data$SD$design
#> data frame with 0 columns and 0 rows
#> 
#> $data$SD$rows
#> [1] 1
#> 
#> 
#> $data$VS
#> $data$VS$design
#>   numTotal numSamp selectMeth
#> 1     1054     103     SRSWOR
#> 2      220      21     SRSWOR
#> 3     1382     135     SRSWOR
#> 4      422      41     SRSWOR
#> 
#> $data$VS$rows
#> [1] 300
#> 
#> 
#> $data$FT
#> $data$FT$design
#>   numTotal numSamp selectMeth
#> 1        1       1     CENSUS
#> 
#> $data$FT$rows
#> [1] 300
#> 
#> 
#> $data$FO
#> $data$FO$design
#>   numTotal numSamp selectMeth
#> 1        1       1     CENSUS
#> 
#> $data$FO$rows
#> [1] 300
#> 
#> 
#> $data$SS
#> $data$SS$design
#>   numTotal numSamp selectMeth
#> 1        1       1     CENSUS
#> 
#> $data$SS$rows
#> [1] 300
#> 
#> 
#> $data$SA
#> $data$SA$design
#>   numTotal numSamp selectMeth
#> 1        1       1     CENSUS
#> 
#> $data$SA$rows
#> [1] 300
#> 
#> 
#> $data$FM
#> $data$FM$design
#> data frame with 0 columns and 0 rows
#> 
#> $data$FM$rows
#> [1] 0
#> 
#> 
#> $data$BV
#> $data$BV$design
#> [1] numTotal   numSamp    selectMeth
#> <0 rows> (or 0-length row.names)
#> 
#> $data$BV$rows
#> [1] 0
#> 
#> 
#> $data$VD
#> $data$VD$design
#>   year
#> 1 1965
#> 
#> $data$VD$rows
#> [1] 311
#> 
#> 
#> $data$SL
#> $data$SL$design
#>   year
#> 1 1965
#> 
#> $data$SL$rows
#> [1] 6
#> 
#> 
#> $data$IS
#> $data$IS$design
#> data frame with 0 columns and 0 rows
#> 
#> $data$IS$rows
#> [1] 25
#> 
#> 
#> 
```
