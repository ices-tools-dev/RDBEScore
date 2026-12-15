# Filter and tidy an RDBESDataObject (deprecated)

This deprecated function filters an RDBESDataObject, removes rows with
broken vessel and species-list links, and optionally removes downstream
orphans. It is retained for compatibility and will be removed in a
future release.

## Usage

``` r
filterAndTidyRDBESDataObject(
  RDBESDataObjectToFilterAndTidy,
  fieldsToFilter,
  valuesToFilter,
  killOrphans = TRUE,
  verbose = FALSE,
  strict = TRUE
)
```

## Arguments

- RDBESDataObjectToFilterAndTidy:

  The RDBESDataObject to filter.

- fieldsToFilter:

  A vector of the field names you wish to check.

- valuesToFilter:

  A vector of the field values you wish to filter for.

- killOrphans:

  Controls the final downstream orphan cleanup. Default is TRUE. Broken
  vessel-link and species-list-link removal always run.

- verbose:

  (Optional) Set to TRUE if you want informative text printed out, or
  FALSE if you don't. The default is FALSE.

- strict:

  (Optional) This function validates its input data - should the
  validation be strict? The default is TRUE.

## Value

The filtered input object of the same class as
`RDBESDataObjectToFilterAndTidy`.

## Effect on sampling records

Available VD and SL records determine which sampling rows are retained:
vessel-link cleanup removes sampling rows with unmatched `VDid` values,
and species-list cleanup removes SS rows without a matching SL entry.
These operations delete sampling rows rather than recoding their values.
They still run when `killOrphans = FALSE`, which disables only the final
downstream orphan cleanup. This function does not trim unused VD and SL
rows based on retained sampling records. That reverse operation is
proposed in <https://github.com/ices-tools-dev/RDBEScore/issues/287>.

## Migration

Use
[`filterRDBESDataObject()`](https://ices-tools-dev.github.io/RDBEScore/reference/filterRDBESDataObject.md)
for filtering with downstream orphan removal. To reproduce the full
cleanup performed here, filter with `killOrphans = FALSE`, call
[`removeBrokenVesselLinks()`](https://ices-tools-dev.github.io/RDBEScore/reference/removeBrokenVesselLinks.md),
then
[`removeBrokenSpeciesListLinks()`](https://ices-tools-dev.github.io/RDBEScore/reference/removeBrokenSpeciesListLinks.md),
and finally
[`findAndKillOrphans()`](https://ices-tools-dev.github.io/RDBEScore/reference/findAndKillOrphans.md)
if orphan removal is wanted. This explicit sequence preserves the
distinction between orphan removal and cleanup of vessel and
species-list links.

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope:

## Examples

``` r
# Migration: filter, remove broken links, then remove downstream orphans
H1DataObj <- H1Example
H1DataObjFiltered <- filterRDBESDataObject(
  H1DataObj, fieldsToFilter = "DEstratumName",
  valuesToFilter = "Pckg_SDAResources_agstrat_H1", killOrphans = FALSE
)
H1DataObjFiltered <- removeBrokenVesselLinks(H1DataObjFiltered)
H1DataObjFiltered <- removeBrokenSpeciesListLinks(H1DataObjFiltered)
H1DataObjFiltered <- findAndKillOrphans(H1DataObjFiltered)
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
