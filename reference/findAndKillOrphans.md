# Find and kill orphans in an RDBESDataObject

This function finds and removed any orphan records in an
RDBESDataObject. Normally data that has been downloaded from the RDBES
will not contain orphan records - however if the data is subsequently
filtered it is possible to introduce orphan records. The direction of
the cleanup is effectively downstream. The function does not remove
parent rows because a child disappeared.

## Usage

``` r
findAndKillOrphans(objectToCheck, verbose = FALSE, strict = TRUE)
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

an RDBESDataObject with any orphan records removed

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope: examples only

## Examples

``` r
H1DataObj <- H1Example
# Filtering a design leaves unlinked records downstream
H1DataObjFiltered <- filterRDBESDataObject(
  H1DataObj, "DEstratumName", "Pckg_SDAResources_agstrat_H1",
  killOrphans = FALSE
)
H1DataObjNoOrphans <- findAndKillOrphans(H1DataObjFiltered)
c(before = nrow(H1DataObjFiltered$SA), after = nrow(H1DataObjNoOrphans$SA))
#> before  after 
#>   1916    300 
```
