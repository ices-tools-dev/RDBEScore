# Remove rows which are not pointing to a valid VesselDetails (VD) records i.e. those rows which have a value of VDid that does not exist in the VD table.

Remove rows which are not pointing to a valid VesselDetails (VD) records
i.e. those rows which have a value of VDid that does not exist in the VD
table.

## Usage

``` r
removeBrokenVesselLinks(objectToCheck, verbose = FALSE, strict = TRUE)
```

## Arguments

- objectToCheck:

  an RDBESDataObject.

- verbose:

  (Optional) If set to TRUE more detailed text will be printed out by
  the function. Default is TRUE.

- strict:

  (Optional) This function validates its input data - should the
  validation be strict? The default is TRUE.

## Value

an RDBESDataObject with any records with an invalid VDid removed

## Development review

- AI-assisted: Yes

- Human review: rix133

- Notes/scope:

## Examples

``` r
H1DataObj <- Pckg_survey_apistrat_H1
# Retain a vessel-length category, leaving sampling records for other vessels
H1DataObjFiltered <- filterRDBESDataObject(H1DataObj, "VDlenCat", "VL1012")
H1DataObjCleaned <- removeBrokenVesselLinks(H1DataObjFiltered, verbose = FALSE)
c(before = nrow(H1DataObjFiltered$VS), after = nrow(H1DataObjCleaned$VS))
#> before  after 
#>    200     49 
```
