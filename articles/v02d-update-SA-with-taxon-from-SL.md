# 02d Update SA with taxon from SL

## Introduction

The aim of this document is to show how to rename the species code from
the Sample (SA) table based on the Species list (SL) table using the
function
[`updateSAwithTaxonFromSL()`](https://ices-tools-dev.github.io/RDBEScore/reference/updateSAwithTaxonFromSL.md)
in the `RDBEScore` package.

## Load the package

``` r

library(RDBEScore)
```

## Prerequisit

In the first step you need to load some example data. Good practice is
to check that the RDBESDataObjects are valid.

**Sampling-data restriction in this example:** each filtering sequence
below explicitly removes sampling rows without matching VD records and
SS rows without matching SL records, then removes downstream orphans.
This preserves the former
[`filterAndTidyRDBESDataObject()`](https://ices-tools-dev.github.io/RDBEScore/reference/filterAndTidyRDBESDataObject.md)
behavior. These steps can exclude sampling observations and are
additional to ordinary filtering. They do not trim unused VD/SL rows
based on CS data, which is separate work planned in [issue
\#287](https://github.com/ices-tools-dev/RDBEScore/issues/287). See
[Manipulating
RDBESDataObjects](https://ices-tools-dev.github.io/RDBEScore/articles/v01b-manipulating-rdbesdataobjects.md)
for details.

``` r

# load an example dataset

# H1 directory
dirH1 <- "../tests/testthat/h1_v_20250211/"

myObject <- createRDBESDataObject(input = dirH1)
myObject <- filterRDBESDataObject(myObject,
                        fieldsToFilter =c("DEsampScheme"),
                        valuesToFilter = c("National Routine"), killOrphans = FALSE)
myObject <- removeBrokenVesselLinks(myObject)
myObject <- removeBrokenSpeciesListLinks(myObject)
myObject <- findAndKillOrphans(myObject)

myObject <- filterRDBESDataObject(myObject,
                        fieldsToFilter =c("DEsampScheme"),
                        valuesToFilter = c("National Routine"), killOrphans = FALSE)
myObject <- removeBrokenVesselLinks(myObject)
myObject <- removeBrokenSpeciesListLinks(myObject)
myObject <- findAndKillOrphans(myObject)
# restrict to 1 haul
myObject <- filterRDBESDataObject(myObject, fieldsToFilter="FOid",
                                valuesToFilter=myObject$FO$FOid[1], killOrphans = FALSE)
myObject <- removeBrokenVesselLinks(myObject)
myObject <- removeBrokenSpeciesListLinks(myObject)
myObject <- findAndKillOrphans(myObject)

numOfRows <- 5
myObject[["SA"]] <- head(myObject[["SA"]],numOfRows)
myObject <- findAndKillOrphans(myObject)

# Change SA species codes to Sprat(126425) 
numOfRows <- nrow(myObject[["SA"]])
myObject[["SA"]]$SAspeCode[1:numOfRows] <- rep("126425", numOfRows)

# Just keep the first row of the SL data
myObject[["SL"]] <- head( myObject[["SL"]][myObject[["SL"]]$SLspeclistName=="ZW_1965_SpeciesList1" &
                 myObject[["SL"]]$SLcatchFrac=="Lan",],1)

# Just keep the first row of the IS data that matches the remaining SLid
mySLid = myObject[["SL"]]$SLid
myObject[["IS"]] <- head(myObject[["IS"]][myObject[["IS"]]$SLid == mySLid,],1)

# Change IS species codes to Clupeidae(125464) 
myObject[["IS"]][,"ISsppCode"] <- as.integer(125464)
myObject[["IS"]][,"IScommTaxon"] <- as.integer(125464)

# check it is a valid RDBESobject
validateRDBESDataObject(myObject, checkDataTypes = TRUE)
```

## A closer look into the example data and its characteristics

The example is from data in hierarchy 1. It contains a single trip with
a single haul. For simplicity, we restrict our analysis to the tables
SL, IS, SS and SA which are the ones handled by the functions which
behaviour we want to demonstrate.

Examining a print of the Species List table (SL) and part where
SLspeclistName is *ZW_1965_SpeciesList* we can conclude that what was
targeted for the sampling was only landings of *Clupeidae* (aphiaId
125464).

``` r

myObject$SL[SLspeclistName=='ZW_1965_SpeciesList1'&SLcatchFrac=='Lan',]
#> Key: <SLid>
#>     SLid SLrecType  SLcou SLinst       SLspeclistName SLyear SLcatchFrac
#>    <int>    <char> <char> <char>               <char>  <int>      <char>
#> 1: 47870        SL     ZW   1051 ZW_1965_SpeciesList1   1965         Lan
```

Here is the single IS row that is part of this species list.

``` r

myObject[["IS"]]
#> Key: <ISid>
#>     ISid  SLid ISrecType IScommTaxon ISsppCode
#>    <int> <int>    <char>       <int>     <int>
#> 1:  1001 47870        IS      125464    125464
```

The Species Selection Table where species list is *ZW_1965_SpeciesList1*
and catch category *Lan*

``` r

myObject$SS[SSspecListName=='ZW_1965_SpeciesList1' & SScatchFra=='Lan',c(1,3,6,8,15,18)]
#> Key: <SSid>
#>      SSid  FOid  SLid SSrecType SScatchFra       SSspecListName
#>     <int> <int> <int>    <char>     <char>               <char>
#> 1: 225062 68983 47870        SS        Lan ZW_1965_SpeciesList1
```

The part of the SA table which corresponds to SS table is

``` r

myObject$SA[,c(1,2,9,14,48,49)]
#> Key: <SAid>
#>      SAid   SSid SAspeCode SAcatchCat SAnoSampReason SAnonRespCol
#>     <num>  <int>    <char>     <char>         <char>       <char>
#> 1: 548860 225062    126425        Lan
```

What was looked for is 125464 - `Clupeidae`.

In the sample we recorded 126425 - `Clupea harengus` which is part of
the `Clupeidae` family. In this point it will be helpful to use
`renameSA` function.

## Rename species code in SA table using SL table.

We looked for fish from the `Clupeidae` family in the sample but in the
end had a more precise taxonomy than we expected: we identified the
sampled fish to the species level which is a more precise taxonomic rank
than family. To solve this inconsistency you can use function
`renameSA`.

``` r

myObjectnew<-updateSAwithTaxonFromSL(RDBESDataObject=myObject,
                            validate=TRUE,
                            verbose=TRUE,
                            strict=TRUE)
#> [1] "Note that TE is NULL but this is allowed in an RDBESDataObject"
#> [2] "Note that LO is NULL but this is allowed in an RDBESDataObject"
#> [3] "Note that OS is NULL but this is allowed in an RDBESDataObject"
#> [4] "Note that LE is NULL but this is allowed in an RDBESDataObject"
#> [1] "Number of rows changed: 1"
```

The function compares the taxonomic rank of the aphia id declared in
table SA and SL. If the aphia id in the table SA is more precise than
the aphia id table SL *and* the aphia ids are from the same family then
the aphia id in the table SA is renamed to the aphia id from SL table.
If the aphia Ids are from different families then the function leaves
the primary value. If the opposite situation takes place, i.e., the
aphia id in table SA is less precise than the one in the SL table, the
function leaves the primary value too.

In the SA results we can see that 126425 - `Clupea harengus` has been
changed to 125464 - `Clupeidae`.

``` r

myObjectnew$SA[,c(1,2,9,14,48,49)]
#> Key: <SAid>
#>      SAid   SSid SAspeCode SAcatchCat SAnoSampReason SAnonRespCol
#>     <num>  <int>    <char>     <char>         <char>       <char>
#> 1: 548860 225062    125464        Lan
```

A similar behaviour of this function could be expected if the taxon
declared in the SL table would be *Teleostei* or *Clupeiformes* instead
of *Clupeidae*.

See also other package vignettes:

- [v01a data
  import](https://ices-tools-dev.github.io/RDBEScore/articles/v01a-data-import.md)
- [v01b manipulating
  rdbesdataobjects](https://ices-tools-dev.github.io/RDBEScore/articles/v01b-manipulating-rdbesdataobjects.md)
- [v02a generating
  probabilities](https://ices-tools-dev.github.io/RDBEScore/articles/v02a-generating-probabilities.md)
- [v02b Generating zeros for species not
  observed](https://ices-tools-dev.github.io/RDBEScore/articles/v02b-Generating-zeros-for-species-not-observed.md)
- [v02c Generating NAs for species not targeted by
  sampling](https://ices-tools-dev.github.io/RDBEScore/articles/v02c-Generating-NAs-for-species-not-targeted-by-sampling.md)
- [v02d update SA with taxon from
  SL](https://ices-tools-dev.github.io/RDBEScore/articles/v02d-update-SA-with-taxon-from-SL.md)
- [v03a Estimating population parameters unbiased
  estimator](https://ices-tools-dev.github.io/RDBEScore/articles/v03a-Estimating-population-parameters-unbiased-estimator.md)
- [v03b Estimating population parameters ratio
  estimator](https://ices-tools-dev.github.io/RDBEScore/articles/v03b-Estimating-population-parameters-ratio-estimator.md)
- [v04 Create IC format from estimation
  results](https://ices-tools-dev.github.io/RDBEScore/articles/v04-Create-IC-format-from-estimation-results.md)

*Last review: 15/10/2026*

\#END
