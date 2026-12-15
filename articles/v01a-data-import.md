# 01a Data import

## Introduction

The aim of this document is to outline the basic workflow of importing
data downloaded from the [ICES Regional Database & Estimation System
(RDBES)](https://rdbes.ices.dk/#/) or a `list` object containing data
frames (or data.tables) into `R` using the `RDBEScore` package.

The function **createRDBESDataObject** is intended to directly import
Commercial Landing (CL), Commercial Effort (CE) and Commercial Sampling
(CS) tables downloaded from [RDBES](https://rdbes.ices.dk/#/).

## Load the package

``` r

library(RDBEScore)
```

``` r

#the directory holding the data to import
dataDir <- "./yourDataDirectory/"

#for demonstration purposes we will use the example data included in the package
#for downloading actual data see the section below
dataDir <- paste0(system.file("extdata", package = "RDBEScore"), "/")
```

## Downloading data from the RDBES

The data can be downloaded from the [RDBES web
site](https://rdbes.ices.dk/#/), or from R with the
[icesRDBES](https://ices-tools-prod.r-universe.dev/icesRDBES) package.
icesRDBES is not on CRAN; install it from the ICES repository:

``` r

install.packages("icesRDBES",
                 repos = c("https://ices-tools-prod.r-universe.dev",
                           "https://cloud.r-project.org"))
```

The download needs access to the RDBES see the
[icesRDBES](https://ices-tools-prod.r-universe.dev/icesRDBES/)
documentation. For example, the CS data of hierarchy 1 for the test
country ZW in 1965, as a `.zip` file with one `.csv` file per table:

``` r

payload <- list(dataType = "CS",
                format = "CsvFilePerTable",
                hierarchies = list("H1"),
                csFilters = list(deYear = list("1965"),
                                 sdCountry = list("ZW")))
zipFile <- icesRDBES::rdbes_download_data(payload, dest_dir = dataDir)
```

After downloading, the file can be imported as shown below.

## Importing zipped files

RDBEScore package can directly import the `.zip` archive from the offial
RDBES download containing all mandatory hierarchy tables plus VD and SL:

``` r

importedH1 <- createRDBESDataObject(input = paste0(dataDir,"H1_Example.zip"))
#print the not NULL table names
names(importedH1[!unlist(lapply(importedH1, is.null))])
#>  [1] "DE" "SD" "VS" "FT" "FO" "SS" "SA" "FM" "BV" "VD" "SL" "IS"
```

The easiest way to get a glimpse of the imported data hierarchy and
single table row counts is just to print it. The information also
includes the range of number sampled and number total for each table
together with the selection method and number of rows.

``` r

#calls the print function 
importedH1
#> Hierarchy 1 RDBESdataObject:
#>  DE: 8
#>  SD: 8
#>  VS: 1214 (SRSWOR,CENSUS,SRSWR: 2-135/4-1382)
#>  FT: 1430 (CENSUS,SRSWR: 1-3/1-100)
#>  FO: 1916 (CENSUS,SRSWR: 1-3/1-20)
#>  SS: 1916 (CENSUS,SRSWR: 1/1-4)
#>  SA: 1916 (CENSUS,SRSWR: 1/1-2)
#>  FM: 7290
#>  BV: 14580 (SRSWR: 2/2)
#>  VD: 311
#>  SL: 6
#>  IS: 25
```

It can import the CL, CE, VD or SL tables `.zip` archives, but will
include all other tables as `NULL`:

``` r

importedSL <- createRDBESDataObject(input = paste0(dataDir,"HSL_Example.zip"))
#print the not NULL table names
importedSL
#> No hierarchy, RDBESdataObject:
#>  SL: 6
#>  IS: 25
```

It can also handle overwriting `zip` file original files with files
appearing later in the list. However each overwrite results in a
warning!

``` r

importFiles <- c(paste0(dataDir,"HSL_Example.zip"),
                 paste0(dataDir,"H1_Example.zip"))
importedTables <- createRDBESDataObject(input = importFiles)
#> Warning in FUN(X[[i]], ...): Duplicate unzipped files detected:
#>  IndividualSpeciesInSpeciesList.csv
#> 
#>  SpeciesList.csv
#print the not NULL table names
names(importedTables[!unlist(lapply(importedTables, is.null))])
#>  [1] "DE" "SD" "VS" "FT" "FO" "SS" "SA" "FM" "BV" "VD" "SL" "IS"
```

## Importing csv files

It can also import the unzipped `.csv` files with the default RDBES
names:

``` r

importedVS <- createRDBESDataObject(input = dataDir,
                                    listOfFileNames = list("VS" = "VesselSelection.csv"))
#print the not NULL table names
names(importedVS[!unlist(lapply(importedVS, is.null))])
#> [1] "VS"
```

## Importing list of data frames

It can also import a `list` object containing data frames (or
data.tables). However, it should be noted that this type of import
bypasses the RDBES upload data integrity checks.

``` r

#list of data frames 
listOfDfsH1 <- readRDS(paste0(dataDir,"H1_Example.rds"))
#print the class of the list elements 
sapply(listOfDfsH1, class)
#>           DE           SD           VS           FT           FO           SS 
#> "data.frame" "data.frame" "data.frame" "data.frame" "data.frame" "data.frame" 
#>           SA           FM           BV           VD           SL           IS 
#> "data.frame" "data.frame" "data.frame" "data.frame" "data.frame" "data.frame"
```

``` r

importedList <- createRDBESDataObject(listOfDfsH1)
#> Warning in createRDBESDataObject(listOfDfsH1): NOTE: Creating RDBES data objects from a list of local data frames or data.tables bypasses the RDBES upload data integrity checks.
```

## Object class RDBESDataObject

It should be noted that the objects created are of the S3 class
“**RDBESDataObject**”. The class has defined **print()**, **summary()**
and **sort()** methods. For more info on theese see vignette
[Manipulating
RDBESDataObjects](https://ices-tools-dev.github.io/RDBEScore/articles/manipulating-rdbesdataobjects.md).

``` r

importedTables <- createRDBESDataObject(paste0(dataDir,"H1_Example.zip"))
class(importedTables)
#> [1] "RDBESDataObject" "list"
```

### validate RDBESDataObject

RDBESDataObject structure can be validated using the
**validateRDBESDataObject()** function.

``` r

validateRDBESDataObject(importedTables, verbose = TRUE)
#> [1] "Note that TE is NULL but this is allowed in an RDBESDataObject"
#> [2] "Note that LO is NULL but this is allowed in an RDBESDataObject"
#> [3] "Note that OS is NULL but this is allowed in an RDBESDataObject"
#> [4] "Note that LE is NULL but this is allowed in an RDBESDataObject"
#> [5] "Note that CL is NULL but this is allowed in an RDBESDataObject"
#> [6] "Note that CE is NULL but this is allowed in an RDBESDataObject"
```

To see what you can do with the imported **RDBESDataObject** see other
vignettes like [01b Manipulating
RDBESDataObjects](https://ices-tools-dev.github.io/RDBEScore/articles/01b-manipulating-rdbesdataobjects.md).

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

*Last review: 09/10/2026*

\#END
