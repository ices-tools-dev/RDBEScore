# 01b Manipulating RDBESDataObjects

## Introduction

The aim of this document is to illustrate some of the ways of
manipulating RDBESDataObjects.

``` r

library(RDBEScore)
```

## Prerequisites

First we’ll load some example data from the RDBES and check it’s valid.
It’s a good idea to check your RDBESDataObjects are valid after any
manipulations you perform. See how to import your own data in the
vignette [Import RDBES
data](https://ices-tools-dev.github.io/RDBEScore/articles/raw-data-import.md)
In this vignette package example data is used.

``` r

# load Hierarchy 1 demo data
myH1RawObject <- H1Example

validateRDBESDataObject(myH1RawObject, verbose = FALSE)
```

### Print, sort and summary of RDBESDataObject

The print method gives list of non-null tables in the RDBESDataObject.
The structure of the output for each table is:

- Table name (DE, TE, LE, etc.)
- Number of rows
- Sampling method (if applicable, SWRWR, NPJS, CENSUS, etc.)
- Range of number sampled (if applicable)
- Range of number total (if applicable)

If there is a single hierarchy present the output is ordered by RDBES
hierarchy structure.

``` r

print(myH1RawObject)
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

Underling the print function there is a summary function that retains
only unique rows for some columns used in print.

``` r

h1summary <- summary(myH1RawObject)
#get the hierarchy
h1summary$hierarchy
#> [1] 1
#extract the number of rows in tables from the summary
sapply(h1summary$data, function(x){x$rows})
#>    DE    SD    VS    FT    FO    SS    SA    FM    BV    VD    SL    IS 
#>     8     8  1214  1430  1916  1916  1916  7290 14580   311     6    25
```

To get the **number of rows** in each non-null table you can simply call
the object:

``` r

myH1RawObject #equivalent to print(summary(myH1RawObject))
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

To get an example Hierarchy 5 data:

``` r

# Hierarchy 5 demo data
myH5RawObject <- H5Example

validateRDBESDataObject(myH5RawObject, verbose = FALSE)

# Number of rows in each non-null table and hierarchy
print(myH5RawObject)
#> Hierarchy 5 RDBESdataObject:
#>  DE: 3
#>  SD: 3
#>  OS: 27 (SRSWR: 3/100)
#>  LE: 27 (SRSWR: 1/2)
#>  FT: 27 (SRSWR: 1/1)
#>  SS: 27 (SRSWR: 1/4)
#>  SA: 27 (SRSWR: 1/2)
#>  FM: 270
#>  BV: 540 (SRSWR: 2/2)
#>  VD: 311
#>  SL: 1
#>  IS: 20
#>  CL: 497
#>  CE: 99
```

### Sorting RDBESDataObject

If the data has a single hierarchy in the DE table a correct sort order
is defined for it. You can use the **sort()** method for it. Printing
the object sorts it automatically if possible.

``` r

#before sorting
names(H8ExampleEE1)
#>  [1] "DE" "SD" "VS" "FT" "FO" "TE" "LO" "OS" "LE" "SS" "SA" "FM" "BV" "VD" "SL"
#> [16] "IS" "CL" "CE"
```

``` r

#after sorting
names(sort(H8ExampleEE1))
#>  [1] "DE" "SD" "TE" "VS" "LE" "FT" "SS" "SA" "FM" "BV" "FO" "LO" "OS" "VD" "SL"
#> [16] "IS" "CL" "CE"
```

``` r

#printing the summary
H8ExampleEE1
#> Hierarchy 8 RDBESdataObject:
#>  DE: 1
#>  SD: 1
#>  TE: 11 (SRSWOR: 2-3/4)
#>  VS: 15 (SRSWR: 1-2/7-12)
#>  LE: 15 (SRSWOR: 1/1)
#>  FT: 0
#>  SS: 15 (CENSUS: 1/1)
#>  SA: 15 (SRSWOR: 1/794-14268)
#>  FM: 0
#>  BV: 3995 (CENSUS: 16-100/16-100)
#>  VD: 7
#>  SL: 1
#>  IS: 2
#>  CL: 71
#>  CE: 132
```

## Combining RDBESDataObjects

RDBESDataObjects can be combined using the **combineRDBESDataObjects()**
function. This might be required when different sampling schemes are
used to collect on-shore and at-sea samples - it will often be required
to combine all the data together before further analysis.

``` r

myCombinedRawObject <- combineRDBESDataObjects(myH1RawObject,
                                               myH5RawObject,
                                               strict = FALSE)
#> Warning: Combining RDBESDataObjects from different hierarchies ( 1 and 5 ).
#> This creates a mixed hierarchy object that may be structurally and
#> statistically invalid for some analyses.

# Number of rows in each non-null table and hierarchies
print(myCombinedRawObject)
#> Warning: No sort order for multiple hierarchies can be defined!
#> Warning: Mixed hierarchy RDBESDataObject!
#> Hierarchy 1 RDBESdataObject:
#>   Hierarchy 5 RDBESdataObject:
#>  DE: 11
#>  SD: 11
#>  VS: 1214 (SRSWOR,CENSUS,SRSWR: 2-135/4-1382)
#>  FT: 1457 (CENSUS,SRSWR: 1-3/1-100)
#>  FO: 1916 (CENSUS,SRSWR: 1-3/1-20)
#>  OS: 27 (SRSWR: 3/100)
#>  LE: 27 (SRSWR: 1/2)
#>  SS: 1943 (CENSUS,SRSWR: 1/1-4)
#>  SA: 1943 (CENSUS,SRSWR: 1/1-2)
#>  FM: 7560
#>  BV: 15120 (SRSWR: 2/2)
#>  VD: 311
#>  SL: 6
#>  IS: 25
#>  CL: 497
#>  CE: 99

validateRDBESDataObject(myCombinedRawObject, verbose = FALSE)
```

## Filtering RDBESDataObjects

RDBESDataObjects can be filtered using the **filterRDBESDataObject()**
function - this allows the RDBESDataObject to be filtered by any field.
A typical use of filtering might be to extract all data collected in a
particular ICES division.

### Filtering, removing broken links and trimming lookup tables

These operations remove different records. Their direction matters when
deciding which sampling observations to retain.

| Operation | Records removed | Direction |
|:---|:---|:---|
| [`filterRDBESDataObject()`](https://ices-tools-dev.github.io/RDBEScore/reference/filterRDBESDataObject.md) | Rows failing the requested field/value selection, followed by downstream orphan rows by default. An ID field is filtered only in the table where it is the primary key. | User selection, then downstream cleanup within the sampling hierarchy. |
| [`removeBrokenVesselLinks()`](https://ices-tools-dev.github.io/RDBEScore/reference/removeBrokenVesselLinks.md) | Sampling rows whose `VDid` has no matching VD row. | Available VD records determine which sampling rows survive. |
| [`removeBrokenSpeciesListLinks()`](https://ices-tools-dev.github.io/RDBEScore/reference/removeBrokenSpeciesListLinks.md) | SS rows without an SL match for species-list name, catch fraction, design year and sampling country. | Available SL records determine which SS rows survive. |
| VD/SL trimming proposed in [issue \#287](https://github.com/ices-tools-dev/RDBEScore/issues/287) | Unused VD and SL rows, based on the retained sampling records. Associated IS records must also be considered when trimming SL. | Retained sampling records determine which lookup rows survive. This is separate work planned for \#287. |

**Ordinary filtering does not automatically restrict sampling records to
the vessels and species lists present in VD and SL.** Its default orphan
cleanup excludes the `VDid` and `SLid` links. For example, filtering VD
by vessel length does not automatically remove sampling rows for the
excluded vessels. Filtering SL by list name does not automatically
remove SS rows referring to other lists. Ordinary filtering also does
not trim unused VD or SL rows after filtering sampling tables.

The deprecated
[`filterAndTidyRDBESDataObject()`](https://ices-tools-dev.github.io/RDBEScore/reference/filterAndTidyRDBESDataObject.md)
filters with immediate orphan cleanup disabled, runs both broken-link
removal functions, then optionally removes downstream orphans. It can
therefore **delete CS (sampling) rows based on the contents of VD and
SL**. It removes rows rather than recoding their values. Its
`killOrphans = FALSE` option disables only the final orphan-removal
step. Broken vessel-link and species-list-link removal still run.

Use
[`filterRDBESDataObject()`](https://ices-tools-dev.github.io/RDBEScore/reference/filterRDBESDataObject.md)
for ordinary filtering. Call the broken-link removal functions
explicitly when you intend to restrict sampling records to the available
VD and SL records, and inspect the records removed before using the
result for estimation. Missing lookup records alone do not establish
that the associated sampling observations should be excluded. The
proposed trimming in \#287 addresses the opposite direction and must
preserve the retained sampling records.

``` r

myH1RawObject <- H1Example

# Number of rows in each non-null table
print(myH1RawObject)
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

``` r

myFields <- c("SDctry","VDctry","VDflgCtry","FTarvLoc")
myValues <- c("ZW","ZWBZH","ZWVFA" )

myFilteredObject <- filterRDBESDataObject(myH1RawObject,
                                         fieldsToFilter = myFields,
                                         valuesToFilter = myValues )

# Number of rows in each non-null table
print(myFilteredObject)
#> Hierarchy 1 RDBESdataObject:
#>  DE: 8
#>  SD: 8
#>  VS: 1214 (SRSWOR,CENSUS,SRSWR: 2-135/4-1382)
#>  FT: 36 (SRSWR: 3/100)
#>  FO: 108 (SRSWR: 3/20)
#>  SS: 108 (SRSWR: 1/4)
#>  SA: 108 (SRSWR: 1/2)
#>  FM: 1080
#>  BV: 2160 (SRSWR: 2/2)
#>  VD: 310
#>  SL: 6
#>  IS: 25

validateRDBESDataObject(myFilteredObject, verbose = FALSE)
```

Since
[`filterRDBESDataObject()`](https://ices-tools-dev.github.io/RDBEScore/reference/filterRDBESDataObject.md)
defaults to `killOrphans = TRUE`, the result above has already undergone
downstream orphan cleanup. This does not remove upstream parent rows
simply because their children were filtered out.

To inspect orphan cleanup as a separate step, first retain the orphans
explicitly:

``` r


myFilteredObjectWithOrphans <- filterRDBESDataObject(
  myH1RawObject, fieldsToFilter = myFields, valuesToFilter = myValues,
  killOrphans = FALSE
)
myFilteredObjectNoOrphans <-
  findAndKillOrphans(objectToCheck = myFilteredObjectWithOrphans, verbose = FALSE)

validateRDBESDataObject(myFilteredObjectNoOrphans, verbose = FALSE)

myFilteredObjectNoOrphans
#> Hierarchy 1 RDBESdataObject:
#>  DE: 8
#>  SD: 8
#>  VS: 1214 (SRSWOR,CENSUS,SRSWR: 2-135/4-1382)
#>  FT: 36 (SRSWR: 3/100)
#>  FO: 108 (SRSWR: 3/20)
#>  SS: 108 (SRSWR: 1/4)
#>  SA: 108 (SRSWR: 1/2)
#>  FM: 1080
#>  BV: 2160 (SRSWR: 2/2)
#>  VD: 310
#>  SL: 6
#>  IS: 25
```

**NB!** Currently filtering happens to all fields together i.e it is not
possible to filter same codelist differently in the same filter call.
Imagine a situation where you want to filter on both “SDCtry” and
“VDflgCtry” ie vessels from EH country sampled by ZW institution. Ie two
calls are needed

``` r

myFilteredObject <- filterRDBESDataObject(myH1RawObject,
                                         fieldsToFilter = "SDctry",
                                         valuesToFilter = "ZW",
                                         killOrphans = T)

filterRDBESDataObject(myFilteredObject,
                                         fieldsToFilter = "VDflgCtry",
                                         valuesToFilter = "EH",
                                         killOrphans = T)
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
#>  VD: 1
#>  SL: 6
#>  IS: 25
```

Sometimes you might want to do the inverse filter eg exclude something.
You can do this by selecting the complement set of values using
`setdiff`.

``` r

# Exclude specific DEid values by selecting all others
allValues <- unique(myH1RawObject$DE$DEid)
excludedValues <- c(5351)
myInverseFiltered <- filterRDBESDataObject(
  myH1RawObject,
  fieldsToFilter = "DEid",
  valuesToFilter = setdiff(allValues, excludedValues),
  killOrphans = TRUE
)

validateRDBESDataObject(myInverseFiltered, verbose = FALSE)
print(myInverseFiltered)
#> Hierarchy 1 RDBESdataObject:
#>  DE: 7
#>  SD: 7
#>  VS: 914 (CENSUS,SRSWOR,SRSWR: 2-34/4-367)
#>  FT: 1130 (CENSUS,SRSWR: 1-3/1-100)
#>  FO: 1616 (CENSUS,SRSWR: 1-3/1-20)
#>  SS: 1616 (CENSUS,SRSWR: 1/1-4)
#>  SA: 1616 (CENSUS,SRSWR: 1/1-2)
#>  FM: 7290
#>  BV: 14580 (SRSWR: 2/2)
#>  VD: 311
#>  SL: 6
#>  IS: 25
```

### Explicitly restricting sampling records using VD and SL

The following two examples deliberately remove sampling rows based on VD
and SL. They demonstrate additional restrictions on the sampling data,
rather than trimming unused VD or SL records.

[`removeBrokenVesselLinks()`](https://ices-tools-dev.github.io/RDBEScore/reference/removeBrokenVesselLinks.md)
removes sampling rows whose `VDid` has no match in VD. Filtering VD
first therefore determines which vessels’ sampling rows can remain. The
helper itself does not remove all downstream orphans. Call
[`findAndKillOrphans()`](https://ices-tools-dev.github.io/RDBEScore/reference/findAndKillOrphans.md)
afterwards if that cleanup is also intended.

``` r


myFields <- c("VDlenCat")
myValues <- c("18-<24" )
myFilteredObject <- filterRDBESDataObject(myFilteredObjectNoOrphans,
                                         fieldsToFilter = myFields,
                                         valuesToFilter = myValues )

myFilteredObjectValidVesselLinks <- removeBrokenVesselLinks(
                                  objectToCheck = myFilteredObject,
                                  verbose = FALSE)

validateRDBESDataObject(myFilteredObjectValidVesselLinks, verbose = FALSE)
```

[`removeBrokenSpeciesListLinks()`](https://ices-tools-dev.github.io/RDBEScore/reference/removeBrokenSpeciesListLinks.md)
removes SS rows without a matching SL entry. Filtering SL first
therefore restricts the species selections that can remain. The helper
leaves downstream orphan cleanup to a separate
[`findAndKillOrphans()`](https://ices-tools-dev.github.io/RDBEScore/reference/findAndKillOrphans.md)
call. These choices can change the observations available for
estimation.

``` r


myFields <- c("SLspeclistName")
myValues <- c("ZW_1965_SpeciesList" )
myFilteredObjectValidSpeciesLinks <- filterRDBESDataObject(myFilteredObjectValidVesselLinks,
                                         fieldsToFilter = myFields,
                                         valuesToFilter = myValues )

myFilteredObjectValidSpeciesLinks <- removeBrokenSpeciesListLinks(
                                  objectToCheck = myFilteredObjectValidSpeciesLinks,
                                  verbose = FALSE)

validateRDBESDataObject(myFilteredObjectValidSpeciesLinks, verbose = FALSE)
```

## Getting Subsets of RDBESDataObject Tables

Sometimes it we want to see how a field or values in the
**RDBESDataObject** are connected to other tables. One use case would be
e.g. to see when a specific Landing Event (LE) occured.For this we can
use the **getLinkedDataFromLevel()** function.

The result contains the requested field and all columns of the target
table, without adding intermediate hierarchy ids. Each row links a
requested value to a target record. Different requested values linked to
the same record are retained. This applies in both directions and to
queries within the same table; column order is not guaranteed.

``` r

#get the TE table corresponding to the first LEid in the H8ExampleEE1 object
getLinkedDataFromLevel("LEid", c(1), H8ExampleEE1, "TE", verbose = TRUE)
#> Traversing upwards in the table hierarchy from LE to TE
#> LE: 1
#> VS: 1
#>     LEid  TEid  SDid  LOid  VSid TErecType TEseqNum TEstratification TEtimeUnit
#>    <num> <int> <int> <int> <int>    <char>    <int>           <char>     <char>
#> 1:     1     1     1    NA    NA        TE        1                Y       Week
#>    TEstratumName TEclustering TEclusterName TEsampler TEnumTotal TEnumSamp
#>           <char>       <char>        <char>    <char>      <int>     <int>
#> 1:      November            N             U                    4         2
#>    TEselProb TEincProb TEselectMeth TEunitName TEselectMethCluster
#>        <num>     <num>       <char>     <char>              <char>
#> 1:        NA        NA       SRSWOR  1-week-48                    
#>    TEnumTotalClusters TEnumSampClusters TEselProbCluster TEincProbCluster
#>                 <int>             <int>            <num>            <num>
#> 1:                 NA                NA               NA               NA
#>    TEsamp TEnoSampReason TEnonRespCol TEauxVarTot TEauxVarValue TEauxVarName
#>    <char>         <char>       <char>       <num>         <num>       <char>
#> 1:      Y                           N          NA            NA             
#>    TEauxVarUnit
#>          <char>
#> 1:
```

Similarly we can get the subset of the LE table corresponding to a
specific value in the TE table. This does not have to be the *id* field,
but can be any field in the table.

``` r

#get the LE table corresponding to the TEstratumName "November" in the H8ExampleEE1 object
getLinkedDataFromLevel("TEstratumName", c("November"), H8ExampleEE1, "LE", verbose = TRUE)
#> Traversing downwards in the table hierarchy from TE to LE 
#> TEstratumName: November
#> VSid: 1, 2, 11
#>    TEstratumName  LEid  OSid  FTid  VSid  TEid  SAid  VDid  FOid  SSid
#>           <char> <int> <int> <int> <int> <int> <int> <int> <int> <int>
#> 1:      November     1    NA    NA     1     1    NA     1    NA    NA
#> 2:      November     2    NA    NA     2     1    NA     1    NA    NA
#> 3:      November    11    NA    NA    11     8    NA     4    NA    NA
#>    LErecType LEencrVessCode LEstratification LEseqNum LEhaulNum LEstratumName
#>       <char>         <char>           <char>    <int>     <int>        <char>
#> 1:        LE           8451                N        1        NA             U
#> 2:        LE           8451                N        2        NA             U
#> 3:        LE           9085                N       11        NA             U
#>    LEclustering LEclusterName LEsampler LEmixedTrip LEcatReg LElocode LElocName
#>          <char>        <char>    <char>      <char>   <char>   <char>    <char>
#> 1:            N             U                     N      Lan    EEPRN          
#> 2:            N             U                     N      Lan    EEPRN          
#> 3:            N             U                     N      Lan    EERMS          
#>    LElocType LEctry     LEdate LEtime LEeconZoneIndi      LEarea LEstatRect
#>       <char> <char>     <char> <char>         <char>      <char>     <char>
#> 1:      Port     EE 2022-11-28                       27.3.d.28.1       44H3
#> 2:      Port     EE 2022-12-05                       27.3.d.28.1       44H3
#> 3:      Port     EE 2022-11-10                       27.3.d.28.1       44H2
#>    LEfishManUnit  LEgsaSubarea LEjurisdArea LEgeoDatBas LEgeoSou LEnatFishAct
#>           <char>        <char>       <char>      <char>   <char>       <char>
#> 1:               NotApplicable                 Official     Logb             
#> 2:               NotApplicable                 Official     Logb             
#> 3:               NotApplicable                 Official     Logb             
#>    LEmetier5         LEmetier6 LEgear LEgeaDatBas LEgearSou LEmeshSize LEselDev
#>       <char>            <char> <char>      <char>    <char>      <int>    <int>
#> 1:           OTM_SPF_16-31_0_0    OTM    Official    CombOD         18       NA
#> 2:           OTM_SPF_16-31_0_0    OTM    Official    CombOD         18       NA
#> 3:           OTM_SPF_16-31_0_0    OTM    Official    CombOD         20       NA
#>    LEselDevMeshSize LEtarget LEmitiDev LEgearDim LEnumTotal LEnumSamp LEselProb
#>               <int>   <char>    <char>     <int>      <int>     <int>     <num>
#> 1:               NA               None        NA          1         1        NA
#> 2:               NA               None        NA          1         1        NA
#> 3:               NA               None        NA          1         1        NA
#>    LEincProb LEselectMeth LEunitName LEselectMethCluster LEnumTotalClusters
#>        <num>       <char>     <char>              <char>              <int>
#> 1:        NA       SRSWOR  LAN-43256                                     NA
#> 2:        NA       SRSWOR  LAN-43356                                     NA
#> 3:        NA       SRSWOR  LAN-43016                                     NA
#>    LEnumSampClusters LEselProbCluster LEincProbCluster LEsamp LEnoSampReason
#>                <int>            <num>            <num> <char>         <char>
#> 1:                NA               NA               NA      Y               
#> 2:                NA               NA               NA      Y               
#> 3:                NA               NA               NA      Y               
#>    LEnonRespCol LEfullTripAva LEauxVarTot LEauxVarValue LEauxVarName
#>          <char>        <char>       <num>         <num>       <char>
#> 1:            N                        NA            NA             
#> 2:            N                        NA            NA             
#> 3:            N                        NA            NA             
#>    LEauxVarUnit
#>          <char>
#> 1:             
#> 2:             
#> 3:
```

Several values can be used to get a subset of the table.

``` r

#get the SA table corresponding to the first 2 TEids in the H8ExampleEE1 object
getLinkedDataFromLevel("TEid", c(1,2), H8ExampleEE1, "SA", verbose = TRUE)
#> Traversing downwards in the table hierarchy from TE to SA 
#> TEid: 1, 2
#> VSid: 1, 2, 3
#> LEid: 1, 2, 3
#> SSid: 1, 2, 3
#>     TEid  SAid  SSid  LEid SArecType SAseqNum SAparSequNum SAstratification
#>    <num> <num> <int> <int>    <char>    <num>        <num>           <char>
#> 1:     1     1     1    NA        SA        1           NA                N
#> 2:     1     2     2    NA        SA        2           NA                N
#> 3:     2     3     3    NA        SA        3           NA                N
#>    SAstratumName SAspeCode SAspeCodeFAO SAstateOfProc SApres
#>           <char>    <char>       <char>        <char> <char>
#> 1:             U    126425          SPR           FRE    WHL
#> 2:             U    126425          SPR           FRE    WHL
#> 3:             U    126425          SPR           FRE    WHL
#>               SAspecState SAcatchCat SAlandCat SAcommCatScl SAcommCat  SAsex
#>                    <char>     <char>    <char>       <char>    <char> <char>
#> 1: DeadOrZeroProbSurvival        Lan       HuC                             U
#> 2: DeadOrZeroProbSurvival        Lan       HuC                             U
#> 3: DeadOrZeroProbSurvival        Lan       HuC                             U
#>    SAeconZoneIndi SAarea SAstatRect SAfishManUnit  SAgsaSubarea SAjurisdArea
#>            <char> <char>     <char>        <char>        <char>       <char>
#> 1:                                                NotApplicable             
#> 2:                                                NotApplicable             
#> 3:                                                NotApplicable             
#>    SAgeoDatBas SAgeoSou SAnatFishAct SAmetier5 SAmetier6 SAgear SAgeaDatBas
#>         <char>   <char>       <char>    <char>    <char> <char>      <char>
#> 1:                                                                         
#> 2:                                                                         
#> 3:                                                                         
#>    SAgearSou SAmeshSize SAselDev SAselDevMeshSize SAunitType SAtotalWtLive
#>       <char>      <int>    <int>            <int>     <char>         <int>
#> 1:                   NA       NA               NA        Box            NA
#> 2:                   NA       NA               NA        Box            NA
#> 3:                   NA       NA               NA        Box            NA
#>    SAsampWtLive SAnumTotal SAnumSamp SAselProb SAincProb SAselectMeth
#>           <int>      <num>     <num>     <num>     <num>       <char>
#> 1:           NA       1279         1        NA        NA       SRSWOR
#> 2:           NA       2034         1        NA        NA       SRSWOR
#> 3:           NA       6666         1        NA        NA       SRSWOR
#>    SAunitName SAlowHierarchy    SAsampler SAsamp SAnoSampReason SAnonRespCol
#>        <char>         <char>       <char> <char>         <char>       <char>
#> 1:     202201              C SelfSampling      Y                           N
#> 2:     202202              C SelfSampling      Y                           N
#> 3:     202203              C SelfSampling      Y                           N
#>    SAnoSampReasonFM SAnoSampReasonBV SAtotalWtMes SAtotWtMeaDatBas SAsampWtMes
#>              <char>           <char>        <int>           <char>       <int>
#> 1:                                         750000         Official         586
#> 2:                                         700000         Official         344
#> 3:                                        1500000         Official         225
#>    SAconFacMeasLive SAauxVarTot SAauxVarValue SAauxVarName SAauxVarUnit
#>               <num>       <num>         <num>       <char>       <char>
#> 1:               NA          NA            NA                          
#> 2:               NA          NA            NA                          
#> 3:               NA          NA            NA
```

Also lower hierarchy tables can be used to get the subset of the higher
hierarchy tables.

``` r

#which vessel caught those fish?
getLinkedDataFromLevel("BVfishId", c("410472143", "410472144"), H8ExampleEE1, "VS", TRUE)
#> Traversing upwards in the table hierarchy from BV to VS
#> BV: 410472143, 410472144
#> SA: 5, 5, 5, 5, 5, 5, 5, 5, 5, 5
#> SS: 5, 5
#> LE: 5, 5
#>     BVfishId  VSid  SDid  VDid  TEid VSrecType VSseqNum VSencrVessCode
#>       <char> <int> <int> <int> <int>    <char>    <int>         <char>
#> 1: 410472143     5     1     3     4        VS        5           8161
#> 2: 410472144     5     1     3     4        VS        5           8161
#>    VSstratification VSstratumName VSclustering VSclusterName VSsampler
#>              <char>        <char>       <char>        <char>    <char>
#> 1:                N             U            N             U          
#> 2:                N             U            N             U          
#>    VSnumTotal VSnumSamp VSselProb VSincProb VSselectMeth VSunitName
#>         <int>     <int>     <num>     <num>       <char>     <char>
#> 1:         11         2        NA        NA        SRSWR           
#> 2:         11         2        NA        NA        SRSWR           
#>    VSselectMethCluster VSnumTotalClusters VSnumSampClusters VSselProbCluster
#>                 <char>              <int>             <int>            <num>
#> 1:                                     NA                NA               NA
#> 2:                                     NA                NA               NA
#>    VSincProbCluster VSsamp VSnoSampReason VSnonRespCol VSauxVarTot
#>               <num> <char>         <char>       <char>       <num>
#> 1:               NA      Y                           N          NA
#> 2:               NA      Y                           N          NA
#>    VSauxVarValue VSauxVarName VSauxVarUnit
#>            <num>       <char>       <char>
#> 1:            NA                          
#> 2:            NA
```

If some table is missing it is skipped if possible. If it is not
possible to skip it, the function will return an error.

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

*Last review: 13/10/2026*

\#END
