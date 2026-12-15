# 02b Generating zeros for species not observed

## Introduction

The aim of this document is demonstrate how the Species List table (SL)
of the RDBES can be used to complement the sample table with zeros in
cases where, e.g., a species was looked for but not found and therefore
does not appear in the Sample table (SA) of the RDBES. The task of
adding zeros to the Sample table (SA) is made easy by using the function
`generateZerosUsingSL` available in the `RDBEScore` package.

## Load the package

``` r

library(RDBEScore)
library(data.table)
#> 
#> Attaching package: 'data.table'
#> The following object is masked from 'package:base':
#> 
#>     %notin%
```

## Load and validate example data

**Sampling-data restriction in this example:** after selecting SL and
the fishing operation, the explicit broken-link cleanup removes sampling
rows without matching VD records and SS rows without matching SL
records. Downstream orphan cleanup follows. This preserves the former
[`filterAndTidyRDBESDataObject()`](https://ices-tools-dev.github.io/RDBEScore/reference/filterAndTidyRDBESDataObject.md)
sequence and can exclude sampling observations. Ordinary
[`filterRDBESDataObject()`](https://ices-tools-dev.github.io/RDBEScore/reference/filterRDBESDataObject.md)
does not perform these two broken-link checks. This is distinct from
trimming unused VD/SL rows, which is planned in [issue
\#287](https://github.com/ices-tools-dev/RDBEScore/issues/287). See
[Manipulating
RDBESDataObjects](https://ices-tools-dev.github.io/RDBEScore/articles/v01b-manipulating-rdbesdataobjects.md).

``` r

# read an example dataset and simplify it to 1 trip and 1 haul. The 1st haul in the data is selected.
data(Pckg_survey_apistrat_H1)
myH1DataObject1 <- Pckg_survey_apistrat_H1
myH1DataObject1$SL<-myH1DataObject1$SL[grepl(myH1DataObject1$SL$SLspeclistName, pat="Pckg_survey_apistrat_H1"),]
myH1DataObject1 <- filterRDBESDataObject(myH1DataObject1, fieldsToFilter="FOid",
                                      valuesToFilter=myH1DataObject1$FO$FOid[1],
                                      killOrphans = FALSE)
# Clean vessel and species-list links before removing downstream orphans
myH1DataObject1 <- removeBrokenVesselLinks(myH1DataObject1)
myH1DataObject1 <- removeBrokenSpeciesListLinks(myH1DataObject1)
myH1DataObject1 <- findAndKillOrphans(myH1DataObject1)
# check it is a valid RDBESobject
validateRDBESDataObject(myH1DataObject1)
```

## A closer look the example data and its characteristics

The example is from data in hierarchy 1. It contains a single trip with
a single haul. For simplicity, we restrict our analysis to the tables
SL, SS and SA which are the ones handled by the functions we which
behaviour we want to demonstrate.

Examining a print of the Species List (SL) and Individual Species tables
(IS) one can conclude that the sampling targeted the landings of only 1
species. In this case the species was *Nephrops norvegicus* (aphiaId
107254).

``` r

myH1DataObject1[c("SL","IS")]
#> $SL
#> Key: <SLid>
#>     SLid SLrecType  SLcou SLinst                             SLspeclistName
#>    <int>    <char> <char> <char>                                     <char>
#> 1:   606        SL     ZW   4484 WGRDBES-EST_TEST_1_Pckg_survey_apistrat_H1
#>    SLyear SLcatchFrac
#>     <int>      <char>
#> 1:   1965         Lan
#> 
#> $IS
#> Key: <ISid>
#>     ISid  SLid ISrecType IScommTaxon ISsppCode
#>    <int> <int>    <char>       <int>     <int>
#> 1: 50649   606        IS      107254    107254
```

Examining a print of the Species Selection table (SS), one can confirm
that only one fishing operation is present in the data and that landings
were indeed sampled from it (for simplicity only a subset of columns is
printed). Note that variable is set to “N” (i.e., No). This will have to
be changed later on if we want zeros calculated.

``` r

myH1DataObject1[[c("SS")]][,c(1:15,19)]
#> Key: <SSid>
#>      SSid  LEid   FOid  TEid  FTid  SLid  OSid SSrecType SSseqNum
#>     <int> <int>  <int> <int> <int> <int> <int>    <char>    <int>
#> 1: 452616    NA 268343    NA    NA   606    NA        SS        1
#>    SSstratification SSstratumName SSclustering SSclusterName SSobsActTyp
#>              <char>        <char>       <char>        <char>      <char>
#> 1:                N             U            N             U        Sort
#>    SScatchFra SSuseCalcZero
#>        <char>        <char>
#> 1:        Lan             N
```

Given the previous, it is expected that if *Nephrops norvegicus* was
sampled it will appear in the RDBES Sample table (SA). One can confirm
that happened by printing that table (for simplicity only a subset of
columns is printed).

``` r

myH1DataObject1[[c("SA")]][,c(1:9,48:49)]
#> Key: <SAid>
#>       SAid   SSid  LEid SArecType SAseqNum SAparSequNum SAstratification
#>      <num>  <int> <int>    <char>    <num>        <num>           <char>
#> 1: 2857923 452616    NA        SA        1           NA                N
#>    SAstratumName SAspeCode SAnoSampReason SAnonRespCol
#>           <char>    <char>         <char>       <char>
#> 1:             U    107254                           N
```

## Generating Zeros for species looked for but not reported in the SA table

Now, lets change the example, by adding a couple of new species to the
Individual Species table (IS): *Pandalus borealis* and *Cancer pagurus*.
We also change variable in table SS to “Y” so that zeros can be
calculated.

``` r

# first we duplicate the IS
myH1DataObject1$IS<-rbind(myH1DataObject1$IS, myH1DataObject1$IS, myH1DataObject1$IS)
# then we update a few fields and reset the IS key
myH1DataObject1$IS[2:3,c("ISid","IScommTaxon","ISsppCode")]<-data.frame(c(1002, 1003),c(107276, 107649),   c(107276, 107649))
setkeyv(myH1DataObject1$IS,"ISid")
# change SSuseCalcZero to "Y"
myH1DataObject1$SS$SSuseCalcZero<-"Y"
# finally we make sure the object we created is a valid RDBES data object. No message is a good sign.
validateRDBESDataObject(myH1DataObject1)
# display new IS
myH1DataObject1[c("IS")]
#> $IS
#> Key: <ISid>
#>     ISid  SLid ISrecType IScommTaxon ISsppCode
#>    <int> <int>    <char>       <int>     <int>
#> 1:  1002   606        IS      107276    107276
#> 2:  1003   606        IS      107649    107649
#> 3: 50649   606        IS      107254    107254
```

After the update, the new dataset likens a situation where observers
looked for three species (*Nephrops norvegicus*, *Cancer pagurus* and
*Pandalus borealis*) with only one of them (*Nephrops norvegicus*)
having been found in the sample. Using function the zeros for those
additional species can be quickly added.

``` r

myH1DataObject1updte<-generateZerosUsingSL(myH1DataObject1)
myH1DataObject1updte$SA[,c(1:9,37, 38, 52, 54)]
#> Key: <SAid>
#>       SAid   SSid  LEid SArecType SAseqNum SAparSequNum SAstratification
#>      <num>  <int> <int>    <char>    <num>        <num>           <char>
#> 1: 2857923 452616    NA        SA        1           NA                N
#> 2: 2857923 452616    NA        SA        1           NA                N
#> 3: 2857923 452616    NA        SA        2           NA                N
#>    SAstratumName SAspeCode SAtotalWtLive SAsampWtLive SAtotalWtMes SAsampWtMes
#>           <char>    <char>         <int>        <int>        <int>       <int>
#> 1:             U    107254            NA           NA          276         276
#> 2:             U    107276            NA            0           NA           0
#> 3:             U    107649            NA            0           NA           0
```

Note that the new rows have floating points values for SAid and SAseqNum
(we use sprintf to ensure the decimal places are displayed). This
facilitates the ordering of the samples and prevents overlaps when
different datasets are joined. Also a SAunitName was created for the new
rows that is identical to the SAid.

``` r

sprintf(myH1DataObject1updte[['SA']]$SAid, fmt = '%.3f')
#> [1] "2857923.000" "2857923.001" "2857923.002"
sprintf(myH1DataObject1updte[['SA']]$SAseqNum, fmt = '%.3f')
#> [1] "1.000" "1.000" "2.000"
print(myH1DataObject1updte[['SA']]$SAunitName)
#> [1] "1" "1" "2"
```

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

*Last review: 14/10/2026*

\#END
