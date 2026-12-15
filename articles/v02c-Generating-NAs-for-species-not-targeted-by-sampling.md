# 02c Generating NAs for species not targeted by sampling

## Introduction

The aim of this document is demonstrate how the Species List table (SL)
of the RDBES can be used to complement the sample table with NAs in
cases where, e.g., a species was not meant to be looked for. This task
is made easy using function `generateNAsUsingSL` available in the
`RDBEScore` package.

## Load the package

``` r

library(RDBEScore)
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

Examining a print of the Species List (SL) and Individual Species (IS)
tables one can conclude that the sampling targeted the landings of only
1 species. In this case the species was *Nephrops norvegicus* (aphiaId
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
printed).

``` r

myH1DataObject1[[c("SS")]][,1:15]
#> Key: <SSid>
#>      SSid  LEid   FOid  TEid  FTid  SLid  OSid SSrecType SSseqNum
#>     <int> <int>  <int> <int> <int> <int> <int>    <char>    <int>
#> 1: 452616    NA 268343    NA    NA   606    NA        SS        1
#>    SSstratification SSstratumName SSclustering SSclusterName SSobsActTyp
#>              <char>        <char>       <char>        <char>      <char>
#> 1:                N             U            N             U        Sort
#>    SScatchFra
#>        <char>
#> 1:        Lan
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

## Generating NAs for species not looked for

Suppose we want to use these data to produce an estimate of, e.g., cod
(aphiaId 126436). That species was not targeted by the sampling
programme so it will not be possible to infer from the data if it was or
not present alongside *Nephrops norvegicus* during the sampling. The
total weight measured (SAtotalWtMes) of cod should therefore be
considered missing (NA).

The function does that (again for convenience, only a few columns of the
SA table are printed).

``` r

myH1DataObject1updte<-generateNAsUsingSL(myH1DataObject1, targetAphiaId = c("126436"))
myH1DataObject1updte$SA[,c(1:9,48:49)]
#> Key: <SAid>
#>       SAid   SSid  LEid SArecType SAseqNum SAparSequNum SAstratification
#>      <num>  <int> <int>    <char>    <num>        <num>           <char>
#> 1: 2857923 452616    NA        SA    1.000           NA                N
#> 2: 2857923 452616    NA        SA    1.001           NA                N
#>    SAstratumName SAspeCode SAnoSampReason SAnonRespCol
#>           <char>    <char>         <char>       <char>
#> 1:             U    107254                           N
#> 2:             U    126436                           N
```

Note that the new rows have floating points values for SAid, and
SAseqNum (we use sprintf to ensure the decimal places are displayed).
This facilitates the ordering of the samples and prevents overlaps when
different datasets are joined. Also a SAunitName was created for the new
row that builds on the SAid and helps to make the row more readily
identifiable.

``` r

sprintf(myH1DataObject1updte[['SA']]$SAid, fmt = '%.3f')
#> [1] "2857923.000" "2857923.001"
sprintf(myH1DataObject1updte[['SA']]$SAseqNum, fmt = '%.3f')
#> [1] "1.000" "1.001"
print(myH1DataObject1updte[['SA']]$SAunitName)
#> [1] "1"                 "NAgen_2857923.001"
```

Note that argument `targetAphiaId` in the function `generateNAsUsingSL`
can also accept a vector thus allowing generation of NAs for multiple
species in one go. In the example below *Pandalus borealis* is added to
the call.

``` r

myH1DataObject1updte<-generateNAsUsingSL(myH1DataObject1, targetAphiaId = c("126436","107649"))
myH1DataObject1updte$SA[,c(1:9,48:49)]
#> Key: <SAid>
#>       SAid   SSid  LEid SArecType SAseqNum SAparSequNum SAstratification
#>      <num>  <int> <int>    <char>    <num>        <num>           <char>
#> 1: 2857923 452616    NA        SA    1.000           NA                N
#> 2: 2857923 452616    NA        SA    1.001           NA                N
#> 3: 2857923 452616    NA        SA    1.002           NA                N
#>    SAstratumName SAspeCode SAnoSampReason SAnonRespCol
#>           <char>    <char>         <char>       <char>
#> 1:             U    107254                           N
#> 2:             U    126436                           N
#> 3:             U    107649                           N
```

## Dealing with diligent observers

In many practical situations, diligent observers sometimes record more
species than those expected. Such “excess” data is frequently useless
from an estimation point-of-view (because the sampling is
observer-dependent and therefore likely non-representative), but in
analyses (e.g., distribution of rare species) or summaries (e.g., totals
of biomass sampled) it may be useful to preserve them in the data.

The difference between these two cases can be specified via the argument
`overwriteSampled` in the function `generateNAsUsingSL`. By default
(estimation case) the argument is set to TRUE which makes
`generateNAsUsingSL` set the weights of these extra species to NA. But,
by explicitly setting that argument as `overwriteSampled=FALSE` the
information collected can also be kept.

To demonstrate this we carry out a small alteration of the example data,
removing the *Nephrops norvegicus* from the Species List. This creates a
somewhat atypical situation: a haul where nothing was supposed to be
looked for but still *Nephrops norvegicus* was registered. We use such
situation here for sake of a simple example.

``` r

# we remove *Nephrops norvegicus*
myH1DataObject1$IS<-myH1DataObject1$IS[-1,]
# Note that because IS has 0 rows, the object stopped validating
validateRDBESDataObject(myH1DataObject1, strict = FALSE)
#> Warning in validateRDBESDataObject(myH1DataObject1, strict = FALSE):
#> objectToCheck contains a non-empty SL table but the IS table is either NULL or
#> empty.
```

Now we call `generateNAsUsingSL` for *Nephrops norvegicus* with its
implicit default `overwriteSampled=TRUE` (regular estimation case). It
is noticeable that the function sets weights of that species to NA

``` r

myH1DataObject1updte<-generateNAsUsingSL(myH1DataObject1, 
                                         targetAphiaId = c("107254"), validate = FALSE)
myH1DataObject1updte$SA[,c(1:9,48:49)]
#> Key: <SAid>
#>       SAid   SSid  LEid SArecType SAseqNum SAparSequNum SAstratification
#>      <num>  <int> <int>    <char>    <num>        <num>           <char>
#> 1: 2857923 452616    NA        SA        1           NA                N
#>    SAstratumName SAspeCode SAnoSampReason SAnonRespCol
#>           <char>    <char>         <char>       <char>
#> 1:             U    107254                           N
```

If, on the other hand, we are interested in keeping all available data,
we set `overwriteSampled=FALSE`

``` r

myH1DataObject1updte<-generateNAsUsingSL(myH1DataObject1, 
                                         targetAphiaId = c("107254"), validate = FALSE,
                                         overwriteSampled=FALSE)
myH1DataObject1updte$SA[,c(1:9,48:49)]
#> Key: <SAid>
#>       SAid   SSid  LEid SArecType SAseqNum SAparSequNum SAstratification
#>      <num>  <int> <int>    <char>    <num>        <num>           <char>
#> 1: 2857923 452616    NA        SA        1           NA                N
#>    SAstratumName SAspeCode SAnoSampReason SAnonRespCol
#>           <char>    <char>         <char>       <char>
#> 1:             U    107254                           N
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

*Last review: 15/10/2026*

\#END
