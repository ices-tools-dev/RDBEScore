# Get lower table data from upper table id

This function takes an upper table field name, values for that field, a
list of tables, and a target lower level table name. It returns the rows
of the target lower level table that are associated with the given
values of the upper table field. NB! running on the RDBESDataObject will
work properly if it is sorted by default the tables are not in the
correct order for a specific hierarchy.

## Usage

``` r
lowerTblData(
  field,
  values,
  tbls,
  level,
  verbose = FALSE,
  requestedField = field,
  requestedValues = values
)
```

## Arguments

- field:

  A character string specifying the name of the upper table field.

- values:

  A vector of values for the upper table field.

- tbls:

  A named list of data frames representing the tables.

- level:

  A character string specifying the name of the target lower level
  table.

- verbose:

  A logical value indicating whether to print intermediate levels during
  recursion.

- requestedField:

  Internal: the originally requested field, carried through the
  recursion (default `field`).

- requestedValues:

  Internal: the originally requested value belonging to each element of
  `values`, carried through the recursion (default `values`).

## Value

A data.table with the originally requested field and all columns of the
`level` table. No intermediate hierarchy IDs are added. It has one row
per unique requested value and linked `level` record.

## Development review

- AI-assisted: Yes

- Review: rix133

## Examples

``` r
# it is important to run the function only on the sorted RDBESDataObject
RDBEScore:::lowerTblData("TEid", c(4), sort(H8ExampleEE1), "SA", TRUE)
#> TEid: 4
#> VSid: 5, 6
#> LEid: 5, 6
#> SSid: 5, 6
#>     TEid  SAid  SSid  LEid SArecType SAseqNum SAparSequNum SAstratification
#>    <num> <num> <int> <int>    <char>    <num>        <num>           <char>
#> 1:     4     5     5    NA        SA        5           NA                N
#> 2:     4     6     6    NA        SA        6           NA                N
#>    SAstratumName SAspeCode SAspeCodeFAO SAstateOfProc SApres
#>           <char>    <char>       <char>        <char> <char>
#> 1:             U    126425          SPR           FRE    WHL
#> 2:             U    126425          SPR           FRE    WHL
#>               SAspecState SAcatchCat SAlandCat SAcommCatScl SAcommCat  SAsex
#>                    <char>     <char>    <char>       <char>    <char> <char>
#> 1: DeadOrZeroProbSurvival        Lan       HuC                             U
#> 2: DeadOrZeroProbSurvival        Lan       HuC                             U
#>    SAeconZoneIndi SAarea SAstatRect SAfishManUnit  SAgsaSubarea SAjurisdArea
#>            <char> <char>     <char>        <char>        <char>       <char>
#> 1:                                                NotApplicable             
#> 2:                                                NotApplicable             
#>    SAgeoDatBas SAgeoSou SAnatFishAct SAmetier5 SAmetier6 SAgear SAgeaDatBas
#>         <char>   <char>       <char>    <char>    <char> <char>      <char>
#> 1:                                                                         
#> 2:                                                                         
#>    SAgearSou SAmeshSize SAselDev SAselDevMeshSize SAunitType SAtotalWtLive
#>       <char>      <int>    <int>            <int>     <char>         <int>
#> 1:                   NA       NA               NA        Box            NA
#> 2:                   NA       NA               NA        Box            NA
#>    SAsampWtLive SAnumTotal SAnumSamp SAselProb SAincProb SAselectMeth
#>           <int>      <num>     <num>     <num>     <num>       <char>
#> 1:           NA        794         1        NA        NA       SRSWOR
#> 2:           NA       2805         1        NA        NA       SRSWOR
#>    SAunitName SAlowHierarchy    SAsampler SAsamp SAnoSampReason SAnonRespCol
#>        <char>         <char>       <char> <char>         <char>       <char>
#> 1:     202205              C SelfSampling      Y                           N
#> 2:     202206              C SelfSampling      Y                           N
#>    SAnoSampReasonFM SAnoSampReasonBV SAtotalWtMes SAtotWtMeaDatBas SAsampWtMes
#>              <char>           <char>        <int>           <char>       <int>
#> 1:                                         649000         Official         817
#> 2:                                        1170000         Official         417
#>    SAconFacMeasLive SAauxVarTot SAauxVarValue SAauxVarName SAauxVarUnit
#>               <num>       <num>         <num>       <char>       <char>
#> 1:               NA          NA            NA                          
#> 2:               NA          NA            NA                          

DE <- data.table::data.table(DEid = c(1, 2, 3, 4), SDid = c(1, 2, 3, 4))
SD <- data.table::data.table(SDid = c(1, 2, 3, 4), TEid = c(1, 2, 3, 4))
TE <- data.table::data.table(SDid = c(1, 2, 3, 4), TEid = c(1, 2, 3, 4))
VS <- data.table::data.table(TEid = c(1, 2, 3, 4), VSid = c(1, 2, 3, 4))
LE <- data.table::data.table(VSid = 1:5, LEid = 1:5, value = c(10, 20, 3, 4, 6))
tblsSprat <- list( DE = DE ,SD = SD, TE = TE, VS = VS, LE = LE )

RDBEScore:::lowerTblData("TEid", c(4), tblsSprat, "LE", TRUE)
#> TEid: 4
#> VSid: 4
#>     TEid  LEid  VSid value
#>    <num> <int> <int> <num>
#> 1:     4     4     4     4
```
