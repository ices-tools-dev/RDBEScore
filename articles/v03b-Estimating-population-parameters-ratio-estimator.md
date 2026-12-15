# 03b Estimating population parameters: ratio estimator

## Introduction

Countries raise their commercial samples in different ways. Some pool
all sampled hauls and raise them directly to the landings. Others raise
hauls to the trip by the number of hauls, trips to the vessel by trip
landings, and so on. This vignette shows how to do any of these with one
function,
[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md),
by choosing the raising method **per stage** of the sampling hierarchy.

Hierarchy 1 is sampled top-down: design stratum (DE), vessel (VS), trip
(FT), haul (FO), species selection (SS), sample (SA) and fish (BV, FM).
Raising goes the other way:

1.  **Within the sample**, the measured fish are raised to the catch
    fraction of the haul, by default by the sampled weight
    (`SAtotalWtMes / SAsampWtMes`).
2.  **At every stage**, the sampled units are raised to their parent
    unit (hauls to their trip, trips to their vessel, vessels to the DE
    stratum) with a factor. The method of each stage is your choice.
3.  **At the DE stratum**, the result is optionally calibrated to a
    total of the DE stratum (`DEauxVarTot`).
4.  **To your own totals**, optionally, for example landings from CL by
    quarter and métier, with strata you choose.

The factors of all stages are multiplied, so each sample gets one weight
`wStages`. The estimate of numbers at age is the sum of `wStages` times
the numbers at age in the samples.

The same functions work for all hierarchies, see [Hierarchy
2](#hierarchy-2), [Hierarchy 5](#hierarchy-5), [Hierarchy
7](#hierarchy-7), [Hierarchy 13](#hierarchy-13), [Temporal
events](#temporal-events), [Hierarchy 4](#hierarchy-4), [Hierarchy
6](#hierarchy-6) and [Locations](#locations) below.

``` r

library(RDBEScore)
library(data.table)
#> 
#> Attaching package: 'data.table'
#> The following object is masked from 'package:base':
#> 
#>     %notin%
```

## The example data

`H1StageRaisingExample` is a small simulated hierarchy 1 object for
plaice (PLE). Because it is simulated, the true numbers at age of the
whole population are known, in `H1StageRaisingTruth`.

There are 4 vessels with 2 trips each and 6 hauls per trip. The sampling
is deliberately uneven: the two vessels that catch young plaice had only
1 haul sampled per trip, the two vessels that catch old plaice had all 6
hauls sampled.

``` r

H1StageRaisingExample$FO[, .(hauls = .N, sampled = sum(FOsamp == "Y")),
                         by = .(FTid)]
#>     FTid hauls sampled
#>    <int> <int>   <int>
#> 1:     1     6       1
#> 2:     2     6       1
#> 3:     3     6       1
#> 4:     4     6       1
#> 5:     5     6       6
#> 6:     6     6       6
#> 7:     7     6       6
#> 8:     8     6       6
H1StageRaisingExample$DE[, .(DEstratumName, DEauxVarTot, DEauxVarName,
                             DEauxVarUnit)]
#>    DEstratumName DEauxVarTot DEauxVarName DEauxVarUnit
#>           <char>       <num>       <char>       <char>
#> 1:             U    6055.894       LandWt           kg
```

## A raising scheme

A scheme says how each stage is raised. It is built with
[`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md),
one
[`stageRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/stageRaising.md)
per stage and one
[`deRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/deRaising.md).
Stages that are not given are pooled (`"none"`). SS is always 1: a
species list with more species gets no extra weight.

At each stage, the units are grouped by parent and design stratum
(`XXstratumName`). For a group $`h`$, $`s_h`$ is the set of its sampled
units and $`n_h`$ their number. Each sampled unit $`i \in s_h`$ gets a
factor $`f_i`$:

| method | factor $`f_i`$ | in words | fields used |
|----|----|----|----|
| `"none"` | $`1`$ | units pooled |  |
| `"count"` | $`N_h / n_h`$ | units in the group / sampled units | $`N_h`$ = `XXnumTotal` |
| `"aux"` | $`X_h / \sum_{j \in s_h} x_j`$ | aux total / sum of aux of the sampled units | $`X_h`$ = `XXauxVarTot`, $`x_j`$ = `XXauxVarValue` |
| `"ratio"` | $`T_h / \sum_{j \in s_h} v_j`$ | total / sum of value | any columns you name, or a function for $`v`$ |
| `"external"` | $`T_h / \sum_{j \in s_h} v_j`$ | total / sum of value | your own tables via [`externalAux()`](https://ices-tools-dev.github.io/RDBEScore/reference/externalAux.md) |
| `"prob"` | $`1 / \pi_i`$ | 1 / inclusion probability | $`\pi_i`$ = `XXincProb` |

*count* and *aux* are presets of *ratio*: *count* is $`T_h = N_h`$ with
$`v_j = 1`$. The selection method (`XXselectMeth`) is never used to
compute a factor, it is only logged.

The factors are multiplied along the path, so each lowest-level sample
$`k`$ gets one weight, for example in hierarchy 1

``` math
w_k = f_{VS} \, f_{FT} \, f_{FO}
```

(SS is always 1). With $`y_{k,a}`$ the numbers at age $`a`$ in sample
$`k`$, raised within the sample, the estimate for domain $`d`$ in DE
stratum $`H`$ is

``` math
\hat N_{d,a} = r_H \sum_{k \in d} w_k \, y_{k,a}
```

with $`r_H = 1`$ for `deRaising("none")`, and for `deRaising("ratio")`

``` math
r_H = \frac{T_H}{\sum_{k \in H} w_k \, x_k}
```

where $`T_H`$ is `DEauxVarTot` and $`x_k`$ the same quantity measured on
the samples (by default the live weight of the species in sample $`k`$).

Within the sample, $`y_{k,a} = f_k \, m_{k,a}`$ with $`m_{k,a}`$ the
fish measured and $`f_k`$ the within-sample factor of
[`sampleRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/sampleRaising.md).
The auxiliary is scaled the same way, $`x_k = f_k \, m_k`$, so the ratio
compares like with like.

In the result of
[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md),
$`f_k`$ is `fSample`, $`x_k`$ is `xSample` and $`w_k`$ is `wStages` (all
in `samples`), $`r_H`$ is `rDE` (in `ratios$DE`), $`r_g`$ is `rTotals`
(in `ratios$totals`) and $`y_{k,a}`$ is `yN` (in `fishBySample`).

With your own totals
([`totalsRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/totalsRaising.md)),
a second ratio follows per totals stratum $`g`$:

``` math
r_g = \frac{T_g}{\sum_{k \in g} w_k \, r_{H(k)} \, x_k}, \qquad
\hat N_{d,a} = \sum_{k \in d} w_k \, r_{H(k)} \, r_{g(k)} \, y_{k,a}
```

Here, hauls are raised to the trip by counts, trips and vessels are
pooled, and the DE step is a ratio to the landed live weight in DE:

``` r

countHaulsScheme <- raisingScheme(
  FO = stageRaising("count"),
  DE = deRaising("ratio", total = "DEauxVarTot",
                 value = "speciesLiveWeight", at = "SA"))
countHaulsScheme
#> RDBES raising scheme (hierarchy 1)
#>   SA (within sample): weight
#>   SS: always 1
#>   VS: none
#>   FT: none
#>   FO: count | total: FOnumTotal | value: 1 | strata: FOstratumName
#>   DE: ratio | total: DEauxVarTot | value: speciesLiveWeight at SA | strata: DEstratumName
```

## Running the estimation

``` r

H1Estimate <- doRatioEstimation(H1StageRaisingExample, species = 127143,
                                raising = countHaulsScheme,
                                target = "Age", plusGroup = 8)
H1Estimate
#> RDBES stage-wise estimate (hierarchy 1)
#>   species: 127143 | target: Age 
#> RDBES raising scheme (hierarchy 1)
#>   SA (within sample): weight
#>   SS: always 1
#>   VS: none
#>   FT: none
#>   FO: count | total: FOnumTotal | value: 1 | strata: FOstratumName
#>   DE: ratio | total: DEauxVarTot | value: speciesLiveWeight at SA | strata: DEstratumName
#>   domains estimated: 4 | by year x quarter x area x metier6 
#>   SOP range: 1 - 1 
#>   log: assumption = 3, info = 4 (see $log)
#>   invalid ICES codes: 0 
#> 
#> Elements (one row per ...):
#>   $estimates      domain x age                                     32 rows
#>   $domains        domain                                           4 rows
#>   $ratios$DE      DE stratum                                       1 rows
#>   $ratios$totals  totals stratum                                   - rows
#>   $samples        lowest-level sample (SA)                         28 rows
#>   $stageUnits     sampled unit, one table per stage (VS, FT, FO)   
#>   $fishBySample   sample x age                                     249 rows
#>   $byStratum      domain x DE stratum x age                        46 rows
#>   $log            log entry                                        7 rows
#>   What each column means: ratioOutputGuide()
#> 
#> First rows of $estimates:
#>      year quarter   area           metier6   age        N meanWeight_g
#>     <int>   <int> <char>            <char> <num>    <num>        <num>
#>  1:  2024       1 27.4.a OTB_DEF_70-99_0_0     1 129.4257     34.38467
#>  2:  2024       1 27.4.a OTB_DEF_70-99_0_0     2 242.6299    115.70468
#>  3:  2024       1 27.4.a OTB_DEF_70-99_0_0     3 638.4281    273.00466
#>  4:  2024       1 27.4.a OTB_DEF_70-99_0_0     4 375.0347    448.59192
#>  5:  2024       1 27.4.a OTB_DEF_70-99_0_0     5 314.7634    569.05339
#>  6:  2024       1 27.4.a OTB_DEF_70-99_0_0     6 416.5173    676.97855
#>  7:  2024       1 27.4.a OTB_DEF_70-99_0_0     7 171.6439    841.46520
#>  8:  2024       1 27.4.a OTB_DEF_70-99_0_0     8 469.1934   1010.23501
#>  9:  2024       1 27.4.b OTB_DEF_70-99_0_0     1 231.4606     40.98053
#> 10:  2024       1 27.4.b OTB_DEF_70-99_0_0     2 461.7541    135.23022
#>     meanLength_mm totalWeight_kg nFish
#>             <num>          <num> <num>
#>  1:      151.0839       4.450261     6
#>  2:      223.6356      28.073410    16
#>  3:      293.3230     174.293847    39
#>  4:      343.8517     168.237516    37
#>  5:      373.5271     179.117158    40
#>  6:      396.4248     281.973260    55
#>  7:      426.9992     144.432329    25
#>  8:      449.6894     473.995641    62
#>  9:      154.8875       9.485380     7
#> 10:      234.7933      62.443113    23
```

The species is given as its AphiaID (WoRMS), here `127143` for plaice,
as in `SAspeCode` and in the species list. FAO codes are not accepted,
because the zero and NA rows added by
[`generateZerosUsingSL()`](https://ices-tools-dev.github.io/RDBEScore/reference/generateZerosUsingSL.md)
and
[`generateNAsUsingSL()`](https://ices-tools-dev.github.io/RDBEScore/reference/generateNAsUsingSL.md)
carry the AphiaID only.

The coded fields (selection methods, catch category, presentation and
others) are checked against the ICES code lists packaged with RDBEScore,
so no internet access is needed. A value that is not in the lists gives
a warning and is listed in `H1Estimate$codeCheck`, but it does not stop
the estimation, because the ICES lists can change after the data were
uploaded. `checkCodes = FALSE` skips the check.

The result is a list of tables, each named by what one row of it is.
Printing the result lists them. The estimates are per domain (year,
quarter, area and métier by default) and age:

``` r

head(H1Estimate$estimates)
#>     year quarter   area           metier6   age        N meanWeight_g
#>    <int>   <int> <char>            <char> <num>    <num>        <num>
#> 1:  2024       1 27.4.a OTB_DEF_70-99_0_0     1 129.4257     34.38467
#> 2:  2024       1 27.4.a OTB_DEF_70-99_0_0     2 242.6299    115.70468
#> 3:  2024       1 27.4.a OTB_DEF_70-99_0_0     3 638.4281    273.00466
#> 4:  2024       1 27.4.a OTB_DEF_70-99_0_0     4 375.0347    448.59192
#> 5:  2024       1 27.4.a OTB_DEF_70-99_0_0     5 314.7634    569.05339
#> 6:  2024       1 27.4.a OTB_DEF_70-99_0_0     6 416.5173    676.97855
#>    meanLength_mm totalWeight_kg nFish
#>            <num>          <num> <num>
#> 1:      151.0839       4.450261     6
#> 2:      223.6356      28.073410    16
#> 3:      293.3230     174.293847    39
#> 4:      343.8517     168.237516    37
#> 5:      373.5271     179.117158    40
#> 6:      396.4248     281.973260    55
```

What belongs to a whole domain, such as the estimated live weight of the
species, the sum-of-products check and the sample counts, is in
`H1Estimate$domains`:

``` r

H1Estimate$domains
#> Key: <year, quarter, area, metier6>
#>     year quarter   area           metier6 liveWeightEst_kg liveWeightSampled_kg
#>    <int>   <int> <char>            <char>            <num>                <num>
#> 1:  2024       1 27.4.a OTB_DEF_70-99_0_0         1454.584             1334.046
#> 2:  2024       1 27.4.b OTB_DEF_70-99_0_0         1491.054             1367.494
#> 3:  2024       2 27.4.a OTB_DEF_70-99_0_0         1450.974             1330.736
#> 4:  2024       2 27.4.b OTB_DEF_70-99_0_0         1659.282             1521.782
#>    rApplied       SOP weightCoverage nSamples nVessels nTrips nHauls
#>       <num>     <num>          <num>    <int>    <int>  <int>  <int>
#> 1: 1.090355 0.9999931              1        7        2      2      7
#> 2: 1.090355 0.9999983              1        7        2      2      7
#> 3: 1.090355 1.0000033              1        7        2      2      7
#> 4: 1.090355 1.0000004              1        7        2      2      7
```

The DE ratios are in `H1Estimate$ratios$DE`, the samples with their
factors in `H1Estimate$samples`.

Assumptions and exclusions are collected in the log:

``` r

H1Estimate$log[, .(step, level, message, n)]
#>                    step      level
#>                  <char>     <char>
#> 1:       getSampleUnits       info
#> 2:   expandWithinSample       info
#> 3: getStageWeights (VS) assumption
#> 4: getStageWeights (FT) assumption
#> 5: getStageWeights (FO) assumption
#> 6:            raiseToDE       info
#> 7:            raiseToDE       info
#>                                                             message     n
#>                                                              <char> <int>
#> 1:                         Lowest-level SA of 127143 (Lan) included    28
#> 2:                                          classWidth set to 10 mm    NA
#> 3:  Factors from method 'none', selection method(s) CENSUS not used     4
#> 4:  Factors from method 'none', selection method(s) CENSUS not used     8
#> 5: Factors from method 'count', selection method(s) SRSWOR not used    28
#> 6:                 DE ratio per DEstratumName with x measured on SA     1
#> 7:                                                Domains estimated     4
```

## The steps one by one

[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md)
runs a chain of exported functions. Each can be run on its own to
inspect what happens.

**1. Sample units.** One row per lowest-level SA (the SA with no
sub-sample below it), with its path through the hierarchy, its domain,
the factor within the sample `fSample` and its live weight `xSample`
(kg).

``` r

sampleUnits <- getSampleUnits(H1StageRaisingExample, species = 127143)
head(sampleUnits[, .(SAid, FOid, FTid, VSid, quarter, area, fSample,
                     xSample, include)])
#>     SAid  FOid  FTid  VSid quarter   area  fSample xSample include
#>    <num> <int> <int> <int>   <int> <char>    <num>   <num>  <lgcl>
#> 1:     1     1     1     1       1 27.4.a 3.787681  38.801    TRUE
#> 2:     2     7     2     1       2 27.4.a 4.596031  52.335    TRUE
#> 3:     3    13     3     2       1 27.4.b 5.727391  57.251    TRUE
#> 4:     4    19     4     2       2 27.4.b 6.188126  66.708    TRUE
#> 5:     5    25     5     3       1 27.4.a 8.398346 246.735    TRUE
#> 6:     6    26     5     3       1 27.4.a 5.070123 131.230    TRUE
```

**2. Expansion within the sample.** Numbers (and weights and lengths) at
age of each sample, raised to the catch fraction it represents.

``` r

fishBySample <- expandWithinSample(H1StageRaisingExample, sampleUnits,
                                   target = "Age")
head(fishBySample[, .(SAid, class, yN, yW_g)])
#>     SAid class        yN       yW_g
#>    <num> <num>     <num>      <num>
#> 1:     1     1 18.938403   653.3749
#> 2:     1     2 26.513764  2939.9977
#> 3:     1     3 75.753612 21255.3272
#> 4:     1     4 22.726084 10374.8359
#> 5:     1     5  7.575361  3577.0856
#> 6:     2     1 22.980153   975.7373
```

**3. Unit tables and stage factors.**
[`getUnitTable()`](https://ices-tools-dev.github.io/RDBEScore/reference/getUnitTable.md)
returns all units of one stage, including sampled hauls in which no
plaice was found.
[`computeStageFactors()`](https://ices-tools-dev.github.io/RDBEScore/reference/computeStageFactors.md)
is the engine that computes the factor of every sampled unit.

``` r

hauls <- getUnitTable(H1StageRaisingExample, "FO")
head(hauls[, .(FOid, FTid, FOstratumName, FOnumTotal, FOnumSamp, sampled)])
#>     FOid  FTid FOstratumName FOnumTotal FOnumSamp sampled
#>    <int> <int>        <char>      <int>     <int>  <lgcl>
#> 1:     1     1             U          6         1    TRUE
#> 2:     2     1             U          6         1   FALSE
#> 3:     3     1             U          6         1   FALSE
#> 4:     4     1             U          6         1   FALSE
#> 5:     5     1             U          6         1   FALSE
#> 6:     6     1             U          6         1   FALSE
haulFactors <- computeStageFactors(hauls, id = "FOid",
                                   by = c("FTid", "FOstratumName"),
                                   total = "FOnumTotal",
                                   sampled = "sampled")
unique(haulFactors[, .(FTid, n, total, fStage)])
#> Key: <FTid>
#>     FTid     n total fStage
#>    <int> <int> <num>  <num>
#> 1:     1     1     6      6
#> 2:     2     1     6      6
#> 3:     3     1     6      6
#> 4:     4     1     6      6
#> 5:     5     6     6      1
#> 6:     6     6     6      1
#> 7:     7     6     6      1
#> 8:     8     6     6      1
```

Trips of the young vessels have 1 sampled haul out of 6, so each sampled
haul counts 6 times. Trips of the old vessels have all hauls sampled, so
the factor is 1.

**4. Stage weights.** The factors of all stages, multiplied into one
weight `wStages` per sample.

``` r

stageWeights <- getStageWeights(H1StageRaisingExample, sampleUnits,
                                countHaulsScheme)
unique(stageWeights[, .(VSid, FTid, f_VS, f_FT, f_FO, wStages)])
#>     VSid  FTid  f_VS  f_FT  f_FO wStages
#>    <int> <int> <num> <num> <num>   <num>
#> 1:     1     1     1     1     6       6
#> 2:     1     2     1     1     6       6
#> 3:     2     3     1     1     6       6
#> 4:     2     4     1     1     6       6
#> 5:     3     5     1     1     1       1
#> 6:     3     6     1     1     1       1
#> 7:     4     7     1     1     1       1
#> 8:     4     8     1     1     1       1
```

**5. Raising to the DE stratum.** Weighted sums per DE stratum, domain
and age, with the DE ratio `DEauxVarTot / sum(w x)`.

``` r

raisedToDE <- raiseToDE(fishBySample, stageWeights, H1StageRaisingExample)
attr(raisedToDE, "deRatios")   # rDE = total / xWeightedStratum
#>    DEstratumName      rDE    total xWeightedStratum
#>           <char>    <num>    <num>            <num>
#> 1:             U 1.090355 6055.894         5554.058
```

When the scheme has totals of your own,
`raiseToTotals(raisedToDE, fishBySample, stageWeights, H1StageRaisingExample)`
follows (see [Raising to your own totals](#own-totals)).

**6. Summary.** Numbers, mean weight and mean length per domain and age,
and per domain the estimated live weight and the sum-of-products check.

``` r

head(summariseRatioEstimates(raisedToDE, plusGroup = 8))
#>     year quarter   area           metier6   age        N meanWeight_g
#>    <int>   <int> <char>            <char> <num>    <num>        <num>
#> 1:  2024       1 27.4.a OTB_DEF_70-99_0_0     1 129.4257     34.38467
#> 2:  2024       1 27.4.a OTB_DEF_70-99_0_0     2 242.6299    115.70468
#> 3:  2024       1 27.4.a OTB_DEF_70-99_0_0     3 638.4281    273.00466
#> 4:  2024       1 27.4.a OTB_DEF_70-99_0_0     4 375.0347    448.59192
#> 5:  2024       1 27.4.a OTB_DEF_70-99_0_0     5 314.7634    569.05339
#> 6:  2024       1 27.4.a OTB_DEF_70-99_0_0     6 416.5173    676.97855
#>    meanLength_mm totalWeight_kg nFish
#>            <num>          <num> <num>
#> 1:      151.0839       4.450261     6
#> 2:      223.6356      28.073410    16
#> 3:      293.3230     174.293847    39
#> 4:      343.8517     168.237516    37
#> 5:      373.5271     179.117158    40
#> 6:      396.4248     281.973260    55
summariseRatioDomains(raisedToDE)
#> Key: <year, quarter, area, metier6>
#>     year quarter   area           metier6 liveWeightEst_kg liveWeightSampled_kg
#>    <int>   <int> <char>            <char>            <num>                <num>
#> 1:  2024       1 27.4.a OTB_DEF_70-99_0_0         1454.584             1334.046
#> 2:  2024       1 27.4.b OTB_DEF_70-99_0_0         1491.054             1367.494
#> 3:  2024       2 27.4.a OTB_DEF_70-99_0_0         1450.974             1330.736
#> 4:  2024       2 27.4.b OTB_DEF_70-99_0_0         1659.282             1521.782
#>    rApplied       SOP weightCoverage nSamples nVessels nTrips nHauls
#>       <num>     <num>          <num>    <int>    <int>  <int>  <int>
#> 1: 1.090355 0.9999931              1        7        2      2      7
#> 2: 1.090355 0.9999983              1        7        2      2      7
#> 3: 1.090355 1.0000033              1        7        2      2      7
#> 4: 1.090355 1.0000004              1        7        2      2      7
```

## Why the method per stage matters

The sampled hauls are not spread evenly: old-fish vessels are sampled
six times more heavily than young-fish vessels. Pooling the hauls lets
the old fish dominate. Raising hauls by counts, or by an auxiliary
variable, corrects for that.

``` r

comparedSchemes <- list(
  pooled = raisingScheme(DE = deRaising("ratio")),
  countHauls = countHaulsScheme,
  auxChain = raisingScheme(FO = stageRaising("aux"),
                           FT = stageRaising("aux"),
                           DE = deRaising("ratio")),
  countAll = raisingScheme(FO = stageRaising("count"),
                           FT = stageRaising("count"),
                           VS = stageRaising("count")))

meanAge <- function(estimates) estimates[, sum(age * N) / sum(N)]
comparison <- rbindlist(lapply(names(comparedSchemes), function(schemeName) {
  estimate <- doRatioEstimation(H1StageRaisingExample, species = 127143,
                                raising = comparedSchemes[[schemeName]])
  data.table(scheme = schemeName, meanAge = meanAge(estimate$estimates),
             totalN = sum(estimate$estimates$N))
}))
rbind(data.table(scheme = "truth", meanAge = meanAge(H1StageRaisingTruth),
                 totalN = sum(H1StageRaisingTruth$N)),
      comparison)
#>        scheme  meanAge    totalN
#>        <char>    <num>     <num>
#> 1:      truth 4.296596 13365.000
#> 2:     pooled 5.588193  9689.268
#> 3: countHauls 4.622277 12239.733
#> 4:   auxChain 4.375714 13132.832
#> 5:   countAll 4.622277 11225.458
```

- **pooled** over-estimates the mean age by more than a year and
  under-estimates the numbers, because old fish are heavier.
- **countHauls** removes most of that error.
- **auxChain** uses the landed weight of each haul and trip, which
  follows the catch even more closely.
- **countAll** has no DE ratio, so its level depends only on the sampled
  hauls. It is the design-based expansion.

This is one simulated data set, so the differences between the corrected
schemes are partly chance. The pooling error is not: it comes from the
sampling design.

## Other options

**Any columns, or a function.** With `"ratio"` you name the total and
the value. The value may be a function of the unit table, for example
days at sea:

``` r

daysAtSea <- function(u) {
  as.numeric(as.Date(u$FTarvDate) - as.Date(u$FTdepDate)) + 1
}
stageRaising("ratio", total = "FTauxVarTot", value = daysAtSea)
```

**External auxiliary information.** Values or totals that are not in the
upload, such as logbook landings or national statistics, can be given as
a table with key columns:

``` r

logbook <- data.frame(FTid = H1StageRaisingExample$FT$FTid,
                      landKg = H1StageRaisingExample$FT$FTauxVarValue)
logbookScheme <- raisingScheme(
  FT = stageRaising("external", total = "FTauxVarTot",
                    value = externalAux(logbook, by = "FTid",
                                        col = "landKg")),
  FO = stageRaising("count"),
  DE = deRaising("ratio"))
logbookScheme
#> RDBES raising scheme (hierarchy 1)
#>   SA (within sample): weight
#>   SS: always 1
#>   VS: none
#>   FT: external | total: FTauxVarTot | value: external 'landKg' by FTid | strata: FTstratumName
#>   FO: count | total: FOnumTotal | value: 1 | strata: FOstratumName
#>   DE: ratio | total: DEauxVarTot | value: speciesLiveWeight at SA | strata: DEstratumName
```

**Reported inclusion probabilities.** `stageRaising("prob")` uses
`1 / XXincProb` as reported.

**Strata.** By default every stage is raised within its design stratum.
`strata = NULL` pools the strata of a parent, and another column of the
stage table can be named instead.

**The DE step.** `deRaising("none")` takes the weighted sum as the
estimate. Every stage must then be raised to its population, unless the
scheme has totals. With `at = "FT"` (or `"FO"`, `"VS"`) the DE ratio
uses a quantity measured on trips (hauls, vessels), and sampled units
without the species stay in the sum. Every stage below `at` must then be
raised, otherwise x covers whole trips while the numbers cover only
their sampled hauls.

**The within-sample factor.** `SA = sampleRaising("weight")` is the
default (`SAtotalWtMes / SAsampWtMes`). `"count"` uses
`SAnumTotal / SAnumSamp`, and `"none"` takes the measured fish as they
are. The x of the DE or totals ratio can be `"speciesLiveWeight"`
(default), `"fishWeight"` (the summed weight of the fish counted) or
`"fishCount"`.

## Raising to your own totals

The DE total covers the sampling frame. Often you also have totals that
the frame does not, such as all landings in CL, or effort in CE. A
[`totalsRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/totalsRaising.md)
step raises the estimate to them, after the DE step.
[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md)
then runs
[`raiseToTotals()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToTotals.md)
after
[`raiseToDE()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToDE.md).
It applies the totals ratio to every sample before summing per domain,
because a totals stratum can cut across domains and DE strata. You
supply the totals as a table, and its key columns are the strata. They
can be any column the samples carry: the domain variables, an SA column
such as `SAcommCat`, or a column of a stage table.

Here the landings in CL are summed per quarter, area and métier:

``` r

CLlandings <- H1StageRaisingExample$CL[, .(kg = sum(CLoffWeight)),
                                        by = .(quarter = CLquar,
                                               area = CLarea,
                                               metier6 = CLmetier6)]
CLlandings
#>    quarter   area           metier6       kg
#>      <int> <char>            <char>    <num>
#> 1:       1 27.4.a OTB_DEF_70-99_0_0 1493.073
#> 2:       2 27.4.a OTB_DEF_70-99_0_0 1474.540
#> 3:       1 27.4.b OTB_DEF_70-99_0_0 1514.707
#> 4:       2 27.4.b OTB_DEF_70-99_0_0 1573.574
totalsScheme <- raisingScheme(
  FO = stageRaising("count"),
  DE = deRaising("ratio"),
  totals = totalsRaising(externalAux(CLlandings,
                                     by = c("quarter", "area", "metier6"),
                                     col = "kg")))
totalsScheme
#> RDBES raising scheme (hierarchy 1)
#>   SA (within sample): weight
#>   SS: always 1
#>   VS: none
#>   FT: none
#>   FO: count | total: FOnumTotal | value: 1 | strata: FOstratumName
#>   DE: ratio | total: DEauxVarTot | value: speciesLiveWeight at SA | strata: DEstratumName
#>   totals: ratio | total: external 'kg' by quarter + area + metier6 | value: speciesLiveWeight at SA | strata: quarter x area x metier6
H1EstimateTotals <- doRatioEstimation(H1StageRaisingExample,
                                      species = 127143,
                                      raising = totalsScheme)
H1EstimateTotals$ratios$totals
#>    quarter   area           metier6   rTotals    total xWeightedStratum nUnits
#>     <char> <char>            <char>     <num>    <num>            <num>  <int>
#> 1:       1 27.4.a OTB_DEF_70-99_0_0 1.0264608 1493.073         1454.584      7
#> 2:       1 27.4.b OTB_DEF_70-99_0_0 1.0158635 1514.707         1491.054      7
#> 3:       2 27.4.a OTB_DEF_70-99_0_0 1.0162412 1474.540         1450.974      7
#> 4:       2 27.4.b OTB_DEF_70-99_0_0 0.9483461 1573.574         1659.282      7
```

In this simulated object the DE total equals the CL landings, so the
totals ratios are near 1. They adjust each quarter × area cell to its
own landings, where the DE ratio used one factor for the whole stratum.
Because every cell lies inside the one DE stratum, the DE ratio cancels:
the result is the same without it. The DE step matters when a totals
stratum spans several DE strata, and the totals step matters most when
the frame covers only part of the landings.

The run stops when a totals stratum has samples but no row in your
table, which usually means codes that do not match (for example `27.4`
against `27.4.a`). A total without samples is logged and not raised.

Direct raising by size category, with no stage factors and no scaling
within the sample, is one combination of these options:

``` r

CLbySizeCat <- myCL[, .(kg = sum(CLoffWeight)),
                    by = .(quarter = CLquar, area = CLarea,
                           metier6 = CLmetier6, SAcommCat = CLsizeCat)]
raisingScheme(
  SA = sampleRaising("none"),
  totals = totalsRaising(
    externalAux(CLbySizeCat,
                by = c("quarter", "area", "metier6", "SAcommCat"),
                col = "kg"),
    value = "fishWeight"))
```

Per stratum and size category $`c`$ this gives
$`\hat N_a = \sum_c n_{a,c} \, W_c / \sum_{j \in c} \mathrm{wt}_j`$: the
landed weight of the category divided by the weight of the measured
fish, times the fish of age $`a`$ among them.

## Hierarchy 2

Hierarchy 2 is at-sea sampling without the vessel stage: design stratum
(DE), trip (FT), fishing operation (FO), species selection (SS) and
sample (SA). Trips are sampled directly in SD, so FT is raised to the DE
stratum. `FTnumTotal` is the number of trips in the population of the FT
stratum. The vessel of a trip is in VD, through the `VDid` of FT.

The scheme names FT and FO and says `hierarchy = 2`:

``` r

# Trips and hauls counted, then a ratio to the DE total
H2Scheme <- raisingScheme(FT = stageRaising("count"),
                     FO = stageRaising("count"),
                     DE = deRaising("ratio"),
                     hierarchy = 2)
H2Estimate <- doRatioEstimation(myH2Object, species = 127143,
                                raising = H2Scheme)
```

Domains come from FO, as in hierarchy 1. The sample counts in the
`domains` table are `nTrips` and `nHauls`. Naming VS in an H2 scheme
stops.

## Hierarchy 5

Hierarchy 5 is onshore sampling: design stratum (DE), onshore event (OS,
for example an auction day or a port day), landing event (LE), species
selection (SS) and sample (SA). FT is optional under LE. When the SS
records link to FT, FT is a third raising stage (OS, LE, FT).

The functions are the same. Only the stage names change, and the scheme
must say `hierarchy = 5`:

``` r

# Auction days counted within their OS stratum, landing events counted
# per auction day, then a ratio to the DE total
H5Scheme <- raisingScheme(OS = stageRaising("count"),
                     LE = stageRaising("count"),
                     DE = deRaising("ratio"),
                     hierarchy = 5)
H5Estimate <- doRatioEstimation(myH5Object, species = 127143,
                                raising = H5Scheme)

# Landing events raised by their landed weight
raisingScheme(OS = stageRaising("count"), LE = stageRaising("aux"),
              hierarchy = 5)

# With FT under LE
raisingScheme(OS = stageRaising("count"), LE = stageRaising("count"),
              FT = stageRaising("count"), hierarchy = 5)
```

What differs from hierarchy 1:

- The domain date is `LEdate`, else `FTarvDate` (when FT is used), else
  `OSsamDate`. Area, rectangle and métier come from LE when the SA value
  is blank.
- VD fields can be used at LE (through the `VDid` of LE, as at VS in
  hierarchy 1), for example `value = "VDlen"`.
- The sample counts in the `domains` table are `nOnshoreEvents`,
  `nLandingEvents` and, with FT, `nTrips`.
- If the data use FT and the scheme does not name it, FT is pooled
  (`"none"`) and this is logged. A scheme that names FT on data without
  FT stops, and so do data where some SS records link to LE and others
  to FT.

## Hierarchy 7

Hierarchy 7 is onshore sampling without trips: design stratum (DE),
onshore event (OS), species selection (SS) and sample (SA). OS is the
only raising stage. LE is not a sampling unit here. It hangs under SS
(`LE$SSid`) and says when, where and with which métier the sampled
landing was caught.

``` r

# Onshore events counted within their OS stratum, then a ratio to the DE
# total
H7Scheme <- raisingScheme(OS = stageRaising("count"), DE = deRaising("ratio"),
                     hierarchy = 7)
H7Estimate <- doRatioEstimation(myH7Object, species = 127143,
                                raising = H7Scheme)
```

- The domain date is `LEdate`, else `OSsamDate`. Area, rectangle and
  métier come from LE when the SA value is blank. More than one LE per
  SS is logged, and the first LE is used.
- Without LE, area and métier come from SA only, and are NA when SA is
  blank.
- The sample count in the `domains` table is `nOnshoreEvents`.

## Hierarchy 13

Hierarchy 13 is at-sea sampling of hauls without vessels or trips:
design stratum (DE), fishing operation (FO), species selection (SS) and
sample (SA). FO is the only raising stage, and `FOnumTotal` is the
number of hauls in the population of the FO stratum.

``` r

H13Scheme <- raisingScheme(FO = stageRaising("count"), DE = deRaising("ratio"),
                      hierarchy = 13)
H13Estimate <- doRatioEstimation(myH13Object, species = 127143,
                                 raising = H13Scheme)
```

Domains come from FO, as in hierarchy 1, but there is no `FTarvDate` to
fall back on. The sample count in the `domains` table is `nHauls`.

## Temporal events: hierarchies 3, 8 and 10

A temporal event (TE) is a period that is sampled, for example a week.
It is a stage like any other, with `TEnumTotal`, `TEnumSamp`,
`TEstratumName` and the auxiliary fields, and it gives no domain.

| Hierarchy | Stages               | Domains from |
|-----------|----------------------|--------------|
| 3         | TE \> VS \> FT \> FO | FO           |
| 10        | VS \> TE \> FT \> FO | FO           |
| 8         | TE \> VS \> LE       | LE           |

In hierarchies 3 and 8 the vessels are sampled within a temporal event,
so `VSnumTotal` is the number of vessels in that period. In hierarchy 10
the temporal events are sampled within a vessel.

``` r

# Weeks counted within their TE stratum (for example a month), vessels
# counted per week, landing events counted per vessel
H8Scheme <- raisingScheme(TE = stageRaising("count"),
                     VS = stageRaising("count"),
                     LE = stageRaising("count"), hierarchy = 8)
H8Estimate <- doRatioEstimation(H8ExampleEE1, species = 126425,
                                raising = H8Scheme)
```

`"count"` divides by the sampled units found in the data, not by the
recorded `XXnumSamp`. In `H8ExampleEE1` some weeks have two vessel
records that each say `VSnumSamp = 1`. Their vessel factor is then
`VSnumTotal / 2`.

## Hierarchy 4

Hierarchy 4 is onshore sampling of trips: onshore event (OS), the trips
landed there (FT) and their landing events (LE). Domains come from LE:
the date is `LEdate`, else `FTarvDate`, else `OSsamDate`.

``` r

H4Scheme <- raisingScheme(OS = stageRaising("count"),
                     FT = stageRaising("count"),
                     LE = stageRaising("count"), hierarchy = 4)
```

## Hierarchy 6

Hierarchy 6 is onshore sampling of trips whose whole catch is landed and
whose area and gear are known: onshore event (OS), the trips landed
there (FT) and one fishing operation per trip (FO, with
`FOaggLev = "T"`). FO gives the area and métier of the sample. LE is
optional under FT (`LE$FTid`) and is not a sampling unit.

``` r

H6Scheme <- raisingScheme(OS = stageRaising("count"),
                     FT = stageRaising("count"),
                     FO = stageRaising("count"), hierarchy = 6)
```

- With one FO per trip, the FO factor is 1 under `"count"`.
- The domain date is `FOendDate`, else `FOstartDate`, `LEdate`,
  `FTarvDate`, `OSsamDate`. Area, rectangle and métier come from FO,
  else from LE, when the SA value is blank. More than one LE per trip is
  logged, and the first LE is used.
- The sample counts in the `domains` table are `nOnshoreEvents`,
  `nTrips` and `nFishingOperations`.

## Locations: hierarchies 9, 11 and 12

A location (LO) is a sampled place, for example a landing site. Below it
are temporal events (TE). Like TE, LO is raised as any other stage and
gives no domain.

| Hierarchy | Stages                        | Domains from             |
|-----------|-------------------------------|--------------------------|
| 12        | LO \> TE \> LE                | LE                       |
| 11        | LO \> TE \> FT, LE not raised | LE, else FT for the date |
| 9         | LO \> TE                      | LE linked to the sample  |

In hierarchy 11, LE is a mandatory table between FT and SS, but it is
not a sampling unit. It is kept on the path with factor 1, so all
sampled landing events of a trip together stand for the trip, and naming
LE in the scheme stops.

In hierarchy 9, SS hangs directly under TE. LE is not a sampling unit:
it links to the sample (`LE$SAid`) and SS, and gives the date, area and
métier. The LE of the sample is used first, then the LE of its top-level
SA, then an LE linked by SS only. Without LE there is no date in
hierarchy 9: quarter and month are NA, the log says so, and the year
comes from DE.

``` r

H9Scheme <- raisingScheme(LO = stageRaising("count"),
                     TE = stageRaising("count"), hierarchy = 9)
H12Scheme <- raisingScheme(LO = stageRaising("count"),
                      TE = stageRaising("count"),
                      LE = stageRaising("count"), hierarchy = 12)
H11Scheme <- raisingScheme(LO = stageRaising("count"),
                      TE = stageRaising("count"),
                      FT = stageRaising("count"), hierarchy = 11)
```

There is no package data for hierarchies 4, 9, 11 and 12. They are
tested on simulated data only.

## Migration of the former H8 sprat example

Earlier versions of this vignette estimated the numbers of sprat at
length and at age in the Estonian hierarchy 8 example (`H8ExampleEE1`)
with
[`addCLtoLowerCS()`](https://ices-tools-dev.github.io/RDBEScore/reference/addCLtoLowerCS.md)
and
[`doBVestimCANUM()`](https://ices-tools-dev.github.io/RDBEScore/reference/doBVestimCANUM.md).
These functions are deprecated and will be removed in a future release.
They pooled the measured fish of one stratum (area 27.3.d.28.1, métier
OTM_SPF_16-31_0_0 and the first or fourth quarter) and raised them to
the CL landings of that stratum:

``` r

strataListCS <- list(LEarea = "27.3.d.28.1",
                     LEmetier6 = "OTM_SPF_16-31_0_0",
                     TEstratumName = month.name[1:3],
                     SAspeCodeFAO = "SPR")
strataListCL <- list(CLarea = "27.3.d.28.1", CLquar = 1,
                     CLmetier6 = "OTM_SPF_16-31_0_0", CLspecFAO = "SPR")
biolCLQ1 <- addCLtoLowerCS(H8ExampleEE1, strataListCS, strataListCL,
                           combineStrata = TRUE, lowerHierarchy = "C",
                           CLfields = "CLoffWeight")
lenCANUMQ1 <- doBVestimCANUM(biolCLQ1, "sumCLoffWeight",
                             classUnits = "Lengthmm",
                             classBreaks = seq(70, 130, 10))
```

The same estimator in
[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md)
raises neither within the sample (`sampleRaising("none")`) nor between
stages. The weight of the measured fish is raised to the CL landings of
each domain (`totalsRaising(..., value = "fishWeight")`):

``` r

H8CLlandings <- H8ExampleEE1$CL[CLspecFAO == "SPR",
                                .(landedKg = sum(as.numeric(CLoffWeight))),
                                by = .(quarter = CLquar, area = CLarea,
                                       metier6 = CLmetier6)]
pooledToCLScheme <- raisingScheme(
  SA = sampleRaising("none"),
  totals = totalsRaising(externalAux(H8CLlandings,
                                     by = c("quarter", "area", "metier6"),
                                     col = "landedKg"),
                         value = "fishWeight"),
  hierarchy = 8)
pooledToCLScheme
#> RDBES raising scheme (hierarchy 8)
#>   SA (within sample): none
#>   SS: always 1
#>   TE: none
#>   VS: none
#>   LE: none
#>   DE: none
#>   totals: ratio | total: external 'landedKg' by quarter + area + metier6 | value: fishWeight at SA | strata: quarter x area x metier6
```

All strata of the CL table that have samples are raised. The tables
below show the stratum of the former example. The species is sprat,
AphiaID `126425`. Numbers at length in the first quarter:

``` r

H8LengthEstimate <- doRatioEstimation(H8ExampleEE1, species = 126425,
                                      raising = pooledToCLScheme,
                                      target = "Length", classWidth = 10,
                                      domainVars = c("quarter", "area",
                                                     "metier6"))
H8LengthEstimate$estimates[quarter == 1 & area == "27.3.d.28.1" &
                             metier6 == "OTM_SPF_16-31_0_0"]
#>    quarter        area           metier6 lengthClass_mm          N meanWeight_g
#>      <int>      <char>            <char>          <num>      <num>        <num>
#> 1:       1 27.3.d.28.1 OTM_SPF_16-31_0_0             70   219519.1     2.500000
#> 2:       1 27.3.d.28.1 OTM_SPF_16-31_0_0             80  3512305.4     3.628125
#> 3:       1 27.3.d.28.1 OTM_SPF_16-31_0_0             90  2963507.7     4.985185
#> 4:       1 27.3.d.28.1 OTM_SPF_16-31_0_0            100 17671286.5     7.500621
#> 5:       1 27.3.d.28.1 OTM_SPF_16-31_0_0            110 15476095.6     9.111348
#> 6:       1 27.3.d.28.1 OTM_SPF_16-31_0_0            120  7244129.9    12.230303
#> 7:       1 27.3.d.28.1 OTM_SPF_16-31_0_0            130   439038.2    13.650000
#>    meanLength_mm totalWeight_kg nFish
#>            <num>          <num> <num>
#> 1:      75.50000       548.7977     2
#> 2:      84.87500     12743.0830    32
#> 3:      93.25926     14773.6346    27
#> 4:     104.13043    132545.6247   161
#> 5:     113.34752    141008.0855   141
#> 6:     122.21212     88597.9035    66
#> 7:     132.50000      5992.8711     4
```

Numbers at age in the first and fourth quarters, with a plus group at
age 8:

``` r

H8AgeEstimate <- doRatioEstimation(H8ExampleEE1, species = 126425,
                                   raising = pooledToCLScheme,
                                   target = "Age", plusGroup = 8,
                                   domainVars = c("quarter", "area",
                                                  "metier6"))
H8AgeEstimate$estimates[quarter %in% c(1, 4) & area == "27.3.d.28.1" &
                          metier6 == "OTM_SPF_16-31_0_0"]
#>     quarter        area           metier6   age          N meanWeight_g
#>       <int>      <char>            <char> <num>      <num>        <num>
#>  1:       1 27.3.d.28.1 OTM_SPF_16-31_0_0     1  5817255.8     3.943396
#>  2:       1 27.3.d.28.1 OTM_SPF_16-31_0_0     2 18329843.8     7.529341
#>  3:       1 27.3.d.28.1 OTM_SPF_16-31_0_0     3 12951626.1     9.051695
#>  4:       1 27.3.d.28.1 OTM_SPF_16-31_0_0     4  2853748.1    13.750000
#>  5:       1 27.3.d.28.1 OTM_SPF_16-31_0_0     5  5268458.1    10.204167
#>  6:       1 27.3.d.28.1 OTM_SPF_16-31_0_0     6   987835.9    10.811111
#>  7:       1 27.3.d.28.1 OTM_SPF_16-31_0_0     7   768316.8    11.500000
#>  8:       1 27.3.d.28.1 OTM_SPF_16-31_0_0     8   548797.7    10.040000
#>  9:       4 27.3.d.28.1 OTM_SPF_16-31_0_0     0  1241905.5     3.804545
#> 10:       4 27.3.d.28.1 OTM_SPF_16-31_0_0     1  2145109.4     9.576316
#> 11:       4 27.3.d.28.1 OTM_SPF_16-31_0_0     2  6943380.5    10.383740
#> 12:       4 27.3.d.28.1 OTM_SPF_16-31_0_0     3  4628920.3    10.913415
#> 13:       4 27.3.d.28.1 OTM_SPF_16-31_0_0     4  2483810.9    12.093182
#> 14:       4 27.3.d.28.1 OTM_SPF_16-31_0_0     5  1467706.4    12.088462
#> 15:       4 27.3.d.28.1 OTM_SPF_16-31_0_0     6   733853.2    12.746154
#> 16:       4 27.3.d.28.1 OTM_SPF_16-31_0_0     7   338701.5    14.883333
#> 17:       4 27.3.d.28.1 OTM_SPF_16-31_0_0     8  1354805.9    11.362500
#>     meanLength_mm totalWeight_kg nFish
#>             <num>          <num> <num>
#>  1:      87.01887      22939.745    53
#>  2:     104.28743     138011.650   167
#>  3:     112.49153     117234.168   118
#>  4:     118.07692      39239.037    26
#>  5:     120.04167      53760.224    48
#>  6:     122.88889      10679.604     9
#>  7:     125.57143       8835.643     7
#>  8:     121.80000       5509.929     5
#>  9:      83.00000       4724.886    22
#> 10:     107.42105      20542.245    38
#> 11:     111.73171      72098.257   123
#> 12:     114.18293      50517.327    82
#> 13:     119.25000      30037.177    44
#> 14:     121.80769      17742.313    26
#> 15:     123.46154       9353.806    13
#> 16:     131.16667       5041.007     6
#> 17:     119.87500      15393.983    24
```

The numbers, mean weights and mean lengths are those of the former
functions, with one exception.
[`doBVestimCANUM()`](https://ices-tools-dev.github.io/RDBEScore/reference/doBVestimCANUM.md)
leaves out the fish below the first class break and gives their landed
weight to the other classes. The former example used `classBreaks = 1:8`
for age, so the 22 sprat of age 0 in the fourth-quarter samples were
left out, and the numbers at ages 1 to 8+ were 2.1% higher than above.
[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md)
keeps age 0. With `classBreaks = 0:8`, the former functions give the
estimates above, as the package tests check
(`tests/testthat/test-ratioReviewCompatibility.R`). All first-quarter
fish are between 70 and 140 mm long, so the 10 mm classes are the former
length classes, including `130+`.

Pooling gives every measured fish the same weight. It can bias the
composition when the samples stand for different parts of the catch. The
stage-wise schemes above raise each sample by its own factors instead.

## Checks

The run stops with a message when the information does not fit the
scheme, for example:

- a total is missing, or differs within a stratum,
- a stratum has a positive total but no sampled units,
- a sampled unit has no external value, or external keys are duplicated,
- the DE step is `"none"`, there are no totals and a stage is not
  raised,
- x is measured on a stage and a stage below it is not raised,
- a totals stratum has samples but no total,
- a stage unit has more than one value of a totals stratum (use
  `at = "SA"` or strata that are fixed per unit).

## Assumptions and limitations

- A sampled haul (or landing event) without a sample of the species
  counts as **zero catch** only if the species was looked for: one of
  its SS records has `SSuseCalcZero = "Y"` and the species is on its
  species list (SL/IS). Without SL/IS in the object, `"Y"` alone counts
  and the log says so. Otherwise the species was **not looked for**, and
  the unit is left out as non-response. Running
  [`generateZerosUsingSL()`](https://ices-tools-dev.github.io/RDBEScore/reference/generateZerosUsingSL.md)
  first turns the zeros into recorded zeros (SA rows with weight 0).
- The DE ratio is formed per DE stratum and shared by all domains
  (quarter, area, métier) of that stratum. Use totals with your own
  strata when that is too coarse.
- Totals strata without samples are not raised. Borrowing from a coarser
  stratum is not automatic.
- `liveWeightEst_kg` in the `domains` table is the estimated live weight
  of the species from the sample weights. SOP therefore compares the
  raised fish weights with the raised sample weights. A value of 1 does
  not prove the weights are right.
- Not covered yet: variance, sub-sampling of BV and discards.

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

\#END
