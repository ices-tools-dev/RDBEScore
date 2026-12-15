# Stage weights of the sample units

Step of stage-wise raising (see
[`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md)).
For every stage of the stage (VS, FT, FO in hierarchy 1, FT, FO in
hierarchy 2, OS, LE and optionally FT in hierarchy 5) it builds the unit
table
([`getUnitTable()`](https://ices-tools-dev.github.io/RDBEScore/reference/getUnitTable.md)),
resolves the total and value chosen by the user (RDBES column, function
or
[`externalAux()`](https://ices-tools-dev.github.io/RDBEScore/reference/externalAux.md)
table), and computes a factor per sampled unit within parent x stratum
([`computeStageFactors()`](https://ices-tools-dev.github.io/RDBEScore/reference/computeStageFactors.md)).
The factors are multiplied down the hierarchy, so every unit gets a
cumulative weight, and every lowest-level SA gets `wStages`, the product
of the stage factors (for example `f_VS * f_FT * f_FO`. SS is always 1).

## Usage

``` r
getStageWeights(RDBESDataObj, sampleUnits, scheme, verbose = FALSE)
```

## Arguments

- RDBESDataObj:

  An `RDBESDataObject` of hierarchy 1, 2 or 5.

- sampleUnits:

  Output of
  [`getSampleUnits()`](https://ices-tools-dev.github.io/RDBEScore/reference/getSampleUnits.md).

- scheme:

  A scheme made with
  [`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md),
  for the same hierarchy as the data.

- verbose:

  Logical. Print log entries as messages. Default `FALSE`.

## Value

`sampleUnits` with the columns `f_XX` (one per stage), `wStages`, `DEid`
and `DEstratumName` added. Attributes: `"unitWeights"`, a list with one
table per stage (unit id, ancestor ids, `fStage` and cumulative weight
`wCumulative` of every sampled unit), `"scheme"` and `"ratioLog"`.

## Details

The stages come from the data: in hierarchy 5, FT is a stage when the SS
records link to FT. A stage the data use but the scheme does not name is
`"none"`. A stage the scheme names but the data do not use stops the
run.

Selection methods are not used for the factors. They are logged per
stage.

**Zeros and non-response.** A sampled unit of the lowest stage (a haul
in hierarchies 1 and 2, a landing event or trip in hierarchy 5) can be:

- with an included sample of the species: its fish count,

- with a recorded zero (an SA with a total or sampled weight of 0, see
  [`getSampleUnits()`](https://ices-tools-dev.github.io/RDBEScore/reference/getSampleUnits.md)):
  zero catch, logged as information,

- without any sample of the species: zero catch only if the species was
  looked for, that is, one of its SS records for the catch category has
  `SSuseCalcZero = "Y"` and the species is on its species list (SL/IS).
  Without SL/IS in the object, `"Y"` alone counts, logged as an
  assumption. Otherwise (`"N"`, blank, or the species not on the list)
  the species was not looked for: non-response, left out of the number
  of sampled units,

- with samples of the species that are all excluded (for example lower
  hierarchy D, missing weights, no FM or BV): no usable information, so
  it is treated as not sampled (non-response).

A unit without any sampled unit below it left (for example a trip
without sampled hauls) is treated as not sampled in the same way. All of
this is logged.

## Development review

- AI-assisted: Yes

- Review: pending

- Notes/scope:

## See also

[`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md),
[`raiseToDE()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToDE.md)
