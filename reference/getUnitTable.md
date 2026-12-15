# Table of the units of one sampling stage

Step of stage-wise raising (see
[`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md)).
Returns one row per unit of one stage (for example every haul in FO),
built from that stage's own table. Units that were sampled but did not
catch the species are therefore included, which matters for counts and
auxiliary sums.

## Usage

``` r
getUnitTable(RDBESDataObj, stage, fields = NULL, verbose = FALSE)
```

## Arguments

- RDBESDataObj:

  An `RDBESDataObject` of hierarchy 1, 2 or 5.

- stage:

  Stage table name: `"VS"`, `"FT"` or `"FO"` in hierarchy 1, `"FT"` or
  `"FO"` in hierarchy 2, `"OS"`, `"LE"` or (when SS links to FT) `"FT"`
  in hierarchy 5.

- fields:

  Optional extra columns of the stage table, or of VD (for stage tables
  with a `VDid`, such as VS and LE, joined through `VDid`).

- verbose:

  Logical. Print log entries as messages. Default `FALSE`.

## Value

A `data.table`, one row per unit. The log is attached as attribute
`"ratioLog"`.

## Details

Each row has the unit id, the parent id, the ids of all stages above up
to DE with `DEstratumName`, the design variables of the stage
(`XXstratumName`, `XXnumTotal`, `XXnumSamp`, `XXincProb`, `XXauxVarTot`,
`XXauxVarValue`, `XXselectMeth`, `XXsamp`, ...), any extra `fields`, and
`sampled`.

A unit counts as **sampled** when `XXsamp` is not `"N"` and it has at
least one record in the stage below. Units marked sampled without
records below are logged and treated as not sampled.

## Development review

- AI-assisted: Yes

- Review: pending

- Notes/scope:

## See also

[`getStageWeights()`](https://ices-tools-dev.github.io/RDBEScore/reference/getStageWeights.md),
[`computeStageFactors()`](https://ices-tools-dev.github.io/RDBEScore/reference/computeStageFactors.md)
