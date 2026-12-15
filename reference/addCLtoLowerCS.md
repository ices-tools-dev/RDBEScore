# Add CL data to a lower-level CS table in an RDBESDataObject (deprecated)

This deprecated function is retained for compatibility and will be
removed in a future release. Use
[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md)
instead (see Migration).

## Usage

``` r
addCLtoLowerCS(
  rdbes,
  strataListCS,
  strataListCL,
  combineStrata = T,
  lowerHierarchy = "C",
  CLfields = c("CLoffWeight"),
  verbose = FALSE
)
```

## Arguments

- rdbes:

  An object of class `RDBESDataObject`. This object contains tables from
  the RDBES data structure, including a `CL` table and `CS` data.

- strataListCS:

  A named list of filter criteria for subsetting the `CS` data in the
  `RDBESDataObject`. The names of the list should match column names in
  any of the `CS` tables.

- strataListCL:

  A named list of filter criteria for subsetting the `CL` data in the
  `RDBESDataObject`. The names of the list should match column names in
  the `CL` table.

- combineStrata:

  Logical, if `TRUE`, strata in the `strataListCS` are combined using a
  vertical bar (`|`).

- lowerHierarchy:

  A character string specifying the level of the lower hierarchy table
  to which the CL data will be added. Currently, only "C" is supported
  ie BV data only.

- CLfields:

  A character vector of field names from the `CL` table that will be
  summed and added as new columns to the lower-level biological data.

- verbose:

  Logical, if `TRUE`, the function prints informative text.

## Value

A data.table containing the biological data from the lower hierarchy
with added strata information from the `CL` table and the sum of the
specified fields from the `CL` data.

## Details

This function adds data from a `CL` table in an `RDBESDataObject` to a
BV or FM table. It combines information from the `CS` and `CL` tables
and calculates aggregate statistics such as the sum of the specified
fields in the `CL` table.

The function first subsets the biological data in the `RDBESDataObject`
based on the criteria in `strataListCS`. It then retrieves the
corresponding `CL` data based on the criteria in `strataListCL`, sums
the fields specified in `CLfields`, and adds them as new columns to the
biological data. If `combineStrata` is `TRUE`, strata columns from the
`CS` data are collapsed using a vertical bar (`|`). The function
currently supports only biological data at the "C" hierarchy level.

## Migration

`addCLtoLowerCS()` followed by
[`doBVestimCANUM()`](https://ices-tools-dev.github.io/RDBEScore/reference/doBVestimCANUM.md)
pools the measured fish of a stratum and raises them to its CL landings.
The same estimate is obtained with
[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md)
and
`raisingScheme(SA = sampleRaising("none"), totals = totalsRaising(..., value = "fishWeight"))`,
with the CL landings per domain given through
[`externalAux()`](https://ices-tools-dev.github.io/RDBEScore/reference/externalAux.md).
The H8 section of
[`vignette("v03b-Estimating-population-parameters-ratio-estimator")`](https://ices-tools-dev.github.io/RDBEScore/articles/v03b-Estimating-population-parameters-ratio-estimator.md)
shows the migration of the former vignette example.

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope:

## See also

[`getLowerTableSubsets`](https://ices-tools-dev.github.io/RDBEScore/reference/getLowerTableSubsets.md),
[`upperTblData`](https://ices-tools-dev.github.io/RDBEScore/reference/upperTblData.md)

## Examples

``` r
H8DataObj <- H8ExampleEE1
# Add first-quarter sprat landings to biological measurements
strataCS <- list(TEstratumName = month.name[1:3], SAspeCodeFAO = "SPR")
strataCL <- list(CLarea = "27.3.d.28.1", CLquar = 1,
                 CLmetier6 = "OTM_SPF_16-31_0_0", CLspecFAO = "SPR")
# Two warnings: the function is deprecated, and the three months are
# pooled into one stratum
biolCL <- addCLtoLowerCS(H8DataObj, strataCS, strataCL,
                       CLfields = "CLoffWeight")
#> Warning: addCLtoLowerCS() is deprecated and will be removed in a future release. Use doRatioEstimation(). See help('addCLtoLowerCS') for the migration.
#> Warning: TEstratumName is collapsed in the result into: "January|February|March"
unique(biolCL[, c("CLquar", "sumCLoffWeight")])
#>    CLquar sumCLoffWeight
#>     <num>          <num>
#> 1:      1         396210
```
