# Estimate Catch at Number (CANUM) for Biological Variables (deprecated)

This deprecated function is retained for compatibility and will be
removed in a future release. Use
[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md)
instead (see Migration).

## Usage

``` r
doBVestimCANUM(
  bv,
  addColumns,
  classUnits = "Ageyear",
  classBreaks = 1:8,
  verbose = FALSE
)
```

## Arguments

- bv:

  A `data.table` containing biological data, with columns for the
  biological variable, class units (e.g., `Ageyear`, `Lengthmm`,
  `Weightg`), and other relevant variables.

- addColumns:

  A character vector of additional column names used to group the data
  for aggregation (e.g., `BVfishId` and other identifiers).

- classUnits:

  A character string specifying the class units of the biological
  variable to use for grouping (e.g., "Ageyear", "Lengthmm", "Weightg").
  Default is "Ageyear".

- classBreaks:

  A numeric vector specifying the breakpoints for classifying the
  biological variable. The last value defines the lower bound of the
  "plus group". Default is `1:8` for age groups.

- verbose:

  Logical, if `TRUE`, prints detailed information about the process.
  Default is `FALSE`.

## Value

A `data.table` containing the aggregated results, including groupings,
calculated means, proportions, indices, and totals for the specified
biological variable.

## Details

This function estimates catch at number (CANUM) for a specified
biological variable, such as age or length. It aggregates data based on
specified columns and generates a "plus group" for the highest value in
the defined classes. The function supports grouping by various units
(e.g., age, length, weight) and calculates required indices, totals, and
proportions for the groups.

The function performs the following steps:

- Validates the presence of the `classUnits` in the biological variable
  data.

- Reshapes the input data using `dcast` and groups the biological
  variable into classes using
  [`cut()`](https://rdrr.io/r/base/cut.html).

- Aggregates mean weights and lengths by the defined classes, along with
  calculating proportions and indices based on the sample size.

- A "plus group" is created for values exceeding the highest
  `classBreaks` value.

- Calculates total weights, catch numbers, and performs a sanity check
  to ensure there are no rounding errors in the final results.

### Mathematical Logic:

Let:

- \\W\_{mean}\\ be the mean weight for each group.

- \\L\_{mean}\\ be the mean length for each group.

- \\n_W\\ be the number of weight measurements in each group.

- \\N\\ be the total number of measurements in the sample.

- \\P\\ be the proportion of the sample represented by each group.

- \\I_W\\ be the weight index for each group.

- \\S\\ be the sum of weight indices across all groups.

- \\C\\ be the total catch weight.

- \\T_W\\ be the total weight for each group.

- \\C\_{num}\\ be the total catch number for each group.

The calculations are as follows:

1.  Proportion of sample: \$\$P = \frac{n_W}{N}\$\$

2.  Weight Index: \$\$I_W = P \times \left( \frac{W\_{mean}}{1000}
    \right)\$\$

3.  Sum of Weight Indices: \$\$S = \sum I_W\$\$

4.  Total Weight Coefficient: \$\$\mathrm{TWCoef} = \frac{C}{S}\$\$

5.  Total Weight per Group: \$\$T_W = I_W \times \mathrm{TWCoef}\$\$

6.  Total Catch Number per Group: \$\$C\_{num} = \frac{T_W}{\left(
    \frac{W\_{mean}}{1000} \right)}\$\$

## Migration

[`addCLtoLowerCS()`](https://ices-tools-dev.github.io/RDBEScore/reference/addCLtoLowerCS.md)
followed by `doBVestimCANUM()` pools the measured fish of a stratum and
raises them to its CL landings. The same estimate is obtained with
[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md)
and
`raisingScheme(SA = sampleRaising("none"), totals = totalsRaising(..., value = "fishWeight"))`,
with the CL landings per domain given through
[`externalAux()`](https://ices-tools-dev.github.io/RDBEScore/reference/externalAux.md).
The H8 section of
[`vignette("v03b-Estimating-population-parameters-ratio-estimator")`](https://ices-tools-dev.github.io/RDBEScore/articles/v03b-Estimating-population-parameters-ratio-estimator.md)
shows the migration of the former vignette example.

Fish below the first class break are left out, and their landed weight
is given to the other classes. With the default `classBreaks = 1:8` this
leaves out age 0, which
[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md)
keeps. Use `classBreaks = 0:8` to compare the two.

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope:

## Examples

``` r
H8DataObj <- H8ExampleEE1
# First-quarter sprat example from the ratio-estimation vignette
strataCS <- list(LEarea = "27.3.d.28.1", LEmetier6 = "OTM_SPF_16-31_0_0",
                 TEstratumName = month.name[1:3], SAspeCodeFAO = "SPR")
strataCL <- list(CLarea = "27.3.d.28.1", CLquar = 1,
                 CLmetier6 = "OTM_SPF_16-31_0_0", CLspecFAO = "SPR")
# Two warnings: the function is deprecated, and the three months are
# pooled into one stratum
biolCL <- addCLtoLowerCS(H8DataObj, strataCS, strataCL,
                       CLfields = "CLoffWeight")
#> Warning: addCLtoLowerCS() is deprecated and will be removed in a future release. Use doRatioEstimation(). See help('addCLtoLowerCS') for the migration.
#> Warning: TEstratumName is collapsed in the result into: "January|February|March"
# A deprecation warning
lengthCANUM <- doBVestimCANUM(biolCL, addColumns = "sumCLoffWeight",
                             classUnits = "Lengthmm",
                             classBreaks = seq(70, 130, 10))
#> Warning: doBVestimCANUM() is deprecated and will be removed in a future release. Use doRatioEstimation(). See help('doBVestimCANUM') for the migration.
lengthCANUM[, c("Group", "WeightgMean", "totWeight", "totNum")]
#>      Group WeightgMean   totWeight     totNum
#>     <fctr>       <num>       <num>      <num>
#> 1: 120-130   12.230303  88597.9035  7244129.9
#> 2: 110-120    9.111348 141008.0855 15476095.6
#> 3:   80-90    3.628125  12743.0830  3512305.4
#> 4: 100-110    7.500621 132545.6247 17671286.5
#> 5:  90-100    4.985185  14773.6346  2963507.7
#> 6:    130+   13.650000   5992.8711   439038.2
#> 7:   70-80    2.500000    548.7977   219519.1
```
