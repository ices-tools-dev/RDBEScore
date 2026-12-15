# Expand the measurements of each sample to the catch fraction it represents

Second step of the ratio estimation workflow (see
[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md)).
For every included lowest-level SA from
[`getSampleUnits()`](https://ices-tools-dev.github.io/RDBEScore/reference/getSampleUnits.md)
the length or age composition measured in FM and BV is expanded to the
catch fraction of the top-level SA, using the sample's `fSample`.
Nothing is raised to the population yet.

## Usage

``` r
expandWithinSample(
  RDBESDataObj,
  sampleUnits,
  target = c("Age", "Length"),
  lengthType = "LengthTotal",
  classWidth = NULL,
  ageRoute = c("sample", "sampleFillPooled"),
  externalALK = NULL,
  gutToLive = NULL,
  useWeights = TRUE,
  verbose = FALSE
)
```

## Arguments

- RDBESDataObj:

  The `RDBESDataObject` used in
  [`getSampleUnits()`](https://ices-tools-dev.github.io/RDBEScore/reference/getSampleUnits.md).

- sampleUnits:

  Output of
  [`getSampleUnits()`](https://ices-tools-dev.github.io/RDBEScore/reference/getSampleUnits.md).

- target:

  `"Age"` or `"Length"`.

- lengthType:

  Length measurement type (ICES `BiologicalMeasurementType`) used in FM
  and BV. Default `"LengthTotal"`.

- classWidth:

  Length class width in mm. Default `NULL` uses the widest FM accuracy,
  or 10 mm when there is no FM.

- ageRoute:

  `"sample"` (default) or `"sampleFillPooled"`, see Details.

- externalALK:

  Optional `data.frame` for lower hierarchy B with columns `lengthClass`
  (mm, lower bound on the `classWidth` grid), `age`, `prop` (proportion
  at age within the length class) and optionally `meanWeight` (g, live)
  and `meanLength` (mm).

- gutToLive:

  Optional numeric factor converting BV `WeightGutted` to live weight.

- useWeights:

  Logical. If `FALSE` individual weights are ignored and mean weights
  are not estimated. Default `TRUE`.

- verbose:

  Logical. Print log entries as messages. Default `FALSE`.

## Value

A `data.table` with one row per lowest-level SA (`SAid`) and class:
`class` (age in years, or length class lower bound in mm), `yN`
(numbers), `yNW` (numbers with a weight), `yW_g` (live weight, g), `yNL`
(numbers with a length), `yL_mm` (sum of lengths, mm), all expanded to
the catch fraction, and `nFish` (fish actually measured or aged in that
class). Attributes: `"target"`, `"classWidth"` and the log `"ratioLog"`.

## Details

**By lower hierarchy**

- **A** (FM + length-stratified BV). Length: FM counts. Age: the
  sample's own age-length key (ALK), \\y_a = f \sum_l n_l m\_{la} /
  m_l\\. Length classes without aged fish are lost and logged, unless
  `ageRoute = "sampleFillPooled"`, which fills them from an ALK pooled
  over all included samples. In the pooled key each aged fish is
  weighted by the number of fish it represents (\\f n_l / m_l\\), not
  equally.

- **B** (FM only). Length: FM counts. Age: only with `externalALK`,
  otherwise the samples are excluded and logged.

- **C** (BV, all fish). Length and age directly from BV. Fish missing
  the target measurement are assumed missing at random within their
  sample.

**Weights.** Individual live weight is taken from BV `WeightLive`, else
`WeightMeasured * SAconFacMeasLive`, else `WeightGutted * gutToLive`. BV
weights only gutted and no `gutToLive` stops the function, unless
`useWeights = FALSE`.

**Length classes.** FM lengths are in mm (`FMclassMeas`) with class
width from `FMaccuracy`. `classWidth` (mm) must be a multiple of every
FM accuracy. Class labels are the lower bound in mm.

## Development review

- AI-assisted: Yes

- Review: pending

- Notes/scope:

## See also

[`getSampleUnits()`](https://ices-tools-dev.github.io/RDBEScore/reference/getSampleUnits.md),
[`getStageWeights()`](https://ices-tools-dev.github.io/RDBEScore/reference/getStageWeights.md)
