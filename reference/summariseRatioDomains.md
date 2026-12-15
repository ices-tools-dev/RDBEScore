# Summarise raised ratio estimates per domain

The values of
[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md)
that belong to a whole domain rather than to one age or length class:
the estimated live weight of the species, the sum-of-products check and
the number of samples and sampled units.

## Usage

``` r
summariseRatioDomains(raised)
```

## Arguments

- raised:

  Output of
  [`raiseToDE()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToDE.md)
  or
  [`raiseToTotals()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToTotals.md).

## Value

A `data.table` with one row per domain: the domain variables,
`liveWeightEst_kg` (estimated live weight of the species),
`liveWeightSampled_kg` (live weight of the samples weighted by the stage
weights, before the DE and totals ratios), `rApplied`
(`liveWeightEst_kg / liveWeightSampled_kg`, the factor applied), `SOP`,
`weightCoverage`, `nSamples` and the number of sampled units per stage:
`nVessels`, `nTrips` and `nHauls` in hierarchy 1, `nTrips` and `nHauls`
in hierarchy 2, `nOnshoreEvents`, `nLandingEvents` (and `nTrips` when FT
is a stage) in hierarchy 5.

## Details

The sum-of-products check is \\SOP = \sum_a N_a \bar w_a / X\\, where X
(`liveWeightEst_kg`) is the estimated live weight of the species from
the sample weights (see
[`raiseToDE()`](https://ices-tools-dev.github.io/RDBEScore/reference/raiseToDE.md)).
It compares the raised fish weights (BV) with the raised sample weights
(SA), and flags unit or weight-presentation errors when it is far
from 1. A value of 1 does not prove the weights are right: a consistent
presentation error cancels out. `weightCoverage` is the share of the
estimated numbers that had an individual weight.

## Development review

- AI-assisted: Yes

- Review: pending

- Notes/scope:

## See also

[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md),
[`summariseRatioEstimates()`](https://ices-tools-dev.github.io/RDBEScore/reference/summariseRatioEstimates.md)
