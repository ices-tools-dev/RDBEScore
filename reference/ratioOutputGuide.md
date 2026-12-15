# What every column of a stage-wise ratio estimate means

A table that explains the output of
[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md):
for every element of the result and every column in it, what one row of
the element is, the unit and the meaning.

## Usage

``` r
ratioOutputGuide(element = NULL)
```

## Arguments

- element:

  Optional element name(s) to keep, for example `"samples"` or
  `"ratios$DE"`. Default `NULL` returns all.

## Value

A `data.table` with columns `element`, `column`, `rowUnit` (what one row
of the element is), `unit` and `meaning`.

## Details

Naming rules of the columns:

- multipliers start with `f` (one step, for example `fSample`, `fStage`,
  `f_FO`), `w` (a product of steps, `wStages`, `wCumulative`) or `r` (a
  ratio to a known total, `rDE`, `rTotals`, `rApplied`),

- the auxiliary variable is `x` (`xSample`, `xWeightedStratum`), the
  live weight of the species is `liveWeight...`,

- `y` in front means one sample scaled to its catch fraction (`yN`), no
  `y` means raised to the population (`N`),

- `n` in front means a count of sampled things, never raised (`nFish`,
  `nHauls`),

- fixed units are in the name (`_g`, `_kg`, `_mm`).

In the column names, `XX` stands for a stage table prefix (for example
`FO` in `FOselectMeth`). Domain variables are the ones chosen in
`domainVars`.

## Development review

- AI-assisted: Yes

- Review: pending

- Notes/scope:

## See also

[`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md)

## Examples

``` r
ratioOutputGuide("domains")
#>     element               column rowUnit    unit
#>      <char>               <char>  <char>  <char>
#>  1: domains                 year  domain        
#>  2: domains              quarter  domain        
#>  3: domains                month  domain        
#>  4: domains                 area  domain        
#>  5: domains             statRect  domain        
#>  6: domains              metier6  domain        
#>  7: domains liveWeightSampled_kg  domain      kg
#>  8: domains     liveWeightEst_kg  domain      kg
#>  9: domains             rApplied  domain  factor
#> 10: domains                  SOP  domain   ratio
#> 11: domains       weightCoverage  domain   share
#> 12: domains             nSamples  domain samples
#> 13: domains             nVessels  domain   units
#> 14: domains               nTrips  domain   units
#> 15: domains               nHauls  domain   units
#> 16: domains       nOnshoreEvents  domain   units
#> 17: domains       nLandingEvents  domain   units
#>                                                                                                                  meaning
#>                                                                                                                   <char>
#>  1:                                                                                      Domain: year of the sample date
#>  2:                                                                                   Domain: quarter of the sample date
#>  3:                                                                                     Domain: month of the sample date
#>  4:                                                                 Domain: area (SA, else FO in H1 and H2, or LE in H5)
#>  5:                                                                           Domain: ICES rectangle (SA, else FO or LE)
#>  6:                                                                           Domain: metier level 6 (SA, else FO or LE)
#>  7:                            Live weight of the species in the samples, times wStages. Before the DE and totals ratios
#>  8:                                          Estimated live weight of the species: liveWeightSampled_kg times the ratios
#>  9:                                  Factor applied by the DE and totals ratios: liveWeightEst_kg / liveWeightSampled_kg
#> 10: Sum of products: sum of totalWeight_kg / liveWeightEst_kg. Fish weights against sample weights. Should be close to 1
#> 11:                                                             Share of N that had an individual weight, sum NW / sum N
#> 12:                                                                              Lowest-level samples used in the domain
#> 13:                                                                                   Sampled vessels in the domain (H1)
#> 14:                                                                  Sampled trips in the domain (H1, H2, or H5 with FT)
#> 15:                                                                                 Sampled hauls in the domain (H1, H2)
#> 16:                                                                            Sampled onshore events in the domain (H5)
#> 17:                                                                            Sampled landing events in the domain (H5)
ratioOutputGuide()[column == "wStages"]
#>    element  column                  rowUnit   unit
#>     <char>  <char>                   <char> <char>
#> 1: samples wStages lowest-level sample (SA) factor
#>                              meaning
#>                               <char>
#> 1: Product of the stage factors f_XX
```
