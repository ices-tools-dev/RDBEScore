# Get an ICES code list used by the RDBES

Returns an ICES vocabulary code list (for example `"SelectionMethod"`,
`"LowerHierarchy"` or `"ProductPresentation"`). By default the list is
read from a snapshot of the ICES vocabulary distributed with the
package, so no internet connection is needed. With `refresh = TRUE` the
current list is downloaded from vocab.ices.dk through
[`icesVocab::getCodeList()`](https://rdrr.io/pkg/icesVocab/man/getCodeList.html).
If the download fails, the snapshot is used with a warning.

## Usage

``` r
getRDBESCodeList(codeType, refresh = FALSE)
```

## Arguments

- codeType:

  Character, a single ICES code type.

- refresh:

  Logical. If `TRUE` the list is downloaded from vocab.ices.dk (needs
  the suggested package icesVocab and internet access), replacing the
  cached list. Default `FALSE`.

## Value

A `data.table` with columns `Key`, `Description` and `Deprecated`. The
attribute `source` is `"package snapshot"` or `"ICES vocabulary"`, and
`retrieved` is the date the list was downloaded.

## Details

The snapshot holds every code type checked by
[`checkRDBESCodes()`](https://ices-tools-dev.github.io/RDBEScore/reference/checkRDBESCodes.md):
`AccuracyCode`, `BiologicalMeasurementType`, `CatchCategory`,
`CatchFraction`, `LowerHierarchy`, `ProductPresentation`,
`RDBESUpperHierarchy`, `ReasonForNotSampling`, `SamplingUnit`,
`SelectionMethod`, `SpecimensState`, `StateOfProcessing`,
`ValueUnitOrScale` and `YesNoFields`. It is made with
`data-raw/refreshRDBESCodeSnapshot.R`. The ICES lists can change after
the snapshot was made, and after the data were uploaded.

Each list is read once per R session and then served from a cache.

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope:

## See also

[`checkRDBESCodes()`](https://ices-tools-dev.github.io/RDBEScore/reference/checkRDBESCodes.md)

## Examples

``` r
selectionMethods <- getRDBESCodeList("SelectionMethod")
selectionMethods
#>               Key
#>            <char>
#>  1:        CENSUS
#>  2:             D
#>  3:         FIXED
#>  4:      NPCLQS-O
#>  5:      NPCLQS-T
#>  6:          NPCS
#>  7:          NPJS
#>  8:     NPQSRSWOR
#>  9:      NPQSRSWR
#> 10:       NPQSYSS
#> 11: NotApplicable
#> 12:             R
#> 13:        SRSWOR
#> 14:         SRSWR
#> 15:          SYSS
#> 16:        UPSWOR
#> 17:         UPSWR
#> 18:       Unknown
#>                                                                Description
#>                                                                     <char>
#>  1:                                                                 Census
#>  2:                      Directed sampling from the remainder of the catch
#>  3:                                                           Fixed sample
#>  4: Non-Probabilistic Cross-Level Quota sampling at other levels than trip
#>  5:         Non-Probabilistic Cross-Level Quota sampling at the trip level
#>  6:                                 Non-Probabilistic Convenience Sampling
#>  7:                                   Non-Probabilistic Judgement Sampling
#>  8:     Non-Probabilistic Quasi Simple Random Sampling Without Replacement
#>  9:        Non-Probabilistic Quasi Simple Random Sampling With Replacement
#> 10:                            Non-Probabilistic Quasi Systematic Sampling
#> 11:                    Used in cases where a selection does not take place
#> 12:                          Random sampling from a subsample of the catch
#> 13:                             Simple Random Sampling Without Replacement
#> 14:                                Simple Random Sampling With Replacement
#> 15:                                                    Systematic Sampling
#> 16:                       Unequal Probability Sampling Without Replacement
#> 17:                          Unequal Probability Sampling With Replacement
#> 18:                                          Selection method is not known
#>     Deprecated
#>         <lgcl>
#>  1:      FALSE
#>  2:      FALSE
#>  3:      FALSE
#>  4:      FALSE
#>  5:      FALSE
#>  6:      FALSE
#>  7:      FALSE
#>  8:      FALSE
#>  9:      FALSE
#> 10:      FALSE
#> 11:      FALSE
#> 12:      FALSE
#> 13:      FALSE
#> 14:      FALSE
#> 15:      FALSE
#> 16:      FALSE
#> 17:      FALSE
#> 18:      FALSE
# Date the packaged ICES list was downloaded
attr(selectionMethods, "retrieved")
#> [1] "2026-11-06"
```
