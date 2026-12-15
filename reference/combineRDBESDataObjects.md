# Combine Two RDBES Raw Objects combines 2 RDBESDataObjects into a single RDBESDataObject by merging individual tables one by one

Combine Two RDBES Raw Objects combines 2 RDBESDataObjects into a single
RDBESDataObject by merging individual tables one by one

## Usage

``` r
combineRDBESDataObjects(
  RDBESDataObject1,
  RDBESDataObject2,
  verbose = FALSE,
  strict = TRUE
)
```

## Arguments

- RDBESDataObject1:

  The first object to combine

- RDBESDataObject2:

  The second object to combine

- verbose:

  (Optional) Set to TRUE if you want informative text printed out, or
  FALSE if you don't. The default is FALSE.

- strict:

  (Optional) This function validates its input data - should the
  validation be strict? The default is TRUE.

## Value

the combination of `RDBESDataObject1` and `RDBESDataObject2`

## Details

When combining RDBESDataObjects from different hierarchies (e.g., H1 and
H5), a warning is issued. The resulting combined object will have a
mixed hierarchy, which may be structurally and statistically invalid for
some analyses. However, such combinations can be useful for fisheries
overviews, annual reports, or countries performing broader estimations.

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope: examples only

## See also

[rbindlist](https://rdrr.io/pkg/data.table/man/rbindlist.html)

## Examples

``` r
H1DataObj <- H1Example
H5DataObj <- H5Example
if (FALSE) { # \dontrun{
# Strict validation (the default) rejects combining different hierarchies
combineRDBESDataObjects(H1DataObj, H5DataObj, strict = TRUE)
} # }
# Explicitly allowing mixed hierarchies produces a warning
combined <- combineRDBESDataObjects(H1DataObj, H5DataObj, strict = FALSE)
#> Warning: Combining RDBESDataObjects from different hierarchies ( 1  and  5 ). This creates a mixed hierarchy object that may be structurally  and statistically invalid for some analyses.
summary(combined)
#> Warning: No sort order for multiple hierarchies can be defined!
#> $hierarchy
#> [1] 1 5
#> 
#> $data
#> $data$DE
#> $data$DE$design
#>   year
#> 1 1965
#> 
#> $data$DE$rows
#> [1] 11
#> 
#> 
#> $data$SD
#> $data$SD$design
#> data frame with 0 columns and 0 rows
#> 
#> $data$SD$rows
#> [1] 11
#> 
#> 
#> $data$VS
#> $data$VS$design
#>    numTotal numSamp selectMeth
#> 1      1054     103     SRSWOR
#> 2       220      21     SRSWOR
#> 3      1382     135     SRSWOR
#> 4       422      41     SRSWOR
#> 5         4       4     CENSUS
#> 6        13       2     SRSWOR
#> 7        10       2     SRSWOR
#> 8         8       2     SRSWOR
#> 9        11       2     SRSWOR
#> 10        9       2     SRSWOR
#> 11        6       2     SRSWOR
#> 12        7       2     SRSWOR
#> 13        5       2     SRSWOR
#> 14       12       2     SRSWOR
#> 15      163      20     SRSWOR
#> 16      109      20     SRSWOR
#> 17      219      20     SRSWOR
#> 18      318      20     SRSWOR
#> 19      259      20     SRSWOR
#> 20      311      20     SRSWOR
#> 21      263      20     SRSWOR
#> 22      180      20     SRSWOR
#> 23      114      20     SRSWOR
#> 24      367      20     SRSWOR
#> 25       20      20     CENSUS
#> 26       34      34     CENSUS
#> 27       26      26     CENSUS
#> 28       28      28     CENSUS
#> 29       19      19     CENSUS
#> 30       32      32     CENSUS
#> 31       17      17     CENSUS
#> 32       21      21     CENSUS
#> 33       24      24     CENSUS
#> 34       60       3      SRSWR
#> 
#> $data$VS$rows
#> [1] 1214
#> 
#> 
#> $data$FT
#> $data$FT$design
#>   numTotal numSamp selectMeth
#> 1        1       1     CENSUS
#> 2      100       3      SRSWR
#> 3        1       1      SRSWR
#> 
#> $data$FT$rows
#> [1] 1457
#> 
#> 
#> $data$FO
#> $data$FO$design
#>   numTotal numSamp selectMeth
#> 1        1       1     CENSUS
#> 2       20       3      SRSWR
#> 
#> $data$FO$rows
#> [1] 1916
#> 
#> 
#> $data$OS
#> $data$OS$design
#>   numTotal numSamp selectMeth
#> 1      100       3      SRSWR
#> 
#> $data$OS$rows
#> [1] 27
#> 
#> 
#> $data$LE
#> $data$LE$design
#>   numTotal numSamp selectMeth
#> 1        2       1      SRSWR
#> 
#> $data$LE$rows
#> [1] 27
#> 
#> 
#> $data$SS
#> $data$SS$design
#>   numTotal numSamp selectMeth
#> 1        1       1     CENSUS
#> 2        4       1      SRSWR
#> 
#> $data$SS$rows
#> [1] 1943
#> 
#> 
#> $data$SA
#> $data$SA$design
#>   numTotal numSamp selectMeth
#> 1        1       1     CENSUS
#> 2        2       1      SRSWR
#> 
#> $data$SA$rows
#> [1] 1943
#> 
#> 
#> $data$FM
#> $data$FM$design
#> data frame with 0 columns and 0 rows
#> 
#> $data$FM$rows
#> [1] 7560
#> 
#> 
#> $data$BV
#> $data$BV$design
#>   numTotal numSamp selectMeth
#> 1        2       2      SRSWR
#> 
#> $data$BV$rows
#> [1] 15120
#> 
#> 
#> $data$VD
#> $data$VD$design
#>   year
#> 1 1965
#> 
#> $data$VD$rows
#> [1] 311
#> 
#> 
#> $data$SL
#> $data$SL$design
#>   year
#> 1 1965
#> 
#> $data$SL$rows
#> [1] 6
#> 
#> 
#> $data$IS
#> $data$IS$design
#> data frame with 0 columns and 0 rows
#> 
#> $data$IS$rows
#> [1] 25
#> 
#> 
#> $data$CL
#> $data$CL$design
#>   year
#> 1 1965
#> 
#> $data$CL$rows
#> [1] 497
#> 
#> 
#> $data$CE
#> $data$CE$design
#>   year
#> 1 1965
#> 
#> $data$CE$rows
#> [1] 99
#> 
#> 
#> 
```
