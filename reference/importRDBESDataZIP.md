# Import RDBES Downloaded Data

An internal function used by `createRDBESDataObject`. Reads the .zip
files downloadable from the ICES RDBES web page. The function accepts a
filepaths to zip files, unzips and import tables as an object of class
`RDBESDataObject`.

## Usage

``` r
importRDBESDataZIP(
  filenames,
  castToCorrectDataTypes = TRUE,
  Hierarchy = NULL,
  ...
)
```

## Arguments

- filenames:

  - path to zipfile. Multiple paths can be entered if, for instance, you
    want to add CL and CE tables to the same object.

- castToCorrectDataTypes:

  Logical. If `TRUE` then the function will attempt to cast the required
  columns to the correct data type. If `FALSE` then the column data
  types will be determined by how the csv files are read in. Default is
  `TRUE`. @param Hierarchy - Optional. A number specifying the hierarchy
  of the data to be imported. If the .zip file contains multiple
  hierarchies.

## Value

a list of all the RDBES data tables The table that are not in input data
are NULL

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope: examples only

## Examples

``` r
# Import the example ZIP distributed with the package
zipPath <- system.file("extdata", "H1_Example.zip", package = "RDBEScore")
object <- RDBEScore:::importRDBESDataZIP(zipPath)
summary(object)
#> $hierarchy
#> [1] 1
#> 
#> $data
#> $data$DE
#> $data$DE$design
#>   year
#> 1 1965
#> 
#> $data$DE$rows
#> [1] 8
#> 
#> 
#> $data$SD
#> $data$SD$design
#> data frame with 0 columns and 0 rows
#> 
#> $data$SD$rows
#> [1] 8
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
#> 
#> $data$FT$rows
#> [1] 1430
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
#> $data$SS
#> $data$SS$design
#>   numTotal numSamp selectMeth
#> 1        1       1     CENSUS
#> 2        4       1      SRSWR
#> 
#> $data$SS$rows
#> [1] 1916
#> 
#> 
#> $data$SA
#> $data$SA$design
#>   numTotal numSamp selectMeth
#> 1        1       1     CENSUS
#> 2        2       1      SRSWR
#> 
#> $data$SA$rows
#> [1] 1916
#> 
#> 
#> $data$FM
#> $data$FM$design
#> data frame with 0 columns and 0 rows
#> 
#> $data$FM$rows
#> [1] 7290
#> 
#> 
#> $data$BV
#> $data$BV$design
#>   numTotal numSamp selectMeth
#> 1        2       2      SRSWR
#> 
#> $data$BV$rows
#> [1] 14580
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
#> 
```
