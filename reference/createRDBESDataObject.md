# Create an RDBES Data Object

This function lets you create an RDBES Data object in your current R
environment.

## Usage

``` r
createRDBESDataObject(
  input = NULL,
  listOfFileNames = NULL,
  castToCorrectDataTypes = TRUE,
  verbose = FALSE,
  ...
)
```

## Arguments

- input:

  Strings or `list` object. The path to the zip file downloaded from
  RDBES (or multiple zip files - see details), or path to a folder of
  `csv` files, or a `list` object in the current environment containing
  data frames of each table. If `NULL` an empty `RDBESDataObject` is
  created.

- listOfFileNames:

  `list` of Strings, Optional. For use with `csv` inputs only, and only
  required if the csv file names are *not* the default file names used
  by RDBES when downloading data (for instance if you created the files
  yourself). The actual file names should be a `list` of the two-letter
  code for the relevant table e.g.
  `list("DE" = "DE.csv", "SD" = "SD.csv", etc.)`. If not used then it is
  assumed the files have the default file names used by the RDBES data
  download ("Design.csv" etc).

- castToCorrectDataTypes:

  Logical. If `TRUE` then the function will attempt to cast the required
  columns to the correct data type. If `FALSE` then the column data
  types will be determined by how the csv files are read in. Default is
  `TRUE`.

- verbose:

  (Optional) Set to TRUE if you want informative text printed out, or
  FALSE if you don't. The default is FALSE.

- ...:

  Additional parameters forwarded to helper functions used by this
  function. Most commonly these are forwarded to
  [`validateRDBESDataObject()`](https://ices-tools-dev.github.io/RDBEScore/reference/validateRDBESDataObject.md)
  during the validation step. Common options:

  - `strict` (logical, default `TRUE`): if `FALSE`, validation issues
    result in warnings instead of stopping with an error.

  - `verbose` (logical, default `FALSE`): request extra informational
    output from validation.

  - `Hierarchy` (integer, e.g. `1`, optional; zip inputs only): when the
    zip file contains multiple hierarchies, selects which hierarchy to
    import. Note: `checkDataTypes` is controlled by the
    `castToCorrectDataTypes` argument of this function and should not be
    supplied via `...`.

## Value

A RDBESDataObject

## Details

The `input` should be either:

- A `zip` file downloaded from RDBES (or multiple zip files if you want
  to include or overwrite tables, for example CL and CE data). NOTE:
  Only the downloaded RDBES data with Table data format with ids is
  loaded by this function and not the uploaded format.

- A folder containing `csv` files downloaded from RDBES (e.g. the
  unzipped file), or any set of csv files of the RDBES tables.

- A `list` of data frames in the current environment representing
  different tables in the hierarchy.

- A `NULL` input will return and empty RDBES data object

***ZIP file inputs*** This `input` should be a path to a zip file
downloaded from RDBES. Multiple zip files can be entered if you want to
include additional tables, for example CL and CE. E.g. \`input =
c("path/to/H1.zip", "path/to/CL.zip"). If any tables in the first input
are overwritten by other inputs a warning is given. You should not input
different hierarchy files; this function will not combine them.

If the zip contains multiple hierarchies (e.g., H1 and H5 within the
same archive), you can select which one to import by passing `Hierarchy`
via `...`, for example: `Hierarchy = 1`. If `Hierarchy` is not specified
and the zip contains multiple hierarchies, an error is raised prompting
you to set it.

***CSV file inputs*** This `input` should be a path to a folder of `csv`
files. These can be the `csv` files downloaded from RDBES (e.g. an
unzipped hierarchy), or *any* set of csv files containing RDBES tables.
If the files do not have the default RDBES name (e.g. 'Design.csv') the
`listOfFileNames` input can by used to specify the file names e.g.
`list("DE" = "DE.csv", "SD" = "SD.csv", etc.)`.

***List of data frames inputs*** This `input` should be a `list` object
containing data frames (or data.tables) for each table in your
hierarchy. They should be named with the appropriate 2-letter code
(`DE`, `SD`, etc.). Columns within these tables will be renamed to the
RDBES model documentation 'R name'. Note if you choose to create an
`RDBESDAtaObject` from local data frames these may have not passed the
data integrity checks performed when you upload to RDBES!

***NULL inputs*** This `input` produces an empty `RDBESDataObject`, i.e.
all tables with correct data classes but the tables will be empty.

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope: examples only

## Examples

``` r
# Create an empty object
emptyDataObj <- createRDBESDataObject(input = NULL)
summary(emptyDataObj)
#> $hierarchy
#> NULL
#> 
#> $data
#> named list()
#> 

# Import a named list of packaged tables
H1DataObj <- Pckg_survey_apistrat_H1
# NULL entries must be omitted from a list of input tables
H1Tables <- Filter(Negate(is.null), data.table::copy(H1DataObj))
# Local table input warns that it bypasses the RDBES upload checks
H1DataObjFromTables <- createRDBESDataObject(input = H1Tables)
#> Warning: NOTE: Creating RDBES data objects from a list of local data frames or data.tables bypasses the RDBES upload data integrity checks.
summary(H1DataObjFromTables)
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
#> [1] 1
#> 
#> 
#> $data$SD
#> $data$SD$design
#> data frame with 0 columns and 0 rows
#> 
#> $data$SD$rows
#> [1] 1
#> 
#> 
#> $data$VS
#> $data$VS$design
#>   numTotal numSamp selectMeth
#> 1     4421     100     SRSWOR
#> 2      755      50     SRSWOR
#> 3     1018      50     SRSWOR
#> 
#> $data$VS$rows
#> [1] 200
#> 
#> 
#> $data$FT
#> $data$FT$design
#>   numTotal numSamp selectMeth
#> 1        1       1     CENSUS
#> 
#> $data$FT$rows
#> [1] 200
#> 
#> 
#> $data$FO
#> $data$FO$design
#>   numTotal numSamp selectMeth
#> 1       10      10     CENSUS
#> 
#> $data$FO$rows
#> [1] 200
#> 
#> 
#> $data$SS
#> $data$SS$design
#>   numTotal numSamp selectMeth
#> 1        1       1     CENSUS
#> 
#> $data$SS$rows
#> [1] 200
#> 
#> 
#> $data$SA
#> $data$SA$design
#>   numTotal numSamp selectMeth
#> 1        1       1     CENSUS
#> 
#> $data$SA$rows
#> [1] 200
#> 
#> 
#> $data$FM
#> $data$FM$design
#> data frame with 0 columns and 0 rows
#> 
#> $data$FM$rows
#> [1] 0
#> 
#> 
#> $data$BV
#> $data$BV$design
#> [1] numTotal   numSamp    selectMeth
#> <0 rows> (or 0-length row.names)
#> 
#> $data$BV$rows
#> [1] 0
#> 
#> 
#> $data$VD
#> $data$VD$design
#>   year
#> 1 1965
#> 
#> $data$VD$rows
#> [1] 300
#> 
#> 
#> $data$SL
#> $data$SL$design
#>   year
#> 1 1965
#> 
#> $data$SL$rows
#> [1] 1
#> 
#> 
#> $data$IS
#> $data$IS$design
#> data frame with 0 columns and 0 rows
#> 
#> $data$IS$rows
#> [1] 1
#> 
#> 
#> 

# Import the example ZIP distributed with the package
zipPath <- system.file("extdata", "H1_Example.zip", package = "RDBEScore")
H1DataObjFromZip <- createRDBESDataObject(input = zipPath)
summary(H1DataObjFromZip)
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
