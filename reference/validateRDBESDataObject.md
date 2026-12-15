# Check Whether an `RDBESDataObject` is in a Valid Format

Perform basic checks on a object.

## Usage

``` r
validateRDBESDataObject(
  objectToCheck,
  checkDataTypes = FALSE,
  verbose = FALSE,
  strict = TRUE
)

checkRDBESDataObject(
  objectToCheck,
  checkDataTypes = FALSE,
  verbose = FALSE,
  strict = TRUE
)
```

## Arguments

- objectToCheck:

  RDBESDataObject i.e. a list of data.tables

- checkDataTypes:

  (Optional) Set to TRUE if you want to check that the data types of the
  required columns are correct, or FALSE if you don't care. Default
  value is FALSE.

- verbose:

  (Optional) Set to TRUE if you want informative text printed out, or
  FALSE if you don't. The default is FALSE.

- strict:

  (Optional) Set to TRUE if you want an error if validation fails, set
  to FALSE if you want only a warning to be issued. The default is TRUE.

## Value

Returns objectToCheck

## Details

Checks if 'objectToCheck' parameter is valid. Returns the parameter if
it is valid and otherwise stops on error. It checks the
`RDBESDataObject` if:

- Is this an object of class RDBESDataObject

- Tables don't have column names that aren't allowed

- Tables have all the required column names

It does not check if the data is valid. The RDBES upload system performs
an extensive set of checks on the uploaded data.

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope: examples only

## Examples

``` r
H1DataObj <- Pckg_survey_apistrat_H1
H1DataObjValidated <- validateRDBESDataObject(H1DataObj, checkDataTypes = TRUE)
summary(H1DataObjValidated)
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

# The backwards-compatible validation alias
checkRDBESDataObject(H1DataObj)
```
