# Create an RDBES Raw Object

Create an R object from a folder containing .csv data files downloaded
from the RDBES upload/download page.

## Usage

``` r
importRDBESDataCSV(
  rdbesExtractPath = NULL,
  listOfFileNames = NULL,
  castToCorrectDataTypes = TRUE,
  ...
)
```

## Arguments

- rdbesExtractPath:

  (Optional) The path to the csv files produced as an extract by the
  ICES RDBES. If no path is suppled then an empty RDBESDataObject will
  be returned.

- listOfFileNames:

  (Optional) A named list of file names - the list names shoudl be the
  two-letter code for the relevent table e.g. list("DE" = "DE.csv",...
  ). If the parameter is not supplied then the default file names used
  by the RDBES data download will be used e.g. "Design.csv" etc.

- castToCorrectDataTypes:

  (Optional) If TRUE then the function will attempt to cast the required
  columns to the correct data type. If FALSE then the column data types
  will be determined by how the csv files are read in. The default is
  TRUE

## Value

A RDBESDataObject. If a path to RDBES extract files is provided then it
will contain the data from those files. If no path is supplied then an
empty RDBESDataObject will be returned.

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope: Added tests dealing with over integer limit

## Examples

``` r
# Import a CSV distributed with the package using its explicit table name
csvDir <- system.file("extdata", package = "RDBEScore")
object <- RDBEScore:::importRDBESDataCSV(
  csvDir, listOfFileNames = list(VS = "VesselSelection.csv")
)
head(object$VS[, c("VSid", "VSselectMeth", "VSnumSamp", "VSnumTotal")])
#> Key: <VSid>
#>     VSid VSselectMeth VSnumSamp VSnumTotal
#>    <int>       <char>     <int>      <int>
#> 1: 75610       SRSWOR       103       1054
#> 2: 75611       SRSWOR       103       1054
#> 3: 75612       SRSWOR       103       1054
#> 4: 75613       SRSWOR       103       1054
#> 5: 75614       SRSWOR       103       1054
#> 6: 75615       SRSWOR       103       1054
```
