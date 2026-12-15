# For a given RDBESDataObject convert the required columns to the correct data types. (This function can cause an error if we have data in the columns that can't be cast to the desired data type.)

For a given RDBESDataObject convert the required columns to the correct
data types. (This function can cause an error if we have data in the
columns that can't be cast to the desired data type.)

## Usage

``` r
setRDBESDataObjectDataTypes(RDBESDataObjectToConvert)
```

## Arguments

- RDBESDataObjectToConvert:

  list - the raw item for conversion

## Value

An RDBESDataObject with the correct date types for the required fields
