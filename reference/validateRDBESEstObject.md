# Check whether an object is a valid RDBESEstObject

Check whether an object is a valid RDBESEstObject

## Usage

``` r
validateRDBESEstObject(objectToCheck, verbose = FALSE)
```

## Arguments

- objectToCheck:

  The object to check

- verbose:

  (Optional) Set to TRUE if you want informative text printed out, or
  FALSE if you don't. The default is FALSE.

## Value

The validated input object, invisibly. Stops if validation fails.

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope: examples running only

## Examples

``` r
H1DataObj <- Pckg_survey_apistrat_H1
H1EstObj <- createRDBESEstObject(H1DataObj, 1, stopTable = "SA")
validateRDBESEstObject(H1EstObj)
```
