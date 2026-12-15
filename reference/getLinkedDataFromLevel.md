# Retrieve Linked Data Between RDBES Tables at a Specified Level

The `getLinkedDataFromLevel` function facilitates the retrieval of
linked data between different levels of RDBES tables. Depending on the
relative positions of the source and target tables within the
`RDBESDataObject`, the function determines whether to traverse "up" or
"down" the data hierarchy to obtain the desired linked data.

## Usage

``` r
getLinkedDataFromLevel(field, values, rdbesTables, level, verbose = FALSE)
```

## Arguments

- field:

  A character string specifying the field name from which to retrieve
  linked data. The first two characters of this field indicate the
  source table.

- values:

  A vector of values corresponding to the specified `field` for which
  linked data is to be retrieved.

- rdbesTables:

  An `RDBESDataObject` containing the relevant RDBES tables. This object
  should include all tables that may be linked based on the provided
  `field` and `level`.

- level:

  A character string specifying the target table level from which to
  retrieve linked data. This must be one of the names within the
  `rdbesTables` object.

- verbose:

  Logical flag indicating whether to print detailed information about
  the data retrieval process. Default is `FALSE`.

## Value

A data.table containing the requested `field` and all columns of the
table at `level`, with one row per unique requested value and linked
record. Intermediate hierarchy IDs are not added. Column order is not
guaranteed.

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope: examples only

## Examples

``` r
H8DataObj <- H8ExampleEE1
# Go up from a biological measurement to its design
linkedDesign <- getLinkedDataFromLevel("BVid", 1, H8DataObj, "DE")
linkedDesign[, c("BVid", "DEid", "DEstratumName")]
#>     BVid  DEid DEstratumName
#>    <num> <int>        <char>
#> 1:     1     1          28.1

# Go down from a design to its samples
linkedSamples <- getLinkedDataFromLevel("DEid", 1, H8DataObj, "SA")
head(linkedSamples[, c("DEid", "SAid", "SAspeCode")])
#>     DEid  SAid SAspeCode
#>    <num> <num>    <char>
#> 1:     1     1    126425
#> 2:     1     2    126425
#> 3:     1     3    126425
#> 4:     1     4    126425
#> 5:     1     8    126425
#> 6:     1     5    126425

# Link a fish identifier to its vessel selection record
linkedVessels <- getLinkedDataFromLevel("BVfishId", H8DataObj$BV$BVfishId[1],
                                       H8DataObj, "VS")
linkedVessels[, c("BVfishId", "VSid", "VDid")]
#>    BVfishId  VSid  VDid
#>      <char> <int> <int>
#> 1: 43256211     1     1
```
