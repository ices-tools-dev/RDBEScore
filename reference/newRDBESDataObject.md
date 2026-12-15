# Constructor for RDBESDataObject class

Constructor for RDBESDataObject class

## Usage

``` r
newRDBESDataObject(
  DE = NULL,
  SD = NULL,
  VS = NULL,
  FT = NULL,
  FO = NULL,
  TE = NULL,
  LO = NULL,
  OS = NULL,
  LE = NULL,
  SS = NULL,
  SA = NULL,
  FM = NULL,
  BV = NULL,
  VD = NULL,
  SL = NULL,
  IS = NULL,
  CL = NULL,
  CE = NULL,
  verbose = FALSE
)
```

## Arguments

- DE:

  Data table of RDBES DE data or null

- SD:

  Data table of RDBES DE data or null

- VS:

  Data table of RDBES DE data or null

- FT:

  Data table of RDBES DE data or null

- FO:

  Data table of RDBES DE data or null

- TE:

  Data table of RDBES DE data or null

- LO:

  Data table of RDBES DE data or null

- OS:

  Data table of RDBES DE data or null

- LE:

  Data table of RDBES DE data or null

- SS:

  Data table of RDBES DE data or null

- SA:

  Data table of RDBES DE data or null

- FM:

  Data table of RDBES DE data or null

- BV:

  Data table of RDBES DE data or null

- VD:

  Data table of RDBES DE data or null

- SL:

  Data table of RDBES DE data or null

- IS:

  Data table of RDBES DE data or null

- CL:

  Data table of RDBES DE data or null

- CE:

  Data table of RDBES DE data or null

- verbose:

  (Optional) Set to TRUE if you want informative text printed out, or
  FALSE if you don't. The default is FALSE.

## Value

a named list

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope: examples only

## Examples

``` r
H1DataObj <- H1Example
# Construct an object from already prepared data.tables
newDataObj <- newRDBESDataObject(DE = data.table::copy(H1DataObj$DE),
                                SD = data.table::copy(H1DataObj$SD))
summary(newDataObj)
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
#> 
```
