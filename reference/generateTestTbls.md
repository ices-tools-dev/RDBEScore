# Generate a List of Related Data Tables

Generates a named list of data tables that follow the structure of
RDBESDataObject. The tables only have columns required for testing The
generate tables

## Usage

``` r
generateTestTbls(tblNames, prevTbls = list(), ...)
```

## Arguments

- tblNames:

  character vector of table names to be created

- prevTbls:

  list of data.tables upstream of the generated table. Defaults to empty
  list

- ...:

  Arguments passed on to
  [`makeTbl`](https://ices-tools-dev.github.io/RDBEScore/reference/makeTbl.md)

  `tblName`

  :   Name of the table

  `rows`

  :   numeric number of rows per parent record. Defaults to 4.

  `propSamp`

  :   numeric proportion of how many of total are sampled. This is
      ignored for "CENSUS". Defaults to 0.5

  `selMeth`

  :   character selection method used. Defaults to "CENSUS". Others like
      SRSWR or SRSSWOR can be used as well

  `stratums`

  :   character vector of the stratum names to be created. Defaults to
      c("U"), meaning not stratified.

  `mean`

  :   numeric the expected mean of the target variable. The variable is
      created using [`rnorm`](https://rdrr.io/r/stats/Normal.html) and
      saved under column ending with "y". Defaults to 5.

## Value

a list of named data.table's

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope: examples only

## Examples

``` r
# Small synthetic hierarchy with two rows per parent
tables <- RDBEScore:::generateTestTbls(c("A", "B", "C"), rows = 2,
                                      selMeth = "SRSWOR")
vapply(tables, nrow, integer(1))
#> A B C 
#> 2 4 8 
head(tables$C)
#>      Cid CnumSamp CnumTotal CselectMeth CstratumName Cstratification   Bid
#>    <int>    <num>     <num>      <char>       <char>          <char> <int>
#> 1:     1        2         4      SRSWOR            U               N     1
#> 2:     2        2         4      SRSWOR            U               N     1
#> 3:     3        2         4      SRSWOR            U               N     2
#> 4:     4        2         4      SRSWOR            U               N     2
#> 5:     5        2         4      SRSWOR            U               N     3
#> 6:     6        2         4      SRSWOR            U               N     3
#>          Cy CrecType
#>       <num>   <char>
#> 1: 4.142810        C
#> 2: 3.475256        C
#> 3: 6.969425        C
#> 4: 5.463175        C
#> 5: 4.143848        C
#> 6: 5.648043        C
```
