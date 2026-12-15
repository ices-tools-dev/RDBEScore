# Generate a Data Table

Generate a Data Table

## Usage

``` r
makeTbl(
  tblName,
  prevTbls = list(),
  rows = 4,
  propSamp = 0.5,
  selMeth = "CENSUS",
  stratums = c("U"),
  mean = 5
)
```

## Arguments

- tblName:

  Name of the table

- prevTbls:

  list of data.tables upstream of the generated table. Defaults to empty
  list

- rows:

  numeric number of rows per parent record. Defaults to 4.

- propSamp:

  numeric proportion of how many of total are sampled. This is ignored
  for "CENSUS". Defaults to 0.5

- selMeth:

  character selection method used. Defaults to "CENSUS". Others like
  SRSWR or SRSSWOR can be used as well

- stratums:

  character vector of the stratum names to be created. Defaults to
  c("U"), meaning not stratified.

- mean:

  numeric the expected mean of the target variable. The variable is
  created using [`rnorm`](https://rdrr.io/r/stats/Normal.html) and saved
  under column ending with "y". Defaults to 5.

## Value

a data.table

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope: examples only

## Examples

``` r
# A small synthetic table for checking a sampling calculation
RDBEScore:::makeTbl("VS", rows = 2, selMeth = "SRSWOR")
#>     VSid VSnumSamp VSnumTotal VSselectMeth VSstratumName VSstratification
#>    <int>     <num>      <num>       <char>        <char>           <char>
#> 1:     1         2          4       SRSWOR             U                N
#> 2:     2         2          4       SRSWOR             U                N
#>         VSy VSrecType
#>       <num>    <char>
#> 1: 4.829151        VS
#> 2: 6.631206        VS
```
