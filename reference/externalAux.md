# Externally provided auxiliary information

Wraps a user table with auxiliary values or totals that are not in the
RDBES upload, for example logbook landings per trip, VMS fishing hours
per haul or national landings per DE stratum. Use it as `total` or
`value` in
[`stageRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/stageRaising.md)
or
[`deRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/deRaising.md).

## Usage

``` r
externalAux(data, by, col)
```

## Arguments

- data:

  A `data.frame` with the key columns and the value column.

- by:

  Key columns. They must also exist in the unit table they are matched
  to: RDBES ids such as `"FTid"`, or natural keys such as
  `"FTunitName"`, `"VSencrVessCode"` or `"DEstratumName"`. For a total,
  the keys identify the parent x stratum.

- col:

  Name of the numeric column in `data` that holds the values.

## Value

An object of class `RDBESExternalAux`.

## Development review

- AI-assisted: Yes

- Review: pending

- Notes/scope:

## See also

[`stageRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/stageRaising.md),
[`deRaising()`](https://ices-tools-dev.github.io/RDBEScore/reference/deRaising.md)

## Examples

``` r
logbook <- data.frame(FTunitName = c("T1", "T2"), landKg = c(5200, 3100))
externalAux(logbook, by = "FTunitName", col = "landKg")
#> $data
#>    FTunitName landKg
#>        <char>  <num>
#> 1:         T1   5200
#> 2:         T2   3100
#> 
#> $by
#> [1] "FTunitName"
#> 
#> $col
#> [1] "landKg"
#> 
#> attr(,"class")
#> [1] "RDBESExternalAux"
```
