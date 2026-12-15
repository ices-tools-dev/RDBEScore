# makeDT

Converts one element of a list of data.frames into a data.table, leaving
`NULL` elements as `NULL`. Used for each RDBES table in
[`importRDBESDataDFS()`](https://ices-tools-dev.github.io/RDBEScore/reference/importRDBESDataDFS.md).

## Usage

``` r
makeDT(x)
```

## Arguments

- x:

  A data.frame, or `NULL`.

## Value

A data.table, or `NULL` if `x` is `NULL`.
