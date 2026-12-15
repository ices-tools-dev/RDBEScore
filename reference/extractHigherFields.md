# extractHigherFields

Gets data from higher in the hierarchy for the given input `table`. Only
SS explicitly supported for now, but could update in the future to
support any table (in theory).

## Usage

``` r
extractHigherFields(object, table, field)
```

## Arguments

- object:

  An RDBESDataObject.

- table:

  The table from which to start and go up the hierarchy (e.g. `"SS"`).

- field:

  The data (column name) to extract from any other table higher in the
  hierarchy, e.g. `"DEyear"` or `"SDctry"`.

## Value

One value per row of `table`, in the same order. Rows that are not
linked to the table holding `field` get `NA` (e.g. orphans left by
filtering DE before
[`findAndKillOrphans()`](https://ices-tools-dev.github.io/RDBEScore/reference/findAndKillOrphans.md)
runs in
[`filterAndTidyRDBESDataObject()`](https://ices-tools-dev.github.io/RDBEScore/reference/filterAndTidyRDBESDataObject.md)).

## Details

At present will not work with data which contains more than one
hierarchy. Also bypasses any optional tables (e.g. FT in H5).

## Development review

- AI-assisted: Yes

- Human review: rix133

- Notes/scope:

## Examples

``` r
head(RDBEScore:::extractHigherFields(H1Example, "SS", "DEyear"))
#> [1] 1965 1965 1965 1965 1965 1965
```
