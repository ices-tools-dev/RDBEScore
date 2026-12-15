# Join two tables using data.table

Internal replacement for `dplyr::left_join()`, `dplyr::inner_join()` and
`dplyr::right_join()`, built on
[`data.table::merge()`](https://rdrr.io/pkg/data.table/man/merge.html)
with `sort = FALSE`. The output follows dplyr's conventions:

- rows are returned in the order of `x`, each `x` row followed by all
  its matching `y` rows in the order they appear in `y`. A right join
  appends the unmatched `y` rows at the end;

- columns are the columns of `x` followed by the non-key columns of `y`;

- non-key columns found in both tables get `suffix` added to their
  names;

- `NA` key values match each other and many-to-many matches return all
  combinations;

- an integer key joined to a double key gives a double key.

## Usage

``` r
joinDT(x, y, by, type = c("left", "inner", "right"), suffix = c(".x", ".y"))
```

## Arguments

- x, y:

  data.frames or data.tables to join.

- by:

  Character vector of key column names. Use a named vector, e.g.
  `c("SSyear" = "SLyear")`, when the key columns have different names in
  `x` (names) and `y` (values). Only the `x` key columns are kept.

- type:

  The type of join: `"left"` keeps all rows of `x`, `"inner"` keeps only
  matching rows and `"right"` keeps all rows of `y`.

- suffix:

  Character vector of length 2 added to the names of non-key columns
  found in both `x` and `y`. Use `""` to keep the names of one table
  unchanged.

## Value

A data.table if `x` is a data.table, otherwise a data.frame.

## Details

Differences from dplyr: if a suffixed name is already taken, `joinDT()`
gives an error (dplyr adds the suffix again). Other combinations of key
types follow data.table's join rules (e.g. a factor or logical key keeps
the type and levels of `x`, and joining factor or logical keys to other
types can give an error).

The input tables are not modified.

## Development review

- AI-assisted: Yes

- Human review: rix133

- Notes/scope: Written to remove the dplyr dependency. Tested on every
  join made by the package test suite (~12k joins currently).
