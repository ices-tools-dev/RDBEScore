# The tables required for each RDBES hierarchy.

A data frame containing the tables required for each RDBES hierachy

## Usage

``` r
tablesInRDBESHierarchies
```

## Format

A data frame containing the tables required for each RDBES hierachy.

- hierarchy:

  the hierachy this applies to H1 to H13

- table:

  the 2-letter table name

- lowerHierarchy:

  is this a lower hierarchy table?

- optional:

  is this table optional within the hierarchy?

- samplingUnit:

  is this table a sampling unit within the hierarchy?

- sortOrder:

  the table sort order within the hiaerarchy

## Source

The ICES RDBES XSD files in data-raw/xsd and the RDBES CS data model in
data-raw/dataFormat, hard-coded in data-raw/getTablesInHierarchies.r

## Details

Tables without children in the hierarchy (for example LE under SS in H7)
come right after their parent table and are not sampling units.
