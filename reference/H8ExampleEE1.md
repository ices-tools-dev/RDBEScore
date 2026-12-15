# A dataset containing test RDBES data for H8 in the RDBESDataObject structure

This example represents commercial sampling and sprat landings from the
Estonian Baltic trawling fleet in 2022. CS, vessel details and species
lists passed RDBES upload screening and were downloaded on 2026-10-14
under test country ZW. CL and CE were attached locally and have not
passed upload checks. The preparation script replaces database IDs with
sequential table IDs, preserving foreign-key links and ordering sampling
records by sequence number.

## Usage

``` r
H8ExampleEE1
```

## Format

A list containing entries required for H8 RDBES data:

- DE:

  the Design data table

- SD:

  the Sampling Details data table

- TE:

  the Temporal Event data table

- VS:

  the Vessel Selection data table

- LE:

  the Landing Event data table

- SS:

  the Species Selection data table

- SA:

  the Sample data table

- BV:

  the Biological Variable data table

- VD:

  the Vessel Details data table

- SL:

  the Species List data table

- IS:

  the Individual Species

- CL:

  the Commertial Landing data table

- CE:

  the Commertial Effort data table

## Source

Richard Meitern @ Estonian Marine Institute, 2025
