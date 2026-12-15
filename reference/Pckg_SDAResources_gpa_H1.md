# A RDBESDataObject converted from package SDAResources dataset gpa

This data set is derived from the data(gpa). The design is 1-stage
cluster sampling with clusters of equal sizes. Each cluster (suite) has
4 elements with the same weight. The target variable is gpa.

## Usage

``` r
Pckg_SDAResources_gpa_H1
```

## Format

A list containing entries required for H1 RDBES data:

- DE:

  the Design data table. Contains 1 DE row with DEstratumName ==
  "Pckg_SDAResources_gpa_H1"

- SD:

  the Sampling Details data table. Contains 1 child SD row

- VS:

  the Vessel Selection data table. Contains 20 child rows (the 20
  observations), each associated to its cluster (suite),
  VSnumberTotalClusters is 100, VSnumberTotal is 4 because all elements
  in cluster are sampled

- FT:

  the Fishing Trip data table. Just 1:1 links to the final data (in SA)

- FO:

  the Fishing Operation data table. Just 1:1 links to the final data (in
  SA)

- SS:

  the Species Selection data table. Just 1:1 links to the final data (in
  SA)

- SA:

  the Sample data table. Each gpa score is a SAsampleWeightMeasured. ATT
  gpa scores are \*100 to meet type requirement (integer)

- FM:

  the Frequency Measure data table

- BV:

  the Biological Variable data table

- VD:

  the Vessel Details data table

- SL:

  the Species List data table

- IS:

  the Individual Species table

## Source

<https://CRAN.R-project.org/package=SDAResources>
