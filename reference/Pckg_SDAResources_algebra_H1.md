# A RDBESDataObject converted from package SDAResources dataset algebra

This data set is derived from a fictional data for an SRS of 12 algebra
classes in a city, from a population of 187 classes. The design is
1-stage cluster sampling with clusters of unequal sizes. Clusters are
classes (class). Clusters (psu) are unequal sized (Mi). In each cluster,
all students are selected (ssus, nrows). The total number of psus is
known (187). The target variable is score.

## Usage

``` r
Pckg_SDAResources_algebra_H1
```

## Format

A list containing entries required for H1 RDBES data:

- DE:

  the Design data table. Contains 1 DE row with DEstratumName ==
  "Pckg_SDAResources_algebra_H1"

- SD:

  the Sampling Details data table. Contains 1 child SD row

- VS:

  the Vessel Selection data table. Contains 299 child rows (the 299
  students observed), each associated to its cluster (class),
  VSnumberTotalClusters is 187, VSnumberSampledClusters is 12,
  VSnumberTotal is Missing

- FT:

  the Fishing Trip data table. Just 1:1 links to the final data (in SA)

- FO:

  the Fishing Operation data table. Just 1:1 links to the final data (in
  SA)

- SS:

  the Species Selection data table. Just 1:1 links to the final data (in
  SA)

- SA:

  the Sample data table. Each score is a SAsampleWeightMeasured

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
