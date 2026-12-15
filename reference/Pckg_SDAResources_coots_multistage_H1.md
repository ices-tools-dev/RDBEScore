# A Multi-stage RDBESDataObject from package SDAResources dataset coots

This data set is derived from the data(coots). The design is 2-stage
cluster sampling with clusters of unequal sizes and Npsu not known.
Clusters are clutches of eggs (nests) with at least 2 eggs. In each
cluster, the volume of two eggs is measured. Clusters (psu) are unequal
sized. In each cluster, 2 eggs are selected (ssus) and measured. The
total number of psus is not known (a drawback in this example). It is
assumed very large (fpc negligible). The target variable is volume.

## Usage

``` r
Pckg_SDAResources_coots_multistage_H1
```

## Format

A list containing entries required for H1 RDBES data:

- DE:

  the Design data table. Contains 1 DE row with DEstratumName ==
  "Pckg_SDAResources_coots_H1"

- SD:

  the Sampling Details data table. Contains 1 child SD row

- VS:

  the Vessel Selection data table. Contains 184 child rows (the 184
  clutches/psus observed), each associated to its cluster (clutch),
  VSnumberTotal is not known, VSnumberSampled is 184

- FT:

  the Fishing Trip data table. Contains 368 child rows (the 368
  eggs/ssus measured), each associated to its vessel (clutch),
  FTnumbersampled is 2, FTnumberTotal is csize

- FO:

  the Fishing Operation data table. Just 1:1 links to the final data (in
  SA)

- SS:

  the Species Selection data table. Just 1:1 links to the final data (in
  SA)

- SA:

  the Sample data table. Each volume is a SAsampleWeightMeasured. ATT
  volumes are \*100000000 to meet type requirement (integer)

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
