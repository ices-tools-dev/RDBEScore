# A RDBESDataObject converted from package survey dataset apiclus1

This data set is derived from the Academic Performance Index computed
for all California schools based on standardized testing of students.
The original data sets contain information for all schools with at least
100 students and for various probability samples of the data. The design
is 1-stage cluster sampling with clusters of unequal sizes. An SRS of 15
districts is selected (psus) from the 757 districts in the population.
All schools within district are selected (ssus). The weights (pw) do not
match 757/15 probably because they have been calibrated. The target
variable is enroll.

## Usage

``` r
Pckg_survey_apiclus1_H1
```

## Format

A list containing entries required for H1 RDBES data:

- DE:

  the Design data table. Contains 1 DE row with DEstratumName ==
  "Pckg_SDAResources_apiclus1_v2_H1"

- SD:

  the Sampling Details data table. Contains 1 child SD row

- VS:

  the Vessel Selection data table. Contains 183 child rows (the 186
  schools finally observed), each associated to its cluster (dname),
  VSnumberTotalClusters is 757, VSnumberTotal is the number of schools
  in the cluster (census), calibrated weights are provided as 1/pw in
  VSinclusionProbCluster

- FT:

  the Fishing Trip data table. Just 1:1 links to the final data (in SA)

- FO:

  the Fishing Operation data table. Just 1:1 links to the final data (in
  SA)

- SS:

  the Species Selection data table. Just 1:1 links to the final data (in
  SA)

- SA:

  the Sample data table. SAsampleWeightMeasured is enroll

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

<https://CRAN.R-project.org/package=survey>
