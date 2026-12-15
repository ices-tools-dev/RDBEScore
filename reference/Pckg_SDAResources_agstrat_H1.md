# A RDBESDataObject converted from package SDAResources dataset agstrat

This data set is derived from the data(agstrat) used in Lohr examples
3.2 and 3.6. Table VS is stratified with VSstratumName set to
agstrat\$region, and VSnumberSampled and VSnumberTotal set according to
agstrat. VSunitName is set to a combination of original agstrat\$county,
agstrat\$state, agstrat\$region and agstrat\$agstrat row numbers. Table
SA contains the variable measured agstrat\$acres92 in
SAtotalWeightMeasured, SAsampleWeightMeasured and
SAconversionFactorMeasLive set to 1. Table DE, SD, FT and FO are for the
most dummy tables inserted to meet RDBES model requirements to be
aggregated during estimation tests. Values of mandatory fields have
dummy values taken from an onboard programme, with exception of
selectionMethod that is set to CENSUS. BV, FM, CL, and CE are not
provided. SL and VD are subset to the essential rows.

## Usage

``` r
Pckg_SDAResources_agstrat_H1
```

## Format

A list containing entries required for H1 RDBES data:

- DE:

  the Design data table. Contains dummy values with exception of
  selectionMethod that is set to CENSUS

- SD:

  the Sampling Details data table. Contains dummy values

- VS:

  the Vessel Selection data table. Contains core information of
  data(agstrat), VSstratumName set to agstrat\$region, and
  VSnumberSampled and VSnumberTotal set according to agstrat, VSunitName
  is set to a combination of original agstrat\$county, agstrat\$state,
  agstrat\$region and agstrat\$agstrat row numbers

- FT:

  the Fishing Trip data table. Contains dummy values

- FO:

  the Fishing Operation data table. Contains dummy values

- SS:

  the Species Selection data table. Contains dummy values

- SA:

  the Sample data table. Contains the variable measured agstrat\$acres92
  in SAtotalWeightMeasured, SAsampleWeightMeasured and
  SAconversionFactorMeasLive set to 1

- FM:

  the Frequency Measure data table. Not provided

- BV:

  the Biological Variable data table. Not provided

- VD:

  the Vessel Details data table. Subset to the essential rows

- SL:

  the Species List data table. Subset to the essential rows

- IS:

  the Individual Species table

## Source

<https://CRAN.R-project.org/package=SDAResources>
