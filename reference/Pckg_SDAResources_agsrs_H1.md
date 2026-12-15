# A RDBESDataObject converted from package SDAResources dataset agsrs

This data set is derived from the data(agsrs) used in Lohr examples 2.6,
2.7 and 2.11 of SDA book. Information required for example 4.8 (domain
estimation) is also added to SA (farmcat \<=\> SAarea). VSnumberSampled
and VSnumberTotal set according to agsrs and book pop values. VSunitName
is set to a combination of original agsrs\$county, agsrs\$state,
agsrs\$region and row numbers. Table SA contains the variable measured
agsrs\$acres92 in SAtotalWeightMeasured, SAsampleWeightMeasured and
SAconversionFactorMeasLive set to 1. Table SA also contains the domain
information, coded in SAarea. Table DE, SD, FT and FO are for the most
dummy tables inserted to meet RDBES model requirements to be aggregated
during estimation tests. Values of mandatory fields have dummy values
with exception of Design-Variables in VS that match the book. BV, FM,
CL, and CE are not provided. SL and VD are subset to the essential rows.

## Usage

``` r
Pckg_SDAResources_agsrs_H1
```

## Format

A list containing entries required for H1 RDBES data:

- DE:

  the Design data table. Contains dummy values with exception of
  Design-Variables in VS that match the book

- SD:

  the Sampling Details data table. Contains dummy values

- VS:

  the Vessel Selection data table. Contains core information of
  data(agsrs), VSnumberSampled and VSnumberTotal set according to agsrs
  and book pop values, VSunitName is set to a combination of original
  agsrs\$county, agsrs\$state, agsrs\$region and row numbers

- FT:

  the Fishing Trip data table. Contains dummy values

- FO:

  the Fishing Operation data table. Contains dummy values

- SS:

  the Species Selection data table. Contains dummy values

- SA:

  the Sample data table. Contains the variable measured agsrs\$acres92
  in SAtotalWeightMeasured, SAsampleWeightMeasured and
  SAconversionFactorMeasLive set to 1, and the domain information, coded
  in SAarea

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
