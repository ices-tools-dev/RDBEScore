# Private function to process the upper hierarchies when creating the RDBESEstObject

Private function to process the upper hierarchies when creating the
RDBESEstObject

## Usage

``` r
procRDBESEstObjUppHier(
  myRDBESEstObj = NULL,
  rdbesPrepObject,
  hierarchyToUse,
  i = 1,
  targetTables,
  verbose = FALSE
)
```

## Arguments

- myRDBESEstObj:

  An RDBESEstObj to add data to

- rdbesPrepObject:

  A prepared RDBESDataObject

- hierarchyToUse:

  The hierarchy we are using

- i:

  Integer to keep track of where we are in the list of tables

- targetTables:

  The RDBES tables we are interested in

- verbose:

  logical. Output messages to console.

## Value

A partial RDBESEstObject with the data from the upper hierarchy
