# Changelog

## RDBEScore 0.4.0

- Deprecated:
  [`addCLtoLowerCS()`](https://ices-tools-dev.github.io/RDBEScore/reference/addCLtoLowerCS.md)
  and
  [`doBVestimCANUM()`](https://ices-tools-dev.github.io/RDBEScore/reference/doBVestimCANUM.md)
  are deprecated pending removal. Use
  [`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md).
  Their help pages and vignette v03b show the migration of the former H8
  example. With the default `classBreaks = 1:8`,
  [`doBVestimCANUM()`](https://ices-tools-dev.github.io/RDBEScore/reference/doBVestimCANUM.md)
  leaves out age-0 fish and gives their landed weight to the older ages
  ([\#293](https://github.com/ices-tools-dev/RDBEScore/issues/293)).
- Breaking: removed `doEstimationRatio()`, which did not work as
  intended. Use
  [`doRatioEstimation()`](https://ices-tools-dev.github.io/RDBEScore/reference/doRatioEstimation.md)
  ([\#293](https://github.com/ices-tools-dev/RDBEScore/issues/293)).
- ICES code lists:
  [`getRDBESCodeList()`](https://ices-tools-dev.github.io/RDBEScore/reference/getRDBESCodeList.md)
  and
  [`checkRDBESCodes()`](https://ices-tools-dev.github.io/RDBEScore/reference/checkRDBESCodes.md)
  use a snapshot of the ICES vocabulary packaged with RDBEScore
  (`inst/extdata/rdbes-code-snapshot.csv`, made with
  `data-raw/refreshRDBESCodeSnapshot.R`), so estimation needs no
  internet access. `icesVocab` is only suggested, for `refresh = TRUE`
  ([\#293](https://github.com/ices-tools-dev/RDBEScore/issues/293)).
- Breaking:
  [`filterRDBESDataObject()`](https://ices-tools-dev.github.io/RDBEScore/reference/filterRDBESDataObject.md)
  now removes downstream orphans by default. Use `killOrphans = FALSE`
  to retain them.
  [`filterAndTidyRDBESDataObject()`](https://ices-tools-dev.github.io/RDBEScore/reference/filterAndTidyRDBESDataObject.md)
  is deprecated pending removal. Its help page documents the explicit
  filtering, broken-link cleanup and orphan-removal sequence needed to
  reproduce its behavior
  ([\#281](https://github.com/ices-tools-dev/RDBEScore/issues/281)).
- Removed the unused internal estimation prototypes
  `doDBEestimantionObjUpp()`, `doDBestimation()` and
  `createDBEPrepObj()`
  ([\#280](https://github.com/ices-tools-dev/RDBEScore/issues/280)).
- Documentation: revised function examples to run with packaged or small
  synthetic data, retaining `\dontrun` for examples that demonstrate
  strict validation errors
  ([\#272](https://github.com/ices-tools-dev/RDBEScore/issues/272)).
- Breaking:
  [`getLinkedDataFromLevel()`](https://ices-tools-dev.github.io/RDBEScore/reference/getLinkedDataFromLevel.md)
  now returns the requested field and target-table columns in both
  directions, without adding intermediate hierarchy ids
  ([\#268](https://github.com/ices-tools-dev/RDBEScore/issues/268)).
  Non-id requested fields are retained when going down the hierarchy.
  [`getLowerTableSubsets()`](https://ices-tools-dev.github.io/RDBEScore/reference/getLowerTableSubsets.md)
  avoids duplicated requested-field columns.
- Package README updated with AI usage guidelines
- Dependencies: removed `dplyr` from Imports. Joins now use the internal
  `data.table` helper
  [`joinDT()`](https://ices-tools-dev.github.io/RDBEScore/reference/joinDT.md),
  which keeps dplyr’s row order, column order and `.x`/`.y` suffixes, so
  results are unchanged;
  [`filterRDBESEstObject()`](https://ices-tools-dev.github.io/RDBEScore/reference/filterRDBESEstObject.md)
  and the vignette use base R/`data.table` instead of dplyr.
- Bug fix: addressed
  [\#259](https://github.com/ices-tools-dev/RDBEScore/issues/259)
  selecting multiple strata with
  [`addCLtoLowerCS()`](https://ices-tools-dev.github.io/RDBEScore/reference/addCLtoLowerCS.md)

## RDBEScore 0.3.5

- Bug fix: addressed
  [\#251](https://github.com/ices-tools-dev/RDBEScore/issues/251).
- Docs/params: expanded docs for
  [`combineRDBESDataObjects()`](https://ices-tools-dev.github.io/RDBEScore/reference/combineRDBESDataObjects.md)
  and
  [`createRDBESDataObject()`](https://ices-tools-dev.github.io/RDBEScore/reference/createRDBESDataObject.md);
  clarified hierarchy behavior and `...` options (strict, verbose,
  hierarchy).
- Mixed hierarchies:
  [`combineRDBESDataObjects()`](https://ices-tools-dev.github.io/RDBEScore/reference/combineRDBESDataObjects.md)
  now warns/errors when objects use different hierarchies (`strict=TRUE`
  for error).
- ID tables:
  [`createTableOfRDBESIds()`](https://ices-tools-dev.github.io/RDBEScore/reference/createTableOfRDBESIds.md)
  merging more robust by hierarchy; clearer BV handling and console
  output.

## RDBEScore 0.3.4

- Defaults:
  [`createRDBESDataObject()`](https://ices-tools-dev.github.io/RDBEScore/reference/createRDBESDataObject.md)
  now runs validation by default
- Estimation object: added `incDesignVariables` to
  [`createRDBESEstObject()`](https://ices-tools-dev.github.io/RDBEScore/reference/createRDBESEstObject.md)
  to optionally drop design variables; convert character columns to
  factors to reduce size.
- SA sub-sampling: replaced recursive logic with a self-join + lookup
  (`prepareSubSampleLevelLookup`), with warnings for missing or
  non‑unique matches.
- Memory: added frequent [`gc()`](https://rdrr.io/r/base/gc.html) calls
  across estimation/join steps for large data.
- Joins: improved field selection for hierarchy 7 in
  [`procRDBESEstObjUppHier()`](https://ices-tools-dev.github.io/RDBEScore/reference/procRDBESEstObjUppHier.md);
  clarified logic for selecting `VDid` fields.
- Docs/CI: added pkgdown GitHub Actions workflow; improved function docs
  (params/returns); updated `.Rbuildignore` and package URLs.
- Vignettes: updated estimation workflow and sub-sampling sections;
  added memory tips, minimal examples, and brief benchmarking notes.
- Performance:
  [`filterRDBESDataObject()`](https://ices-tools-dev.github.io/RDBEScore/reference/filterRDBESDataObject.md)
  now uses `data.table` for faster filtering.

## RDBEScore 0.3.3

- Update to work with with the 2025 RDBES data call format

## RDBEScore 0.3.2

- Can import zip files of the updated download format where each
  hierarchy is in a separate directory
- added optional install method to readme

## RDBEScore 0.3.1

- update to the latest RDBES data format (version 1.19.20)

## RDBEScore 0.3.0 - 20/11/2023

This version introduces a bunch of changes to the package. The updated
behaviour is best explained in the vignettes. The main changes are:

- The package has been updated to use the newest RDBES data format
  (version 1.19.18)
- S3 methods print, summary and sort have been added for the
  `RDBESDataObject` class
- All vignettes are updated to reflect the changes in the package
- A lot of example data is added to the package from packages survey and
  SDAResources
- Example data for RDBES hierarchies 1, 5 and 8 is added to the package
  data
- function `createRDBESDataObject` is now the only data import function
  in the package
- `createRDBESDataObject` accepts .zip files, al list of data frames and
  folder of. csv files as input
- a `strict` parameter is added to `validateRDBESDataObject` to control
  the strictness of the validation
- A new set of tests have been added to the package

Also some minor fixes to functions have been added.

## RDBEScore 0.2.0

- `generateZerosUsingSL`: fixed behaviour and added tests for function

## RDBEScore 0.1.0

- `RDBESRawObjects` (and associated functions) have been renamed to
  `RDBESDataObjects`. Code from previous versions of the package will
  need to be updated.
