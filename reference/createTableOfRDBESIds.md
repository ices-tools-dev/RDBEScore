# Create a table of RDBES Ids

Create a table of RDBES Ids

## Usage

``` r
createTableOfRDBESIds(x, addSAseqNums = TRUE)
```

## Arguments

- x:

  RDBESdataObject

- addSAseqNums:

  should SAseqNum be included? Default value is TRUE

## Value

data frame of Ids of all tables in sampling hierarchy

## Development review

- AI-assisted: Yes

- Review: rix133

- Notes/scope:

## Examples

``` r
idTable <- RDBEScore:::createTableOfRDBESIds(Pckg_survey_apistrat_H1)
#> Processing DE table. 
#> Merging DE  with  SD  tables. 
#> Using DEid  from  DE table and SDid  from  SD table. 
#> Using DEid  from  DE table and SDid  from  SD table. 
#> Processing SD table. 
#> Merging SD  with  VS  tables. 
#> Using SDid  from  SD table and VSid  from  VS table. 
#> Processing VS table. 
#> Merging VS  with  FT  tables. 
#> Using VSid  from  VS table and FTid  from  FT table. 
#> Processing FT table. 
#> Merging FT  with  FO  tables. 
#> Using FTid  from  FT table and FOid  from  FO table. 
#> Processing FO table. 
#> Merging FO  with  SS  tables. 
#> Using FOid  from  FO table and SSid  from  SS table. 
#> Processing SS table. 
#> Merging SS  with  SA  tables. 
#> Using SSid  from  SS table and SAid SAseqNum, and SAparSequNum from  SA table. 
#> Processing SA table. 
#> Merging SA  with  FM  tables. 
#> Using SAid  from  SA table and FMid  from  FM table. 
#> Processing FM table. 
#> Merging FM  with  BV  tables. 
#> Using FMid  from  FM table and BVid and BVfishId from  BV table. 
head(idTable)
#>    DEid  SDid   VSid  FTid   FOid   SSid    SAid FMid BVid BVfishId SAseqNum
#> 1 13793 13825 143064 74738 268343 452616 2857923   NA   NA     <NA>        1
#> 2 13793 13825 143065 74739 268344 452617 2857924   NA   NA     <NA>       10
#> 3 13793 13825 143066 74740 268345 452618 2857925   NA   NA     <NA>      100
#> 4 13793 13825 143067 74741 268346 452619 2857926   NA   NA     <NA>      101
#> 5 13793 13825 143068 74742 268347 452620 2857927   NA   NA     <NA>      102
#> 6 13793 13825 143069 74743 268348 452621 2857928   NA   NA     <NA>      103
#>   SAparSequNum
#> 1           NA
#> 2           NA
#> 3           NA
#> 4           NA
#> 5           NA
#> 6           NA
```
