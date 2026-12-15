# Raising within the sample

Says how the measured fish of a sample are scaled to the catch fraction
of the SA record. Given as `SA = ` in
[`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md).
The factor is per SA record. With sub-samples it is the product along
the SA chain.

## Usage

``` r
sampleRaising(method = c("weight", "count", "none"))
```

## Arguments

- method:

  `"weight"`, `"count"` or `"none"`.

## Value

An object of class `RDBESSampleRaising`.

## Details

|                      |                                                 |
|----------------------|-------------------------------------------------|
| method               | factor per SA record                            |
| `"weight"` (default) | `SAtotalWtMes / SAsampWtMes`                    |
| `"count"`            | `SAnumTotal / SAnumSamp`                        |
| `"none"`             | 1: the measured fish are the sample, not scaled |

The auxiliary x of the DE or totals ratio is scaled with the same
factor, so x and the numbers at age stay consistent.

## Development review

- AI-assisted: Yes

- Review: pending

- Notes/scope:

## See also

[`raisingScheme()`](https://ices-tools-dev.github.io/RDBEScore/reference/raisingScheme.md)

## Examples

``` r
sampleRaising("none")
#> $method
#> [1] "none"
#> 
#> attr(,"class")
#> [1] "RDBESSampleRaising"
```
