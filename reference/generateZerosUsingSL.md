# Generate zeros in samples using Species List information

examples for now see
https://github.com/ices-eg/WK_RDBES/tree/master/WKRDB-EST2/chairs/Nuno

## Usage

``` r
generateZerosUsingSL(x, verbose = FALSE, strict = TRUE)
```

## Arguments

- x:

  RDBES data frame

- verbose:

  (Optional) Set to TRUE if you want informative text printed out, or
  FALSE if you don't. The default is FALSE.

- strict:

  (Optional) This function validates its input data - should the
  validation be strict? The default is TRUE.

## Value

RDBES data frame where SA was complemented with species looked for
(sensu in sampling objectives) but not registered in sample

## Development review

- AI-assisted: No

- Human review: rix133
