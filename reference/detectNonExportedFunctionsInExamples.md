# Detect Non-Exported Functions Used in Package Examples

Scans the `man/` directory of an R package and identifies calls to
non-exported functions in the examples sections of its Rd documentation.
Function definitions are collected from the package's `R/` directory,
and exported function names are read from the package's `NAMESPACE`
file.

## Usage

``` r
detectNonExportedFunctionsInExamples(pkgPath)
```

## Arguments

- pkgPath:

  Character string specifying the path to the root directory of an R
  package source tree. The directory should contain `man/`, `R/`, and
  `NAMESPACE`.

## Value

A data frame with one row per detected call and the following columns:

- topic:

  Name of the Rd documentation topic in which the call was detected,
  usually the filename without the `.Rd` extension.

- function_name:

  Name of the non-exported function detected in the example.

- call_type:

  Type of call: `unqualified` for a direct function call, or
  `explicit :::` for an explicitly namespace-qualified call using the
  triple-colon operator.

- defined_in_package:

  Logical value indicating whether the function was found among the
  function definitions detected in the package's `R/` source files.

If no matching calls are found, an empty data frame with these columns
is returned.

## Details

The function does not execute examples. It parses the documentation and
source files to identify candidate calls to non-exported functions.

The function identifies two types of calls:

- Unqualified calls to functions defined in the package source that are
  not listed as exports in `NAMESPACE`.

- Calls using `pkg:::fun()`, where `pkg` matches the package directory
  name and `fun` is not exported.

The `defined_in_package` column is based on static inspection of source
files. A value of `FALSE` for an explicitly qualified call means that a
matching direct function definition was not found. This does not
necessarily mean that the function is absent; it may be generated
dynamically or defined in a form not recognized by the detector.

The analysis is static and may not identify calls created dynamically
through mechanisms such as [`get()`](https://rdrr.io/r/base/get.html),
[`assign()`](https://rdrr.io/r/base/assign.html), or metaprogramming. It
also relies on the package's source files and `NAMESPACE` being
consistent with the documentation being inspected.

## Development review

- AI-assisted: Yes

- Review:

- Notes/scope: not really reviewed, just worked when needed and could be
  useful in the future

## See also

[`tools::parse_Rd()`](https://rdrr.io/r/tools/parse_Rd.html),
[`tools::Rd2ex()`](https://rdrr.io/r/tools/Rd2HTML.html)

## Examples

``` r
if (FALSE) { # \dontrun{
# Scan a local package source directory
issues <- detectNonExportedFunctionsInExamples("path/to/package")

# Display all detected calls
print(issues)

# Inspect calls whose definitions were not found in the source
subset(issues, defined_in_package == FALSE)
} # }
```
