# Get the excel downloads path for criteria files

Get the excel downloads path for criteria files

## Usage

``` r
.TADA_get_downloads_path(filename = NULL, path = NULL)
```

## Arguments

- filename:

  Character. The name of the .xlsx file to locate. Default is NULL,
  which returns the selected download folder path only.

- path:

  Character. Optional custom directory path to save files. If NULL, the
  default Downloads folder will be used.

## Value

A full file path combining the chosen directory and filename, or the
directory path only if filename is NULL.

## Examples

``` r
if (FALSE) { # \dontrun{
# saves to default Downloads path
myfilepath <- .TADA_get_downloads_path("criteria.xlsx")
# results in an error if a path is not found
myfilepath <- .TADA_get_downloads_path("criteria.xlsx", path = "C:/myfolder")
} # }
```
