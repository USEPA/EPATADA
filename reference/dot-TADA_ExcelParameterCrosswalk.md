# Generate WQP to ATTAINS Parameter and Optional CST Crosswalk Excel File

Create or refresh an Excel workbook to manage parameter crosswalks
between user-provided values and EPA ATTAINS domain values. The workbook
contains three sheets:

## Usage

``` r
.TADA_ExcelParameterCrosswalk(
  ParametersCrosswalk,
  org_id,
  overwrite = FALSE,
  filename = "ParamUseMLCrosswalks.xlsx"
)
```

## Arguments

- ParametersCrosswalk:

  A data frame containing the parameter crosswalk template to write to
  the `ParametersCrosswalk` worksheet. It must include a column named
  `ATTAINS.ParameterName`, and may include additional columns that will
  be written as-is.

- org_id:

  Character or vector of character values identifying the
  organization(s) from ATTAINS.

- overwrite:

  Logical; if `TRUE`, overwrite an existing file at the destination
  path. If `FALSE` and the file already exists, a new file name with a
  timestamp is created. Defaults to `FALSE`.

- filename:

  Character string giving the output Excel filename. Defaults to
  `"ParamUseMLCrosswalks.xlsx"`.

## Value

The path to the saved workbook, invisibly. The function is called for
its side effects of creating and saving an Excel file.

## Details

- `ATTAINS.PriorOrgParamUseRef`: a reference table containing the
  history of all parameter use combinations for the selected
  organization (from any cycle year for an organization). Note: ATTAINS
  parameters are not limited to an organization.

- `ParametersCrosswalk`: the editable crosswalk table for the current
  organization, including data validation and status/helper formulas.

- `Index`: a hidden support sheet used to store lookup values for drop
  downs and formula-driven validation messages.

The function loads a packaged reference dataset of ATTAINS parameter use
history, filters it to the supplied `org_id`, and writes it to the
workbook. It then populates the `ParametersCrosswalk` sheet, adds a drop
down list of allowable ATTAINS parameter names, and inserts formulas
that help users identify whether a selected parameter is:

- missing or marked not applicable,

- absent from the ATTAINS domain list,

- previously used by another organization, or

- previously used by the same organization.

If the target Excel file already exists and `overwrite = FALSE`, a
timestamped filename will be generated instead of replacing the existing
file.

The workbook is written with the following behaviors:

- The `ParametersCrosswalk` sheet is visible and editable.

- The `Index` sheet is hidden.

- A drop down validation list is applied to column 3 of
  `ParametersCrosswalk` for rows 2 through 1000.

- Status and modification message formulas are written for up to the
  first 100 data rows.

- Conditional formatting highlights blank, populated, and
  `"Not Applicable for Analysis."` entries in the parameter-name column.

## See also

[`TADA_ColorPalette()`](https://usepa.github.io/EPATADA/reference/TADA_ColorPalette.md)
for workbook styling.

## Examples

``` r
if (FALSE) { # \dontrun{
 Montana_example <- TADA_CrosswalkCSTWQPATTAINSParam(
    Data_MT_MissoulaCounty,
    org_id = "MTDEQ",
    auto_assign = "Org"
 )

# Build a workbook using an existing crosswalk template generated from
# either TADA_CrosswalkCSTWQPATTAINSParam or TADA_CrosswalkWQPATTAINSParam
out_file <- EPATADA:::.TADA_ExcelParameterCrosswalk(
  ParametersCrosswalk = Montana_example,
  org_id = c("ORG123"),
  overwrite = FALSE,
  filename = "ParamUseMLCrosswalks.xlsx"
)
} # }
```
