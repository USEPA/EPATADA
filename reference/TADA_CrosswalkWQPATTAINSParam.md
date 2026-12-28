# Create or Update ATTAINS Parameter to TADA ComparableDataIdentifier Crosswalk

Use this function to build a crosswalk between `ATTAINS.ParameterName`
and `TADA.ComparableDataIdentifier` for a selected organization in
ATTAINS.

## Usage

``` r
TADA_CrosswalkWQPATTAINSParam(
  .data,
  org_id = NULL,
  paramRef = NULL,
  auto_assign = "All",
  excel = FALSE,
  overwrite = FALSE,
  path = NULL
)
```

## Arguments

- .data:

  A TADA dataframe after all desired data cleaning, processing,
  harmonization, filtering, and censored data handling functions have
  been applied.

- org_id:

  The ATTAINS organization identifier must be supplied by the user.
  "USEPA" may be included as an org_id which will populate the EPA
  304(a) recommended criteria for any TADA.CharacteristicName if one is
  found. "All" or "NULL" are also allowable values and may be helpful
  for new ATTAINS users or those performing assessments for multiple
  states and tribes. If "All" is selected, this will return all prior
  ATTAINS information from all ATTAINS organizations in prior ATTAINS
  assessment cycles as individual rows for each organization. If "NULL"
  is selected all unique prior ATTAINS information from any ATTAINS
  organizations are returned but are not labeled and can be manually
  edited. Enter
  `rExpertQuery::EQ_DomainValues("org_id", api_key = .setEQKey())` into
  the console to get a list of valid organization identifiers. A list of
  organization identifiers can also be found by downloading the ATTAINS
  Domains Excel file:
  https://www.epa.gov/system/files/other-files/2025-02/domains_2025-02-25.xlsx.
  Organization identifiers are listed in the "code" column of the
  "OrgName" tab.

- paramRef:

  A data frame which contains a completed crosswalk between
  TADA_ComparableDataIdentifier(s) and ATTAINS.ParameterName(s). This
  data frame must contain at least these three column names:
  TADA.ComparableDataIdentifier, ATTAINS.ParameterName and
  ATTAINS.OrganizationIdentifier.

- auto_assign:

  Character string with value of "None", "All", or "Org". Default is
  "All". If a user selects "All" this provides a match between
  ATTAINS.ParameterName(s) and
  TADA.CharacteristicName(s)/TADA.ComparableDataIdentifier(s) using a
  TADA reviewed characteristic alias table. If "Org" is selected then
  this only returns the ATTAINS.ParameterName(s) and
  TADA.CharacteristicName(s)/ TADA.ComparableDataIdentifier(s) match if
  the specified ATTAINS organization has included that ATTAINS parameter
  name in past assessment cycles. If "None" is selected, users will be
  required to fill the crosswalk on their own completely or provide
  their own paramRef crosswalk which contains the crosswalk of
  ATTAINS.ParameterName(s) to
  TADA.CharacteristicName(s)/TADA.ComparableDataIdentifier(s).

- excel:

  A Boolean value that returns an excel spreadsheet if excel = TRUE.
  This spreadsheet is created in the user's downloads folder path. If
  you have any trouble locating the file, please type the following into
  your R console to locate it: file.path(Sys.getenv("USERPROFILE"),
  "Downloads"). The file will be named "ParamUseMLCrosswalks.xlsx". The
  excel spreadsheet will highlight the cells in which users should input
  information.

- overwrite:

  A Boolean value. If overwrite = TRUE, the excel file will be replaced
  (overwritten) by the new file you create if you re-run this function.
  Users should only specify overwrite = TRUE once they are ready to
  re-run this function if they have already ran it once.

- path:

  Character. Optional custom directory path to save files. If NULL, the
  default Downloads folder will be used.

## Value

An excel file or data frame which contains the columns:
TADA.ComparableDataIdentifier, ATTAINS.OrganizationIdentifier,
ATTAINS.ParameterName, and ATTAINS.FlagParameterName. Users will need to
complete the crosswalk between ATTAINS.ParameterName and
TADA.ComparableDataIdentifier.

## Details

Users may need multiple rows when:

1.  one ATTAINS parameter maps to multiple TADA identifiers, or

2.  one TADA comparable data identifier maps to multiple ATTAINS
    parameters.

A pre-existing crosswalk can be supplied via `paramRef`. It must
include: `TADA.ComparableDataIdentifier`, `ATTAINS.ParameterName`, and
`ATTAINS.OrganizationIdentifier`. Existing matches are retained and any
additional TADA.ComparableDataIdentifiers found in your WQP data frame
will need to be defined.

If no suitable ATTAINS parameter exists, users may contact
`attains@epa.gov`. Any valid ATTAINS domain value may be used, even if
it was not previously used by the selected organization. If a parameter
was not used before by that organization, it will be flagged in
`ATTAINS.FlagParameterName`.

## Examples

``` r
if (FALSE) { # \dontrun{
# This creates a blank paramRef template of UT Nutrients data.
paramRef_UT_none <- TADA_CrosswalkWQPATTAINSParam(
  Data_Nutrients_UT,
  org_id = "UTAHDWQ", auto_assign = "None", excel = FALSE
)

# This auto assigns a crosswalk, which is NOT specific to the org_id
paramRef_UT <- TADA_CrosswalkWQPATTAINSParam(
 Data_Nutrients_UT,
 auto_assign = "All",
 org_id = "UTAHDWQ",
 excel = FALSE)

# user modifies the table
modified.paramRef_UT <- dplyr::mutate(
  paramRef_UT, ATTAINS.ParameterName = dplyr::case_when(
    grepl("AMMONIA", TADA.ComparableDataIdentifier) ~ "AMMONIA, TOTAL",
    grepl("NITROGEN_TOTAL_AS N_MG/L", TADA.ComparableDataIdentifier) ~ "NITROGEN",
    grepl(
      "NITRATE_TOTAL_AS N_MG/L", TADA.ComparableDataIdentifier) ~
      "NITRATE/NITRITE (NITRITE + NITRATE AS N)"
    )
   ) |>
   dplyr::distinct()

# user supplies the modified crosswalk
paramRef_UT2 <- TADA_CrosswalkWQPATTAINSParam(
  Data_Nutrients_UT, auto_assign = "None",
  paramRef = modified.paramRef_UT, org_id = "UTAHDWQ", excel = FALSE
)
} # }
```
