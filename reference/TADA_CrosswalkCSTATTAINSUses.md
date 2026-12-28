# Retrieve or Update ATTAINS Uses to CST Uses Crosswalk

This function generates a crosswalk between the uses in ATTAINS with the
uses in the Criteria Search Tool (CST). TADA has created an internal
uses alias crosswalk. Users can use this function to look at all of the
unique ATTAINS.UseName defined for an organization and a list of
potential matches found. Users can choose to supply a paramRef and/or
AU_UsesRef in this function to help narrow down the list further to only
uses that will be relevant to proceed with analysis in Module 3.

## Usage

``` r
TADA_CrosswalkCSTATTAINSUses(
  org_id = NULL,
  paramRef = NULL,
  source = NULL,
  excel = FALSE,
  overwrite = FALSE
)
```

## Arguments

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
  TADA_ComparableDataIdentifier(s) and ATTAINS.ParameterName(s). If
  provided, the ATTAINS.UseName will be filtered by only uses associated
  with the parameters in this ref from prior ATTAINS assessment cycles.

- source:

  return matches from the CST from different methods from the TADA Uses
  Alias table. Options include "percent_word", "column_indicator",
  "both" or left as NULL for any methods.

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

## Value

A dataframe which contains the columns: TADA.ComparableDataIdentifier,
ATTAINS.OrganizationIdentifier, ATTAINS.ParameterName, and
ATTAINS.FlagUseName. Users will need to review the crosswalk between
ATTAINS.ParameterName, ATTAINS.UseName and
TADA.ComparableDataIdentifier.

## Examples

``` r
# returns full list of ATTAINS.UseName and uses from the CST
usesRef_All <- TADA_CrosswalkCSTATTAINSUses()
#> TADA_CrosswalkCSTATTAINSUses: paramRef = NULLreturning all ATTAINS.UseName for your organization and the TADA recommended use names from the Criteria Search Tool(CST)
#> TADA_UsesRef: org_id = NULLNo organization specified. Returning all ATTAINS.UseName from the ATTAINS domain.
#> EQ_DomainValues: For use_name the values in the 'name' column of the function output are the allowable values for rExpertQuery functions.
#> EQ_DomainValues: domain list retrieved from ATTAINS web services.

# First, generate and fill out a parameter crosswalk (see TADA_CrosswalkWQPATTAINSParam()):
paramRef_UT <- TADA_CrosswalkWQPATTAINSParam(Data_Nutrients_UT, org_id = "UTAHDWQ", excel = FALSE)
#> TADA_CrosswalkWQPATTAINSParam: auto_assign == 'All' was selected, finding an alias ATTAINS.ParameterName match for each TADA.ComparableDataIdentifier - by WQP CharacteristicName if one is found.

usesRef_UT <- TADA_CrosswalkCSTATTAINSUses( org_id = "UTAHDWQ", paramRef = paramRef_UT)
#> EQ_DomainValues: For use_name the values in the 'name' column of the function output are the allowable values for rExpertQuery functions.
#> EQ_DomainValues: domain list retrieved from ATTAINS web services.
```
