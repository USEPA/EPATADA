# Create or Update ATTAINS Parameter and Use crosswalk

This function generates a crosswalk of ATTAINS parameter names and use
names for a TADA data frame and selected ATTAINS organization(s). Users
should review each ATTAINS.ParameterName and ATTAINS.UseName combination
to ensure it maps correctly to the intended
TADA.ComparableDataIdentifier.

## Usage

``` r
TADA_CreateParamUseRef(
  .data,
  org_id = NULL,
  paramRef = NULL,
  paramUseRef = NULL,
  usesRef = NULL,
  auto_assign = FALSE,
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

- paramUseRef:

  A data frame which contains a completed crosswalk of
  ATTAINS.ParameterName(s) that will be analyzed for each
  ATTAINS.UseName. Users will need to ensure this crosswalk contains the
  appropriate column names in order to run the function. Users who have
  previously completed this crosswalk table can re-use it and review
  this output for accuracy.

- usesRef:

  An optional data frame containing a crosswalk between ATTAINS use
  names and CST use names. If supplied, this table is used to map
  ATTAINS.UseName to CST.UseName.

- auto_assign:

  A boolean value. If TRUE, this will assign all unique ATTAINS.UseName
  to an ATTAINS.ParameterName if that parameter has not been included in
  prior ATTAINS assessment cycles for that
  ATTAINS.OrganizationIdentifier. If FALSE, the value for
  ATTAINS.UseName will be left blank for that ATTAINS.ParameterName and
  you will need to manually assign the use names as needed.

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

A dataframe which contains the columns: TADA.ComparableDataIdentifier,
ATTAINS.OrganizationIdentifier, ATTAINS.ParameterName, and
ATTAINS.FlagUseName. Users will need to review the crosswalk between
ATTAINS.ParameterName, ATTAINS.UseName and
TADA.ComparableDataIdentifier.

## Details

Before running this function, users must first create a parameter
crosswalk using either TADA_CrosswalkWQPATTAINSParam() or
TADA_CrosswalkCSTWQPATTAINSParam(), depending on the source data. Unique
ATTAINS.UseName values are retrieved from prior ATTAINS assessment
cycles through ATTAINS Expert Query. If a parameter maps to multiple
comparable data identifiers, users must decide whether each one should
receive an ATTAINS.UseName or be excluded.

If a use name is not available in prior ATTAINS domain values, users can
contact the ATTAINS help desk at <attains@epa.gov>. New uses may also be
supplied through AU_UsesRef or paramUseRef. If AU_UsesRef is provided,
the function attempts to assign use names to ATTAINS parameters by
matching ATTAINS.WaterType values from the AU crosswalk to ATTAINS
Expert Query results.

Users may also manually edit the output or override Excel data
validation. The ATTAINS.FlagUseName column indicates whether a use name
was found in prior ATTAINS assessment cycles for the given organization
and parameter.

## See also

[`TADA_CrosswalkWQPATTAINSParam()`](https://usepa.github.io/EPATADA/reference/TADA_CrosswalkWQPATTAINSParam.md)

## Examples

``` r
# First, generate and fill out a parameter crosswalk (see TADA_CrosswalkWQPATTAINSParam()):
paramRef_UT <- TADA_CrosswalkCSTWQPATTAINSParam(
 Data_Nutrients_UT,
 auto_assign = "All",
 org_id = "UTAHDWQ",
 excel = FALSE)
#> TADA_CrosswalkWQPATTAINSParam: auto_assign == 'All' was selected, finding an alias ATTAINS.ParameterName match for each TADA.ComparableDataIdentifier - by WQP CharacteristicName if one is found.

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

paramRef_UT2 <- TADA_CrosswalkCSTWQPATTAINSParam(
  Data_Nutrients_UT, auto_assign = "None",
  paramRef = modified.paramRef_UT, org_id = "UTAHDWQ", excel = FALSE
)

# Recommended step: Modify the ATTAINS.UseName to CST.UseName crosswalk.

# Generate the default TADA uses crosswalk table
usesRef_UT <- TADA_CrosswalkCSTATTAINSUses(org_id = "UTAHDWQ", paramRef = paramRef_UT2)
#> EQ_DomainValues: For use_name the values in the 'name' column of the function output are the allowable values for rExpertQuery functions.
#> EQ_DomainValues: domain list retrieved from ATTAINS web services.

# Users can modify this crosswalk to define which uses are truly an alias
# to match the CST uses to those ATTAINS uses they've defined
modified.useRef_UT <- dplyr::filter(
  usesRef_UT,
    USE_CLASS_NAME_LOCATION_ETC == "AQUATIC WILDLIFE; CLASSES 3A, 3B, 3C, 3D" &
      (ATTAINS.UseName == "AQUATIC WILDLIFE (COLD WATER)" |
      ATTAINS.UseName == "AQUATIC WILDLIFE (WARM WATER)") |
    (USE_CLASS_NAME_LOCATION_ETC == "DOMESTIC SOURCE, CLASS 1C" &
      ATTAINS.UseName == "DOMESTIC SOURCE")) |>
      dplyr::distinct()

# Next, enter the crosswalk generated above as the paramRef function input
# for TADA_CrosswalkCSTATTAINSUses():
paramUsesRef_UT <- TADA_CreateParamUseRef(
  org_id = "UTAHDWQ",
  Data_Nutrients_UT,
  usesRef = modified.useRef_UT,
  paramRef = paramRef_UT2,
  excel = FALSE
)
#> TADA_CreateParamUseRef: 
#>   NAs were found in ATTAINS.ParameterName. 
#>   Please ensure that you have inputted all field values of interest in 
#>   the ATTAINS.ParameterName column generated from TADA_CrosswalkWQPATTAINSParam().

# Now, let's use auto_assign = TRUE
paramUsesRef_UT2 <- TADA_CreateParamUseRef(
  org_id = "UTAHDWQ",
  Data_Nutrients_UT,
  usesRef = modified.useRef_UT,
  auto_assign = TRUE,
  paramRef = paramRef_UT2,
  excel = FALSE
)
#> TADA_CreateParamUseRef: 
#>   NAs were found in ATTAINS.ParameterName. 
#>   Please ensure that you have inputted all field values of interest in 
#>   the ATTAINS.ParameterName column generated from TADA_CrosswalkWQPATTAINSParam().

# what if you do not define the usesRef crosswalk?
# TADA will use the default internal TADA uses crosswalk to showcase any
# uses that may be synonymous between ATTAINS and CST
paramUsesRef_UT3 <- TADA_CreateParamUseRef(
  org_id = "UTAHDWQ",
  Data_Nutrients_UT,
  usesRef = NULL,
  auto_assign = FALSE,
  paramRef = paramRef_UT2,
  excel = FALSE
)
#> TADA_CreateParamUseRef: 
#>   NAs were found in ATTAINS.ParameterName. 
#>   Please ensure that you have inputted all field values of interest in 
#>   the ATTAINS.ParameterName column generated from TADA_CrosswalkWQPATTAINSParam().
#> EQ_DomainValues: For use_name the values in the 'name' column of the function output are the allowable values for rExpertQuery functions.
#> EQ_DomainValues: domain list retrieved from ATTAINS web services.
#> Warning: You did not supply a usesRef, returning a list of all prior ATTAINS.UseName and CST.UseName that have been identified as a potential alias

```
