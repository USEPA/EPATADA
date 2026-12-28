# Criteria and Methodology Template

Assessment criteria and methodologies used to evaluate water quality
vary across the nation. TADA users can use this template to define the
criteria and methodologies for each parameter-use combination of
interest for their organization.

## Usage

``` r
TADA_DefineCriteriaMethodology(
  .data,
  org_id = NULL,
  MLSummaryRef = NULL,
  criteriaMethods = NULL,
  auto_assign = FALSE,
  displayUniqueId = TRUE,
  excel = FALSE,
  overwrite = FALSE,
  path = NULL
)
```

## Arguments

- .data:

  A TADA data frame. Run all desired cleaning, processing,
  harmonization, filtering, and censored-data handling before using this
  function.

- org_id:

  ATTAINS organization identifier. `"USEPA"` may be used to populate EPA
  304(a) recommended criteria for matching `TADA.CharacteristicName`
  values. `"All"` returns all prior ATTAINS information across
  organizations as separate rows. `"NULL"` returns all unique prior
  ATTAINS information without organization labels for manual editing.

- MLSummaryRef:

  Optional spatial crosswalk used to assign unique spatial criteria to a
  parameter, use, waterbody, or monitoring site/assessment unit. If
  supplied, it must contain: `"ATTAINS.OrganizationIdentifier"`,
  `"ATTAINS.AssessmentUnitIdentifier"`,
  `"MonitoringLocationIdentifier"`, `"MonitoringLocationTypeName"`,
  `"TADA.ComparableDataIdentifier"`, `"ATTAINS.ParameterName"`,
  `"ATTAINS.UseName"`, `"ATTAINS.WaterType"`, `"SaltFresh"`,
  `"DepthCategory"`, `"LongitudeMeasure"`, `"LatitudeMeasure"`,
  `"IncludeOrExclude"`, and `"UniqueSpatialCriteria"`. When supplied and
  `displayUniqueId` is not specified, IDs are retained by default.

- criteriaMethods:

  Optional user-supplied criteria and methodology table. Supplied values
  take priority. Any missing parameter/use combinations from the input
  data will be added and must be completed manually if analysis is
  desired.

- auto_assign:

  Logical; default `FALSE`. If `TRUE`, a draft criteria/methods table is
  generated using default assignment through
  [`TADA_CrosswalkWQPATTAINSParam()`](https://usepa.github.io/EPATADA/reference/TADA_CrosswalkWQPATTAINSParam.md),
  [`TADA_CrosswalkCSTATTAINSUses()`](https://usepa.github.io/EPATADA/reference/TADA_CrosswalkCSTATTAINSUses.md),
  [`TADA_CreateParamUseRef()`](https://usepa.github.io/EPATADA/reference/TADA_CreateParamUseRef.md),
  and
  [`TADA_MLSummary()`](https://usepa.github.io/EPATADA/reference/TADA_MLSummary.md).
  Requires `.data` and `org_id`.

- displayUniqueId:

  Logical. If `TRUE`, unique `TADA.ComparableDataIdentifier` values are
  shown in the output to define criteria and methodology.

- excel:

  A Boolean value that returns an excel spreadsheet if excel = TRUE.
  This spreadsheet is created in the user's downloads folder path. If
  you have any trouble locating the file, please type the following into
  your R console to locate it: file.path(Sys.getenv("USERPROFILE"),
  "Downloads"). The file will be named "CriteriaMethodology.xlsx". The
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

A list containing three data frames with the (1) criteria and
methodology table in TADA format, (2) the Data Dictionary table, and (3)
the Allowable Values table.

## Details

The table can be created manually, auto-populated from ATTAINS and the
Criteria Search Tool (CST) using the input WQP data frame, or built from
a pre-filled user-supplied criteria table template or MLSummaryRef
generated through the recommended Module 2 workflow using, in order:
[`TADA_CrosswalkWQPATTAINSParam()`](https://usepa.github.io/EPATADA/reference/TADA_CrosswalkWQPATTAINSParam.md),
[`TADA_CrosswalkCSTATTAINSUses()`](https://usepa.github.io/EPATADA/reference/TADA_CrosswalkCSTATTAINSUses.md),
[`TADA_CreateParamUseRef()`](https://usepa.github.io/EPATADA/reference/TADA_CreateParamUseRef.md),
and
[`TADA_MLSummary()`](https://usepa.github.io/EPATADA/reference/TADA_MLSummary.md).

The output is in a TADA compatible format and includes allowable values
for each column. Users may provide full criteria/methodology information
or only magnitude values. If criteria differ by acute vs. chronic
condition, waterbody type, season, or other factors, additional rows
should be created for each unique case. Additional columns capture data
sufficiency information such as minimum sample size, assessment period
dates, and seasonality.

Allowable values for `ATTAINS.UseName`, `ATTAINS.ParameterName`, and
`ATTAINS.OrganizationIdentifier` can be retrieved with:


    ATTAINS.uses <- rExpertQuery::EQ_DomainValues("use_name", api_key = .setEQKey())
    ATTAINS.parameters <- rExpertQuery::EQ_DomainValues("param_name", api_key = .setEQKey())
    ATTAINS.organizations <- rExpertQuery::EQ_DomainValues("org_id", api_key = .setEQKey())

## Examples

``` r
# empty dataframe with colnames
blank_criteria <- TADA_DefineCriteriaMethodology()
#> All arguments are blank, returning an empty dataframe with column names only.

# criteria table with all unique TADA.ComparableDataIdentifier from WQP data
UT_criteria_comparables <- TADA_DefineCriteriaMethodology(
  Data_Nutrients_UT,
  org_id = "UTAHDWQ", excel = TRUE
 )[[1]]

# auto assign param and uses crosswalk method
UT_criteria_auto <- TADA_DefineCriteriaMethodology(
  Data_MT_MissoulaCounty,
  org_id = "MTDEQ",
  auto_assign = TRUE
 )[[1]]
#> TADA_DefineCriteriaMethodology: auto_assign = TRUE was selected but no MLSummaryRef. Generating TADA_MLSummary with default assignment.
#> TADA_DefineCriteriaMethodology: auto_assign = TRUE was selected. Running TADA_CrosswalkWQPATTAINSParam with default assignment.
#> TADA_DefineCriteriaMethodology: auto_assign = TRUE was selected. Running TADA_CrosswalkCSTATTAINSUses with default assignment.
#> EQ_DomainValues: For use_name the values in the 'name' column of the function output are the allowable values for rExpertQuery functions.
#> EQ_DomainValues: domain list retrieved from ATTAINS web services.
#> EQ_DomainValues: For use_name the values in the 'name' column of the function output are the allowable values for rExpertQuery functions.
#> EQ_DomainValues: domain list retrieved from ATTAINS web services.
#> TADA_DefineCriteriaMethodology: removing any instances where CST Pollutant names are 'PH VARIATION', 'TEMPERATURE RISE ABOVE AMBIENT'. TADA functions cannot currently handle analysis for these instances.
#> Warning in TADA_DefineCriteriaMethodology: There are 1 TADA.CharacteristicName units that do not match with the CST autoassign MagnitudeUnit values. Converting these MagnitudeUnit values from CST to match TADA.ResultMeasure.MeasureUnitCode. Please review these conversions.

# retrieve criteria table from the TADACommunityHub
UT_criteria_CommunityHub <- TADA_GetCriteriaFile(org_id = "UTAHDWQ")

# provide and filters a user supplied criteria table using TADACommunityHub file
# to only relevant param/characteristics in their dataframe
UT_criteria_user <- TADA_DefineCriteriaMethodology(
  Data_MT_MissoulaCounty,
  org_id = "UTAHDWQ",
  criteriaMethods = UT_criteria_CommunityHub
 )[[1]]
```
