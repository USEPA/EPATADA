#' Get Monitoring Location Identifier and Assessment Unit Identifier
#' Crosswalk from ATTAINS
#'
#' Tribes and States who participate in electronic reporting of water quality
#' conditions through EPA ATTAINS may optionally submit a crosswalk of WQP
#' monitoring location identifiers associated with their assessment units to
#' ATTAINS. If an organization has recorded this information in ATTAINS,
#' this function can be used to get the ATTAINS user submitted crosswalk of
#' known monitoring location identifiers and assessment units. As of 2025, all
#' tribal nations record this information in ATTAINS but only a few states.
#'
#' @param org_id Character vector. ATTAINS organization identifier(s). Use "all"
#'   (default) to retrieve the national extract for all organizations.
#' @param batch_upload Logical. If TRUE, return columns formatted for ATTAINS
#'   batch upload (ASSESSMENT_UNIT_ID, MS_ORG_ID, MS_LOCATION_ID, MS_DATA_LINK).
#'   If FALSE (default), return TADA workflow column names.
#' @param api_key Optional API key for Expert Query. If NULL, the default TADA key
#'   will be used via .setEQKey().
#' @return A data.frame. When batch_upload = FALSE, columns:
#'   OrganizationIdentifier, ATTAINS.OrganizationIdentifier,
#'   ATTAINS.MonitoringLocationIdentifier, ATTAINS.AssessmentUnitIdentifier,
#'   ATTAINS.MonitoringDataLinkText, ATTAINS.WaterType.
#'   When batch_upload = TRUE, columns:
#'   MS_ORG_ID, MS_LOCATION_ID, ASSESSMENT_UNIT_ID, MS_DATA_LINK.
#' @export
TADA_GetATTAINSAUMLCrosswalk <- function(
  org_id = "all",
  batch_upload = FALSE,
  api_key = NULL
) {
  # Ensure rExpertQuery is available
  if (!requireNamespace("rExpertQuery", quietly = TRUE)) {
    stop(
      "TADA_GetATTAINSAUMLCrosswalk requires the 'rExpertQuery' package. Please install it."
    )
  }

  # Default API key if not supplied
  if (is.null(api_key)) {
    api_key <- .setEQKey()
  }

  # Reference table of all ATTAINS org IDs (expects a column named 'code')
  org.ref <- TADA_GetATTAINSOrgIDsRef()

  # Normalize and detect "all"
  is_all <- length(org_id) == 1 &&
    is.character(org_id) &&
    tolower(org_id) == "all"

  # Validate user-supplied org_ids when not "all"
  if (!is_all) {
    bad <- setdiff(org_id, org.ref$code)
    if (length(bad) > 0) {
      stop(
        "TADA_GetATTAINSAUMLCrosswalk: organization identifier(s) not found in ATTAINS: ",
        paste(bad, collapse = ", ")
      )
    }
  }

  # Retrieve AU–ML crosswalk
  au.info <- NULL
  if (is_all) {
    au.info <- spsUtil::quiet(rExpertQuery::EQ_NationalExtract("au_mls"))
  } else {
    # Retrieve per org and bind to ensure consistency across EQ implementations
    pulls <- lapply(org_id, function(oid) {
      spsUtil::quiet(tryCatch(
        rExpertQuery::EQ_AUsMLs(org_id = oid, api_key = api_key),
        error = function(e) NULL
      ))
    })
    pulls <- pulls[vapply(
      pulls,
      function(x) is.data.frame(x) && nrow(x) > 0,
      logical(1)
    )]
    if (length(pulls) > 0) {
      au.info <- dplyr::bind_rows(pulls)
    } else {
      au.info <- NULL
    }
  }

  # If nothing returned, provide a correctly-shaped empty data.frame
  if (is.null(au.info) || !is.data.frame(au.info) || nrow(au.info) == 0) {
    empty <- data.frame(
      OrganizationIdentifier = character(0),
      ATTAINS.OrganizationIdentifier = character(0),
      ATTAINS.MonitoringLocationIdentifier = character(0),
      ATTAINS.AssessmentUnitIdentifier = character(0),
      ATTAINS.MonitoringDataLinkText = character(0),
      ATTAINS.WaterType = character(0),
      stringsAsFactors = FALSE
    )
    # Informative message for users
    org_label <- if (is_all) {
      "all organizations"
    } else {
      if (length(org_id) > 1) {
        paste0(
          paste(org_id[-length(org_id)], collapse = ", "),
          " and ",
          org_id[length(org_id)]
        )
      } else {
        org_id
      }
    }
    message(
      "TADA_GetATTAINSAUMLCrosswalk: No AU/ML crosswalk records returned from ATTAINS for ",
      org_label,
      "."
    )
    return(empty)
  }

  # Ensure required columns exist; add if missing
  needed <- c(
    "monitoringLocationId",
    "monitoringLocationOrgId",
    "assessmentUnitId",
    "monitoringLocationDataLink",
    "waterType",
    "organizationId"
  )
  for (nm in setdiff(needed, names(au.info))) {
    au.info[[nm]] <- NA_character_
  }

  # Build normalized crosswalk
  au.crosswalk <- au.info |>
    dplyr::filter(!is.na(monitoringLocationId) & monitoringLocationId != "") |>
    dplyr::distinct() |>
    dplyr::transmute(
      OrganizationIdentifier = monitoringLocationOrgId,
      ATTAINS.OrganizationIdentifier = organizationId,
      ATTAINS.MonitoringLocationIdentifier = monitoringLocationId,
      ATTAINS.AssessmentUnitIdentifier = assessmentUnitId,
      ATTAINS.MonitoringDataLinkText = monitoringLocationDataLink,
      ATTAINS.WaterType = waterType
    ) |>
    dplyr::distinct()

  # Human‑readable organization label for messages
  org_label <- if (is_all) {
    "all organizations"
  } else {
    if (length(org_id) > 1) {
      paste0(
        paste(org_id[-length(org_id)], collapse = ", "),
        " and ",
        org_id[length(org_id)]
      )
    } else {
      org_id
    }
  }

  # Informative count message
  if (nrow(au.crosswalk) > 0) {
    message(
      "TADA_GetATTAINSAUMLCrosswalk: There are ",
      nrow(au.crosswalk),
      " monitoring location identifiers associated with assessment units for ",
      org_label,
      " in ATTAINS."
    )
  } else {
    message(
      "TADA_GetATTAINSAUMLCrosswalk: No monitoring location identifiers were recorded in ATTAINS for ",
      org_label,
      " assessment units."
    )
  }

  # Batch upload formatting when requested
  if (isTRUE(batch_upload) && nrow(au.crosswalk) > 0) {
    au.crosswalk <- au.crosswalk |>
      dplyr::select(
        -dplyr::any_of(c("ATTAINS.WaterType", "ATTAINS.OrganizationIdentifier"))
      ) |>
      dplyr::rename(
        ASSESSMENT_UNIT_ID = ATTAINS.AssessmentUnitIdentifier,
        MS_ORG_ID = OrganizationIdentifier,
        MS_LOCATION_ID = ATTAINS.MonitoringLocationIdentifier,
        MS_DATA_LINK = ATTAINS.MonitoringDataLinkText
      )
  }

  au.crosswalk
}

#' Update Monitoring Location Identifier and Assessment Unit Identifier
#' Crosswalk in ATTAINS
#'
#' This function creates the batch upload files needed to create or update
#' Monitoring Location Identifiers in ATTAINS Assessment Unit profiles. Users
#' can specify whether all records should be overwritten (replaced) or if new
#' Monitoring Location Identifiers should be appended (added) to existing
#' records.
#'
#' ATTAINS batch upload files are available here:
#' https://www.epa.gov/waterdata/upload-data-resources-registered-attains-users#batch-upload-templates
#' See Assessment Unit Batch Upload Template.
#'
#' @param org_id Character string. The ATTAINS organization identifier may be
#' supplied by the user. More than one org_id may be provided when batch_upload
#' = FALSE. If batch_upload = TRUE, only one org_id may be provided as batch
#' uploads to ATTAINS can only be done for one organization at a time. A list of
#' organization identifiers can be found by downloading the ATTAINS Domains
#' Excel file:
#' https://www.epa.gov/system/files/other-files/2025-02/domains_2025-02-25.xlsx.
#' Organization identifiers are listed in the "OrgName" tab. The "code" column
#' contains the organization identifiers that should be used for this param. When
#' org_id = "all", all assessment unit/monitoring locations matches recorded in
#' ATTAINS from all organizations will be returned. The default is org_id = "all".
#'
#' @param api_key Optional character string. An api key for Expert Query web
#' services. If not supplied, the default TADA api key will be used. For best
#' performance, it is recommended that users obtain and use their own api key.
#' Request an api key here: https://owapps.epa.gov/expertquery/api-documentation
#'
#' @param wqp_data_links Character argument. When wqp_data_links is equal to
#' "add" or "replace", the function will build the URL for the Water Quality
#' Portal Data Site page for each Monitoring Location Identifier in the data
#' frame. When wqp_data_links = "add", the URL will be added to any existing text in the
#' MS_DATA_LINK_TEXT column. When wqp_data_links = "replace", the URL will
#' replace any existing text in the MS_DATA_LINK_TEXT column. When
#' wqp_data_links = "none", no URLs will be created or added to the returned
#' data frame. Default is wqp_data_links = "add".
#'
#' @param check_links Boolean argument. When check_links = TRUE the function
#' will examine the response code of each MS_DATA_LINK URL and only retain those
#' with a 200 response, which indicates the URL is valid.
#'
#' @param attains_replace Character argument. When attains_replace = FALSE, all
#' Monitoring Location Identifiers in the user supplied crosswalk will be
#' appended to the existing ATTAINS crosswalk. When attains_replace = TRUE,
#' Monitoring Location Identifiers will only be retained if they are in the
#' user supplied crosswalk. Default equals FALSE.
#'
#' @param update_mlid Boolean argument. Updates MonitoringLocationIdentifier to
#' be compatible with WQP MonitoringLocationIdentifiers by adding prefix for provider
#' and organization identifier if needed when update_mlid = TRUE. Default is
#' update_mlid = TRUE.
#'
#' @param crosswalk A user-supplied dataframe. The column names and contents can match either
#' those in the ATTAINS_batchupload (ASSESSMENT_UNIT_ID, MS_ORG_ID, MS_LOCATION_ID,
#' and MS_DATA_LINK) or the ATTAINS_crosswalk (OrganizationIdentifier,
#' ATTAINS.OrganizationIdentifier, ATTAINS.MonitoringLocationIdentifier,
#' ATTAINS.AssessmentUnitIdentifier, ATTAINS.MonitoringDataLinkText, and
#' ATTAINS.WaterType) output from TADA_CreateAUMLCrosswalk or
#' TADA_CreateATTAINSAUMLCrosswalk. When crosswalk = NULL, the crosswalk will be
#' downloaded from ATTAINS. This allows users to add URLs for the Water Quality
#' Portal data site pages to the ATTAINS assessment unit profile where possible
#' without updating other information in ATTAINS.
#'
#' @param batch_upload Boolean argument. When batch_upload = TRUE, the column
#' names in the returned df will match the column names required for ATTAINS
#' batch upload. When batch_upload = FALSE, the column names will match those in
#' the TADA workflow. Default is batch_upload = FALSE.
#'
#' @return When batch_upload = FALSE, A dataframe with six columns:
#' OrganizationIdentifier, ATTAINS.OrganizationIdentifier,
#' ATTAINS.MonitoringLocationIdentifier, ATTAINS.AssessmentUnitIdentifier,
#' ATTAINS.MonitoringDataLinkText, ATTAINS.WaterType is returned.
#' When batch_upload = TRUE, A dataframe with four columns:
#' MS_ORG_ID, MS_LOCATION_ID, ASSESSMENT_UNIT_ID, MS_DATA_LINK
#' is returned. This is the crosswalk between monitoring location identifiers
#' and assessment units that the state or tribal organization submitted
#' to ATTAINS (optional).
#'
#' @seealso [TADA_GetATTAINSAUMLCrosswalk()]
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Alaska example to updated data links with no user supplied crosswalk
#' AK_adddatalinks <- TADA_UpdateATTAINSAUMLCrosswalk(
#'   org_id = "AKDECWQ",
#'   crosswalk = NULL,
#'   attains_replace = FALSE,
#'   wqp_data_links = "replace"
#' )
#'
#' # Alaska example using a user supplied crosswalk to update entries in
#' # ATTAINS by appending user supplied information to ATTAINS crosswalk
#'
#' # example assessment unit identifiers
#' ATTAINS.AssessmentUnitIdentifier <- c(
#'   "AK_M_1021211_000", "AK_M_1021008_000",
#'   "AK_M_1021109_013", "AK_M_1021109_013",
#'   "AK_M_1021109_013"
#' )
#'
#' # example organization identifiers
#' OrganizationIdentifier <-
#'   c("AKDECWQ", "AKDECWQ", "AKDECWQ", "AKDECWQ", "AKDECWQ")
#' ATTAINS.OrganizationIdentifier <-
#'   c("AKDECWQ", "AKDECWQ", "AKDECWQ", "AKDECWQ", "AKDECWQ")
#'
#' # example monitoring location identifiers
#' ATTAINS.MonitoringLocationIdentifier <- c(
#'   "ExampleSite1", "ExampleSite2", "ExampleSite3",
#'   "ExampleSite4", "ExampleSite5"
#' )
#'
#' # example water types
#' ATTAINS.WaterType <- c(
#'   "BEACH", "BAY", "CREEK",
#'   "ESTUARY", "CREEK"
#' )
#'
#' # example urls
#' ATTAINS.MonitoringDataLinkText <- c(
#'   "https://www.waterqualitydata.us/provider/STORET/AKDECWQ/",
#'   "https://www.waterqualitydata.us/provider/STORET/AKDECWQ/",
#'   "https://www.waterqualitydata.us/provider/STORET/AKDECWQ/",
#'   "https://www.waterqualitydata.us/provider/STORET/AKDECWQ/",
#'   "https://www.waterqualitydata.us/provider/STORET/AKDECWQ/"
#' )
#'
#' # create example crosswalk data frame
#' ex.user.cw <- data.frame(
#'   ATTAINS.MonitoringLocationIdentifier, OrganizationIdentifier,
#'   ATTAINS.OrganizationIdentifier, ATTAINS.AssessmentUnitIdentifier,
#'   ATTAINS.WaterType, ATTAINS.MonitoringDataLinkText
#' )
#'
#' AK_appenduserdata <- TADA_UpdateATTAINSAUMLCrosswalk(
#'   org_id = "AKDECWQ",
#'   crosswalk = ex.user.cw,
#'   attains_replace = FALSE,
#'   wqp_data_links = "none"
#' )
#' }
#'
TADA_UpdateATTAINSAUMLCrosswalk <- function(
  org_id = "all",
  crosswalk = NULL,
  attains_replace = FALSE,
  wqp_data_links = "add",
  update_mlid = TRUE,
  batch_upload = FALSE,
  check_links = FALSE,
  api_key = NULL
) {
  # get default api_key if user does not supply one
  if (is.null(api_key)) {
    api_key <- .setEQKey()
  }

  if (is.null(crosswalk) & attains_replace == TRUE) {
    stop(paste0(
      "TADA_UpdateATTAINSAUMLCrosswalk: ",
      "in order to replace MonitoringLocations stored in ATTAINS ",
      "user must provide a ",
      "MonitoringLocation/AssessmentUnitcrosswalk."
    ))
  }

  if (
    (org_id == "all" & batch_upload == TRUE) |
      (length(org_id) > 1 & batch_upload == TRUE)
  ) {
    stop(paste0(
      "TADA_UpdateATTAINSAUMLCrosswalk: ",
      "in order to create a batch upload file, the user must specify a single org_id."
    ))
  }

  # if the crosswalk is not a dataframe, stop the function
  if (!is.data.frame(crosswalk) & !is.null(crosswalk)) {
    stop(paste0(
      "TADA_UpdateATTAINSAUMLCrosswalk: ",
      "A crosswalk dataframe with columns 'ATTAINS.assessmentunit.identifier' and ",
      "'MonitoringLocationIdentifier' or setting crosswalk = NULL is required to run ",
      "this function."
    ))
  }

  # check that crosswalk is a dataframe before proceeding
  if (is.data.frame(crosswalk)) {
    # check crosswalk has all of the required columns
    crosswalk_cols <- c(
      "ATTAINS.AssessmentUnitIdentifier",
      "ATTAINS.MonitoringLocationIdentifier",
      "OrganizationIdentifier",
      "ATTAINS.OrganizationIdentifier"
    )

    batchupload_cols <- c(
      "ASSESSMENT_UNIT_ID",
      "MS_ORG_ID",
      "MS_LOCATION_ID",
      "MS_DATA_LINK"
    )

    if (
      !all(crosswalk_cols %in% names(crosswalk)) &
        !all(batchupload_cols %in% names(crosswalk))
    ) {
      stop(paste0(
        "Column names must reflect the TADA workflow requirements. ",
        "Review function documentation for more information."
      ))
    }

    if (all(batchupload_cols %in% names(crosswalk))) {
      crosswalk <- crosswalk |>
        dplyr::rename(
          ATTAINS.AssessmentUnitIdentifier = ASSESSMENT_UNIT_ID,
          OrganizationIdentifier = MS_ORG_ID,
          ATTAINS.MonitoringLocationIdentifier = MS_LOCATION_ID,
          ATTAINS.MonitoringDataLinkText = MS_DATA_LINK
        ) |>
        dplyr::mutate(ATTAINS.OrganizationIdentifier = org_id)

      wat.types <- spsUtil::quiet(rExpertQuery::EQ_AUsMLs(
        org_id = org_id,
        api_key = api_key
      )) |>
        dplyr::select(assessmentUnitId, waterType) |>
        dplyr::rename(
          ATTAINS.AssessmentUnitIdentifier = assessmentUnitId,
          ATTAINS.WaterType = waterType
        ) |>
        dplyr::distinct()

      crosswalk <- crosswalk |>
        dplyr::left_join(
          wat.types,
          by = dplyr::join_by(ATTAINS.AssessmentUnitIdentifier)
        )
    }
  }

  if (attains_replace == FALSE) {
    # create assessment unit crosswalk from ATTAINS

    attains.crosswalk <- suppressMessages(TADA_GetATTAINSAUMLCrosswalk(
      org_id = org_id
    ))

    if (is.null(crosswalk)) {
      update.crosswalk <- attains.crosswalk

      rm(attains.crosswalk)
    }

    if (!is.null(crosswalk)) {
      # combine user supplied and attains crosswalks to create one crosswalk
      # no rows are omitted
      update.crosswalk <- attains.crosswalk |>
        dplyr::full_join(
          crosswalk,
          by = dplyr::join_by(
            ATTAINS.MonitoringLocationIdentifier,
            OrganizationIdentifier,
            ATTAINS.OrganizationIdentifier,
            ATTAINS.AssessmentUnitIdentifier,
            ATTAINS.MonitoringDataLinkText,
            ATTAINS.WaterType
          )
        ) |>
        dplyr::distinct()

      rm(attains.crosswalk, crosswalk)
    }
  }

  # when replace is true, only rows in user-supplied crosswalk are used

  if (attains_replace == TRUE) {
    update.crosswalk <- crosswalk

    rm(crosswalk)
  }

  # add provider ref if required

  if (
    wqp_data_links == "add" | wqp_data_links == "replace" | update_mlid == TRUE
  ) {
    provider.ref <- TADA_GetWQPOrganizationRef() |>
      dplyr::select(OrganizationIdentifier, ProviderName) |>
      dplyr::distinct() |>
      dplyr::mutate(OrgIDForURL = OrganizationIdentifier)
  }

  # internal function to update monitoring location identifiers
  updateMonLocIds <- function(.data) {
    # add additional rows to account for the addition of "_WQX" to many org
    # names for WQP data
    add.orgs <- provider.ref |>
      dplyr::filter(
        ProviderName == "STORET",
        grepl("_WQX", OrganizationIdentifier)
      ) |>
      dplyr::mutate(
        OrganizationIdentifier = stringr::str_remove_all(OrgIDForURL, "_WQX")
      )

    # combine provider refs
    provider.ref <- provider.ref |> dplyr::bind_rows(add.orgs)

    # remove intermediate object
    rm(add.orgs)

    # join provider ref df to crosswalk
    update.crosswalk <- .data |>
      dplyr::left_join(
        provider.ref,
        by = dplyr::join_by(OrganizationIdentifier)
      )

    # build the updated mls for storet results
    update.crosswalk.storet <- update.crosswalk |>
      dplyr::filter(ProviderName == "STORET") |>
      dplyr::mutate(
        ATTAINS.MonitoringLocationIdentifier = stringr::str_remove(
          ATTAINS.MonitoringLocationIdentifier,
          paste0(OrganizationIdentifier, "-")
        ),
        ATTAINS.MonitoringLocationIdentifier = stringr::str_remove(
          ATTAINS.MonitoringLocationIdentifier,
          OrganizationIdentifier
        ),
        ATTAINS.MonitoringLocationIdentifier = stringr::str_remove(
          ATTAINS.MonitoringLocationIdentifier,
          "_WQX"
        ),
        ATTAINS.MonitoringLocationIdentifier = paste0(
          OrganizationIdentifier,
          "-",
          ATTAINS.MonitoringLocationIdentifier
        )
      )

    # join nwis and storet crosswalks
    update.crosswalk <- update.crosswalk |>
      dplyr::filter(!ProviderName %in% c("STORET")) |>
      dplyr::bind_rows(update.crosswalk.storet)

    rm(update.crosswalk.storet, provider.ref)

    return(update.crosswalk)
  }

  # internal function to create new urls for monitoring locations
  createNewMLUrls <- function(.data, ref) {
    if (!"ProviderName" %in% names(.data)) {
      .data <- .data |>
        dplyr::left_join(ref, by = dplyr::join_by(OrganizationIdentifier))
    }

    new.urls <- .data |>
      # dplyr::filter(ProviderName == "STORET") |>
      dplyr::mutate(
        ATTAINS.MonitoringDataLinkText.New = as.character(ifelse(
          is.na(OrgIDForURL),
          NA,
          URLencode(paste0(
            "https://www.waterqualitydata.us/provider/",
            ProviderName,
            "/",
            OrgIDForURL,
            "/",
            ATTAINS.MonitoringLocationIdentifier,
            "/"
          ))
        ))
      ) |>
      dplyr::select(-dplyr::any_of("OrgIDForURL"))

    return(new.urls)
  }

  if (check_links == TRUE) {
    # internal function to check urls
    checkUrlResp <- function(.data, url.col) {
      urls <- .data[[url.col]]
      idx <- which(!is.na(urls) & nzchar(urls))
      response.code <- NA_character_
      if (!length(idx)) {
        return(.data)
      }

      codes <- vapply(
        urls[idx],
        function(u) {
          tryCatch(
            {
              r <- httr::HEAD(u, httr::timeout(5))
              as.character(httr::status_code(r))
            },
            error = function(e) NA_character_
          )
        },
        character(1)
      )
      response.code[idx] <- codes
      .data
    }
  }

  if (update_mlid == TRUE & wqp_data_links == "none") {
    update.crosswalk <- updateMonLocIds(update.crosswalk)

    if (check_links == TRUE) {
      update.crosswalk <- checkUrlResp(
        update.crosswalk,
        url.col = "ATTAINS.MonitoringDataLinkText"
      )

      update.crosswalk <- update.crosswalk |>
        dplyr::mutate(
          ATTAINS.MonitoringDataLinkText = dplyr::if_else(
            !is.na(response.code) & response.code == "200",
            ATTAINS.MonitoringDataLinkText,
            NA_character_
          )
        ) |>
        dplyr::select(-dplyr::any_of("response.code"))
    }
  }

  if (update_mlid == TRUE & wqp_data_links == "replace") {
    update.crosswalk <- updateMonLocIds(update.crosswalk)

    update.crosswalk <- createNewMLUrls(update.crosswalk, ref = provider.ref) |>
      dplyr::select(-ATTAINS.MonitoringDataLinkText) |>
      dplyr::rename(
        ATTAINS.MonitoringDataLinkText = ATTAINS.MonitoringDataLinkText.New
      )

    if (check_links == TRUE) {
      update.crosswalk <- checkUrlResp(
        update.crosswalk,
        url.col = "ATTAINS.MonitoringDataLinkText"
      )

      update.crosswalk <- update.crosswalk |>
        dplyr::mutate(
          ATTAINS.MonitoringDataLinkText = dplyr::if_else(
            !is.na(response.code) & response.code == "200",
            ATTAINS.MonitoringDataLinkText,
            NA_character_
          )
        ) |>
        dplyr::select(-dplyr::any_of("response.code"))
    }
  }

  if (update_mlid == TRUE & wqp_data_links == "add") {
    update.crosswalk <- updateMonLocIds(update.crosswalk)

    update.crosswalk <- createNewMLUrls(update.crosswalk, ref = provider.ref)

    if (check_links == TRUE) {
      update.crosswalk <- checkUrlResp(
        update.crosswalk,
        url.col = "ATTAINS.MonitoringDataLinkText"
      )

      update.crosswalk <- update.crosswalk |>
        dplyr::mutate(
          ATTAINS.MonitoringDataLinkText = ifelse(
            stringr::str_detect(response.code, "^200$"),
            ATTAINS.MonitoringDataLinkText,
            NA_character_
          )
        ) |>
        dplyr::select(-response.code)

      update.crosswalk <- checkUrlResp(
        update.crosswalk,
        url.col = "ATTAINS.MonitoringDataLinkText.New"
      )

      update.crosswalk <- update.crosswalk |>
        dplyr::mutate(
          ATTAINS.MonitoringDataLinkText.New = ifelse(
            stringr::str_detect(response.code, "^200$"),
            ATTAINS.MonitoringDataLinkText.New,
            NA
          )
        ) |>
        dplyr::select(-response.code)
    }

    update.crosswalk <- update.crosswalk |>
      dplyr::mutate(
        ATTAINS.MonitoringDataLinkText = dplyr::case_when(
          !is.na(ATTAINS.MonitoringDataLinkText) &
            !is.na(ATTAINS.MonitoringDataLinkText.New) ~ paste0(
            ATTAINS.MonitoringDataLinkText,
            "; ",
            ATTAINS.MonitoringDataLinkText.New
          ),
          is.na(ATTAINS.MonitoringDataLinkText) &
            !is.na(
              ATTAINS.MonitoringDataLinkText.New
            ) ~ ATTAINS.MonitoringDataLinkText.New,
          !is.na(ATTAINS.MonitoringDataLinkText) &
            is.na(
              ATTAINS.MonitoringDataLinkText.New
            ) ~ ATTAINS.MonitoringDataLinkText,
          is.na(ATTAINS.MonitoringDataLinkText) &
            is.na(ATTAINS.MonitoringDataLinkText.New) ~ NA
        )
      ) |>
      dplyr::select(-ATTAINS.MonitoringDataLinkText.New)
  }

  if (update_mlid == FALSE & wqp_data_links == "none") {
    update.crosswalk <- update.crosswalk
  }

  if (update_mlid == FALSE & wqp_data_links == "replace") {
    update.crosswalk <- update.crosswalk |>
      dplyr::mutate(
        OLD_ATTAINS.MonitoringLocationIdentifier = ATTAINS.MonitoringLocationIdentifier
      ) |>
      updateMonLocIds()

    update.crosswalk <- createNewMLUrls(update.crosswalk, ref = provider.ref) |>
      dplyr::select(-ATTAINS.MonitoringDataLinkText) |>
      dplyr::rename(
        ATTAINS.MonitoringDataLinkText = ATTAINS.MonitoringDataLinkText.New
      ) |>
      dplyr::select(
        -dplyr::any_of(c("OrgIDForURL", "ATTAINS.MonitoringLocationIdentifier"))
      ) |>
      dplyr::rename(
        ATTAINS.MonitoringLocationIdentifier = OLD_ATTAINS.MonitoringLocationIdentifier
      )
  }

  if (update_mlid == FALSE & wqp_data_links == "add") {
    update.crosswalk <- update.crosswalk |>
      dplyr::mutate(
        OLD_ATTAINS.MonitoringLocationIdentifier = ATTAINS.MonitoringLocationIdentifier
      ) |>
      updateMonLocIds()

    update.crosswalk <- createNewMLUrls(update.crosswalk, ref = provider.ref)

    if (check_links == TRUE) {
      update.crosswalk <- checkUrlResp(
        update.crosswalk,
        url.col = "ATTAINS.MonitoringDataLinkText"
      )

      update.crosswalk <- update.crosswalk |>
        dplyr::mutate(
          ATTAINS.MonitoringDataLinkText = ifelse(
            stringr::str_detect(response.code, "^200$"),
            ATTAINS.MonitoringDataLinkText,
            NA_character_
          )
        ) |>
        dplyr::select(-response.code)

      update.crosswalk <- checkUrlResp(
        update.crosswalk,
        url.col = "ATTAINS.MonitoringDataLinkText.New"
      )

      update.crosswalk <- update.crosswalk |>
        dplyr::mutate(
          ATTAINS.MonitoringDataLinkText.New = ifelse(
            stringr::str_detect(response.code, "^200$"),
            ATTAINS.MonitoringDataLinkText.New,
            NA
          )
        ) |>
        dplyr::select(-response.code)

      update.crosswalk <- update.crosswalk |>
        dplyr::mutate(
          ATTAINS.MonitoringDataLinkText = dplyr::case_when(
            !is.na(ATTAINS.MonitoringDataLinkText) &
              !is.na(ATTAINS.MonitoringDataLinkText.New) ~ paste0(
              ATTAINS.MonitoringDataLinkText,
              "; ",
              ATTAINS.MonitoringDataLinkText.New
            ),
            is.na(ATTAINS.MonitoringDataLinkText) &
              !is.na(
                ATTAINS.MonitoringDataLinkText.New
              ) ~ ATTAINS.MonitoringDataLinkText.New,
            !is.na(ATTAINS.MonitoringDataLinkText) &
              is.na(
                ATTAINS.MonitoringDataLinkText.New
              ) ~ ATTAINS.MonitoringDataLinkText,
            is.na(ATTAINS.MonitoringDataLinkText) &
              is.na(ATTAINS.MonitoringDataLinkText.New) ~ NA
          )
        ) |>
        dplyr::select(
          -ATTAINS.MonitoringDataLinkText.New,
          -ATTAINS.MonitoringLocationIdentifier
        ) |>
        dplyr::rename(
          ATTAINS.MonitoringLocationIdentifier = OLD_ATTAINS.MonitoringLocationIdentifier
        )
    }

    if (check_links == FALSE) {
      update.crosswalk <- update.crosswalk |>
        dplyr::mutate(
          ATTAINS.MonitoringDataLinkText = dplyr::case_when(
            !is.na(ATTAINS.MonitoringDataLinkText) &
              !is.na(ATTAINS.MonitoringDataLinkText.New) ~ paste0(
              ATTAINS.MonitoringDataLinkText,
              "; ",
              ATTAINS.MonitoringDataLinkText.New
            ),
            is.na(ATTAINS.MonitoringDataLinkText) &
              !is.na(
                ATTAINS.MonitoringDataLinkText.New
              ) ~ ATTAINS.MonitoringDataLinkText.New,
            !is.na(ATTAINS.MonitoringDataLinkText) &
              is.na(
                ATTAINS.MonitoringDataLinkText.New
              ) ~ ATTAINS.MonitoringDataLinkText,
            is.na(ATTAINS.MonitoringDataLinkText) &
              is.na(ATTAINS.MonitoringDataLinkText.New) ~ NA
          )
        ) |>
        dplyr::select(
          -ATTAINS.MonitoringDataLinkText.New,
          -ATTAINS.MonitoringLocationIdentifier
        ) |>
        dplyr::rename(
          ATTAINS.MonitoringLocationIdentifier = OLD_ATTAINS.MonitoringLocationIdentifier
        )
    }
  }

  # Ensure ATTAINS.WaterType exists before final selection
  if (!"ATTAINS.WaterType" %in% names(update.crosswalk)) {
    update.crosswalk$ATTAINS.WaterType <- NA_character_
    message(
      "ATTAINS.WaterType is required but missing. Adding column and populating with NA"
    )
  }

  # select relevant column names and ordering for output in TADA workflow format.
  update.crosswalk <- update.crosswalk |>
    dplyr::select(
      OrganizationIdentifier,
      ATTAINS.OrganizationIdentifier,
      ATTAINS.MonitoringLocationIdentifier,
      ATTAINS.AssessmentUnitIdentifier,
      ATTAINS.MonitoringDataLinkText,
      ATTAINS.WaterType
    )

  # If batch upload is desired, format the output in the required format.
  if (batch_upload == TRUE) {
    update.crosswalk <- update.crosswalk |>
      dplyr::select(-c(ATTAINS.WaterType, ATTAINS.OrganizationIdentifier)) |>
      dplyr::rename(
        ASSESSMENT_UNIT_ID = ATTAINS.AssessmentUnitIdentifier,
        MS_ORG_ID = OrganizationIdentifier,
        MS_LOCATION_ID = ATTAINS.MonitoringLocationIdentifier,
        MS_DATA_LINK = ATTAINS.MonitoringDataLinkText
      )
  }

  return(update.crosswalk)
}

#' Create or Update ATTAINS Parameter to TADA ComparableDataIdentifier Crosswalk
#'
#' Use this function to build a crosswalk between
#' `ATTAINS.ParameterName` and `TADA.ComparableDataIdentifier` for a selected
#' organization in ATTAINS.
#'
#' Users may need multiple rows when:
#' 1. one ATTAINS parameter maps to multiple TADA identifiers, or
#' 2. one TADA comparable data identifier maps to multiple ATTAINS parameters.
#'
#' A pre-existing crosswalk can be supplied via `paramRef`. It must include:
#' `TADA.ComparableDataIdentifier`, `ATTAINS.ParameterName`, and
#' `ATTAINS.OrganizationIdentifier`. Existing matches are retained and any
#' additional TADA.ComparableDataIdentifiers found in your WQP data frame
#' will need to be defined.
#'
#' If no suitable ATTAINS parameter exists, users may contact
#' `attains@epa.gov`. Any valid ATTAINS domain value may be used, even if it was
#' not previously used by the selected organization. If a parameter was not used
#' before by that organization, it will be flagged in `Flag.ATTAINSParameterName`.
#'
#' @param .data A TADA dataframe after all desired data cleaning,
#' processing, harmonization, filtering, and censored data handling functions
#' have been applied.
#'
#' @param org_id The ATTAINS organization identifier must be supplied by the
#' user. "USEPA" may be included as an org_id which will populate the EPA 304(a)
#' recommended criteria for any TADA.CharacteristicName if one is found. "All" or
#' "NULL" are also allowable values and may be helpful for new ATTAINS users or
#' those performing assessments for multiple states and tribes. If "All" is
#' selected, this will return all prior ATTAINS information from all ATTAINS
#' organizations in prior ATTAINS assessment cycles as individual rows for each
#' organization. If "NULL" is selected all unique prior ATTAINS information from
#' any ATTAINS organizations are returned but are not labeled and can be manually
#' edited. Enter `rExpertQuery::EQ_DomainValues("org_id", api_key = .setEQKey())`
#' into the console to get a list of valid organization identifiers. A list of
#' organization identifiers can also be found by downloading the ATTAINS Domains
#' Excel file:
#' https://www.epa.gov/system/files/other-files/2025-02/domains_2025-02-25.xlsx.
#' Organization identifiers are listed in the "code" column of the "OrgName" tab.
#'
#' @param paramRef A data frame which contains a completed crosswalk between
#' TADA_ComparableDataIdentifier(s) and ATTAINS.ParameterName(s).
#' This data frame must contain at least these three column names:
#' TADA.ComparableDataIdentifier, ATTAINS.ParameterName and
#' ATTAINS.OrganizationIdentifier.
#'
#' @param auto_assign Character string with value of "None", "All", or "Org".
#' Default is "All". If a user selects "All" this provides a match between
#' ATTAINS.ParameterName(s) and TADA.CharacteristicName(s)/TADA.ComparableDataIdentifier(s)
#' using a TADA reviewed characteristic alias table. If "Org" is selected then
#' this only returns the ATTAINS.ParameterName(s) and TADA.CharacteristicName(s)/
#' TADA.ComparableDataIdentifier(s) match if the specified ATTAINS organization
#' has included that ATTAINS parameter name in past assessment cycles. If "None"
#' is selected, users will be required to fill the crosswalk on their own completely
#' or provide their own paramRef crosswalk which contains the crosswalk of
#' ATTAINS.ParameterName(s) to TADA.CharacteristicName(s)/TADA.ComparableDataIdentifier(s).
#'
#' @param excel A Boolean value that returns an excel spreadsheet if
#' excel = TRUE. This spreadsheet is created in the user's downloads folder path.
#' If you have any trouble locating the file, please type the following into
#' your R console to locate it: file.path(Sys.getenv("USERPROFILE"), "Downloads").
#' The file will be named "ParamUseMLCrosswalks.xlsx". The excel spreadsheet will highlight
#' the cells in which users should input information.
#'
#' @param overwrite A Boolean value. If overwrite = TRUE, the excel file will be
#' replaced (overwritten) by the new file you create if you re-run this function.
#' Users should only specify overwrite = TRUE once they are ready to re-run this
#' function if they have already ran it once.
#'
#' @param path Character. Optional custom directory path to save files.
#' If NULL, the default Downloads folder will be used.
#'
#' @return An excel file or data frame which contains the columns:
#' TADA.ComparableDataIdentifier, ATTAINS.OrganizationIdentifier,
#' ATTAINS.ParameterName, and Flag.ATTAINSParameterName. Users will need to
#' complete the crosswalk between ATTAINS.ParameterName and
#' TADA.ComparableDataIdentifier.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # basic harmonization of data frame
#' Data_UT_harmonized <- TADA_HarmonizeSynonyms(Data_Nutrients_UT) |>
#'   TADA_ConvertResultUnits()
#' 
#' # This creates a blank paramRef template of UT Nutrients data.
#' paramRef_UT_none <- TADA_CrosswalkWQPATTAINSParam(
#'   Data_UT_harmonized,
#'   org_id = "UTAHDWQ",
#'   auto_assign = "None",
#'   excel = FALSE
#' )
#'
#' # This auto assigns a crosswalk, which is NOT specific to the org_id
#' paramRef_UT <- TADA_CrosswalkWQPATTAINSParam(
#'  Data_UT_harmonized,
#'  auto_assign = "All",
#'  org_id = "UTAHDWQ",
#'  excel = FALSE)
#'
#' # user modifies the table
#' modified.paramRef_UT <- dplyr::mutate(
#'   paramRef_UT, ATTAINS.ParameterName = dplyr::case_when(
#'     grepl("AMMONIA", TADA.ComparableDataIdentifier) ~ "AMMONIA, TOTAL",
#'     grepl("NITROGEN_TOTAL_AS N_MG/L", TADA.ComparableDataIdentifier) ~ "NITROGEN",
#'     grepl(
#'       "NITRATE_TOTAL_AS N_MG/L", TADA.ComparableDataIdentifier) ~
#'       "NITRATE/NITRITE (NITRITE + NITRATE AS N)"
#'     )
#'    ) |>
#'    dplyr::distinct()
#'
#' # user supplies the modified crosswalk
#' paramRef_UT2 <- TADA_CrosswalkWQPATTAINSParam(
#'   Data_UT_harmonized,
#'   auto_assign = "None",
#'   paramRef = modified.paramRef_UT,
#'   org_id = "UTAHDWQ",
#'   excel = FALSE
#' )
#' }
#'
TADA_CrosswalkWQPATTAINSParam <- function(
  .data,
  org_id = NULL,
  paramRef = NULL,
  auto_assign = "All",
  excel = FALSE,
  overwrite = FALSE,
  path = NULL
) {
  #------------------------------------------------------------
  # Input validation
  #------------------------------------------------------------
  if (!auto_assign %in% c("None", "All", "Org")) {
    stop(paste0(
      "TADA_CrosswalkWQPATTAINSParam: ",
      "argument input ",
      auto_assign,
      " is not a valid entry. Please type one of 'None', 'All', 'Org' as a value."
    ))
  }

  if (!is.null(paramRef) && !identical(auto_assign, "None")) {
    stop(paste0(
      "TADA_CrosswalkWQPATTAINSParam: ",
      "when 'paramRef' is supplied, 'auto_assign' must be set to 'None'. ",
      "Please rerun the function with auto_assign = 'None' or remove 'paramRef'."
    ))
  }

  if (isTRUE(excel) == FALSE && isTRUE(overwrite) == TRUE) {
    stop(paste0(
      "TADA_CrosswalkWQPATTAINSParam: ",
      "argument input excel = FALSE and overwrite = TRUE is an invalid combination. ",
      "Cannot overwrite the excel generated spreadsheet if a user specifies excel = FALSE"
    ))
  }

  #------------------------------------------------------------
  # Handle empty input case early
  #------------------------------------------------------------
  if (missing(.data) && missing(org_id) && missing(paramRef)) {
    message(
      "All arguments are blank, returning an empty dataframe with column names only."
    )

    ParametersCrosswalk <- data.frame(
      TADA.ComparableDataIdentifier = character(0),
      ATTAINS.OrganizationIdentifier = character(0),
      ATTAINS.ParameterName = character(0),
      Flag.ATTAINSParameterName = character(0),
      Flag.ParameterInput = character(0)
    )

    if (isTRUE(excel)) {
      .TADA_ExcelParameterCrosswalk(
        ParametersCrosswalk = ParametersCrosswalk,
        org_id = org_id,
        overwrite = overwrite
      )
    }

    return(ParametersCrosswalk)
  }

  #------------------------------------------------------------
  # Basic org_id handling
  #------------------------------------------------------------
  if (is.null(org_id)) {
    org_id <- ""
    message(
      "Proceeding function with 'org_id = NULL'. If this was not intentional, please supply a valid 'org_id'."
    )
  }

  if (length(org_id) > 0 && any(tolower(org_id) == "all")) {
    message(
      "org_id == 'All' was selected. Retrieving all values found from any org_id domain."
    )
    org_id <- TADA_GetATTAINSOrgIDsRef()$code
  }

  if (length(org_id) > 1) {
    message(paste0(
      "TADA_CrosswalkWQPATTAINSParam: More than one org_name was defined in your dataframe. ",
      "Generating duplicate rows of TADA.ComparableDataIdentifier for each org."
    ))
  }

  #------------------------------------------------------------
  # Validate paramRef if provided
  #------------------------------------------------------------
  if (!is.null(paramRef)) {
    if (!is.data.frame(paramRef)) {
      stop(paste0(
        "TADA_CrosswalkWQPATTAINSParam: 'paramRef' must be a data frame with these 3 columns: ",
        "TADA.ComparableDataIdentifier, ATTAINS.ParameterName and ATTAINS.OrganizationIdentifier"
      ))
    }

    col.names <- c(
      "TADA.ComparableDataIdentifier",
      "ATTAINS.ParameterName",
      "ATTAINS.OrganizationIdentifier"
    )

    if (!all(col.names %in% names(paramRef))) {
      stop(paste0(
        "TADA_CrosswalkWQPATTAINSParam: 'paramRef' must be a data frame with these 3 columns: ",
        "TADA.ComparableDataIdentifier, ATTAINS.ParameterName and ATTAINS.OrganizationIdentifier"
      ))
    }
  }

  #------------------------------------------------------------
  # Build paramRef from .data if needed
  #------------------------------------------------------------
  if (
    !is.null(paramRef) &&
      !("TADA.ComparableDataIdentifier" %in% names(paramRef))
  ) {
    paramRef <- paramRef |>
      dplyr::left_join(
        .data,
        by = c(
          "TADA.CharacteristicName",
          "TADA.MethodSpeciationName",
          "TADA.ResultSampleFractionText"
        )
      ) |>
      dplyr::select(
        "TADA.CharacteristicName",
        "TADA.ComparableDataIdentifier",
        "ATTAINS.OrganizationIdentifier",
        "ATTAINS.ParameterName",
        "Flag.ATTAINSParameterName"
      )
  }

  #------------------------------------------------------------
  # Build base TADA parameter combinations
  #------------------------------------------------------------
  TADA_param <- dplyr::distinct(.data[,
    c("TADA.ComparableDataIdentifier"),
    drop = FALSE
  ]) |>
    dplyr::distinct() |>
    dplyr::mutate(ATTAINS.OrganizationIdentifier = NA_character_) |>
    tidyr::complete(
      TADA.ComparableDataIdentifier,
      ATTAINS.OrganizationIdentifier = org_id
    ) |>
    dplyr::filter(!is.na(ATTAINS.OrganizationIdentifier)) |>
    dplyr::left_join(
      .data[, c("TADA.ComparableDataIdentifier", "TADA.CharacteristicName")],
      by = dplyr::join_by(TADA.ComparableDataIdentifier),
      relationship = "many-to-many"
    ) |>
    dplyr::distinct()

  #------------------------------------------------------------
  # Load ATTAINS reference table
  #------------------------------------------------------------
  load(system.file("extdata", "ATTAINSParamUseOrgRef.rda", package = "EPATADA"))

  ATTAINS_param <- ATTAINSParamUseOrgRef |>
    dplyr::filter(ATTAINS.OrganizationIdentifier %in% org_id) |>
    dplyr::arrange(ATTAINS.ParameterName)

  if ("" %in% org_id) {
    ATTAINS_param <- ATTAINSParamUseOrgRef |>
      dplyr::mutate(ATTAINS.OrganizationIdentifier = "")
  }

  #------------------------------------------------------------
  # Warn on invalid org_id values
  #------------------------------------------------------------
  if (
    sum(
      !org_id[!org_id %in% c("EPA304a", "")] %in%
        TADA_GetATTAINSOrgIDsRef()[, "code"]
    ) >
      0
  ) {
    warning(
      "TADA_CrosswalkWQPATTAINSParam: One or more organization identifiers entered by user is not found in ATTAINS."
    )
  }

  #------------------------------------------------------------
  # Initialize crosswalk based on auto_assign
  #------------------------------------------------------------
  if (tolower(auto_assign) == "none") {
    ParametersCrosswalk <- TADA_param |>
      dplyr::mutate(ATTAINS.ParameterName = as.character(NA)) |>
      dplyr::select(
        TADA.ComparableDataIdentifier,
        ATTAINS.OrganizationIdentifier,
        ATTAINS.ParameterName
      ) |>
      dplyr::arrange(ATTAINS.OrganizationIdentifier) |>
      dplyr::mutate(
        ATTAINS.ParameterName = as.character(NA),
        Flag.ATTAINSParameterName = "No parameter crosswalk provided for TADA.ComparableDataIdentifier. Parameter will not be used for assessment",
        Flag.ParameterInput = "Default. No crosswalk was provided."
      ) |>
      dplyr::distinct()
  }

  if (tolower(auto_assign) == "all") {
    message(paste0(
      "TADA_CrosswalkWQPATTAINSParam: auto_assign == 'All' was selected, ",
      "finding an alias ATTAINS.ParameterName match for each TADA.ComparableDataIdentifier - by WQP CharacteristicName if one is found."
    ))

    TADACharAliasRef <- utils::read.csv(system.file(
      "extdata",
      "TADACharAliasRef.csv",
      package = "EPATADA"
    ))

    TADACharAliasRef <- TADACharAliasRef |>
      dplyr::filter(
        ATTAINS.ParameterName %in% ATTAINSParamUseOrgRef$ATTAINS.ParameterName
      )

    ParametersCrosswalk <- TADA_param |>
      dplyr::mutate(ATTAINS.ParameterName = as.character(NA)) |>
      dplyr::select(
        TADA.CharacteristicName,
        TADA.ComparableDataIdentifier,
        ATTAINS.OrganizationIdentifier,
        ATTAINS.ParameterName
      ) |>
      dplyr::left_join(
        TADACharAliasRef,
        by = c("TADA.CharacteristicName" = "CharacteristicName"),
        relationship = "many-to-many"
      ) |>
      dplyr::mutate(ATTAINS.ParameterName = ATTAINS.ParameterName.y) |>
      dplyr::select(
        TADA.ComparableDataIdentifier,
        ATTAINS.OrganizationIdentifier,
        ATTAINS.ParameterName
      ) |>
      dplyr::arrange(ATTAINS.OrganizationIdentifier) |>
      dplyr::mutate(
        Flag.ATTAINSParameterName = dplyr::case_when(
          ATTAINS.ParameterName == "Not Applicable for Analysis." |
            is.na(
              ATTAINS.ParameterName
            ) ~ "No parameter crosswalk provided for TADA.ComparableDataIdentifier. Parameter will not be used for assessment.",
          !ATTAINS.ParameterName %in%
            ATTAINSParamUseOrgRef$ATTAINS.ParameterName ~ "Parameter name is not included in ATTAINS, contact ATTAINS to add parameter name to Domain List.",
          ATTAINS.ParameterName %in%
            ATTAINSParamUseOrgRef$ATTAINS.ParameterName &
            !paste(ATTAINS.OrganizationIdentifier, ATTAINS.ParameterName) %in%
              paste(
                ATTAINSParamUseOrgRef$ATTAINS.OrganizationIdentifier,
                ATTAINSParamUseOrgRef$ATTAINS.ParameterName
              ) ~ "This ATTAINS parameter name was included in past ATTAINS assessment cycles, but not for this organization.",
          paste(ATTAINS.OrganizationIdentifier, ATTAINS.ParameterName) %in%
            paste(
              ATTAINSParamUseOrgRef$ATTAINS.OrganizationIdentifier,
              ATTAINSParamUseOrgRef$ATTAINS.ParameterName
            ) ~ "This ATTAINS parameter name was included in past ATTAINS assessment cycles for this organization."
        ),
        Flag.ParameterInput = dplyr::if_else(
          !is.na(ATTAINS.ParameterName),
          "This crosswalk was provided through an alias match auto_assign = 'All', between ATTAINS.ParameterName and TADA.CharacteristicName.",
          "No crosswalk was provided and no alias matches were found."
        )
      ) |>
      dplyr::distinct()
  }

  if (tolower(auto_assign) == "org") {
    message(paste0(
      "TADA_CrosswalkWQPATTAINSParam: auto_assign == 'Org' was selected, finding an alias ATTAINS.ParameterName match, by ATTAINS.OrganizationName, for each TADA.ComparableDataIdentifier - by WQP CharacteristicName if one is found."
    ))

    TADACharAliasRef <- utils::read.csv(system.file(
      "extdata",
      "TADACharAliasRef.csv",
      package = "EPATADA"
    ))

    TADACharAliasRef <- TADACharAliasRef |>
      dplyr::filter(
        ATTAINS.ParameterName %in% ATTAINS_param$ATTAINS.ParameterName
      )

    ParametersCrosswalk <- TADA_param |>
      dplyr::mutate(ATTAINS.ParameterName = as.character(NA)) |>
      dplyr::select(
        TADA.CharacteristicName,
        TADA.ComparableDataIdentifier,
        ATTAINS.OrganizationIdentifier,
        ATTAINS.ParameterName
      ) |>
      dplyr::left_join(
        TADACharAliasRef,
        by = c("TADA.CharacteristicName" = "CharacteristicName"),
        relationship = "many-to-many"
      ) |>
      dplyr::mutate(ATTAINS.ParameterName = ATTAINS.ParameterName.y) |>
      dplyr::select(
        TADA.ComparableDataIdentifier,
        ATTAINS.OrganizationIdentifier,
        ATTAINS.ParameterName
      ) |>
      dplyr::arrange(ATTAINS.OrganizationIdentifier) |>
      dplyr::mutate(
        Flag.ATTAINSParameterName = dplyr::case_when(
          ATTAINS.ParameterName == "Not Applicable for Analysis." |
            is.na(
              ATTAINS.ParameterName
            ) ~ "No parameter crosswalk provided for TADA.ComparableDataIdentifier. Parameter will not be used for assessment.",
          !ATTAINS.ParameterName %in%
            ATTAINSParamUseOrgRef$ATTAINS.ParameterName ~ "Parameter name is not included in ATTAINS, contact ATTAINS to add parameter name to Domain List.",
          ATTAINS.ParameterName %in%
            ATTAINSParamUseOrgRef$ATTAINS.ParameterName &
            !paste(ATTAINS.OrganizationIdentifier, ATTAINS.ParameterName) %in%
              paste(
                ATTAINSParamUseOrgRef$ATTAINS.OrganizationIdentifier,
                ATTAINSParamUseOrgRef$ATTAINS.ParameterName
              ) ~ "This ATTAINS parameter name was included in past ATTAINS assessment cycles, but not for this organization.",
          paste(ATTAINS.OrganizationIdentifier, ATTAINS.ParameterName) %in%
            paste(
              ATTAINSParamUseOrgRef$ATTAINS.OrganizationIdentifier,
              ATTAINSParamUseOrgRef$ATTAINS.ParameterName
            ) ~ "This ATTAINS parameter name was included in past ATTAINS assessment cycles for this organization."
        ),
        ATTAINS.ParameterName = dplyr::if_else(
          Flag.ATTAINSParameterName ==
            "This ATTAINS parameter name was included in past ATTAINS assessment cycles for this organization." |
            ATTAINS.OrganizationIdentifier == "",
          ATTAINS.ParameterName,
          NA_character_
        ),
        Flag.ParameterInput = dplyr::if_else(
          !is.na(ATTAINS.ParameterName),
          "This crosswalk was provided through an alias match auto_assign = 'Org', between ATTAINS.ParameterName and TADA.CharacteristicName.",
          "No crosswalk was provided and no alias matches were found for this organization."
        )
      ) |>
      dplyr::distinct()
  }

  #------------------------------------------------------------
  # Overlay user-supplied paramRef if provided
  #------------------------------------------------------------
  if (!is.null(paramRef)) {
    paramRef <- paramRef |>
      dplyr::select(
        ATTAINS.OrganizationIdentifier,
        TADA.ComparableDataIdentifier,
        ATTAINS.ParameterName,
        CST.PollutantName
      ) |>
      dplyr::mutate(
        Flag.ParameterInput = "This crosswalk was provided through a user supplied table"
      ) |>
      dplyr::filter(!is.na(ATTAINS.ParameterName))
    
    ParametersCrosswalk <- ParametersCrosswalk |>
      dplyr::select(
        dplyr::any_of(c(
          "ATTAINS.OrganizationIdentifier",
          "TADA.ComparableDataIdentifier",
          "ATTAINS.ParameterName",
          "CST.PollutantName",
          "Flag.ParameterInput"
        ))
      ) |>
      dplyr::filter(
        !TADA.ComparableDataIdentifier %in%
          paramRef$TADA.ComparableDataIdentifier
      ) |>
      dplyr::bind_rows(
        paramRef
      ) |>
      dplyr::mutate(
        Flag.ATTAINSParameterName = dplyr::case_when(
          ATTAINS.ParameterName == "Not Applicable for Analysis." |
            is.na(ATTAINS.ParameterName) ~
            "No ATTAINS.ParameterName crosswalk provided for TADA.ComparableDataIdentifier. Parameter will not be used for assessment.",
          !ATTAINS.ParameterName %in%
            ATTAINSParamUseOrgRef$ATTAINS.ParameterName ~
            "Parameter name is not included in ATTAINS, contact ATTAINS to add ATTAINS.ParameterName name to Domain List.",
          ATTAINS.ParameterName %in%
            ATTAINSParamUseOrgRef$ATTAINS.ParameterName &
            !paste(ATTAINS.OrganizationIdentifier, ATTAINS.ParameterName) %in%
            paste(
              ATTAINSParamUseOrgRef$ATTAINS.OrganizationIdentifier,
              ATTAINSParamUseOrgRef$ATTAINS.ParameterName
            ) ~
            "This ATTAINS parameter name was included in past ATTAINS assessment cycles, but not for this organization.",
          paste(ATTAINS.OrganizationIdentifier, ATTAINS.ParameterName) %in%
            paste(
              ATTAINSParamUseOrgRef$ATTAINS.OrganizationIdentifier,
              ATTAINSParamUseOrgRef$ATTAINS.ParameterName
            ) ~
            "This ATTAINS parameter name was included in past ATTAINS assessment cycles for this organization"
        )
      ) |>
      dplyr::select(
        dplyr::any_of(c(
          "TADA.ComparableDataIdentifier",
          "ATTAINS.OrganizationIdentifier",
          "ATTAINS.ParameterName",
          "CST.PollutantName",
          "Flag.ATTAINSParameterName",
          "Flag.ParameterInput"
        ))
      )
  }

  #------------------------------------------------------------
  # Optional Excel export
  #------------------------------------------------------------
  if (isTRUE(excel)) {
    .TADA_ExcelParameterCrosswalk(
      ParametersCrosswalk = ParametersCrosswalk,
      org_id = org_id,
      overwrite = overwrite
    )
  }

  #------------------------------------------------------------
  # Final explicit return
  #------------------------------------------------------------
  ParametersCrosswalk <- ParametersCrosswalk |> dplyr::distinct()

  return(ParametersCrosswalk)
}

#' Crosswalk Criteria Search Tool Pollutant (CST) Name to TADA Comparable Identifier
#'
#' This function matches Criteria Search Tool pollutant names to each unique
#' TADA.ComparableDataIdentifier. Users can choose to modify the crosswalk
#' but must choose from from a domain list specific to the CST entity.
#' Users can choose to optionally crosswalk ATTAINS.ParameterName using one
#' of the auto_assign methods.
#'
#' This function will automatically run `TADA_CrosswalkWQPATTAINSParam`
#'
#' @param .data A TADA dataframe after all desired data cleaning,
#' processing, harmonization, filtering, and censored data handling functions
#' have been applied.
#'
#' @param org_id The ATTAINS organization identifier must be supplied by the
#' user. "USEPA" may be included as an org_id which will populate the EPA 304(a)
#' recommended criteria for any TADA.CharacteristicName if one is found. "All" or
#' "NULL" are also allowable values and may be helpful for new ATTAINS users or
#' those performing assessments for multiple states and tribes. If "All" is
#' selected, this will return all prior ATTAINS information from all ATTAINS
#' organizations in prior ATTAINS assessment cycles as individual rows for each
#' organization. If "NULL" is selected all unique prior ATTAINS information from
#' any ATTAINS organizations are returned but are not labeled and can be manually
#' edited. Enter `rExpertQuery::EQ_DomainValues("org_id", api_key = .setEQKey())`
#' into the console to get a list of valid organization identifiers. A list of
#' organization identifiers can also be found by downloading the ATTAINS Domains
#' Excel file:
#' https://www.epa.gov/system/files/other-files/2025-02/domains_2025-02-25.xlsx.
#' Organization identifiers are listed in the "code" column of the "OrgName" tab.
#'
#' @param paramRef A data frame which contains a completed crosswalk between
#' TADA_ComparableDataIdentifier(s) and ATTAINS.ParameterName(s).
#' This data frame must contain at least these three column names:
#' TADA.ComparableDataIdentifier, ATTAINS.ParameterName and
#' ATTAINS.OrganizationIdentifier.
#'
#' @param auto_assign Character string with value of "None", "All", or "Org".
#' Default is "All". If a user selects "All" this provides a match between
#' ATTAINS.ParameterName(s) and TADA.CharacteristicName(s)/TADA.ComparableDataIdentifier(s)
#' using a TADA reviewed characteristic alias table. If "Org" is selected then
#' this only returns the ATTAINS.ParameterName(s) and TADA.CharacteristicName(s)/
#' TADA.ComparableDataIdentifier(s) match if the specified ATTAINS organization
#' has included that ATTAINS parameter name in past assessment cycles. If "None"
#' is selected, users will be required to fill the crosswalk on their own completely
#' or provide their own paramRef crosswalk which contains the crosswalk of
#' ATTAINS.ParameterName(s) to TADA.CharacteristicName(s)/TADA.ComparableDataIdentifier(s).
#'
#' @param excel A Boolean value that returns an excel spreadsheet if
#' excel = TRUE. This spreadsheet is created in the user's downloads folder path.
#' If you have any trouble locating the file, please type the following into
#' your R console to locate it: file.path(Sys.getenv("USERPROFILE"), "Downloads").
#' The file will be named "ParamUseMLCrosswalks.xlsx". The excel spreadsheet will highlight
#' the cells in which users should input information.
#'
#' @param overwrite A Boolean value. If overwrite = TRUE, the excel file will be
#' replaced (overwritten) by the new file you create if you re-run this function.
#' Users should only specify overwrite = TRUE once they are ready to re-run this
#' function if they have already ran it once.
#'
#' @return An excel file or data frame which contains the columns:
#' TADA.ComparableDataIdentifier, ATTAINS.OrganizationIdentifier,
#' ATTAINS.ParameterName, and Flag.ATTAINSParameterName. Users will need to
#' complete the crosswalk between ATTAINS.ParameterName and
#' TADA.ComparableDataIdentifier.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # basic harmonization of data frame
#' Data_UT_harmonized <- TADA_HarmonizeSynonyms(Data_Nutrients_UT) |>
#'   TADA_ConvertResultUnits()
#'
#' # This creates a blank paramRef template of UT Nutrients data.
#' paramRef_UT_none <- TADA_CrosswalkCSTWQPATTAINSParam(
#'   Data_UT_harmonized,
#'   org_id = "UTAHDWQ",
#'   auto_assign = "None",
#'   excel = FALSE
#' )
#'
#' # creates the crosswalk with ATTAINS parameters that are org-specific
#' paramRef_UT_org <- TADA_CrosswalkCSTWQPATTAINSParam(
#'  Data_UT_harmonized,
#'  auto_assign = "Org",
#'  org_id = "UTAHDWQ",
#'  excel = FALSE)
#'
#' # creates the crosswalk with ATTAINS parameter from the entire ATTAINS domain
#' paramRef_UT_all <- TADA_CrosswalkCSTWQPATTAINSParam(
#'  Data_UT_harmonized,
#'  auto_assign = "All",
#'  org_id = "UTAHDWQ",
#'  excel = FALSE)
#' 
#' # user modifies the crosswalk
#' modified.paramRef_UT <- dplyr::mutate(
#'   paramRef_UT_all, ATTAINS.ParameterName = dplyr::case_when(
#'     grepl("AMMONIA", TADA.ComparableDataIdentifier) ~ "AMMONIA, TOTAL",
#'     grepl("NITROGEN", TADA.ComparableDataIdentifier) ~ "NITROGEN",
#'     grepl(
#'       "NITRATE", TADA.ComparableDataIdentifier) ~
#'       "NITRATE/NITRITE (NITRITE + NITRATE AS N)"
#'     )
#'    ) |>
#'    dplyr::distinct()
#'
#' # user uploads a user supplied paramRef to update flags
#' paramRef_UT2 <- TADA_CrosswalkCSTWQPATTAINSParam(
#'   Data_UT_harmonized,
#'   auto_assign = "None",
#'   paramRef = modified.paramRef_UT,
#'   org_id = "UTAHDWQ",
#'   excel = FALSE
#' )
#' }
#'
TADA_CrosswalkCSTWQPATTAINSParam <- function(
  .data,
  org_id = NULL,
  paramRef = NULL,
  auto_assign = "All",
  excel = FALSE,
  overwrite = FALSE
) {
  attains_crosswalk <- TADA_CrosswalkWQPATTAINSParam(
    .data = .data,
    org_id = org_id,
    paramRef = paramRef,
    auto_assign = auto_assign
  )

  if (toupper(auto_assign) == "NONE") {
    if ("CST.PollutantName" %in% names(attains_crosswalk)) {
      out <- attains_crosswalk
    } else {
      out <- attains_crosswalk |>
        dplyr::mutate(CST.PollutantName = NA_character_)
    }
  } else {
    # rejoin .data to retrieve TADA.CharacteristicName
    data_char <- dplyr::distinct(.data[,
      c("TADA.ComparableDataIdentifier", "TADA.CharacteristicName"),
      drop = FALSE
    ])

    attains_plus_char <- attains_crosswalk |>
      dplyr::left_join(
        data_char,
        by = "TADA.ComparableDataIdentifier",
        relationship = "many-to-many"
      )

    # load CST reference data
    TADACharAliasRef <- utils::read.csv(
      system.file("extdata", "TADACharAliasRef.csv", package = "EPATADA"),
      stringsAsFactors = FALSE
    )
    orgs <- utils::read.csv(
      system.file(
        "extdata",
        "ATTAINSOrgToCSTEntityRef.csv",
        package = "EPATADA"
      ),
      stringsAsFactors = FALSE
    )

    cst_ref <- TADA_CST_GetCriteria() |>
      dplyr::mutate(
        POLLUTANT_NAME = toupper(POLLUTANT_NAME),
        STD_POLLUTANT_NAME = toupper(STD_POLLUTANT_NAME)
      ) |>
      dplyr::left_join(orgs, by = "ENTITY_ABBR") |>
      dplyr::left_join(
        TADACharAliasRef,
        by = c("POLLUTANT_NAME", "STD_POLLUTANT_NAME"),
        relationship = "many-to-many"
      ) |>
      dplyr::select(
        TADA.CharacteristicName = CharacteristicName,
        ATTAINS.OrganizationIdentifier,
        CST.PollutantName = POLLUTANT_NAME
      ) |>
      dplyr::distinct()

    out <- attains_plus_char |>
      dplyr::left_join(
        cst_ref,
        by = c("TADA.CharacteristicName", "ATTAINS.OrganizationIdentifier"),
        relationship = "many-to-many"
      ) |>
      dplyr::select(
        TADA.ComparableDataIdentifier,
        CST.PollutantName,
        ATTAINS.ParameterName,
        ATTAINS.OrganizationIdentifier,
        Flag.ATTAINSParameterName,
        Flag.ParameterInput
      ) |>
      dplyr::distinct()
  }
  if (isTRUE(excel)) {
    save_path <- .TADA_ExcelParameterCrosswalk(
      ParametersCrosswalk = out,
      org_id = org_id,
      overwrite = overwrite
    )
  }
  return(out)
}


#' Generate WQP to ATTAINS Parameter and Optional CST Crosswalk Excel File
#'
#' Create or refresh an Excel workbook to manage parameter crosswalks between
#' user-provided values and EPA ATTAINS domain values. The workbook contains
#' three sheets:
#'
#' - `ATTAINS.PriorOrgParamUseRef`: a reference table containing the history of
#'   all parameter use combinations for the selected organization (from any cycle
#'   year for an organization).
#'   Note: ATTAINS parameters are not limited to an organization.
#' - `ParametersCrosswalk`: the editable crosswalk table for the current
#'   organization, including data validation and status/helper formulas.
#' - `Index`: a hidden support sheet used to store lookup values for drop downs
#'   and formula-driven validation messages.
#'
#' The function loads a packaged reference dataset of ATTAINS parameter use
#' history, filters it to the supplied `org_id`, and writes it to the workbook.
#' It then populates the `ParametersCrosswalk` sheet, adds a drop down list of
#' allowable ATTAINS parameter names, and inserts formulas that help users
#' identify whether a selected parameter is:
#' - missing or marked not applicable,
#' - absent from the ATTAINS domain list,
#' - previously used by another organization, or
#' - previously used by the same organization.
#'
#' If the target Excel file already exists and `overwrite = FALSE`, a timestamped
#' filename will be generated instead of replacing the existing file.
#'
#' @param ParametersCrosswalk A data frame containing the parameter crosswalk
#'   template to write to the `ParametersCrosswalk` worksheet. It must include a
#'   column named `ATTAINS.ParameterName`, and may include additional columns
#'   that will be written as-is.
#' @param org_id Character or vector of character values identifying the
#'   organization(s) from ATTAINS.
#' @param overwrite Logical; if `TRUE`, overwrite an existing file at the
#'   destination path. If `FALSE` and the file already exists, a new file name
#'   with a timestamp is created. Defaults to `FALSE`.
#' @param filename Character string giving the output Excel filename.
#'   Defaults to `"ParamUseMLCrosswalks.xlsx"`.
#'
#' @return The path to the saved workbook, invisibly. The function is called for
#'   its side effects of creating and saving an Excel file.
#'
#' @details
#' The workbook is written with the following behaviors:
#' \itemize{
#'   \item The `ParametersCrosswalk` sheet is visible and editable.
#'   \item The `Index` sheet is hidden.
#'   \item A drop down validation list is applied to column 3 of
#'     `ParametersCrosswalk` for rows 2 through 1000.
#'   \item Status and modification message formulas are written for up to the
#'     first 100 data rows.
#'   \item Conditional formatting highlights blank, populated, and
#'     `"Not Applicable for Analysis."` entries in the parameter-name column.
#' }
#'
#' @seealso
#' [TADA_ColorPalette()] for workbook styling.
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#'  Montana_example <- TADA_CrosswalkCSTWQPATTAINSParam(
#'     Data_MT_MissoulaCounty,
#'     org_id = "MTDEQ",
#'     auto_assign = "Org"
#'  )
#'
#' # Build a workbook using an existing crosswalk template generated from
#' # either TADA_CrosswalkCSTWQPATTAINSParam or TADA_CrosswalkWQPATTAINSParam
#' out_file <- EPATADA:::.TADA_ExcelParameterCrosswalk(
#'   ParametersCrosswalk = Montana_example,
#'   org_id = c("ORG123"),
#'   overwrite = FALSE,
#'   filename = "ParamUseMLCrosswalks.xlsx"
#' )
#' }
.TADA_ExcelParameterCrosswalk <- function(
  ParametersCrosswalk,
  org_id,
  overwrite = FALSE,
  filename = "ParamCrosswalks.xlsx"
) {
  downloads_path <- .TADA_get_downloads_path(filename)
  wb <- openxlsx::createWorkbook()

  # Required columns / optional columns
  required_cols <- c(
    "TADA.ComparableDataIdentifier",
    "ATTAINS.OrganizationIdentifier",
    "ATTAINS.ParameterName",
    "Flag.ATTAINSParameterName"
  )
  optional_cst_col <- "CST.PollutantName"

  missing_required <- setdiff(required_cols, names(ParametersCrosswalk))
  if (length(missing_required) > 0) {
    stop(
      "ParametersCrosswalk is missing required columns: ",
      paste(missing_required, collapse = ", ")
    )
  }

  has_cst <- optional_cst_col %in% names(ParametersCrosswalk)

  # Sheets: make ParametersCrosswalk the first tab
  for (sh in c("ParametersCrosswalk", "ATTAINS.PriorOrgParamUseRef", "Index")) {
    if (sh %in% names(wb)) {
      openxlsx::removeWorksheet(wb, sh)
    }
    openxlsx::addWorksheet(wb, sh)
  }

  # Visibility
  sv <- openxlsx::sheetVisibility(wb)
  sv[names(wb) == "ParametersCrosswalk"] <- "visible"
  sv[names(wb) == "Index"] <- "hidden"
  sv[names(wb) == "ATTAINS.PriorOrgParamUseRef"] <- "visible"
  openxlsx::sheetVisibility(wb) <- sv

  header_st <- openxlsx::createStyle(textDecoration = "Bold")

  # Load ATTAINS prior-use reference
  load(system.file("extdata", "ATTAINSParamUseOrgRef.rda", package = "EPATADA"))
  ATTAINS_param <- ATTAINSParamUseOrgRef |>
    dplyr::filter(ATTAINS.OrganizationIdentifier %in% org_id) |>
    dplyr::arrange(ATTAINS.ParameterName)

  # CST allowable values
  orgs <- utils::read.csv(
    system.file("extdata", "ATTAINSOrgToCSTEntityRef.csv", package = "EPATADA"),
    stringsAsFactors = FALSE
  )

  cst_ref <- TADA_CST_GetCriteria() |>
    dplyr::mutate(
      POLLUTANT_NAME = toupper(POLLUTANT_NAME),
      STD_POLLUTANT_NAME = toupper(STD_POLLUTANT_NAME)
    ) |>
    dplyr::left_join(orgs, by = "ENTITY_ABBR") |>
    dplyr::select(
      ATTAINS.OrganizationIdentifier,
      CST.PollutantName = POLLUTANT_NAME
    ) |>
    dplyr::filter(ATTAINS.OrganizationIdentifier %in% org_id) |>
    dplyr::distinct()

  CST_Pollutant <- sort(unique(stats::na.omit(as.character(
    cst_ref$CST.PollutantName
  ))))

  no_match_df <- data.frame(
    ATTAINS.OrganizationIdentifier = "NA",
    ATTAINS.ParameterName = "Not Applicable for Analysis.",
    ATTAINS.UseName = "Not Applicable for Analysis."
  )

  # Index sheet values for ATTAINS drop down/reference
  openxlsx::writeData(
    wb,
    "Index",
    startCol = 4,
    x = rbind(
      no_match_df,
      ATTAINSParamUseOrgRef[, c(
        "ATTAINS.OrganizationIdentifier",
        "ATTAINS.ParameterName",
        "ATTAINS.UseName"
      )] |>
        dplyr::arrange(ATTAINS.ParameterName)
    )
  )

  # Write ParametersCrosswalk without Flag.ParameterInput
  openxlsx::writeData(
    wb,
    "ParametersCrosswalk",
    x = ParametersCrosswalk[,
      !names(ParametersCrosswalk) %in% "Flag.ParameterInput"
    ],
    headerStyle = header_st
  )

  openxlsx::writeData(
    wb,
    "ATTAINS.PriorOrgParamUseRef",
    x = ATTAINS_param,
    headerStyle = header_st
  )

  # Put parameter names in Index for validation
  openxlsx::writeData(
    wb,
    "Index",
    startCol = 1,
    x = data.frame(
      ATTAINS.ParameterName = unique(ATTAINS_param$ATTAINS.ParameterName)
    )
  )

  if (has_cst) {
    openxlsx::writeData(
      wb,
      "Index",
      startCol = 7,
      x = data.frame(CST.PollutantName = CST_Pollutant)
    )
  }

  # Dynamic column positions
  attains_col <- which(names(ParametersCrosswalk) == "ATTAINS.ParameterName")
  org_col <- which(
    names(ParametersCrosswalk) == "ATTAINS.OrganizationIdentifier"
  )
  flag_param_col <- which(
    names(ParametersCrosswalk) == "Flag.ATTAINSParameterName"
  )
  cst_col <- if (has_cst) {
    which(names(ParametersCrosswalk) == "CST.PollutantName")
  } else {
    integer(0)
  }

  attains_letter <- openxlsx::int2col(attains_col)
  org_letter <- openxlsx::int2col(org_col)

  # Data validation for ATTAINS.ParameterName
  suppressWarnings(openxlsx::dataValidation(
    wb,
    "ParametersCrosswalk",
    cols = attains_col,
    rows = 2:1000,
    type = "list",
    value = "'Index'!$E$2:$E$30000",
    allowBlank = TRUE
  ))

  # Data validation for CST.PollutantName if present
  if (has_cst) {
    suppressWarnings(openxlsx::dataValidation(
      wb,
      "ParametersCrosswalk",
      cols = cst_col,
      rows = 2:1000,
      type = "list",
      value = sprintf("'Index'!$G$2:$G$%d", length(CST_Pollutant) + 1),
      allowBlank = TRUE
    ))
  }

  if (nrow(ParametersCrosswalk) > 100) {
    message("More than 100 rows; formulas only generated for first 100 rows.")
  }

  # Helper formulas
  for (i in seq_len(min(nrow(ParametersCrosswalk), 100))) {
    row <- i + 1

    openxlsx::writeFormula(
      wb,
      "ParametersCrosswalk",
      startCol = flag_param_col,
      startRow = row,
      array = TRUE,
      x = paste0(
        '=IF(OR(',
        attains_letter,
        row,
        '="",',
        attains_letter,
        row,
        '="Not Applicable for Analysis."),',
        '"No ATTAINS.ParameterName crosswalk provided for TADA.ComparableDataIdentifier. Parameter will not be used for assessment",',
        'IF(ISNA(MATCH(',
        attains_letter,
        row,
        ",Index!E:E,0)),",
        '"Parameter name is not included in ATTAINS, contact ATTAINS to add ATTAINS.ParameterName name to Domain List.",',
        'IF(ISNA(MATCH(1,(',
        attains_letter,
        row,
        '=ATTAINS.PriorOrgParamUseRef!D:D)*(',
        org_letter,
        row,
        '=ATTAINS.PriorOrgParamUseRef!A:A),0)),',
        '"This ATTAINS parameter name was included in past ATTAINS assessment cycles, but not for this organization.",',
        '"This ATTAINS parameter name was included in past ATTAINS assessment cycles for this organization.")))'
      )
    )
  }

  # Conditional formatting on ATTAINS.ParameterName
  openxlsx::conditionalFormatting(
    wb,
    "ParametersCrosswalk",
    cols = attains_col,
    rows = 2:(nrow(ParametersCrosswalk) + 1),
    type = "blanks",
    style = openxlsx::createStyle(bgFill = TADA_ColorPalette()[13])
  )
  openxlsx::conditionalFormatting(
    wb,
    "ParametersCrosswalk",
    cols = attains_col,
    rows = 2:(nrow(ParametersCrosswalk) + 1),
    type = "notBlanks",
    style = openxlsx::createStyle(bgFill = TADA_ColorPalette()[8])
  )
  openxlsx::conditionalFormatting(
    wb,
    "ParametersCrosswalk",
    cols = attains_col,
    rows = 2:(nrow(ParametersCrosswalk) + 1),
    type = "contains",
    rule = "Not Applicable for Analysis.",
    style = openxlsx::createStyle(bgFill = TADA_ColorPalette()[13])
  )

  # Optional CST column formatting
  if (has_cst) {
    openxlsx::conditionalFormatting(
      wb,
      "ParametersCrosswalk",
      cols = cst_col,
      rows = 2:(nrow(ParametersCrosswalk) + 1),
      type = "blanks",
      style = openxlsx::createStyle(bgFill = TADA_ColorPalette()[13])
    )
    openxlsx::conditionalFormatting(
      wb,
      "ParametersCrosswalk",
      cols = cst_col,
      rows = 2:(nrow(ParametersCrosswalk) + 1),
      type = "notBlanks",
      style = openxlsx::createStyle(bgFill = TADA_ColorPalette()[8])
    )
  }

  # Auto-fit all columns
  openxlsx::setColWidths(
    wb,
    "ParametersCrosswalk",
    cols = 1:ncol(ParametersCrosswalk[,
      !names(ParametersCrosswalk) %in% "Flag.ParameterInput"
    ]),
    widths = "auto"
  )

  openxlsx::setColWidths(
    wb,
    "ATTAINS.PriorOrgParamUseRef",
    cols = 1:ncol(ATTAINS_param),
    widths = "auto"
  )

  openxlsx::setColWidths(wb, "Index", cols = 1:7, widths = "auto")

  # Save path logic
  save_path <- downloads_path
  if (!isTRUE(overwrite) && file.exists(downloads_path)) {
    save_path <- sprintf(
      "%s_%s.%s",
      tools::file_path_sans_ext(downloads_path),
      format(Sys.time(), "%Y%m%d_%H%M%S"),
      tools::file_ext(downloads_path)
    )
  }

  openxlsx::saveWorkbook(wb, save_path, overwrite = TRUE)
  message("Saved as: ", normalizePath(save_path))
  invisible(save_path)
}


#' Retrieve or Update ATTAINS Uses to CST Uses Crosswalk
#'
#' This function generates a crosswalk between the uses in ATTAINS with the uses
#' in the Criteria Search Tool (CST). TADA has created an internal uses alias
#' crosswalk. Users can use this function to look at all of the unique
#' ATTAINS.UseName defined for an organization and a list of potential matches
#' found. Users can choose to supply a paramRef and/or AU_UsesRef in this function
#' to help narrow down the list further to only uses that will be relevant to
#' proceed with analysis in Module 3.
#'
#' @param org_id The ATTAINS organization identifier must be supplied by the
#' user. "USEPA" may be included as an org_id which will populate the EPA 304(a)
#' recommended criteria for any TADA.CharacteristicName if one is found. "All" or
#' "NULL" are also allowable values and may be helpful for new ATTAINS users or
#' those performing assessments for multiple states and tribes. If "All" is
#' selected, this will return all prior ATTAINS information from all ATTAINS
#' organizations in prior ATTAINS assessment cycles as individual rows for each
#' organization. If "NULL" is selected all unique prior ATTAINS information from
#' any ATTAINS organizations are returned but are not labeled and can be manually
#' edited. Enter `rExpertQuery::EQ_DomainValues("org_id", api_key = .setEQKey())`
#' into the console to get a list of valid organization identifiers. A list of
#' organization identifiers can also be found by downloading the ATTAINS Domains
#' Excel file:
#' https://www.epa.gov/system/files/other-files/2025-02/domains_2025-02-25.xlsx.
#' Organization identifiers are listed in the "code" column of the "OrgName" tab.
#'
#' @param paramRef A data frame which contains a completed crosswalk between
#' TADA_ComparableDataIdentifier(s) and ATTAINS.ParameterName(s). If provided,
#' the ATTAINS.UseName will be filtered by only uses associated with the
#' parameters in this ref from prior ATTAINS assessment cycles.
#'
#' @param excel A Boolean value that returns an excel spreadsheet if
#' excel = TRUE. This spreadsheet is created in the user's downloads folder path.
#' If you have any trouble locating the file, please type the following into
#' your R console to locate it: file.path(Sys.getenv("USERPROFILE"), "Downloads").
#' The file will be named "ParamUseMLCrosswalks.xlsx". The excel spreadsheet will highlight
#' the cells in which users should input information.
#' 
#' @param path Character. Optional custom directory path to save files.
#' If NULL, the default Downloads folder will be used.
#'
#' @param overwrite A Boolean value. If overwrite = TRUE, the excel file will be
#' replaced (overwritten) by the new file you create if you re-run this function.
#' Users should only specify overwrite = TRUE once they are ready to re-run this
#' function if they have already ran it once.
#'
#' @param source return matches from the CST from different methods from the TADA
#' Uses Alias table. Options include "percent_word", "column_indicator", "both"
#' or left as NULL for any methods.
#'
#' @return A dataframe which contains the columns: TADA.ComparableDataIdentifier,
#' ATTAINS.OrganizationIdentifier, ATTAINS.ParameterName,
#' and Flag.ATTAINSUseName. Users will need to review the crosswalk between
#' ATTAINS.ParameterName, ATTAINS.UseName and TADA.ComparableDataIdentifier.
#'
#' @export
#'
#' @examples
#' # returns full list of ATTAINS.UseName and uses from the CST
#' usesRef_All <- TADA_CrosswalkCSTATTAINSUses()
#' 
#' # returns UTAH specific list of ATTAINS.UseName and uses from the CST
#' usesRef_UT <- TADA_CrosswalkCSTATTAINSUses(org_id = "UTAHDWQ")
#'
#' # First, generate and fill out a parameter crosswalk (see TADA_CrosswalkWQPATTAINSParam()):
#' paramRef_UT <- TADA_CrosswalkWQPATTAINSParam(
#'    Data_Nutrients_UT,
#'    org_id = "UTAHDWQ",
#'    excel = FALSE
#' )
#'
#' # provide it as a paramRef input to filter down final uses crosswalk list
#' # to only relevant param-uses combo from prior ATTAINS submissions
#' usesRef_UT_filtered <- TADA_CrosswalkCSTATTAINSUses(
#'    org_id = "UTAHDWQ",
#'    paramRef = paramRef_UT
#' )
#'
TADA_CrosswalkCSTATTAINSUses <- function(
  org_id = NULL,
  paramRef = NULL,
  source = NULL,
  excel = FALSE,
  overwrite = FALSE,
  path = NULL
) {
  # validations
  if (is.null(paramRef)) {
    message(paste0(
      "TADA_CrosswalkCSTATTAINSUses: paramRef = NULL",
      "returning all ATTAINS.UseName for your organization and the TADA recommended use names from the Criteria Search Tool(CST)"
    ))
  }

  if (is.null(org_id)) {
    message(
      "TADA_UsesRef: org_id = NULL",
      "No organization specified. Returning all ATTAINS.UseName from the ATTAINS domain."
    )
  }

  ATTAINS.uses <- rExpertQuery::EQ_DomainValues(
    domain = "use_name",
    api_key = .setEQKey()
  )

  if (!is.null(org_id)) {
    ATTAINS.uses <- ATTAINS.uses |> dplyr::filter(context %in% org_id)
  }

  if (!is.null(paramRef)) {
    load(system.file(
      "extdata",
      "ATTAINSParamUseOrgRef.rda",
      package = "EPATADA"
    ))

    ATTAINSParamUseOrgRef <- ATTAINSParamUseOrgRef |>
      dplyr::filter(
        ATTAINS.ParameterName %in% paramRef$ATTAINS.ParameterName
      ) |>
      dplyr::filter(ATTAINS.OrganizationIdentifier %in% org_id)

    ATTAINS.uses <- ATTAINS.uses |>
      dplyr::filter(name %in% ATTAINSParamUseOrgRef$ATTAINS.UseName)
  }

  TADAUsesAliasRef <- utils::read.csv(
    system.file("extdata", "TADAUsesAliasRef.csv", package = "EPATADA"),
    stringsAsFactors = FALSE
  )

  uses <- ATTAINS.uses |>
    dplyr::mutate(name = toupper(name), IncludeOrExclude = "Include") |>
    dplyr::select(
      ATTAINS.OrganizationIdentifier = context,
      ATTAINS.UseName = name
    ) |>
    dplyr::left_join(
      TADAUsesAliasRef,
      by = c("ATTAINS.UseName", "ATTAINS.OrganizationIdentifier")
    ) |>
    dplyr::select(
      ATTAINS.OrganizationIdentifier,
      ATTAINS.UseName,
      USE_CLASS_NAME_LOCATION_ETC,
      Flag.MatchSource
    ) |>
    dplyr::distinct()

  if (is.null(source) || length(source) == 0) {
    source <- "both"
  }

  if (length(source) > 1) {
    stop("TADA_CrosswalkCSTATTAINSUses: source must be a single value.")
  }

  if (!source %in% c("percent_word", "column_indicator", "both")) {
    stop(
      'TADA_CrosswalkCSTATTAINSUses: invalid source argument input provided. Please supply one of "percent_word", "column_indicator", "both" or leave as NULL'
    )
  }

  if (isTRUE(excel)) {
    .TADA_ExcelUsesCrosswalk(
      uses = uses,
      org_id = org_id,
      overwrite = overwrite,
      filename = "UsesCrosswalk.xlsx",
      path = path
    )
  }

  return(uses)
}



#' Create an Excel workbook for use crosswalks
#'
#' Creates and saves an Excel workbook for a uses crosswalk table, typically
#' used to support TADA/ATTAINS/CST use crosswalk workflows.
#'
#' @param uses A data.frame containing the uses crosswalk to export.
#' @param org_id Character vector of organization identifier(s) associated with
#'   the crosswalk.
#' @param overwrite Logical. If `FALSE` and the output file already exists, a
#'   timestamp will be appended to create a unique filename. If `TRUE`, the
#'   existing file will be overwritten.
#' @param filename Character. Output workbook filename. Defaults to
#'   `"UsesCrosswalk.xlsx"`.
#' @param path Character or `NULL`. Optional output directory. If `NULL`, a
#'   default downloads path is used.
#'
#' @return Invisibly returns the saved file path.
#'
#' @details
#' This function is intended to write a workbook containing the supplied uses
#' crosswalk. The exact workbook structure and formatting are determined by the
#' function implementation.
#'
#' @export
.TADA_ExcelUsesCrosswalk <- function(
  uses,
  org_id,
  overwrite = FALSE,
  filename = "UsesCrosswalk.xlsx",
  path = NULL
) {
  downloads_path <- .TADA_get_downloads_path(filename, path = path)
  wb <- openxlsx::createWorkbook()

  openxlsx::addWorksheet(wb, "UsesCrosswalk")

  header_st <- openxlsx::createStyle(textDecoration = "Bold")
  pal <- TADA_ColorPalette()

  # Load ATTAINS reference data
  load(system.file("extdata", "ATTAINSParamUseOrgRef.rda", package = "EPATADA"))
  ATTAINS_use_ref <- ATTAINSParamUseOrgRef |>
    dplyr::filter(ATTAINS.OrganizationIdentifier %in% org_id) |>
    dplyr::distinct(ATTAINS.OrganizationIdentifier, ATTAINS.UseName)

  # Load CST entity to ATTAINS org crosswalk
  ATTAINSOrgToCSTEntityRef <- utils::read.csv(
    system.file("extdata", "ATTAINSOrgToCSTEntityRef.csv", package = "EPATADA"),
    stringsAsFactors = FALSE
  )

  # Load CST reference data
  cst_ref <- TADA_CST_GetCriteria() |>
    dplyr::mutate(
      POLLUTANT_NAME = toupper(POLLUTANT_NAME),
      USE_CLASS_NAME_LOCATION_ETC = toupper(USE_CLASS_NAME_LOCATION_ETC)
    ) |>
    dplyr::distinct(POLLUTANT_NAME, USE_CLASS_NAME_LOCATION_ETC, ENTITY_ABBR) |>
    dplyr::left_join(ATTAINSOrgToCSTEntityRef, by = "ENTITY_ABBR") |>
    dplyr::filter(ATTAINS.OrganizationIdentifier %in% org_id)

  # Write the main table
  openxlsx::writeData(
    wb,
    sheet = "UsesCrosswalk",
    x = uses,
    startCol = 1,
    startRow = 1,
    headerStyle = header_st
  )

  # Column positions
  atta_name_col <- which(names(uses) == "ATTAINS.UseName")
  cst_use_col <- which(names(uses) == "USE_CLASS_NAME_LOCATION_ETC")

  # Hidden Index sheet
  if (!"Index" %in% openxlsx::sheets(wb)) {
    openxlsx::addWorksheet(wb, "Index")
  }

  # Write ATTAINS use dropdown values to Index
  openxlsx::writeData(
    wb,
    sheet = "Index",
    x = data.frame(
      ATTAINS.UseName = sort(unique(ATTAINS_use_ref$ATTAINS.UseName))
    ),
    startCol = 1,
    startRow = 1
  )

  # Write CST use dropdown values to Index
  openxlsx::writeData(
    wb,
    sheet = "Index",
    x = data.frame(
      CST.UseName = sort(unique(cst_ref$USE_CLASS_NAME_LOCATION_ETC))
    ),
    startCol = 2,
    startRow = 1
  )

  # Dropdown validation for ATTAINS.UseName
  if (length(atta_name_col) == 1) {
    suppressWarnings(openxlsx::dataValidation(
      wb,
      "UsesCrosswalk",
      cols = atta_name_col,
      rows = 2:1000,
      type = "list",
      value = sprintf(
        "'Index'!$A$2:$A$%d",
        length(unique(ATTAINS_use_ref$ATTAINS.UseName)) + 1
      ),
      allowBlank = TRUE
    ))
  }

  # Dropdown validation for CST use
  if (length(cst_use_col) == 1) {
    suppressWarnings(openxlsx::dataValidation(
      wb,
      "UsesCrosswalk",
      cols = cst_use_col,
      rows = 2:1000,
      type = "list",
      value = sprintf(
        "'Index'!$B$2:$B$%d",
        length(unique(cst_ref$USE_CLASS_NAME_LOCATION_ETC)) + 1
      ),
      allowBlank = TRUE
    ))
  }

  # Color coding
  cols_to_format <- c(atta_name_col, cst_use_col)
  cols_to_format <- unique(cols_to_format[!is.na(cols_to_format)])

  for (cc in cols_to_format) {
    openxlsx::conditionalFormatting(
      wb,
      "UsesCrosswalk",
      cols = cc,
      rows = 2:1000,
      type = "blanks",
      style = openxlsx::createStyle(bgFill = pal[13])
    )
    openxlsx::conditionalFormatting(
      wb,
      "UsesCrosswalk",
      cols = cc,
      rows = 2:1000,
      type = "notBlanks",
      style = openxlsx::createStyle(bgFill = pal[8])
    )
  }

  # Auto-fit widths
  openxlsx::setColWidths(
    wb,
    sheet = "UsesCrosswalk",
    cols = 1:ncol(uses),
    widths = "auto"
  )

  # Save workbook
  save_path <- downloads_path
  if (!isTRUE(overwrite) && file.exists(downloads_path)) {
    save_path <- sprintf(
      "%s_%s.%s",
      tools::file_path_sans_ext(downloads_path),
      format(Sys.time(), "%Y%m%d_%H%M%S"),
      tools::file_ext(downloads_path)
    )
  }

  openxlsx::saveWorkbook(wb, save_path, overwrite = TRUE)
  message("File saved to: ", normalizePath(save_path))
  invisible(save_path)
}

#' Create or Update ATTAINS Parameter and Use crosswalk
#'
#' This function generates a crosswalk of ATTAINS parameter names and use names
#' for a TADA data frame and selected ATTAINS organization(s). Users should
#' review each ATTAINS.ParameterName and ATTAINS.UseName combination to ensure
#' it maps correctly to the intended TADA.ComparableDataIdentifier.
#'
#' Before running this function, users must first create a parameter crosswalk
#' using either TADA_CrosswalkWQPATTAINSParam() or
#' TADA_CrosswalkCSTWQPATTAINSParam(), depending on the source data. Unique
#' ATTAINS.UseName values are retrieved from prior ATTAINS assessment cycles
#' through ATTAINS Expert Query. If a parameter maps to multiple comparable data
#' identifiers, users must decide whether each one should receive an
#' ATTAINS.UseName or be excluded.
#'
#' If a use name is not available in prior ATTAINS domain values, users can
#' contact the ATTAINS help desk at \email{attains@epa.gov}. New uses may also be
#' supplied through AU_UsesRef or paramUseRef. If AU_UsesRef is provided, the
#' function attempts to assign use names to ATTAINS parameters by matching
#' ATTAINS.WaterType values from the AU crosswalk to ATTAINS Expert Query
#' results.
#'
#' Users may also manually edit the output or override Excel data validation.
#' The Flag.ATTAINSUseName column indicates whether a use name was found in
#' prior ATTAINS assessment cycles for the given organization and parameter.
#'
#' @param .data A TADA dataframe after all desired data cleaning,
#' processing, harmonization, filtering, and censored data handling functions
#' have been applied.
#'
#' @param org_id The ATTAINS organization identifier must be supplied by the
#' user. "USEPA" may be included as an org_id which will populate the EPA 304(a)
#' recommended criteria for any TADA.CharacteristicName if one is found. "All" or
#' "NULL" are also allowable values and may be helpful for new ATTAINS users or
#' those performing assessments for multiple states and tribes. If "All" is
#' selected, this will return all prior ATTAINS information from all ATTAINS
#' organizations in prior ATTAINS assessment cycles as individual rows for each
#' organization. If "NULL" is selected all unique prior ATTAINS information from
#' any ATTAINS organizations are returned but are not labeled and can be manually
#' edited. Enter `rExpertQuery::EQ_DomainValues("org_id", api_key = .setEQKey())`
#' into the console to get a list of valid organization identifiers. A list of
#' organization identifiers can also be found by downloading the ATTAINS Domains
#' Excel file:
#' https://www.epa.gov/system/files/other-files/2025-02/domains_2025-02-25.xlsx.
#' Organization identifiers are listed in the "code" column of the "OrgName" tab.
#'
#' @param paramRef A data frame which contains a completed crosswalk between
#' TADA_ComparableDataIdentifier(s) and ATTAINS.ParameterName(s).
#' This data frame must contain at least these three column names:
#' TADA.ComparableDataIdentifier, ATTAINS.ParameterName and
#' ATTAINS.OrganizationIdentifier.
#'
#' @param usesRef An optional data frame containing a crosswalk between
#' ATTAINS use names and CST use names. If supplied, this table is used to map
#' ATTAINS.UseName to CST.UseName.
#'
#' @param paramUseRef A data frame which contains a completed crosswalk of
#' ATTAINS.ParameterName(s) that will be analyzed for each ATTAINS.UseName.
#' Users will need to ensure this crosswalk contains the appropriate column
#' names in order to  run the function. Users who have previously completed
#' this crosswalk table can re-use it and review this output for accuracy.
#'
#' @param auto_assign A boolean value. If TRUE, this will assign all unique
#' ATTAINS.UseName to an ATTAINS.ParameterName if that parameter has not been
#' included in prior ATTAINS assessment cycles for that ATTAINS.OrganizationIdentifier.
#' If FALSE, the value for ATTAINS.UseName will be left blank for that ATTAINS.ParameterName
#' and you will need to manually assign the use names as needed.
#'
#' @param excel A Boolean value that returns an excel spreadsheet if
#' excel = TRUE. This spreadsheet is created in the user's downloads folder path.
#' If you have any trouble locating the file, please type the following into
#' your R console to locate it: file.path(Sys.getenv("USERPROFILE"), "Downloads").
#' The file will be named "ParamUseMLCrosswalks.xlsx". The excel spreadsheet will highlight
#' the cells in which users should input information.
#'
#' @param overwrite A Boolean value. If overwrite = TRUE, the excel file will be
#' replaced (overwritten) by the new file you create if you re-run this function.
#' Users should only specify overwrite = TRUE once they are ready to re-run this
#' function if they have already ran it once.
#'
#' @param path Character. Optional custom directory path to save files.
#' If NULL, the default Downloads folder will be used.
#' 
#' @param excel_param_dropdown Character. Only use when excel = TRUE.
#' Controls the `ATTAINS.ParameterName` dropdown behavior for non-blank exports.
#' Values are `"org"` and `"national"`.
#'
#' @return A dataframe which contains the columns: TADA.ComparableDataIdentifier,
#' ATTAINS.OrganizationIdentifier, ATTAINS.ParameterName,
#' and Flag.ATTAINSUseName. Users will need to review the crosswalk between
#' ATTAINS.ParameterName, ATTAINS.UseName and TADA.ComparableDataIdentifier.
#'
#' @seealso [TADA_CrosswalkWQPATTAINSParam()]
#'
#' @export
#'
#' @examples
#' # First, harmonize synonyms then generate and fill out a parameter crosswalk
#' Data_UT_harmonized <- TADA_HarmonizeSynonyms(Data_Nutrients_UT) |>
#'  TADA_ConvertResultUnits()
#'
#' paramRef_UT <- TADA_CrosswalkCSTWQPATTAINSParam(
#'  Data_UT_harmonized,
#'  auto_assign = "All",
#'  org_id = "UTAHDWQ",
#'  excel = FALSE)
#'
#' modified.paramRef_UT <- dplyr::mutate(
#'   paramRef_UT, ATTAINS.ParameterName = dplyr::case_when(
#'     grepl("AMMONIA", TADA.ComparableDataIdentifier) ~ "AMMONIA, TOTAL",
#'     grepl("NITROGEN", TADA.ComparableDataIdentifier) ~ "NITROGEN",
#'     grepl(
#'       "NITRATE", TADA.ComparableDataIdentifier) ~
#'       "NITRATE/NITRITE (NITRITE + NITRATE AS N)"
#'     )
#'    ) |>
#'    dplyr::distinct()
#'
#' paramRef_UT2 <- TADA_CrosswalkCSTWQPATTAINSParam(
#'   Data_UT_harmonized,
#'   auto_assign = "None",
#'   paramRef = modified.paramRef_UT,
#'   org_id = "UTAHDWQ",
#'   excel = FALSE
#' )
#'
#' # Recommended step: Modify the ATTAINS.UseName to CST.UseName crosswalk.
#'
#' # Generate the default TADA uses crosswalk table
#' usesRef_UT <- TADA_CrosswalkCSTATTAINSUses(org_id = "UTAHDWQ", paramRef = paramRef_UT2)
#'
#' # Users can modify this crosswalk to define which uses are truly an alias
#' # to match the CST uses to those ATTAINS uses they've defined
#' modified.useRef_UT <- dplyr::filter(
#'   usesRef_UT,
#'     USE_CLASS_NAME_LOCATION_ETC == "AQUATIC WILDLIFE; CLASSES 3A, 3B, 3C, 3D" &
#'       (ATTAINS.UseName == "AQUATIC WILDLIFE (COLD WATER)" |
#'       ATTAINS.UseName == "AQUATIC WILDLIFE (WARM WATER)") |
#'     (USE_CLASS_NAME_LOCATION_ETC == "DOMESTIC SOURCE, CLASS 1C" &
#'       ATTAINS.UseName == "DOMESTIC SOURCE")) |>
#'       dplyr::distinct()
#'
#' # Next, enter the crosswalk generated above as the paramRef function input
#' # for TADA_CrosswalkCSTATTAINSUses():
#' paramUsesRef_UT <- TADA_CreateParamUseRef(
#'   org_id = "UTAHDWQ",
#'   Data_UT_harmonized,
#'   usesRef = modified.useRef_UT,
#'   paramRef = paramRef_UT2,
#'   excel = FALSE
#' )
#'
#' # Now, let's use auto_assign = TRUE
#' paramUsesRef_UT2 <- TADA_CreateParamUseRef(
#'   org_id = "UTAHDWQ",
#'   .data = Data_UT_harmonized,
#'   usesRef = modified.useRef_UT,
#'   auto_assign = TRUE,
#'   paramRef = paramRef_UT2,
#'   excel = FALSE
#' )
#'
#' # what if you do not define the usesRef crosswalk?
#' # TADA will use the default internal TADA uses crosswalk to showcase any
#' # uses that may be synonymous between ATTAINS and CST
#' paramUsesRef_UT3 <- TADA_CreateParamUseRef(
#'   org_id = "UTAHDWQ",
#'   Data_UT_harmonized,
#'   usesRef = NULL,
#'   auto_assign = FALSE,
#'   paramRef = paramRef_UT2,
#'   excel = FALSE
#' )
#'
TADA_CreateParamUseRef <- function(
  .data,
  org_id = NULL,
  paramRef = NULL,
  paramUseRef = NULL,
  usesRef = NULL,
  auto_assign = FALSE,
  excel = FALSE,
  overwrite = FALSE,
  path = NULL,
  excel_param_dropdown = "org"
) {
  empty_crosswalk <- data.frame(
    TADA.ComparableDataIdentifier = character(0),
    ATTAINS.OrganizationIdentifier = character(0),
    ATTAINS.ParameterName = character(0),
    ATTAINS.UseName = character(0),
    CST.PollutantName = character(0),
    CST.UseName = character(0),
    IncludeOrExclude = character(0),
    Flag.ATTAINSUseName = character(0),
    Flag.UseInput = character(0)
  )

  # Basic validation
  if (excel == FALSE && overwrite == TRUE) {
    stop(
      "Argument input excel = FALSE and overwrite = TRUE is an invalid combination."
    )
  }

  if (!excel_param_dropdown %in% c("org", "national")) {
    stop(
      "TADA_CreateParamUseRef: 'excel_param_dropdown' must be either 'org' or 'national'."
    )
  }

  # if an excel file is created, check first to see if path works
  downloads_path <- .TADA_get_downloads_path(
    "ParamUsesCrosswalks.xlsx",
    path = path
  )
  # Return an empty dataframe or blank Excel template when all main inputs are missing
  if (
    missing(.data) &&
      missing(org_id) &&
      missing(paramRef) &&
      missing(paramUseRef) &&
      missing(usesRef)
  ) {
    message(
      "All arguments are blank. Returning an empty dataframe; if excel = TRUE, a blank Excel template will be generated."
    )

    if (isTRUE(excel)) {
      blank_crosswalk <- empty_crosswalk

      .TADA_ExcelParamUsesCrosswalk(
        UsesCrosswalk = blank_crosswalk,
        org_id = org_id,
        overwrite = overwrite,
        filename = "ParamUsesCrosswalk.xlsx",
        path = path,
        excel_param_dropdown = "national",
        excel_blank = TRUE
      )
    }

    return(empty_crosswalk)
  }

  if (is.null(paramRef)) {
    stop("TADA_CreateParamUseRef: 'paramRef' is required.")
  }

  if (!is.data.frame(paramRef)) {
    stop(
      "TADA_CreateParamUseRef: 'paramRef' must be a data frame with at least TADA.ComparableDataIdentifier and ATTAINS.ParameterName."
    )
  }

  if (!is.null(usesRef) && !("CST.PollutantName" %in% names(paramRef))) {
    stop(
      "TADA_CreateParamUseRef: when 'usesRef' is supplied, 'paramRef' must include ",
      "'CST.PollutantName'."
    )
  }

  if (sum(!is.na(paramRef$ATTAINS.ParameterName)) == 0) {
    warning(
      "TADA_CreateParamUseRef: No values were found in ATTAINS.ParameterName. ",
      "Please ensure that you have inputted all field values of interest in the ",
      "ATTAINS.ParameterName column generated from TADA_CrosswalkWQPATTAINSParam()."
    )
  }

  if (sum(is.na(paramRef$ATTAINS.ParameterName)) > 1) {
    message(
      "TADA_CreateParamUseRef: \n",
      "  NAs were found in ATTAINS.ParameterName. \n",
      "  Please ensure that you have inputted all field values of interest in \n",
      "  the ATTAINS.ParameterName column generated from TADA_CrosswalkWQPATTAINSParam()."
    )
  }

  if (!is.null(paramUseRef)) {
    if (!is.data.frame(paramUseRef)) {
      stop("TADA_CreateParamUseRef: 'paramUseRef' must be a data frame.")
    }
    required <- c(
      "ATTAINS.OrganizationIdentifier",
      "ATTAINS.ParameterName",
      "ATTAINS.UseName"
    )
    miss <- setdiff(required, names(paramUseRef))
    if (length(miss)) {
      stop(
        "TADA_CreateParamUseRef: 'paramUseRef' is missing required column(s): ",
        paste(miss, collapse = ", "),
        ". Required: ",
        paste(required, collapse = ", "),
        ". IncludeOrExclude is optional (defaults to 'Include'). ",
        "TADA.ComparableDataIdentifier is optional (will be joined from .data if needed)."
      )
    }
  }

  .data <- as.data.frame(.data)

  if (is.null(org_id)) {
    org_id <- ""
    message(
      "Proceeding function with 'org_id = NULL'. If this was not intentional, please supply a valid 'org_id'."
    )
  }

  if (tolower("all") %in% tolower(org_id)) {
    message(
      "org_id == 'All' was selected. Retrieving all values found from any org_id domain."
    )
    org_id <- TADA_GetATTAINSOrgIDsRef()$code
  }

  if (
    sum(
      !org_id[!org_id %in% c("EPA304a", "")] %in%
        TADA_GetATTAINSOrgIDsRef()[, "code"]
    ) >
      0
  ) {
    warning(
      "TADA_CreateParamUseRef: One or more organization identifiers entered by user is not found in ATTAINS."
    )
  }

  if (!("TADA.ComparableDataIdentifier" %in% names(paramRef))) {
    paramRef <- paramRef |>
      dplyr::left_join(
        .data |>
          dplyr::select(TADA.ComparableDataIdentifier, TADA.CharacteristicName),
        by = "TADA.CharacteristicName"
      ) |>
      dplyr::select(
        TADA.CharacteristicName,
        TADA.ComparableDataIdentifier,
        ATTAINS.OrganizationIdentifier,
        ATTAINS.ParameterName,
        Flag.ATTAINSParameterName
      )
  }

  # Only do CST-use processing if CST.PollutantName exists
  has_cst <- "CST.PollutantName" %in% names(paramRef)

  if (has_cst) {
    if (is.null(usesRef)) {
      usesRef <- TADA_CrosswalkCSTATTAINSUses(
        org_id = org_id,
        paramRef = paramRef
      )
      warning(
        "You did not supply a usesRef, returning a list of all prior ATTAINS.UseName and CST.UseName that have been identified as a potential alias"
      )
    }

    TADAUsesAliasRef <- usesRef

    ATTAINSOrgToCSTEntityRef <- utils::read.csv(
      system.file(
        "extdata",
        "ATTAINSOrgToCSTEntityRef.csv",
        package = "EPATADA"
      ),
      stringsAsFactors = FALSE
    )

    CSTPollutantUseOrgRef <- TADA_CST_GetCriteria() |>
      dplyr::mutate(dplyr::across(
        c(
          POLLUTANT_NAME,
          ENTITY_NAME,
          ENTITY_ABBR,
          CRITERIATYPEAQUAHUMHLTH,
          CRITERIATYPEFRESHSALTWATER,
          CRITERIATYPE_ACUTECHRONIC,
          CRITERIATYPE_WATERORG,
          USE_CLASS_NAME_LOCATION_ETC
        ),
        toupper
      )) |>
      dplyr::left_join(
        ATTAINSOrgToCSTEntityRef,
        by = dplyr::join_by(ENTITY_ABBR)
      ) |>
      dplyr::left_join(
        TADAUsesAliasRef,
        by = dplyr::join_by(
          USE_CLASS_NAME_LOCATION_ETC,
          ATTAINS.OrganizationIdentifier
        ),
        relationship = "many-to-many"
      ) |>
      dplyr::filter(
        ATTAINS.OrganizationIdentifier %in% org_id,
        POLLUTANT_NAME %in% paramRef$CST.PollutantName
      )
  }

  # Retrieve all prior ATTAINS param and uses by organization from prior ATTAINS assessment cycle
  load(system.file("extdata", "ATTAINSParamUseOrgRef.rda", package = "EPATADA"))

  # filter by param and org
  ATTAINSParamUseOrgRef <- ATTAINSParamUseOrgRef |>
    dplyr::select(
      ATTAINS.OrganizationIdentifier,
      ATTAINS.ParameterName,
      ATTAINS.UseName
    ) |>
    dplyr::mutate(ATTAINS.UseName = toupper(ATTAINS.UseName)) |>
    dplyr::filter(
      ATTAINS.ParameterName %in% paramRef$ATTAINS.ParameterName,
      ATTAINS.OrganizationIdentifier %in% org_id
    )

  # also filter for only relevant uses defined in user's usesRef
  if (has_cst) {
    ATTAINSParamUseOrgRef <- dplyr::filter(
      ATTAINSParamUseOrgRef,
      ATTAINS.UseName %in% usesRef$ATTAINS.UseName
    )
  }

  # joins with CST.PollutantName if a user has supplied the CST crosswalk as well
  join_cols <- intersect(
    names(paramRef),
    c(
      "TADA.ComparableDataIdentifier",
      "ATTAINS.OrganizationIdentifier",
      "ATTAINS.ParameterName",
      "ATTAINS.UseName",
      "CST.PollutantName"
    )
  )

  # pulls in prior ATTAINS uses associated with all unique ATTAINS parameter for an org in prior assessment cycle
  UsesCrosswalk <- paramRef |>
    dplyr::left_join(
      ATTAINSParamUseOrgRef,
      by = c("ATTAINS.ParameterName", "ATTAINS.OrganizationIdentifier"),
      relationship = "many-to-many"
    ) |>
    dplyr::select(dplyr::all_of(join_cols), ATTAINS.UseName) |>
    dplyr::filter(ATTAINS.ParameterName != "Not Applicable for Analysis.") |>
    dplyr::distinct() |>
    dplyr::mutate(Flag.UseInput = "Default")

  # first, joins CST alias if CST.PollutantName was included. Next check if a user supplied table was supplied.
  if (has_cst) {
    # Standardize text values to uppercase so joins and comparisons are case-insensitive
    # and consistent across ATTAINS/CST data sources.
    UsesCrosswalk <- UsesCrosswalk |>
      dplyr::mutate(
        CST.PollutantName = toupper(CST.PollutantName),
        ATTAINS.OrganizationIdentifier = toupper(
          ATTAINS.OrganizationIdentifier
        ),
        ATTAINS.UseName = toupper(ATTAINS.UseName)
      )

    # Keep rows where no CST pollutant was supplied.
    # These rows cannot be matched to CST alias/reference data, so we preserve them
    # and create placeholder CST columns for downstream binding/selection consistency.
    UsesCrosswalk_na_CST_pollutant <- UsesCrosswalk |>
      dplyr::filter(is.na(CST.PollutantName)) |>
      dplyr::mutate(
        POLLUTANT_NAME = NA_character_,
        USE_CLASS_NAME_LOCATION_ETC = NA_character_
      )

    # For rows that do have a CST pollutant, but no ATTAINS use name,
    # join to the CST-to-ATTAINS reference using pollutant + organization only.
    # This allows CST use-name candidates to be found even when ATTAINS.UseName is missing.
    UsesCrosswalk_na_ATTAINS_Use <- UsesCrosswalk |>
      dplyr::filter(!is.na(CST.PollutantName)) |>
      dplyr::select(-ATTAINS.UseName) |>
      dplyr::left_join(
        CSTPollutantUseOrgRef,
        by = c(
          "CST.PollutantName" = "POLLUTANT_NAME",
          "ATTAINS.OrganizationIdentifier"
        )
      )

    # For rows that have both a CST pollutant and an ATTAINS use name,
    # join on pollutant + organization + ATTAINS use name so the closest alias match
    # can be identified directly.
    UsesCrosswalk_w_ATTAINS_use <- UsesCrosswalk |>
      dplyr::filter(!is.na(CST.PollutantName), !is.na(ATTAINS.UseName)) |>
      dplyr::left_join(
        CSTPollutantUseOrgRef,
        by = c(
          "CST.PollutantName" = "POLLUTANT_NAME",
          "ATTAINS.OrganizationIdentifier",
          "ATTAINS.UseName"
        )
      )

    # Recombine the rows from the three pathways:
    # 1) no CST pollutant
    # 2) CST pollutant present, no ATTAINS use name
    # 3) CST pollutant present, ATTAINS use name present
    # Then keep the output columns needed for the crosswalk.
    UsesCrosswalk <- dplyr::bind_rows(
      UsesCrosswalk_na_ATTAINS_Use,
      UsesCrosswalk_w_ATTAINS_use,
      UsesCrosswalk_na_CST_pollutant
    ) |>
      dplyr::select(
        TADA.ComparableDataIdentifier,
        ATTAINS.OrganizationIdentifier,
        ATTAINS.ParameterName,
        CST.PollutantName,
        ATTAINS.UseName,
        CST.UseName = USE_CLASS_NAME_LOCATION_ETC,
        Flag.UseInput
      ) |>
      # Group by the key fields so we can apply row-level filtering logic that depends
      # on the number of records per TADA/org/pollutant/CST use combination.
      dplyr::group_by(
        TADA.ComparableDataIdentifier,
        ATTAINS.OrganizationIdentifier,
        CST.PollutantName,
        CST.UseName
      ) |>
      dplyr::filter(
        # Keep rows with no ATTAINS.UseName, or rows whose use name is recognized in the
        # prior ATTAINS org/use reference.
        is.na(ATTAINS.UseName) |
          ATTAINS.UseName %in% unique(ATTAINSParamUseOrgRef$ATTAINS.UseName),

        # If a row has no ATTAINS.UseName, allow only one record for the grouped combo.
        # If ATTAINS.UseName exists, keep the row regardless.
        dplyr::n() == 1 | !is.na(ATTAINS.UseName),

        # Exclude rows for the placeholder parameter name used to indicate
        # that the parameter should not be analyzed.
        toupper(ATTAINS.ParameterName) != "NOT APPLICABLE FOR ANALYSIS"
      ) |>
      dplyr::ungroup() |>
      # After all filtering, normalize ATTAINS.UseName again by keeping only use names
      # that are known aliases in the CST/ATTAINS alias reference.
      # Any non-matching use names are turned into NA.
      dplyr::mutate(
        ATTAINS.UseName = dplyr::if_else(
          ATTAINS.UseName %in% TADAUsesAliasRef$ATTAINS.UseName,
          ATTAINS.UseName,
          NA_character_
        )
      ) |>
      # Remove duplicate rows that may have been created by the joins.
      dplyr::distinct()
  }

  # for any ATTAINS.UseName that could not be populated for an ATTAINS.ParameterName, decide if assign all unique ATTAINS.UseName to that parameter.
  if (isTRUE(auto_assign)) {
    all_uses <- UsesCrosswalk |>
      dplyr::filter(!is.na(ATTAINS.UseName)) |>
      dplyr::distinct(ATTAINS.OrganizationIdentifier, ATTAINS.UseName)

    param_list <- paramRef |>
      dplyr::filter(!is.na(ATTAINS.ParameterName)) |>
      dplyr::distinct(ATTAINS.ParameterName)

    existing_param_use <- UsesCrosswalk |>
      dplyr::filter(!is.na(ATTAINS.ParameterName), !is.na(ATTAINS.UseName)) |>
      dplyr::distinct(
        ATTAINS.OrganizationIdentifier,
        ATTAINS.ParameterName,
        ATTAINS.UseName
      )

    temp <- UsesCrosswalk |>
      dplyr::filter(is.na(ATTAINS.UseName)) |>
      dplyr::select(
        TADA.ComparableDataIdentifier,
        ATTAINS.OrganizationIdentifier,
        ATTAINS.ParameterName,
        CST.PollutantName,
        CST.UseName,
        Flag.UseInput
      ) |>
      dplyr::semi_join(param_list, by = "ATTAINS.ParameterName") |>
      dplyr::left_join(
        all_uses,
        by = "ATTAINS.OrganizationIdentifier",
        relationship = "many-to-many"
      ) |>
      dplyr::anti_join(
        existing_param_use,
        by = c(
          "ATTAINS.OrganizationIdentifier",
          "ATTAINS.ParameterName",
          "ATTAINS.UseName"
        )
      ) |>
      dplyr::mutate(
        IncludeOrExclude = "Include",
        Flag.UseInput = "auto_assign = TRUE"
      ) |>
      dplyr::select(
        TADA.ComparableDataIdentifier,
        ATTAINS.OrganizationIdentifier,
        ATTAINS.ParameterName,
        ATTAINS.UseName,
        CST.PollutantName,
        CST.UseName,
        IncludeOrExclude,
        Flag.UseInput
      )

    UsesCrosswalk <- UsesCrosswalk |>
      dplyr::filter(!is.na(ATTAINS.UseName)) |>
      dplyr::bind_rows(temp) |>
      dplyr::distinct()
  }

  # user supplied paramUsesRef - prioritize this list.
  if (!is.null(paramUseRef)) {
    UsesCrosswalk_User_supplied <- paramUseRef |>
      dplyr::mutate(Flag.UseInput = "User Supplied") |>
      TADA_CorrectColType()

    UsesCrosswalk <- UsesCrosswalk |>
      dplyr::select(dplyr::any_of(c(
        "TADA.ComparableDataIdentifier",
        "ATTAINS.OrganizationIdentifier",
        "ATTAINS.ParameterName",
        "ATTAINS.UseName",
        "CST.PollutantName",
        "CST.UseName",
        "Flag.UseInput"
      ))) |>
      dplyr::mutate(IncludeOrExclude = "Include")

    UsesCrosswalk <- dplyr::bind_rows(
      UsesCrosswalk_User_supplied,
      UsesCrosswalk
    ) |>
      dplyr::mutate(
        IncludeOrExclude = tidyr::replace_na(IncludeOrExclude, "Include")
      ) |>
      dplyr::distinct()
  } else {
    UsesCrosswalk <- UsesCrosswalk |>
      dplyr::select(dplyr::any_of(c(
        "TADA.ComparableDataIdentifier",
        "ATTAINS.OrganizationIdentifier",
        "ATTAINS.ParameterName",
        "ATTAINS.UseName",
        "CST.PollutantName",
        "CST.UseName",
        "Flag.UseInput"
      ))) |>
      dplyr::mutate(IncludeOrExclude = "Include")
  }

  # create Flag.ATTAINSUseName
  UsesCrosswalk <- UsesCrosswalk |>
    dplyr::mutate(
      Flag.ATTAINSUseName = dplyr::case_when(
        IncludeOrExclude ==
          "Exclude" ~ "Use name does not apply for this ATTAINS.ParameterName. Excluding this use name from analysis.",

        is.na(ATTAINS.UseName) |
          ATTAINS.UseName ==
            "" ~ "No use name is provided. Consider choosing an appropriate ATTAINS.UseName.",

        !paste(ATTAINS.OrganizationIdentifier, ATTAINS.UseName) %in%
          paste(
            ATTAINSParamUseOrgRef$ATTAINS.OrganizationIdentifier,
            ATTAINSParamUseOrgRef$ATTAINS.UseName
          ) ~ "Use name has not been assessed in prior cycles.",

        !paste(
          ATTAINS.OrganizationIdentifier,
          ATTAINS.ParameterName,
          ATTAINS.UseName
        ) %in%
          paste(
            ATTAINSParamUseOrgRef$ATTAINS.OrganizationIdentifier,
            ATTAINSParamUseOrgRef$ATTAINS.ParameterName,
            ATTAINSParamUseOrgRef$ATTAINS.UseName
          ) ~ "Use name has been assessed in prior cycles by this organization, but not for this parameter name.",

        TRUE ~ "Use name has been assessed in prior cycles by this organization."
      )
    )

  if (isTRUE(excel)) {
    .TADA_ExcelParamUsesCrosswalk(
      UsesCrosswalk = UsesCrosswalk,
      org_id = org_id,
      overwrite = overwrite,
      filename = "ParamUsesCrosswalk.xlsx",
      path = path,
      excel_param_dropdown = excel_param_dropdown
    )
  }

  UsesCrosswalk
}


#' Create an Excel template or export workbook for parameter-use crosswalks
#'
#' Creates an Excel workbook containing a `ParamUsesCrosswalk` sheet and an
#' `Index` sheet with allowable values and data-validation lists for ATTAINS and
#' CST fields.
#'
#' @param UsesCrosswalk A data.frame containing the parameter-use crosswalk to write
#'   to the workbook. Expected columns may include
#'   `ATTAINS.OrganizationIdentifier`, `TADA.ComparableDataIdentifier`,
#'   `ATTAINS.ParameterName`, `ATTAINS.UseName`, `CST.PollutantName`,
#'   `CST.UseName`, `Flag.ATTAINSParameterName`, and `Flag.ParameterInput`.
#' @param org_id Character vector of organization identifier(s) used to filter
#'   organization-specific allowable values. Ignored when `excel_blank = TRUE`.
#' @param overwrite Logical. If `FALSE` and the output file exists, a timestamped
#'   filename is created instead. If `TRUE`, the file is overwritten.
#' @param filename Character. Output workbook filename.
#' @param path Character or `NULL`. Optional output directory. If `NULL`, the
#'   file is written to the default downloads path.
#' @param excel_param_dropdown Character. Controls the `ATTAINS.ParameterName`
#'   dropdown behavior for non-blank exports. Typical values are `"org"` and
#'   `"national"`.
#' @param excel_blank Logical. If `TRUE`, creates a blank template with national
#'   domain lists rather than organization-specific values.
#'
#' @return Invisibly returns the saved file path.
#'
#' @details
#' The workbook contains:
#' \itemize{
#'   \item a `ParamUsesCrosswalk` worksheet with the supplied crosswalk table;
#'   \item an `Index` worksheet containing allowable values for dropdown lists;
#'   \item data validation on supported columns;
#'   \item conditional formatting to highlight blank and non-blank cells.
#' }
#'
#' When `excel_blank = TRUE`, the function uses full national domain lists for
#' dropdowns. When `excel_blank = FALSE`, allowable values are restricted to the
#' supplied `org_id`(s).
#'
#' @import openxlsx
#' @importFrom dplyr distinct filter mutate left_join select
#' @importFrom utils read.csv
#' @export
.TADA_ExcelParamUsesCrosswalk <- function(
  UsesCrosswalk,
  org_id,
  overwrite = FALSE,
  filename = "ParamUsesCrosswalk.xlsx",
  path = NULL,
  excel_param_dropdown = "org",
  excel_blank = FALSE
) {
  downloads_path <- .TADA_get_downloads_path(filename, path = path)
  wb <- openxlsx::createWorkbook()

  openxlsx::addWorksheet(wb, "ParamUsesCrosswalk")

  header_st <- openxlsx::createStyle(textDecoration = "Bold")
  pal <- TADA_ColorPalette()

  # Load reference data
  load(system.file("extdata", "ATTAINSParamUseOrgRef.rda", package = "EPATADA"))

  if (!excel_blank) {
    ATTAINSOrgToCSTEntityRef <- utils::read.csv(
      system.file(
        "extdata",
        "ATTAINSOrgToCSTEntityRef.csv",
        package = "EPATADA"
      ),
      stringsAsFactors = FALSE
    )
  }

  # Build allowable value tables
  if (excel_blank) {
    # Full national domain lists for blank template
    ATTAINS_param_use <- ATTAINSParamUseOrgRef |>
      dplyr::distinct(ATTAINS.ParameterName, ATTAINS.UseName)

    cst_ref <- TADA_CST_GetCriteria() |>
      dplyr::mutate(
        POLLUTANT_NAME = toupper(POLLUTANT_NAME),
        USE_CLASS_NAME_LOCATION_ETC = toupper(USE_CLASS_NAME_LOCATION_ETC)
      ) |>
      dplyr::distinct(POLLUTANT_NAME, USE_CLASS_NAME_LOCATION_ETC)
  } else {
    # Organization-specific mode
    ATTAINS_param_use <- ATTAINSParamUseOrgRef |>
      dplyr::filter(ATTAINS.OrganizationIdentifier %in% org_id) |>
      dplyr::distinct(
        ATTAINS.OrganizationIdentifier,
        ATTAINS.ParameterName,
        ATTAINS.UseName
      )

    cst_ref <- TADA_CST_GetCriteria() |>
      dplyr::mutate(
        POLLUTANT_NAME = toupper(POLLUTANT_NAME),
        USE_CLASS_NAME_LOCATION_ETC = toupper(USE_CLASS_NAME_LOCATION_ETC)
      ) |>
      dplyr::distinct(
        POLLUTANT_NAME,
        USE_CLASS_NAME_LOCATION_ETC,
        ENTITY_ABBR
      ) |>
      dplyr::left_join(ATTAINSOrgToCSTEntityRef, by = "ENTITY_ABBR") |>
      dplyr::filter(ATTAINS.OrganizationIdentifier %in% org_id)
  }

  # Write main sheet with all columns, even if 0 rows
  openxlsx::writeData(
    wb,
    sheet = "ParamUsesCrosswalk",
    x = UsesCrosswalk,
    startCol = 1,
    startRow = 1,
    headerStyle = header_st
  )

  # Column positions
  param_col <- which(names(UsesCrosswalk) == "ATTAINS.ParameterName")
  use_col <- which(names(UsesCrosswalk) == "ATTAINS.UseName")
  cst_pollutant_col <- which(names(UsesCrosswalk) == "CST.PollutantName")
  cst_use_col <- which(names(UsesCrosswalk) == "CST.UseName")

  # Hover notes on headers
  if (length(param_col) == 1) {
    openxlsx::writeComment(
      wb,
      sheet = "ParamUsesCrosswalk",
      col = param_col,
      row = 1,
      comment = openxlsx::createComment(
        comment = if (excel_blank) {
          paste0(
            "ATTAINS.ParameterName drop-down includes the full national ATTAINS domain list. "
          )
        } else if (identical(excel_param_dropdown, "org")) {
          paste0(
            "ATTAINS.ParameterName drop-down values are filtered to parameters previously used by organization(s): ",
            if (is.null(org_id)) "NULL" else paste(org_id, collapse = ", "),
            '. To review the full national ATTAINS domain list, rerun with the input excel_param_dropdown = "org"'
          )
        } else {
          "ATTAINS.ParameterName drop-down values use the full national ATTAINS domain list."
        },
        author = "EPATADA"
      )
    )
  }

  if (length(use_col) == 1) {
    openxlsx::writeComment(
      wb,
      sheet = "ParamUsesCrosswalk",
      col = use_col,
      row = 1,
      comment = openxlsx::createComment(
        comment = if (excel_blank) {
          "ATTAINS.UseName uses the full national ATTAINS prior-use reference."
        } else {
          "ATTAINS.UseName values are organization-specific prior ATTAINS use values."
        },
        author = "EPATADA"
      )
    )
  }

  if (length(cst_pollutant_col) == 1) {
    openxlsx::writeComment(
      wb,
      sheet = "ParamUsesCrosswalk",
      col = cst_pollutant_col,
      row = 1,
      comment = openxlsx::createComment(
        comment = if (excel_blank) {
          "CST.PollutantName uses the full national CST domain list."
        } else {
          "CST.PollutantName values are limited to pollutants relevant to the selected organization."
        },
        author = "EPATADA"
      )
    )
  }

  if (length(cst_use_col) == 1) {
    openxlsx::writeComment(
      wb,
      sheet = "ParamUsesCrosswalk",
      col = cst_use_col,
      row = 1,
      comment = openxlsx::createComment(
        comment = if (excel_blank) {
          "CST.UseName uses the full national CST domain list."
        } else {
          "CST.UseName values are limited to organization-specific CST use categories."
        },
        author = "EPATADA"
      )
    )
  }

  # Auto-fit main sheet
  openxlsx::setColWidths(
    wb,
    "ParamUsesCrosswalk",
    cols = 1:ncol(UsesCrosswalk),
    widths = "auto"
  )

  # Add an Index sheet
  if (!"Index" %in% openxlsx::sheets(wb)) {
    openxlsx::addWorksheet(wb, "Index")
  }

  # Write allowable values to Index
  if (excel_blank) {
    openxlsx::writeData(
      wb,
      "Index",
      x = data.frame(
        ATTAINS.ParameterName = unique(ATTAINS_param_use$ATTAINS.ParameterName)
      ),
      startCol = 1,
      startRow = 1
    )

    openxlsx::writeData(
      wb,
      "Index",
      x = data.frame(
        ATTAINS.UseName = unique(ATTAINS_param_use$ATTAINS.UseName)
      ),
      startCol = 2,
      startRow = 1
    )
  } else {
    openxlsx::writeData(
      wb,
      "Index",
      x = data.frame(
        ATTAINS.OrganizationIdentifier = ATTAINS_param_use$ATTAINS.OrganizationIdentifier,
        ATTAINS.ParameterName = ATTAINS_param_use$ATTAINS.ParameterName,
        ATTAINS.UseName = ATTAINS_param_use$ATTAINS.UseName
      ),
      startCol = 1,
      startRow = 1
    )
  }

  openxlsx::writeData(
    wb,
    "Index",
    x = data.frame(CST.PollutantName = unique(cst_ref$POLLUTANT_NAME)),
    startCol = 5,
    startRow = 1
  )

  openxlsx::writeData(
    wb,
    "Index",
    x = data.frame(CST.UseName = unique(cst_ref$USE_CLASS_NAME_LOCATION_ETC)),
    startCol = 6,
    startRow = 1
  )

  # Apply validations to a template-friendly range
  dv_rows <- 2:1000

  # ATTAINS.ParameterName validation
  if (length(param_col) == 1) {
    suppressWarnings(openxlsx::dataValidation(
      wb,
      "ParamUsesCrosswalk",
      cols = param_col,
      rows = dv_rows,
      type = "list",
      value = if (excel_blank) {
        sprintf("'Index'!$A$2:$A$%d", nrow(ATTAINS_param_use) + 1)
      } else if (identical(excel_param_dropdown, "national")) {
        sprintf("'Index'!$B$2:$B$%d", nrow(ATTAINS_param_use) + 1)
      } else {
        sprintf("'Index'!$B$2:$B$%d", nrow(ATTAINS_param_use) + 1)
      },
      allowBlank = TRUE
    ))
  }

  # ATTAINS.UseName validation
  if (length(use_col) == 1) {
    suppressWarnings(openxlsx::dataValidation(
      wb,
      "ParamUsesCrosswalk",
      cols = use_col,
      rows = dv_rows,
      type = "list",
      value = if (excel_blank) {
        sprintf("'Index'!$B$2:$B$%d", nrow(ATTAINS_param_use) + 1)
      } else {
        sprintf("'Index'!$C$2:$C$%d", nrow(ATTAINS_param_use) + 1)
      },
      allowBlank = TRUE
    ))
  }

  # CST.PollutantName validation
  if (length(cst_pollutant_col) == 1) {
    suppressWarnings(openxlsx::dataValidation(
      wb,
      "ParamUsesCrosswalk",
      cols = cst_pollutant_col,
      rows = dv_rows,
      type = "list",
      value = sprintf(
        "'Index'!$E$2:$E$%d",
        length(unique(cst_ref$POLLUTANT_NAME)) + 1
      ),
      allowBlank = TRUE
    ))
  }

  # CST.UseName validation
  if (length(cst_use_col) == 1) {
    suppressWarnings(openxlsx::dataValidation(
      wb,
      "ParamUsesCrosswalk",
      cols = cst_use_col,
      rows = dv_rows,
      type = "list",
      value = sprintf(
        "'Index'!$F$2:$F$%d",
        length(unique(cst_ref$USE_CLASS_NAME_LOCATION_ETC)) + 1
      ),
      allowBlank = TRUE
    ))
  }

  # Color code columns
  if (all(c("CST.PollutantName", "CST.UseName") %in% names(UsesCrosswalk))) {
    cols_to_format <- c(param_col, use_col, cst_pollutant_col, cst_use_col)
  } else {
    cols_to_format <- c(param_col, use_col)
  }

  cols_to_format <- unique(cols_to_format[!is.na(cols_to_format)])

  for (cc in cols_to_format) {
    openxlsx::conditionalFormatting(
      wb,
      "ParamUsesCrosswalk",
      cols = cc,
      rows = dv_rows,
      type = "blanks",
      style = openxlsx::createStyle(bgFill = pal[13])
    )
    openxlsx::conditionalFormatting(
      wb,
      "ParamUsesCrosswalk",
      cols = cc,
      rows = dv_rows,
      type = "notBlanks",
      style = openxlsx::createStyle(bgFill = pal[8])
    )
  }

  # Save workbook
  save_path <- downloads_path
  if (!isTRUE(overwrite) && file.exists(downloads_path)) {
    save_path <- sprintf(
      "%s_%s.%s",
      tools::file_path_sans_ext(downloads_path),
      format(Sys.time(), "%Y%m%d_%H%M%S"),
      tools::file_ext(downloads_path)
    )
  }

  openxlsx::saveWorkbook(wb, save_path, overwrite = TRUE)
  message("File saved to: ", normalizePath(save_path))
  invisible(save_path)
}


#' ATTAINS Assessment Unit and Use Name Crosswalk
#'
#' This function pulls in all prior ATTAINS Use names associated with each
#' Assessment Unit (AU) from the prior ATTAINS cycle. This function requires an
#' ATTAINS.OrganizationIdentifier and a crosswalk of an organization's WQP
#' Monitoring Locations, ATTAINS Assessment Units, and ATTAINS Water Type as a
#' function input (AUMLRef). The output from the $ATTAINS_crosswalk list from
#' `TADA_CreateATTAINSAUMLCrosswalk(.data, return_sf = FALSE)` can
#' be used directly as the AUMLRef argument input in this function. Alternatively,
#' a user supplied crosswalk can be entered or `TADA_GetATTAINSAUMLCrosswalk()`
#' and/or `TADA_UpdateATTAINSAUMLCrosswalk()` functions can be leveraged
#' to generate the crosswalk.
#'
#' This function is mainly designed to assist with pulling
#' existing Uses that have been entered
#' into ATTAINS in the prior ATTAINS cycle (most recent assessment).
#'
#' For any NEW AUs and/or NEW uses, users must modify
#' the output of this function to manually add those uses and assessment units to
#' the crosswalk. Alternatively, we have developed a helper function,
#' [TADA_AssignUsesToWaterType()], to assist with assigning uses to NEW AUs. This
#' can be leveraged to assign uses for any new assessment units based on water type.
#' Users can either supply their own Water Type to Use crosswalk or utilize ATTAINS
#' webservices to pull in the Water Type to Use reference file. This Water to Use
#' reference file can be used to assign all unique Uses to a new/modified AU based
#' on which uses have been assigned to that water type in the past by the specified
#' ATTAINS organization. Any new or modified AU and use information that gets
#' submitted to ATTAINS in the current assessment cycle will not be available via
#' ATTAINS webservices until the assessment is approved and completed.
#'
#' @param .data A TADA dataframe after all desired data cleaning,
#' processing, harmonization, filtering, and censored data handling functions
#' have been applied.
#'
#' @param org_id The ATTAINS organization identifier must be supplied by the
#' user. "USEPA" may be included as an org_id which will populate the EPA 304(a)
#' recommended criteria for any TADA.CharacteristicName if one is found. "All" or
#' "NULL" are also allowable values and may be helpful for new ATTAINS users or
#' those performing assessments for multiple states and tribes. If "All" is
#' selected, this will return all prior ATTAINS information from all ATTAINS
#' organizations in prior ATTAINS assessment cycles as individual rows for each
#' organization. If "NULL" is selected all unique prior ATTAINS information from
#' any ATTAINS organizations are returned but are not labeled and can be manually
#' edited. Enter `rExpertQuery::EQ_DomainValues("org_id", api_key = .setEQKey())`
#' into the console to get a list of valid organization identifiers. A list of
#' organization identifiers can also be found by downloading the ATTAINS Domains
#' Excel file:
#' https://www.epa.gov/system/files/other-files/2025-02/domains_2025-02-25.xlsx.
#' Organization identifiers are listed in the "code" column of the "OrgName" tab.
#'
#' @param api_key Optional character string. An api key for Expert Query web
#' services. If not supplied, the default TADA api key will be used. For best
#' performance, it is recommended that users obtain and use their own api key.
#' Request an api key here: https://owapps.epa.gov/expertquery/api-documentation
#'
#' @param AU_UsesRef An optional data frame input. If provided, the ATTAINS.UseName
#' will be populated from the ATTAINS.UseName found in this data frame rather
#' than the ATTAINS assessment profile. This data frame must contain the following
#' column names which can be generated from the output of TADA_AssignUsesToAU:
#' ATTAINS.OrganizationIdentifier, ATTAINS.AssessmentUnitIdentifier, ATTAINS.UseName,
#' and ATTAINS.WaterType.
#'
#' @param AUMLRef An optional data frame input. If provided, this data frame
#' should contain a completed crosswalk of monitoring location sites associated
#' with an assessment unit. This data frame must contain the following
#' column names which can be generated from the output of TADA_CreateAUMLCrosswalk:
#' ATTAINS.OrganizationIdentifier, TADA.MonitoringLocationIdentifier,
#' ATTAINS.AssessmentUnitIdentifier, and ATTAINS.WaterType.
#'
#' @param waterUseRef An optional data frame input containing a user supplied list
#' of ATTAINS uses to ATTAINS water type. Users will need to ensure this crosswalk
#' contains the appropriate column names in order to run the function.
#'
#' @param excel A Boolean value that returns an excel spreadsheet if
#' excel = TRUE. This spreadsheet is created in the user's downloads folder path.
#' If you have any trouble locating the file, please type the following into
#' your R console to locate it: file.path(Sys.getenv("USERPROFILE"), "Downloads").
#' The file will be named "ParamUseMLCrosswalks.xlsx". The excel spreadsheet will highlight
#' the cells in which users should input information.
#'
#' @param overwrite A Boolean value. If overwrite = TRUE, the excel file will be
#' replaced (overwritten) by the new file you create if you re-run this function.
#' Users should only specify overwrite = TRUE once they are ready to re-run this
#' function if they have already ran it once.
#'
#' @seealso [TADA_DataRetrieval()] for the required format of .data
#' @seealso [TADA_CreateATTAINSAUMLCrosswalk()] to help generate the required AUMLRef
#' @seealso [TADA_GetATTAINSAUMLCrosswalk()] to help generate the required AUMLRef
#' @seealso [TADA_UpdateATTAINSAUMLCrosswalk()] to help generate the required AUMLRef
#' @seealso [TADA_AssignUsesToWaterType()] to help assign ATTAINS Uses to NEW ATTAINS Assessment Units based on ATTAINS Water Type
#'
#' @return A data frame with all the MonitoringLocationIdentifier Sites for each defined AU.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Pull a sample TADA data frame
#' TADA_AK_Example <- TADA_DataRetrieval(
#'   startDate = "2022-01-01", endDate = "2022-12-31",
#'   organization = "AKDECWQ", statecode = "AK",
#'   characteristicName = c("Enterococcus", "Escherichia", "Escherichia coli"),
#'   ask = FALSE
#' )
#'
#' # Alaska example to update data links with no user supplied crosswalk
#' AK_adddatalinks <- TADA_UpdateATTAINSAUMLCrosswalk(
#'   org_id = "AKDECWQ",
#'   crosswalk = NULL,
#'   attains_replace = FALSE,
#'   wqp_data_links = "replace"
#' )
#'
#' # Alaska example using a user supplied crosswalk to update entries in
#' # ATTAINS by appending user supplied information to ATTAINS crosswalk
#'
#' # example new AU identifiers
#' ATTAINS.AssessmentUnitIdentifier <- c(
#'   "NEW:AK_M_1021211_000", "NEW:AK_M_1021008_000",
#'   "NEW:AK_M_1021109_013", "NEW:AK_L_2040108_063",
#'   "NEW:AK_M_1021109_013"
#' )
#'
#' # example organization identifiers
#' ATTAINS.OrganizationIdentifier <-
#'   c("AKDECWQ", "AKDECWQ", "AKDECWQ", "AKDECWQ", "AKDECWQ")
#'
#' # example ML matched to new AUs, these are only examples
#' ATTAINS.MonitoringLocationIdentifier <- c(
#'   "AKDECWQ-Snag Point", "AKDECWQ-Kanakanak", "AKDECWQ-ANC02_HSLP",
#'   "AKDECWQ-Scandinavian", "AKDECWQ-ANC03_HSLP"
#' )
#'
#' ATTAINS.WaterType <- c(
#'   "BEACH", "BAY", "CREEK",
#'   "ESTUARY", "CREEK"
#' )
#'
#' # create example crosswalk data frame
#' ex.user.cw <- data.frame(
#'   ATTAINS.MonitoringLocationIdentifier,
#'   ATTAINS.OrganizationIdentifier,
#'   OrganizationIdentifier = ATTAINS.OrganizationIdentifier,
#'   ATTAINS.AssessmentUnitIdentifier,
#'   ATTAINS.MonitoringDataLinkText = NA, ATTAINS.WaterType
#' )
#'
#' AK_appenduserdata <- TADA_UpdateATTAINSAUMLCrosswalk(
#'   org_id = "AKDECWQ",
#'   crosswalk = ex.user.cw,
#'   attains_replace = FALSE,
#'   wqp_data_links = "replace"
#' )
#'
#' # New AUs that are not found in ATTAINS show blank ATTAINS.UseName
#' AK_CreateAU_UsesRef <- TADA_AssignUsesToAU(
#'   TADA_AK_Example,
#'   org_id = "AKDECWQ",
#'   AUMLRef = AK_appenduserdata,
#'   excel = FALSE
#' )
#'
#' # Let's use a wateruseRef now to fill in these values.
#' AK_CreateAU_UsesRef_auto_assign <- TADA_AssignUsesToAU(
#'   TADA_AK_Example,
#'   org_id = "AKDECWQ",
#'   AUMLRef = AK_appenduserdata,
#'   waterUseRef = TADA_AssignUsesToWaterType(TADA_AK_EXAMPLE, org_id = "AKDECWQ"),
#'   excel = FALSE
#' )
#'
#' # We can save and reuse a AU_UsesRef as desired.
#' AK_CreateAU_UsesRef2 <- TADA_AssignUsesToAU(
#'   TADA_AK_Example,
#'   org_id = "AKDECWQ",
#'   AU_UsesRef = AK_CreateAU_UsesRef_auto_assign,
#'   AUMLRef = AK_appenduserdata,
#'   excel = FALSE
#' )
#' }
#'
TADA_AssignUsesToAU <- function(
  .data,
  org_id = NULL,
  AUMLRef = NULL,
  AU_UsesRef = NULL,
  waterUseRef = NULL,
  excel = FALSE,
  overwrite = FALSE,
  api_key = NULL
) {
  # Resolve API key from options/env, else hard-coded default
  if (is.null(api_key) || !nzchar(api_key)) {
    api_key <- .setEQKey()
  }

  # ensure correct column types for any user supplied dfs
  .data <- TADA_CorrectColType(.data)

  if (!is.null(AU_UsesRef)) {
    AU_UsesRef <- TADA_CorrectColType(AU_UsesRef)
  }

  if (!is.null(waterUseRef)) {
    waterUseRef <- TADA_CorrectColType(waterUseRef)
  }

  # Return an empty dataframe with column names only if a user does not define any arg inputs.
  if (
    missing(.data) && missing(org_id) && missing(excel) && missing(overwrite)
  ) {
    message(
      "All arguments are blank, returning an empty dataframe with column names only."
    )

    empty_df <- data.frame(
      ATTAINS.OrganizationIdentifier = character(0),
      ATTAINS.AssessmentUnitIdentifier = character(0), # ATTAINS.assessmentunitname,
      ATTAINS.UseName = character(0),
      ATTAINS.WaterType = character(0),
      TADA.AssessmentUnitStatus = character(0),
      IncludeOrExclude = character(0)
    )

    return(empty_df)
  } else {
    # overwrite argument should only be used when creating an excel file.
    if (excel == FALSE && overwrite == TRUE) {
      stop(paste0(
        "argument input excel = FALSE and overwrite = TRUE is an invalid combination.",
        "Cannot overwrite the excel generated spreadsheet if a user specifies excel = FALSE."
      ))
    }

    if (is.null(AUMLRef)) {
      stop(paste0(
        "TADA_AssignUsesToAU: ",
        "You must provide an AUMLRef to run this function."
      ))
    }

    # Pulls in all domain values of parameter and use names by orgs in ATTAINS. Filtering by state is done in the next steps.
    load(system.file(
      "extdata",
      "ATTAINSParamUseOrgRef.rda",
      package = "EPATADA"
    ))

    # check to see if user-supplied AUMLRef is a df with appropriate columns and is filled out.
    # AUMLRef validation (after)
    if (!is.null(AUMLRef) && !is.character(AUMLRef)) {
      if (!is.data.frame(AUMLRef)) {
        stop(
          "TADA_AssignUsesToAU: 'AUMLRef' must be a data frame with these 3 columns: ",
          "ATTAINS.WaterType, ATTAINS.AssessmentUnitIdentifier, and ATTAINS.OrganizationIdentifier."
        )
      }

      required_cols <- c(
        "ATTAINS.WaterType",
        "ATTAINS.AssessmentUnitIdentifier",
        "ATTAINS.OrganizationIdentifier"
      )
      missing_cols <- setdiff(required_cols, names(AUMLRef))
      if (length(missing_cols) > 0) {
        stop(
          "TADA_AssignUsesToAU: 'AUMLRef' is missing required column(s): ",
          paste(missing_cols, collapse = ", "),
          ". Required columns: ",
          paste(required_cols, collapse = ", ")
        )
      }

      AUMLRef <- AUMLRef |>
        dplyr::select(
          ATTAINS.AssessmentUnitIdentifier,
          ATTAINS.WaterType,
          ATTAINS.OrganizationIdentifier
        ) |>
        TADA_CorrectColType()
    }

    # if null, creates a list of all unique TADA.ComparableDataIdentifier, but no org populated.
    if (!is.character(org_id) & is.null(org_id)) {
      org_id <- ""
      message(
        "Proceeding function with 'org_id = NULL'. If this was not intentional, please supply a valid 'org_id'."
      )
    }

    # if org_id = all, create a crosswalk for all ATTAINS org in the data frame.
    if (tolower("all") %in% tolower(org_id)) {
      if (is.null(AUMLRef)) {
        # Emit a simple, early message unconditionally
        message(
          "org_id == 'All' was selected, no AUMLRef provided; attempting to pull domain orgs."
        )

        # Attempt to retrieve domain orgs; warn on failure but keep going
        org_id <- tryCatch(
          {
            dv <- rExpertQuery::EQ_DomainValues(
              "org_id",
              ,
              api_key = .setEQKey()
            )
            if (!is.null(dv) && "code" %in% names(dv)) {
              dv[["code"]]
            } else {
              warning(
                "EQ_DomainValues('org_id') returned no 'code' column; proceeding with empty org list."
              )
              character()
            }
          },
          error = function(e) {
            warning(
              "Failed to retrieve ATTAINS org domain values: ",
              conditionMessage(e)
            )
            character()
          }
        )
      } else {
        message(
          "org_id == 'All' was selected, AUMLRef provided; using orgs found in AUMLRef."
        )
        org_id <- unique(stats::na.omit(AUMLRef$ATTAINS.OrganizationIdentifier))
      }
    }

    # Handle later, if multiple org_id are used, create a loop when calling rATTAINS (or if we use ATTAINS Expert Query National extract, no loop needed)
    # org_id <- as.list(org_id)

    # Checks if org_id are valid names found in ATTAINS - with the exception of "EPA 304(a)" as that is not an ATTAINS org_id.
    if (
      sum(
        !org_id[!org_id %in% c("EPA304a", "")] %in%
          TADA_GetATTAINSOrgIDsRef()[, "code"]
      ) >
        0
    ) {
      stop(paste0(
        "TADA_AssignUsesToAU: ",
        "One or more organization identifiers entered by user is not found in ATTAINS. "
      ))
    }

    # Pulls in Existing Uses by Existing AU from ATTAINS Expert Query
    message(
      "TADA_AssignUsesToAU: Importing existing uses by AU from ATTAINS Expert Query."
    )

    OrgID_assessments <- spsUtil::quiet(rExpertQuery::EQ_Assessments(
      org_id = org_id,
      api_key = api_key
    ))

    if (NROW(OrgID_assessments) == 0) {
      OrgID_assessments <- data.frame(
        assessmentUnitId = character(0),
        organizationId = character(0), # ATTAINS.assessmentunitname,
        waterType = character(0),
        useName = character(0)
      )
    }

    OrgID_assessments <- dplyr::filter(
      OrgID_assessments,
      assessmentUnitId %in% unique(AUMLRef$ATTAINS.AssessmentUnitIdentifier)
    ) |>
      TADA_CorrectColType()

    # Joins Existing Uses to Existing AUs in your AUMLRef dataframe. Non-matches are flagged as New AU.
    CreateAU_UsesRef <- AUMLRef |>
      dplyr::left_join(
        OrgID_assessments,
        by = c(
          "ATTAINS.AssessmentUnitIdentifier" = "assessmentUnitId",
          "ATTAINS.OrganizationIdentifier" = "organizationId"
        ),
        relationship = "many-to-many"
      ) |>
      dplyr::mutate(
        TADA.AssessmentUnitStatus = dplyr::if_else(
          ATTAINS.AssessmentUnitIdentifier %in%
            unique(OrgID_assessments$assessmentUnitId),
          "Existing",
          "New"
        )
      ) |>
      dplyr::bind_cols(data.frame(
        IncludeOrExclude = as.character("Include")
      )) |>
      dplyr::mutate(
        ATTAINS.WaterType = dplyr::coalesce(waterType, ATTAINS.WaterType)
      ) |>
      dplyr::select(
        ATTAINS.OrganizationIdentifier,
        ATTAINS.AssessmentUnitIdentifier, # ATTAINS.assessmentunitname,
        ATTAINS.UseName = useName,
        ATTAINS.WaterType,
        TADA.AssessmentUnitStatus,
        IncludeOrExclude
      ) |>
      dplyr::filter(ATTAINS.OrganizationIdentifier %in% org_id) |>
      dplyr::distinct() |>
      dplyr::arrange(ATTAINS.AssessmentUnitIdentifier, ATTAINS.UseName)

    # Guard st_drop_geometry
    if (inherits(CreateAU_UsesRef, "sf")) {
      CreateAU_UsesRef <- sf::st_drop_geometry(CreateAU_UsesRef)
    }

    # User provides a WaterUseRef - specifying the assignment of Uses to AUs not found in ATTAINS by its Water Type.
    if (!is.null(waterUseRef)) {
      AUMLRef <- dplyr::select(
        AUMLRef,
        ATTAINS.AssessmentUnitIdentifier,
        ATTAINS.OrganizationIdentifier,
        ATTAINS.WaterType
      )

      waterUseRef <- waterUseRef |> dplyr::filter(IncludeOrExclude == "Include")

      CreateAU_UsesRef_MissingUse <- dplyr::filter(
        CreateAU_UsesRef,
        is.na(ATTAINS.UseName)
      )

      CreateAU_UsesRef_MissingUse <- CreateAU_UsesRef_MissingUse |>
        dplyr::select(
          ATTAINS.AssessmentUnitIdentifier,
          ATTAINS.OrganizationIdentifier,
          ATTAINS.WaterType,
          TADA.AssessmentUnitStatus
        ) |>
        dplyr::left_join(
          AUMLRef,
          by = c(
            "ATTAINS.OrganizationIdentifier",
            "ATTAINS.AssessmentUnitIdentifier",
            "ATTAINS.WaterType"
          )
        ) |>
        dplyr::left_join(
          waterUseRef,
          by = c("ATTAINS.OrganizationIdentifier", "ATTAINS.WaterType")
        )

      CreateAU_UsesRef <- CreateAU_UsesRef |>
        dplyr::filter(!is.na(ATTAINS.UseName)) |>
        dplyr::bind_rows(CreateAU_UsesRef_MissingUse) |>
        dplyr::select(
          ATTAINS.OrganizationIdentifier,
          ATTAINS.AssessmentUnitIdentifier, # ATTAINS.assessmentunitname,
          ATTAINS.UseName,
          ATTAINS.WaterType,
          TADA.AssessmentUnitStatus,
          IncludeOrExclude
        ) |>
        dplyr::distinct()
    }

    # User provides their own AU_UsesRef that has been filled out.
    if (!is.null(AU_UsesRef)) {
      message(paste(
        "TADA_AssignUsesToAU: When AU_UsesRef (a user-provided mapping of Assessment Units to Uses) is supplied,",
        "the function assigns only the Uses listed in that mapping to the AUs it contains and does not append any additional Uses."
      ))

      AU_UsesRef_matches <- AU_UsesRef |>
        dplyr::filter(
          ATTAINS.AssessmentUnitIdentifier %in%
            OrgID_assessments$assessmentUnitId
        ) |>
        dplyr::mutate(
          TADA.AssessmentUnitStatus = "Existing",
          IncludeOrExclude = dplyr::if_else(
            is.na(IncludeOrExclude),
            "Include",
            IncludeOrExclude
          )
        )

      CreateAU_UsesRef <- CreateAU_UsesRef |>
        dplyr::filter(
          !ATTAINS.AssessmentUnitIdentifier %in%
            AU_UsesRef$ATTAINS.AssessmentUnitIdentifier
        ) |>
        dplyr::mutate(
          TADA.AssessmentUnitStatus = "New",
          IncludeOrExclude = "Include"
        ) |>
        dplyr::bind_rows(AU_UsesRef_matches)
    }

    if (excel == TRUE) {
      # default Downloads file location.
      downloads_path <- file.path(
        Sys.getenv("USERPROFILE"),
        "Downloads",
        "CreateAU_UsesRef.xlsx"
      )

      wb <- openxlsx::createWorkbook()
      openxlsx::addWorksheet(wb, "CreateAU_UsesRef", visible = TRUE)
      openxlsx::addWorksheet(wb, "Index", visible = FALSE)

      # Format column header
      header_st <- openxlsx::createStyle(textDecoration = "Bold")
      # Format Column widths
      openxlsx::setColWidths(
        wb,
        "CreateAU_UsesRef",
        cols = 1:ncol(CreateAU_UsesRef),
        widths = "auto"
      )

      # set zoom size
      set_zoom <- function(x) gsub('(?<=zoomScale=")[0-9]+', x, sV, perl = TRUE)
      n_sheets <- length(wb$worksheets)
      for (i in 1:n_sheets) {
        sV <- wb$worksheets[[i]]$sheetViews
        wb$worksheets[[i]]$sheetViews <- set_zoom(90)
      }

      # writes CreateAU_UsesRef dataframe
      openxlsx::writeData(
        wb,
        "CreateAU_UsesRef",
        startCol = 1,
        x = CreateAU_UsesRef,
        headerStyle = header_st
      )

      # Index of allowable values for drop-down lists
      openxlsx::writeData(
        wb,
        "Index",
        startCol = 1,
        x = data.frame("IncludeOrExclude" = c("Include", "Exclude"))
      )

      # data validation drop down list created below.
      suppressWarnings(openxlsx::dataValidation(
        wb,
        sheet = "CreateAU_UsesRef",
        cols = 6,
        rows = 2:10000,
        type = "list",
        value = sprintf("'Index'!$A$2:$A$5"),
        allowBlank = TRUE,
        showErrorMsg = TRUE,
        showInputMsg = TRUE
      ))

      # Conditional Formatting
      openxlsx::conditionalFormatting(
        wb,
        "CreateAU_UsesRef",
        cols = 6,
        rows = 2:(nrow(CreateAU_UsesRef) + 1),
        type = "contains",
        rule = "Include",
        style = openxlsx::createStyle(bgFill = TADA_ColorPalette()[9])
      ) # default values or indicates good to go cells.

      openxlsx::conditionalFormatting(
        wb,
        "CreateAU_UsesRef",
        cols = 6,
        rows = 2:(nrow(CreateAU_UsesRef) + 1),
        type = "contains",
        rule = "Exclude",
        style = openxlsx::createStyle(bgFill = TADA_ColorPalette()[8])
      ) # using yellow to indicate modified cell

      if (overwrite == TRUE) {
        openxlsx::saveWorkbook(wb, downloads_path, overwrite = T)
      }

      if (overwrite == FALSE) {
        warning(
          "If you would like to replace the file, use overwrite = TRUE argument in TADA_CreateUseAUef"
        )
        openxlsx::saveWorkbook(wb, downloads_path, overwrite = F)
      }

      message("File saved to: ", normalizePath(downloads_path))

      CreateAU_UsesRef <- openxlsx::read.xlsx(
        downloads_path,
        sheet = "CreateAU_UsesRef"
      )
    }

    return(CreateAU_UsesRef)
  }
}

#' Helper Function to Apply Uses to Unassigned Assessment Units by Water Type
#'
#' This is a helper function to TADA_AssignUsesToAU and is meant to help users
#' with reviewing all water type and use name combination from their org.
#' This function will help to assign ATTAINS use names to any new or modified
#' assessment unit provided from a user's AUMLRef if there are any.
#'
#' This function will assume all use names applies to a water type from the
#' prior assessment cycles are being done for an organization's assessment.
#' Users are expected to modify this ref file as needed.
#'
#' @param .data A TADA dataframe after all desired data cleaning,
#' processing, harmonization, filtering, and censored data handling functions
#' have been applied.
#'
#' @param org_id The ATTAINS organization identifier must be supplied by the
#' user. "USEPA" may be included as an org_id which will populate the EPA 304(a)
#' recommended criteria for any TADA.CharacteristicName if one is found. "All" or
#' "NULL" are also allowable values and may be helpful for new ATTAINS users or
#' those performing assessments for multiple states and tribes. If "All" is
#' selected, this will return all prior ATTAINS information from all ATTAINS
#' organizations in prior ATTAINS assessment cycles as individual rows for each
#' organization. If "NULL" is selected all unique prior ATTAINS information from
#' any ATTAINS organizations are returned but are not labeled and can be manually
#' edited. Enter `rExpertQuery::EQ_DomainValues("org_id", api_key = .setEQKey())` into the console to
#' get a list of valid organization identifiers. A list of organization identifiers
#' can also be found by downloading the ATTAINS Domains Excel file:
#' https://www.epa.gov/system/files/other-files/2025-02/domains_2025-02-25.xlsx.
#' Organization identifiers are listed in the "code" column of the "OrgName" tab.
#'
#' @param api_key Optional character string. An api key for Expert Query web
#' services. If not supplied, the default TADA api key will be used. For best
#' performance, it is recommended that users obtain and use their own api key.
#' Request an api key here: https://owapps.epa.gov/expertquery/api-documentation
#'
#' @param waterUseRef An optional data frame input. If provided, this data frame
#' should contain a completed crosswalk of use names associated with a water type.
#' Users will need to ensure this crosswalk contains the appropriate column names in
#' order to run the function.
#'
#' @param AUMLRef An optional data frame input. If provided, this data frame
#' should contain a completed crosswalk of monitoring location sites associated
#' with an assessment unit. This data frame must contain the following
#' column names which can be generated from the output of TADA_CreateAUMLCrosswalk:
#' ATTAINS.OrganizationIdentifier, TADA.MonitoringLocationIdentifier,
#' ATTAINS.AssessmentUnitIdentifier, and ATTAINS.WaterType.
#'
#' @return A data frame with all the MonitoringLocationIdentifier Sites for a defined AU.
#'
#' @seealso [TADA_AssignUsesToAU()]
#'
#' @export
#'
#' @examples
#' TADA_AssignUsesToWaterType(TADA_AK_EXAMPLE, org_id = "AKDECWQ")
#'
TADA_AssignUsesToWaterType <- function(
  .data,
  org_id = NULL,
  waterUseRef = NULL,
  AUMLRef = NULL,
  api_key = NULL
) {
  # Resolve API key from options/env, else hard-coded default
  if (is.null(api_key) || !nzchar(api_key)) {
    api_key <- .setEQKey()
  }

  # if null, creates a list of all unique TADA.ComparableDataIdentifier, but no org populated.
  if (!is.character(org_id) & is.null(org_id)) {
    org_id <- ""
    message(
      "Proceeding function with 'org_id = NULL'. If this was not intentional, please supply a valid 'org_id'."
    )
  }

  # if org_id = all, create a crosswalk for all ATTAINS org in the data frame.
  if (tolower("all") %in% tolower(org_id)) {
    if (is.null(AUMLRef)) {
      # Emit a simple, early message unconditionally
      message(
        "org_id == 'All' was selected, no AUMLRef provided; attempting to pull domain orgs."
      )

      # Attempt to retrieve domain orgs; warn on failure but keep going
      org_id <- tryCatch(
        {
          dv <- rExpertQuery::EQ_DomainValues("org_id", api_key = .setEQKey())
          if (!is.null(dv) && "code" %in% names(dv)) {
            dv[["code"]]
          } else {
            warning(
              "EQ_DomainValues('org_id') returned no 'code' column; proceeding with empty org list."
            )
            character()
          }
        },
        error = function(e) {
          warning(
            "Failed to retrieve ATTAINS org domain values: ",
            conditionMessage(e)
          )
          character()
        }
      )
    } else {
      message(
        "org_id == 'All' was selected, AUMLRef provided; using orgs found in AUMLRef."
      )
      org_id <- unique(stats::na.omit(AUMLRef$ATTAINS.OrganizationIdentifier))
    }
  }

  # Pulls in all domain values of parameter and use names by orgs in ATTAINS. Filtering by state is done in the next steps.
  load(system.file("extdata", "ATTAINSParamUseOrgRef.rda", package = "EPATADA"))

  # Checks if org_id are valid names found in ATTAINS - with the exception of "EPA 304(a)" as that is not an ATTAINS org_id.
  if (
    sum(
      !org_id[!org_id %in% c("EPA304a", "")] %in%
        TADA_GetATTAINSOrgIDsRef()[, "code"]
    ) >
      0
  ) {
    warning(paste0(
      "TADA_AssignUsesToWaterType: ",
      "One or more organization identifiers entered by user is not found in ATTAINS. "
    ))
  }

  # Calls on EQ_Assessments from latest assessment cycle. Pulls in unique water types and uses by org
  message(paste0(
    "TADA_AssignUsesToWaterType: Importing unique water types and uses ",
    "by organization from Expert Query."
  ))

  OrgID_assessments <- spsUtil::quiet(rExpertQuery::EQ_Assessments(
    org_id = org_id,
    api_key = api_key
  ))

  CreateWaterUseRef <- OrgID_assessments[, c(
    "organizationName",
    "organizationId",
    "waterType",
    "useName"
  )] |>
    dplyr::distinct() |>
    dplyr::bind_cols(data.frame(IncludeOrExclude = as.character("Include"))) |>
    dplyr::select(
      ATTAINS.OrganizationName = organizationName,
      ATTAINS.OrganizationIdentifier = organizationId,
      ATTAINS.UseName = useName,
      ATTAINS.WaterType = waterType,
      IncludeOrExclude
    )

  # User supplies their own use to water ref table.
  if (!is.null(waterUseRef)) {
    CreateWaterUseRef <- waterUseRef |>
      dplyr::distinct() |>
      dplyr::bind_cols(data.frame(
        IncludeOrExclude = as.character("Include")
      )) |>
      dplyr::select(
        ATTAINS.OrganizationName,
        ATTAINS.OrganizationIdentifier,
        ATTAINS.UseName,
        ATTAINS.WaterType,
        IncludeOrExclude
      )
  }

  return(CreateWaterUseRef)
}

#' Review and Apply Any Site-specific Criteria to Monitoring Location Sites or Assessment Units
#'
#' This function will pull in all unique MonitoringLocationName, MonitoringLocationType,
#' and MonitoringLocationIdentifier from the TADA dataframe and join it to
#' TADA_CreateParamUseRef. Users are not required to provide a crosswalk between
#' WQP Monitoring locations and Assessment units if they are only interested in
#' summarizing assessments on a monitoring location level.
#'
#' If users are interested in summarizing water quality data results by Assessment
#' Units, users will need to provide both AUMLRef and AU_UsesRef files (see TADA
#' Module 2 tools) which to assist in their monitoring location to assessment
#' unit crosswalk (see TADA_GetATTAINSAUMLCrosswalk, TADA_CreateAUMLCrosswalk,
#' and TADA_GetATTAINSByAUID) and uses to assessment unit crosswalk
#' (see TADA_AssignUsesToWaterType and TADA_AssignUsesToAU) prior to this step.
#'
#' Users can apply any unique site-specific criteria (for example, warm waters,
#' cold waters, water classifications, species-based waters, ecoregions etc.) to
#' any monitoring location sites or assessment units as needed. The excel file
#' allows for filtering across columns for efficient review of and edits to
#' site specific criteria.
#'
#' @param .data A TADA dataframe after all desired data cleaning,
#' processing, harmonization, filtering, and censored data handling functions
#' have been applied.
#'
#' @param org_id The ATTAINS organization identifier must be supplied by the
#' user. "USEPA" may be included as an org_id which will populate the EPA 304(a)
#' recommended criteria for any TADA.CharacteristicName if one is found. "All" or
#' "NULL" are also allowable values and may be helpful for new ATTAINS users or
#' those performing assessments for multiple states and tribes. If "All" is
#' selected, this will return all prior ATTAINS information from all ATTAINS
#' organizations in prior ATTAINS assessment cycles as individual rows for each
#' organization. If "NULL" is selected all unique prior ATTAINS information from
#' any ATTAINS organizations are returned but are not labeled and can be manually
#' edited. Enter `rExpertQuery::EQ_DomainValues("org_id", api_key = .setEQKey())`
#' into the console to get a list of valid organization identifiers. A list of
#' organization identifiers can also be found by downloading the ATTAINS Domains
#' Excel file:
#' https://www.epa.gov/system/files/other-files/2025-02/domains_2025-02-25.xlsx.
#' Organization identifiers are listed in the "code" column of the "OrgName" tab.
#'
#' @param paramUseRef A data frame which contains a completed crosswalk of
#' ATTAINS.ParameterName(s) that will be analyzed for each ATTAINS.UseName.
#' Users will need to ensure this crosswalk contains the appropriate column
#' names in order to  run the function. Users who have previously completed
#' this crosswalk table can re-use it and review this output for accuracy.
#'
#' @param AU_UsesRef An optional data frame input. If provided, the ATTAINS.UseName
#' will be populated from the ATTAINS.UseName found in this data frame rather
#' than the ATTAINS assessment profile. This data frame must contain the following
#' column names which can be generated from the output of TADA_AssignUsesToAU:
#' ATTAINS.OrganizationIdentifier, ATTAINS.AssessmentUnitIdentifier, ATTAINS.UseName,
#' and ATTAINS.WaterType.
#'
#' @param AUMLRef An optional data frame input. If provided, this data frame
#' should contain a completed crosswalk of monitoring location sites associated
#' with an assessment unit. This data frame must contain the following
#' column names which can be generated from the output of TADA_CreateAUMLCrosswalk:
#' ATTAINS.OrganizationIdentifier, TADA.MonitoringLocationIdentifier,
#' ATTAINS.AssessmentUnitIdentifier, and ATTAINS.WaterType.
#'
#' @param MLSummaryRef An optional data frame which contains the completed spatial
#' crosswalk to assign any unique spatial criteria to a parameter, use, waterbody
#' or monitoring site/assessment unit. If provided the data frame must contain
#' these columns:
#' "ATTAINS.OrganizationIdentifier", "ATTAINS.AssessmentUnitIdentifier",
#' "MonitoringLocationIdentifier", "MonitoringLocationTypeName",
#' "TADA.ComparableDataIdentifier", "ATTAINS.ParameterName", "ATTAINS.UseName",
#' "ATTAINS.WaterType", "SaltFresh", "DepthCategory", "LongitudeMeasure",
#' "LatitudeMeasure", "IncludeOrExclude" and "UniqueSpatialCriteria".
#'
#' @param excel A Boolean value that returns an excel spreadsheet if
#' excel = TRUE. This spreadsheet is created in the user's downloads folder path.
#' If you have any trouble locating the file, please type the following into
#' your R console to locate it: file.path(Sys.getenv("USERPROFILE"), "Downloads").
#' The file will be named "ParamUseMLCrosswalks.xlsx". The excel spreadsheet will highlight
#' the cells in which users should input information.
#'
#' @param overwrite A Boolean value. If overwrite = TRUE, the excel file will be
#' replaced (overwritten) by the new file you create if you re-run this function.
#' Users should only specify overwrite = TRUE once they are ready to re-run this
#' function if they have already ran it once.
#'
#' @param path Character. Optional custom directory path to save files.
#' If NULL, the default Downloads folder will be used.
#'
#' @return A data frame with any unique spatial descriptions defined with columns:
#' "ATTAINS.OrganizationIdentifier", "ATTAINS.AssessmentUnitIdentifier",
#' "MonitoringLocationIdentifier", "MonitoringLocationTypeName",
#' "TADA.ComparableDataIdentifier", "ATTAINS.ParameterName", "ATTAINS.UseName",
#' "ATTAINS.WaterType", "SaltFresh", "DepthCategory", "LongitudeMeasure",
#' "LatitudeMeasure", "IncludeOrExclude" and "UniqueSpatialCriteria".
#'
#' @seealso [TADA_CreateParamUseRef()]
#' @seealso [TADA_AssignUsesToAU()]
#' @seealso [TADA_AssignUsesToWaterType()]
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # First, harmonize synonyms then generate and fill out a parameter crosswalk
#' Data_UT_harmonized <- TADA_HarmonizeSynonyms(Data_Nutrients_UT) |>
#'  TADA_ConvertResultUnits()
#'
#' paramRef_UT <- TADA_CrosswalkCSTWQPATTAINSParam(
#'  Data_UT_harmonized,
#'  auto_assign = "All",
#'  org_id = "UTAHDWQ",
#'  excel = FALSE)
#'
#' modified.paramRef_UT <- dplyr::mutate(
#'   paramRef_UT, ATTAINS.ParameterName = dplyr::case_when(
#'     grepl("AMMONIA", TADA.ComparableDataIdentifier) ~ "AMMONIA, TOTAL",
#'     grepl("NITROGEN", TADA.ComparableDataIdentifier) ~ "NITROGEN",
#'     grepl(
#'       "NITRATE", TADA.ComparableDataIdentifier) ~
#'       "NITRATE/NITRITE (NITRITE + NITRATE AS N)"
#'     )
#'    ) |>
#'    dplyr::distinct()
#'
#' paramRef_UT2 <- TADA_CrosswalkCSTWQPATTAINSParam(
#'   Data_UT_harmonized,
#'   auto_assign = "None",
#'   paramRef = modified.paramRef_UT,
#'   org_id = "UTAHDWQ",
#'   excel = FALSE
#' )
#'
#' # Recommended step: Modify the ATTAINS.UseName to CST.UseName crosswalk.
#'
#' # Generate the default TADA uses crosswalk table
#' usesRef_UT <- TADA_CrosswalkCSTATTAINSUses(org_id = "UTAHDWQ", paramRef = paramRef_UT2)
#'
#' # Users can modify this crosswalk to define which uses are truly an alias
#' # to match the CST uses to those ATTAINS uses they've defined
#' modified.useRef_UT <- dplyr::filter(
#'   usesRef_UT,
#'     USE_CLASS_NAME_LOCATION_ETC == "AQUATIC WILDLIFE; CLASSES 3A, 3B, 3C, 3D" &
#'       (ATTAINS.UseName == "AQUATIC WILDLIFE (COLD WATER)" |
#'       ATTAINS.UseName == "AQUATIC WILDLIFE (WARM WATER)") |
#'     (USE_CLASS_NAME_LOCATION_ETC == "DOMESTIC SOURCE, CLASS 1C" &
#'       ATTAINS.UseName == "DOMESTIC SOURCE")) |>
#'       dplyr::distinct()
#'
#' # Next, enter the crosswalk generated above as the paramRef function input
#' # for TADA_CrosswalkCSTATTAINSUses():
#' paramUsesRef_UT <- TADA_CreateParamUseRef(
#'   org_id = "UTAHDWQ",
#'   Data_UT_harmonized,
#'   usesRef = modified.useRef_UT,
#'   paramRef = paramRef_UT2,
#'   excel = FALSE
#' )
#'
#' # Now, run TADA_MLSummary(): Note AUMLRef and AU_UsesRef are recommended inputs
#' # but are not provided in this example.
#' MLSummaryRef_UT <- TADA_MLSummary(
#'   Data_UT_harmonized,
#'   org_id = c("UTAHDWQ"),
#'   AU_UsesRef = NULL, AUMLRef = NULL,
#'   paramUseRef = paramUsesRef_UT,
#'   excel = FALSE
#' )
#' }
#'
TADA_MLSummary <- function(
  .data,
  org_id = NULL,
  paramUseRef = NULL,
  AUMLRef = NULL,
  AU_UsesRef = NULL,
  MLSummaryRef = NULL,
  excel = FALSE,
  overwrite = FALSE,
  path = NULL
) {
  # ------------------------------------------------------------
  # Empty return helper
  # ------------------------------------------------------------
  empty_ref <- function() {
    data.frame(
      TADA.MonitoringLocationIdentifier = character(0),
      TADA.MonitoringLocationTypeName = character(0),
      TADA.LongitudeMeasure = character(0),
      TADA.LatitudeMeasure = character(0),
      TADA.ComparableDataIdentifier = character(0),
      ATTAINS.OrganizationIdentifier = character(0),
      ATTAINS.AssessmentUnitIdentifier = character(0),
      ATTAINS.ParameterName = character(0),
      ATTAINS.UseName = character(0),
      ATTAINS.WaterType = character(0),
      IncludeOrExclude = character(0),
      SaltFresh = character(0),
      UniqueSpatialCriteria = character(0),
      Flag.UseInput = character(0),
      CST.PollutantName = character(0),
      CST.UseName = character(0),
      stringsAsFactors = FALSE
    )
  }

  # ------------------------------------------------------------
  # Blank input case
  # ------------------------------------------------------------
  if (
    missing(.data) &&
    missing(org_id) &&
    missing(paramUseRef) &&
    missing(AUMLRef) &&
    missing(AU_UsesRef) &&
    missing(MLSummaryRef)
  ) {
    message("All arguments are blank, returning an empty dataframe with column names only.")
    out <- empty_ref()
    
    if (isTRUE(excel)) {
      .TADA_ExcelMLSummaryRef(
        MLSummaryRef = out,
        org_id = org_id,
        overwrite = overwrite,
        filename = "MLSummaryRef.xlsx",
        path = path,
        excel_blank = TRUE,
        .data = out
      )
    }
    
    return(out)
  }

  .data <- as.data.frame(.data)

  # ------------------------------------------------------------
  # Required columns
  # ------------------------------------------------------------
  req_data <- c(
    "TADA.ComparableDataIdentifier",
    "TADA.MonitoringLocationIdentifier"
  )
  miss_data <- setdiff(req_data, names(.data))
  if (length(miss_data) > 0) {
    stop(
      "TADA_CreateMLSummaryRef: .data is missing: ",
      paste(miss_data, collapse = ", ")
    )
  }

  if (is.null(paramUseRef)) {
    stop("TADA_CreateMLSummaryRef: paramUseRef is required.")
  }

  req_param <- c(
    "TADA.ComparableDataIdentifier",
    "ATTAINS.OrganizationIdentifier",
    "ATTAINS.ParameterName",
    "ATTAINS.UseName"
  )
  miss_param <- setdiff(req_param, names(paramUseRef))
  if (length(miss_param) > 0) {
    stop(
      "TADA_CreateMLSummaryRef: paramUseRef is missing: ",
      paste(miss_param, collapse = ", ")
    )
  }

  if (!is.null(AUMLRef)) {
    req_au <- c(
      "ATTAINS.OrganizationIdentifier",
      "ATTAINS.AssessmentUnitIdentifier"
    )
    miss_au <- setdiff(req_au, names(AUMLRef))
    if (length(miss_au) > 0) {
      stop(
        "TADA_CreateMLSummaryRef: AUMLRef is missing: ",
        paste(miss_au, collapse = ", ")
      )
    }
  }

  if (!is.null(AU_UsesRef)) {
    req_au_use <- c(
      "ATTAINS.OrganizationIdentifier",
      "ATTAINS.AssessmentUnitIdentifier",
      "ATTAINS.WaterType",
      "ATTAINS.UseName"
    )
    miss_au_use <- setdiff(req_au_use, names(AU_UsesRef))
    if (length(miss_au_use) > 0) {
      stop(
        "TADA_CreateMLSummaryRef: AU_UsesRef is missing: ",
        paste(miss_au_use, collapse = ", ")
      )
    }
  }

  if (!is.null(MLSummaryRef)) {
    req_ml <- c(
      "ATTAINS.OrganizationIdentifier",
      "TADA.MonitoringLocationIdentifier",
      "TADA.ComparableDataIdentifier",
      "ATTAINS.ParameterName",
      "ATTAINS.UseName"
    )
    miss_ml <- setdiff(req_ml, names(MLSummaryRef))
    if (length(miss_ml) > 0) {
      stop(
        "TADA_CreateMLSummaryRef: MLSummaryRef is missing: ",
        paste(miss_ml, collapse = ", ")
      )
    }
  }

  # ------------------------------------------------------------
  # Upper-case key columns
  # ------------------------------------------------------------
  toupper_join_keys <- function(x) {
    cols <- intersect(
      c(
        "TADA.ComparableDataIdentifier",
        "TADA.MonitoringLocationIdentifier",
        "OrganizationIdentifier",
        "ATTAINS.OrganizationIdentifier",
        "ATTAINS.UseName",
        "IncludeOrExclude",
        "ATTAINS.AssessmentUnitIdentifier",
        "ATTAINS.WaterType"
      ),
      names(x)
    )

    x |>
      dplyr::mutate(dplyr::across(
        dplyr::any_of(cols),
        ~ toupper(as.character(.x))
      ))
  }

  .data <- toupper_join_keys(.data)
  paramUseRef <- toupper_join_keys(paramUseRef)
  if (!is.null(AUMLRef)) {
    AUMLRef <- toupper_join_keys(AUMLRef)
  }
  if (!is.null(AU_UsesRef)) {
    AU_UsesRef <- toupper_join_keys(AU_UsesRef)
  }
  if (!is.null(MLSummaryRef)) {
    MLSummaryRef <- toupper_join_keys(MLSummaryRef)
  }

  # ------------------------------------------------------------
  # Base join: .data + paramUseRef
  # ------------------------------------------------------------
  out <- .data |>
    dplyr::left_join(
      paramUseRef,
      by = "TADA.ComparableDataIdentifier",
      relationship = "many-to-many"
    )

  # ------------------------------------------------------------
  # Join AUMLRef if provided
  # ------------------------------------------------------------
  if (!is.null(AUMLRef)) {
    au_ml_keys <- intersect(
      c(
        "TADA.MonitoringLocationIdentifier",
        "OrganizationIdentifier",
        "ATTAINS.OrganizationIdentifier",
        "LongitudeMeasure",
        "LatitudeMeasure"
      ),
      intersect(names(out), names(AUMLRef))
    )

    if (length(au_ml_keys) == 0) {
      stop(
        "TADA_CreateMLSummaryRef: AUMLRef has no common join fields with the paramUseRef joined data."
      )
    }

    out <- out |>
      dplyr::left_join(
        AUMLRef,
        by = au_ml_keys,
        relationship = "many-to-many",
        suffix = c("", ".AUML")
      )
  }

  # ------------------------------------------------------------
  # Join AU_UsesRef if provided
  # ------------------------------------------------------------
  if (!is.null(AU_UsesRef)) {
    au_use_keys <- intersect(
      c(
        "ATTAINS.OrganizationIdentifier",
        "ATTAINS.AssessmentUnitIdentifier",
        "ATTAINS.WaterType",
        "ATTAINS.UseName",
        "IncludeOrExclude"
      ),
      intersect(names(out), names(AU_UsesRef))
    )

    if (length(au_use_keys) == 0) {
      stop(
        "TADA_CreateMLSummaryRef: AU_UsesRef has no common join fields with the AUML joined data."
      )
    }

    out <- out |>
      dplyr::left_join(
        AU_UsesRef,
        by = au_use_keys,
        relationship = "many-to-many",
        suffix = c("", ".AUUse")
      )
  }

  # ------------------------------------------------------------
  # Select core output columns
  # ------------------------------------------------------------
  key_cols <- c(
    "TADA.MonitoringLocationIdentifier",
    "TADA.MonitoringLocationTypeName",
    "TADA.LongitudeMeasure",
    "TADA.LatitudeMeasure",
    "TADA.ComparableDataIdentifier",
    "ATTAINS.OrganizationIdentifier",
    "ATTAINS.AssessmentUnitIdentifier",
    "ATTAINS.ParameterName",
    "ATTAINS.UseName",
    "ATTAINS.WaterType",
    "IncludeOrExclude",
    "SaltFresh",
    "UniqueSpatialCriteria",
    "Flag.UseInput",
    "CST.PollutantName",
    "CST.UseName"
  )

  out <- out |>
    dplyr::mutate(UniqueSpatialCriteria = NA_character_) |>
    dplyr::select(dplyr::any_of(key_cols)) |>
    dplyr::distinct()

  # ------------------------------------------------------------
  # Prioritize user-supplied MLSummaryRef
  # ------------------------------------------------------------
  if (!is.null(MLSummaryRef)) {
    user_rows <- MLSummaryRef |>
      dplyr::mutate(
        Flag.UseInput = dplyr::if_else(
          is.na(Flag.UseInput),
          "User Supplied",
          Flag.UseInput
        )
      )

    join_rows <- out |>
      dplyr::mutate(
        Flag.UseInput = "Derived from joins; not present in user-supplied MLSummaryRef"
      )

    join_cols <- intersect(
      c(
        "TADA.MonitoringLocationIdentifier",
        "TADA.MonitoringLocationTypeName",
        "TADA.LongitudeMeasure",
        "TADA.LatitudeMeasure",
        "TADA.ComparableDataIdentifier",
        "ATTAINS.OrganizationIdentifier",
        "ATTAINS.AssessmentUnitIdentifier",
        "ATTAINS.ParameterName",
        "ATTAINS.UseName",
        "ATTAINS.WaterType",
        "IncludeOrExclude",
        "SaltFresh",
        "UniqueSpatialCriteria",
        "CST.PollutantName",
        "CST.UseName"
      ),
      intersect(names(user_rows), names(join_rows))
    )

    extra_rows <- join_rows |> dplyr::anti_join(user_rows, by = join_cols)

    out <- dplyr::bind_rows(user_rows, extra_rows) |>
      dplyr::select(dplyr::any_of(key_cols)) |>
      dplyr::distinct()
  }

  out <- out |> dplyr::filter(!is.na(ATTAINS.UseName)) |> dplyr::distinct()

  if (isTRUE(excel)) {
    .TADA_ExcelMLSummaryRef(
      MLSummaryRef = out,
      org_id = org_id,
      overwrite = overwrite,
      filename = "MLSummaryRef.xlsx",
      path = path,
      excel_blank = FALSE,
      .data = .data
    )
  }

  return(out)
}

#' Internal function to generate an Excel workbook for `TADAMLSummaryRef`
#'
#' Writes the supplied `MLSummaryRef` data frame to an Excel workbook with a
#' single worksheet named `MLSummaryRef`, applies basic formatting, and saves
#' the workbook to disk.
#'
#' @param MLSummaryRef A data.frame containing the monitoring location summary
#'   reference table to export.
#' @param org_id Character vector of organization identifier(s). Included for
#'   consistency with related export functions.
#' @param overwrite Logical. If `FALSE` and the output file already exists, a
#'   timestamp will be appended to the filename. If `TRUE`, the file will be
#'   overwritten.
#' @param filename Character. Output workbook filename. Defaults to
#'   `"MLSummaryRef.xlsx"`.
#' @param path Character or `NULL`. Optional output directory. If `NULL`, the
#'   default downloads path is used.
#' @param excel_blank Logical. Reserved for blank-template workflows. Included
#'   for interface consistency.
#' @param .data Optional input data used by upstream workflows. Included for
#'   interface consistency.
#'
#' @return Invisibly returns the saved file path.
#'
#' @details
#' The workbook:
#' \itemize{
#'   \item writes `MLSummaryRef` to a worksheet named `MLSummaryRef`;
#'   \item auto-adjusts column widths;
#'   \item freezes the pane at row 2 and column 4;
#'   \item wraps text for key identifier/criteria fields;
#'   \item applies conditional formatting to `UniqueSpatialCriteria` when present.
#' }
#'
#' @import openxlsx
#' @importFrom utils read.csv
#' @export
.TADA_ExcelMLSummaryRef <- function(
  MLSummaryRef,
  org_id = NULL,
  overwrite = FALSE,
  filename = "MLSummaryRef.xlsx",
  path = NULL,
  excel_blank = FALSE,
  .data = NULL
) {
  downloads_path <- .TADA_get_downloads_path(filename, path = path)
  wb <- openxlsx::createWorkbook()

  openxlsx::addWorksheet(wb, "MLSummaryRef")

  header_st <- openxlsx::createStyle(textDecoration = "bold")
  pal <- TADA_ColorPalette()

  # Write main sheet
  openxlsx::writeData(
    wb,
    "MLSummaryRef",
    x = MLSummaryRef,
    startCol = 1,
    startRow = 1,
    headerStyle = header_st
  )

  openxlsx::setColWidths(
    wb,
    "MLSummaryRef",
    cols = 1:ncol(MLSummaryRef),
    widths = "auto"
  )

  openxlsx::freezePane(
    wb,
    "MLSummaryRef",
    firstActiveRow = 2,
    firstActiveCol = 4
  )

  # Wrap key text columns
  for (nm in c(
    "TADA.MonitoringLocationIdentifier",
    "TADA.MonitoringLocationTypeName",
    "UniqueSpatialCriteria"
  )) {
    if (nm %in% names(MLSummaryRef)) {
      openxlsx::addStyle(
        wb,
        "MLSummaryRef",
        style = openxlsx::createStyle(wrapText = TRUE),
        rows = 2:(nrow(MLSummaryRef) + 1),
        cols = which(names(MLSummaryRef) == nm),
        gridExpand = TRUE,
        stack = TRUE
      )
    }
  }

  # Only apply TADA palette formatting to UniqueSpatialCriteria
  if ("UniqueSpatialCriteria" %in% names(MLSummaryRef)) {
    usc_col <- which(names(MLSummaryRef) == "UniqueSpatialCriteria")

    openxlsx::conditionalFormatting(
      wb,
      "MLSummaryRef",
      cols = usc_col,
      rows = 2:(nrow(MLSummaryRef) + 1),
      type = "blanks",
      style = openxlsx::createStyle(bgFill = pal[13])
    )

    openxlsx::conditionalFormatting(
      wb,
      "MLSummaryRef",
      cols = usc_col,
      rows = 2:(nrow(MLSummaryRef) + 1),
      type = "notBlanks",
      style = openxlsx::createStyle(bgFill = pal[8])
    )
  }

  # Save
  save_path <- downloads_path
  if (!isTRUE(overwrite) && file.exists(downloads_path)) {
    save_path <- sprintf(
      "%s_%s.%s",
      tools::file_path_sans_ext(downloads_path),
      format(Sys.time(), "%Y%m%d_%H%M%S"),
      tools::file_ext(downloads_path)
    )
  }

  openxlsx::saveWorkbook(wb, save_path, overwrite = TRUE)
  message("File saved to: ", normalizePath(save_path))
  invisible(save_path)
}


#' Create an ATTAINS AU–ML Crosswalk from WQP Monitoring Location IDs for New Point AUs
#'
#' Build a distinct crosswalk between WQP Monitoring Locations and ATTAINS
#' Assessment Units. Missing or blank `ATTAINS.AssessmentUnitIdentifier` values
#' are filled from `TADA.MonitoringLocationIdentifier`, optionally prefixed
#' with `auid_prefix`. Existing non-missing, non-blank AUIDs are left unchanged.
#' Optionally, this function can also return either a df or a shp file containing
#' the point or multipoint geometry and its corresponding assessment unit identifier.
#'
#' If `ATTAINS.WaterType` is missing or contains any blank values, the function
#' attempts to populate it by calling `TADA_UpdateATTAINSWaterTypes()`
#' internally with `overwrite_existing = FALSE` and `validation = "none"`.
#'
#' @param .data A data frame containing, at minimum:
#'   - `TADA.MonitoringLocationIdentifier`
#'
#'   If `create_geo = TRUE`, the input must also contain:
#'   - `TADA.LatitudeMeasure`
#'   - `TADA.LongitudeMeasure`
#'   - `HorizontalCoordinateReferenceSystemDatumName`
#'
#'   If missing water-type values need to be crosswalked, the input must also
#'   contain:
#'   - `TADA.MonitoringLocationTypeName`
#'
#'   Optional columns:
#'   - `ATTAINS.AssessmentUnitIdentifier`
#'   - `ATTAINS.WaterType`
#'
#' @param auid_prefix Character or `NULL`. If provided and non-empty, this
#'   prefix is added only to newly created
#'   `ATTAINS.AssessmentUnitIdentifier` values.
#' @param create_geo Logical. If `TRUE`, also create point geometry using
#'   `TADA_CreatePointAUGeometry()`.
#' @param download_geo Logical. If `TRUE`, write the geometry shapefile to the
#'   user's downloads folder.
#' @param tada_df Logical. If `TRUE`, append the geometry,
#'  ATTAINS.MonitoringLocationIdentifier, ATTAINS.AssessmentUnitIdentifier, and
#'  ATTAINS.WaterType columns to the existing TADA df (.data) for mapping purposes.
#'  create_geo must equal `TRUE` in order to use tada_df equals `TRUE`.
#'
#' @return If `create_geo = FALSE`, a distinct crosswalk data frame containing:
#'   - `ATTAINS.MonitoringLocationIdentifier`
#'   - `ATTAINS.AssessmentUnitIdentifier`
#'   - `ATTAINS.WaterType`
#'
#'   If `create_geo = TRUE`, a named list with:
#'   - `crosswalk`
#'   - `geometry`
#'
#'   If `tada_df = TRUE`, a named list with:
#'   -`crosswalk`
#'   - `TADA_with_newAUs`
#'
#'   If both `create_geo = TRUE` and `tada_df = TRUE`, a named list with:
#'   - `crosswalk`
#'   - `geometry`
#'   - `TADA_with_newAUs`
#'
#'
#' @details
#' - Missing or blank `ATTAINS.AssessmentUnitIdentifier` values are replaced
#'   with `TADA.MonitoringLocationIdentifier`.
#' - If `auid_prefix` is supplied and non-empty, it is used only for newly
#'   created AUIDs.
#' - `ATTAINS.MonitoringLocationIdentifier` is created from
#'   `TADA.MonitoringLocationIdentifier`.
#' - `ATTAINS.WaterType` is not overwritten unless it is missing or blank.
#'
#' @seealso [TADA_UpdateATTAINSWaterTypes()], [TADA_CreatePointAUGeometry()]
#'
#' @examples
#' \dontrun{
#' testdat <- Data_TribalNations_Harmonized |>
#'   dplyr::filter(OrganizationIdentifier == "BLCKFEET") |>
#'   dplyr::slice_sample(n = 25)
#'
#' testdat_newAUs <- TADA_CreatePointAUs(
#'   testdat,
#'   create_geo = TRUE,
#'   tada_df = TRUE
#' )
#'
#' TADA_ViewNewAUs(testdat_newAUs$tada_df)
#' }
#' @export
#'
TADA_CreatePointAUs <- function(
  .data,
  auid_prefix = NULL,
  create_geo = FALSE,
  download_geo = FALSE,
  tada_df = FALSE
) {
  # check for conflicting params
  if (isFALSE(create_geo) & isTRUE(tada_df)) {
    stop(paste0(
      "TADA_CreatePointAUs: If the user would like new AU geometry ",
      "and other AU information appended to the original TADA df, both 'create_geo' ",
      "and 'tada_df' must equal TRUE"
    ))
  }

  TADA_CheckType(.data, "data.frame", "Input object") # check .data is data.frame

  req <- c("TADA.MonitoringLocationIdentifier")
  geo_req <- c(
    "TADA.LatitudeMeasure",
    "TADA.LongitudeMeasure",
    "HorizontalCoordinateReferenceSystemDatumName"
  )

  if (isTRUE(create_geo)) {
    req <- c(req, geo_req)
  }

  missing <- setdiff(req, names(.data))
  if (length(missing) > 0) {
    stop(
      "TADA_CreatePointAUs: Missing required column(s): ",
      paste(missing, collapse = ", ")
    )
  }

  # Check if the input data frame is empty
  if (nrow(.data) == 0) {
    message("The entered data frame is empty. The function will not run.")
    return(NULL) # Exit the function early
  }

  # ensure AUID column exists and is filled from monitoring location ID as needed
  .data <- fill_missing_assessment_unit_id(.data, auid_prefix = auid_prefix)

  # create ATTAINS.MonitoringLocationIdentifier
  .data$ATTAINS.MonitoringLocationIdentifier <- .data$TADA.MonitoringLocationIdentifier

  # determine whether ATTAINS.WaterType needs crosswalking
  need_crosswalk <- !("ATTAINS.WaterType" %in% names(.data)) ||
    any(
      is.na(.data$ATTAINS.WaterType) |
        trimws(as.character(.data$ATTAINS.WaterType)) == "",
      na.rm = TRUE
    )

  if (isTRUE(need_crosswalk)) {
    if (!"TADA.MonitoringLocationTypeName" %in% names(.data)) {
      stop(
        "TADA_CreatePointAUs: Missing required column for water-type crosswalk: TADA.MonitoringLocationTypeName"
      )
    }

    .data <- TADA_UpdateATTAINSWaterTypes(.data, replace_all = FALSE)
  }

  if (nrow(.data) == 0) {
    stop("No rows in data after crosswalk")
  }

  retain <- c(
    "ATTAINS.MonitoringLocationIdentifier",
    "ATTAINS.AssessmentUnitIdentifier",
    "ATTAINS.WaterType"
  )

  PointAU.Crosswalk <- .data |>
    dplyr::select(dplyr::any_of(retain)) |>
    dplyr::distinct()

  # return crosswalk when create_geo equals FALSE
  if (!isTRUE(create_geo)) {
    return(PointAU.Crosswalk)
  }

  PointAUs <- list(
    crosswalk = PointAU.Crosswalk,
    geometry = NULL,
    tada_df = NULL
  )

  PointAUs$geometry <- TADA_CreatePointAUGeometry(
    .data = .data,
    target_crs = 4269,
    download_geo = download_geo,
    auid_prefix = auid_prefix
  )

  if (isTRUE(tada_df)) {
    PointAUs$tada_df <- .data |>
      dplyr::left_join(
        PointAU.Crosswalk,
        by = c(
          "TADA.MonitoringLocationIdentifier" = "ATTAINS.MonitoringLocationIdentifier"
        ),
        suffix = c("", ".cw")
      ) |>
      dplyr::mutate(
        ATTAINS.AssessmentUnitIdentifier = dplyr::coalesce(
          ATTAINS.AssessmentUnitIdentifier,
          ATTAINS.AssessmentUnitIdentifier.cw
        ),
        ATTAINS.WaterType = dplyr::coalesce(
          ATTAINS.WaterType,
          ATTAINS.WaterType.cw
        ),
        ATTAINS.MonitoringLocationIdentifier = dplyr::coalesce(
          ATTAINS.MonitoringLocationIdentifier,
          TADA.MonitoringLocationIdentifier
        )
      ) |>
      dplyr::select(-dplyr::ends_with(".cw"))
  }
  # remove NULL elements if you don't want them returned
  PointAUs <- PointAUs[!vapply(PointAUs, is.null, logical(1))]

  return(PointAUs)
}

#' Build ATTAINS water type crosswalk
#'
#' Internal helper to construct the crosswalk used to assign ATTAINS.WaterType
#' from TADA.MonitoringLocationTypeName.
#'
#' @inheritParams TADA_UpdateATTAINSWaterTypes
#' @param org_only Logical. If TRUE, only organization-specific ATTAINS water
#' types are used. If FALSE, unmatched types fall back to the TADA default
#' crosswalk.
#'
#' @return A data frame with columns:
#' \describe{
#'   \item{TADA.MonitoringLocationTypeName}{Upper-case monitoring location type name}
#'   \item{TADA.ATTAINS.WaterType}{Recommended ATTAINS water type}
#' }
#'
#' @keywords internal
build_attains_water_type_crosswalk <- function(
  org_id = NULL,
  org_only = FALSE
) {
  if (
    !is.null(org_id) &&
      (!is.character(org_id) || length(org_id) != 1 || is.na(org_id))
  ) {
    stop(
      "build_attains_water_type_crosswalk: org_id must be NULL or a single non-NA character string."
    )
  }

  if (!is.logical(org_only) || length(org_only) != 1 || is.na(org_only)) {
    stop(
      "build_attains_water_type_crosswalk: org_only must be a single non-NA logical."
    )
  }

  # Load base crosswalk
  cw <- readr::read_csv(
    system.file(
      "extdata",
      "ATTAINSWaterTypeToWQPMonLocType.csv",
      package = "EPATADA"
    ),
    show_col_types = FALSE,
    progress = FALSE
  ) |>
    dplyr::select(Name, ATTAINS.WaterType, TADA.Rank) |>
    dplyr::mutate(TADA.MonitoringLocationTypeName = toupper(Name)) |>
    dplyr::select(-Name) |>
    dplyr::distinct()

  # Helper to create TADA default crosswalk
  make_default_cw <- function(x) {
    x |>
      dplyr::group_by(TADA.MonitoringLocationTypeName) |>
      dplyr::slice_min(order_by = TADA.Rank, with_ties = FALSE) |>
      dplyr::ungroup() |>
      dplyr::select(-TADA.Rank) |>
      dplyr::rename(TADA.ATTAINS.WaterType = ATTAINS.WaterType)
  }

  default_cw <- make_default_cw(cw)

  # No org-specific filtering requested
  if (is.null(org_id)) {
    return(default_cw)
  }

  # Load org-specific allowed water types
  load(system.file(
    "extdata",
    "ATTAINSWaterTypeByOrgName.rda",
    package = "EPATADA"
  ))

  if (!exists("ATTAINSWaterTypeByOrgName", inherits = FALSE)) {
    stop(
      "build_attains_water_type_crosswalk: could not load ATTAINSWaterTypeByOrgName."
    )
  }

  org_watertypes <- ATTAINSWaterTypeByOrgName |>
    dplyr::filter(organizationId == org_id) |>
    dplyr::select(waterType) |>
    dplyr::distinct() |>
    dplyr::pull()

  if (length(org_watertypes) == 0) {
    stop(paste0(
      "build_attains_water_type_crosswalk: org_id '",
      org_id,
      "' not found in ATTAINSWaterTypeByOrgName."
    ))
  }

  org_cw <- cw |>
    dplyr::filter(ATTAINS.WaterType %in% org_watertypes) |>
    dplyr::group_by(TADA.MonitoringLocationTypeName) |>
    dplyr::slice_min(order_by = TADA.Rank, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::rename(TADA.ATTAINS.WaterType = ATTAINS.WaterType)

  if (isTRUE(org_only)) {
    return(org_cw)
  }

  # Org-specific first, then default fallback for unmatched type names
  dplyr::bind_rows(org_cw, default_cw) |>
    dplyr::group_by(TADA.MonitoringLocationTypeName) |>
    dplyr::slice_min(
      order_by = dplyr::if_else(!is.na(TADA.ATTAINS.WaterType), 1L, 2L),
      with_ties = FALSE
    ) |>
    dplyr::ungroup() |>
    dplyr::distinct(TADA.MonitoringLocationTypeName, .keep_all = TRUE)
}


#' Crosswalk WQP Monitoring Location Type to ATTAINS Water Type
#'
#' Adds or updates ATTAINS.WaterType using TADA.MonitoringLocationTypeName.
#' By default, only missing ATTAINS.WaterType values are populated.
#'
#' @param .data A TADA data frame.
#' @param org_id Character string. Optional organization ID used to prioritize
#' organization-specific ATTAINS values.
#' @param org_only Logical. If TRUE, only org-specific ATTAINS values are used.
#' If FALSE, unmatched types fall back to the TADA default crosswalk.
#' @param replace_all Logical. If TRUE, replace all ATTAINS.WaterType values.
#' If FALSE, only fill missing values. Default is FALSE.
#'
#' @return A TADA data frame with ATTAINS.WaterType populated.
#' @export
#'
#' @examples
#'
#' \dontrun{
#'
#' # example for MT data
#' testdat <- Data_MT_MissoulaCounty
#'
#' crosswalk <- TADA_UpdateATTAINSWaterTypes(testdat, org_id = "MTDEQ")
#' }
TADA_UpdateATTAINSWaterTypes <- function(
  .data,
  org_id = NULL,
  org_only = FALSE,
  replace_all = FALSE
) {
  required_cols <- c(
    "TADA.MonitoringLocationIdentifier",
    "TADA.MonitoringLocationTypeName"
  )

  missing_cols <- setdiff(required_cols, names(.data))
  if (length(missing_cols) > 0) {
    stop(
      "TADA_UpdateATTAINSWaterTypes: .data must contain TADA.MonitoringLocationIdentifier and TADA.MonitoringLocationTypeName."
    )
  }

  if (
    !is.null(org_id) &&
      (!is.character(org_id) || length(org_id) != 1 || is.na(org_id))
  ) {
    stop(
      "TADA_UpdateATTAINSWaterTypes: org_id must be NULL or a single non-NA character string."
    )
  }

  if (!is.logical(org_only) || length(org_only) != 1 || is.na(org_only)) {
    stop(
      "TADA_UpdateATTAINSWaterTypes: org_only must be a single non-NA logical."
    )
  }

  if (
    !is.logical(replace_all) || length(replace_all) != 1 || is.na(replace_all)
  ) {
    stop(
      "TADA_UpdateATTAINSWaterTypes: replace_all must be a single non-NA logical."
    )
  }

  # normalize blanks to NA
  if ("ATTAINS.WaterType" %in% names(.data)) {
    .data <- .data |>
      dplyr::mutate(ATTAINS.WaterType = dplyr::na_if(ATTAINS.WaterType, ""))
  }

  # Keep one row per monitoring location for the lookup
  lookup <- .data |>
    dplyr::distinct(
      TADA.MonitoringLocationIdentifier,
      TADA.MonitoringLocationTypeName,
      .keep_all = TRUE
    )

  # Build crosswalk
  cw <- build_attains_water_type_crosswalk(org_id = org_id, org_only = org_only)

  # Join crosswalk to lookup
  lookup <- lookup |>
    dplyr::left_join(
      cw,
      by = dplyr::join_by(TADA.MonitoringLocationTypeName),
      relationship = "many-to-many"
    )

  # Resolve water type
  if ("ATTAINS.WaterType" %in% names(lookup)) {
    if (isTRUE(replace_all)) {
      lookup <- lookup |>
        dplyr::mutate(ATTAINS.WaterType = TADA.ATTAINS.WaterType)
    } else {
      lookup <- lookup |>
        dplyr::mutate(
          ATTAINS.WaterType = dplyr::coalesce(
            ATTAINS.WaterType,
            TADA.ATTAINS.WaterType
          )
        )
    }
  } else {
    lookup <- lookup |>
      dplyr::mutate(ATTAINS.WaterType = TADA.ATTAINS.WaterType)
  }

  # Return only what we need
  lookup <- lookup |>
    dplyr::select(TADA.MonitoringLocationIdentifier, ATTAINS.WaterType)

  # Join back to original data
  .data <- .data |>
    dplyr::select(-dplyr::any_of("ATTAINS.WaterType")) |>
    dplyr::left_join(
      lookup,
      by = dplyr::join_by(TADA.MonitoringLocationIdentifier),
      relationship = "many-to-many"
    )

  .data |> TADA_OrderCols()
}


#' Review ATTAINS Water Types
#'
#' Validates ATTAINS.WaterType against allowable ATTAINS domain values.
#' Can either flag invalid values or update them using the crosswalk.
#'
#' @param .data A TADA data frame.
#' @param review_action Character string. One of "flag" or "update".
#'
#' @return A TADA data frame with `TADA.ATTAINSWaterType.Flag` added.
#' If `review_action = "update"`, invalid values may also be replaced if an
#' ATTAINS water type match is available.
#' @export
#'
#' @examples
#'
#' \dontrun{
#'
#' # example of updating invalid ATTAINS water types
#' example.df <- tibble::tibble(
#' TADA.MonitoringLocationIdentifier = c("id1", "id2"),
#' TADA.MonitoringLocationTypeName = c("RIVER/STREAM", "LAKE"),
#' ATTAINS.WaterType = c("INVALID WATER TYPE 1", "INVALID WATER TYPE 2")
#' )
#'
#' review.df <- TADA_ReviewATTAINSWaterTypes(df, review_action = "update")
#' }
TADA_ReviewATTAINSWaterTypes <- function(
  .data,
  review_action = c("flag", "update")
) {
  required_cols <- c(
    "TADA.MonitoringLocationIdentifier",
    "TADA.MonitoringLocationTypeName",
    "ATTAINS.WaterType"
  )

  missing_cols <- setdiff(required_cols, names(.data))
  if (length(missing_cols) > 0) {
    stop(
      "TADA_ReviewATTAINSWaterTypes: .data must contain TADA.MonitoringLocationIdentifier, TADA.MonitoringLocationTypeName, and ATTAINS.WaterType."
    )
  }

  review_action <- match.arg(review_action)

  # Normalize blanks to NA
  .data <- .data |>
    dplyr::mutate(ATTAINS.WaterType = dplyr::na_if(ATTAINS.WaterType, ""))

  # Allowed ATTAINS water types
  attains.types <- quiet(
    rExpertQuery::EQ_DomainValues("water_type") |>
      dplyr::select(name) |>
      dplyr::distinct() |>
      dplyr::pull()
  ) |>
    append(c("", NA))

  # Set flag values
  invalid_flag <- "ATTAINS.WaterType value does not match any allowable ATTAINS.WaterType."

  valid_flag <- "ATTAINS.WaterType matches an allowable ATTAINS.WaterType value."

  # Identify invalid values
  invalid_lookup <- .data |>
    dplyr::filter(!ATTAINS.WaterType %in% attains.types) |>
    dplyr::distinct(
      TADA.MonitoringLocationIdentifier,
      TADA.MonitoringLocationTypeName
    )

  if (nrow(invalid_lookup) == 0) {
    .data <- .data |> dplyr::mutate(TADA.ATTAINSWaterType.Flag = valid_flag)
    return(.data |> TADA_OrderCols())
  }

  if (review_action == "flag") {
    flag_lookup <- invalid_lookup |>
      dplyr::mutate(TADA.ATTAINSWaterType.Flag = invalid_flag)

    .data <- .data |>
      dplyr::left_join(
        flag_lookup,
        by = dplyr::join_by(
          TADA.MonitoringLocationIdentifier,
          TADA.MonitoringLocationTypeName
        ),
        relationship = "many-to-many"
      ) |>
      dplyr::mutate(
        TADA.ATTAINSWaterType.Flag = dplyr::if_else(
          is.na(TADA.ATTAINSWaterType.Flag),
          valid_flag,
          TADA.ATTAINSWaterType.Flag
        )
      )

    return(.data |> TADA_OrderCols())
  }

  # review_action == "update"
  if (review_action == "update") {
    cw <- build_attains_water_type_crosswalk()

    update_lookup <- invalid_lookup |>
      dplyr::left_join(
        cw,
        by = dplyr::join_by(TADA.MonitoringLocationTypeName)
      ) |>
      dplyr::transmute(
        TADA.MonitoringLocationIdentifier,
        TADA.MonitoringLocationTypeName,
        New.ATTAINS.WaterType = TADA.ATTAINS.WaterType,
        TADA.ATTAINSWaterType.Flag = dplyr::if_else(
          !is.na(New.ATTAINS.WaterType),
          "ATTAINS.WaterType was updated to match an allowable ATTAINS.WaterType value by crosswalking TADA.MonitoringLocationTypeName.",
          "ATTAINS.WaterType set to NA as no ATTAINS.WaterType value was found for this TADA.MonitoringLocationTypeName."
        )
      )

    .data <- .data |>
      dplyr::left_join(
        update_lookup,
        by = dplyr::join_by(
          TADA.MonitoringLocationIdentifier,
          TADA.MonitoringLocationTypeName
        ),
        relationship = "many-to-many"
      ) |>
      dplyr::mutate(
        ATTAINS.WaterType = dplyr::coalesce(
          New.ATTAINS.WaterType,
          ATTAINS.WaterType
        ),
        TADA.ATTAINSWaterType.Flag = dplyr::if_else(
          is.na(TADA.ATTAINSWaterType.Flag),
          valid_flag,
          TADA.ATTAINSWaterType.Flag
        )
      ) |>
      dplyr::select(-New.ATTAINS.WaterType)

    .data |> TADA_OrderCols()

    rm(valid_flag, invalid_flag)

    return(.data)
  }
}


#' Assign Salt or Freshwater Indicator
#'
#' Assigns A Salt or Freshwater Indicator at the monitoring location or assessment
#' unit level by either ATTAINS.WaterType or TADA.MonitoringLocationTypeName.
#'
#' @param .data A data frame containing at least one location column
#' (TADA.MonitoringLocationIdentifier or ATTAINS.AssessmentUnitIdentifier) and
#' at least one water type column (TADA.MonitoringLocationTypeName or
#' ATTAINS.WaterType). Columns provided must match the columns selected for
#' indicator assignment in the other function params.
#' @param location_col Character string. Options are "AU" or "ML". When location_col
#' equals "AU", ATTAINS.AssessmentUnitIdentifier is used as the location column.
#' When location_col equals "ML", TADA.MonitoringLocationIdentifier is used as
#' the location_col. Default is location_col equals "AU".
#' @param type_col Character string. Options are "TADA" or "ATTAINS". When
#' type_col equals "TADA", TADA.MonitoringLocationTypeName is used to crosswalk
#' each location with a salt/freshwater indicator. When type_col equals "ATTAINS",
#' ATTAINS.WaterType is used to crosswalk each location with a salt/freshwater
#' indicator. Default is type_col equals "ATTAINS".
#' @param ref An optional data frame containing the crosswalk of salt/fresh to either
#' ATTAINS.WaterType or TADA.MonitoringLocationTypeName. Users can choose to
#' modify this table or use the default NULL table generated from `TADA_GetSaltFreshRef()`
#'
#' @return The input data frame with an added TADA.SaltFreshIndicator column.
#' @export
#'
#' @examples
#'
#' \dontrun{
#' # Get test data with both freshwater and saltwater results
#' testdat <- TADA_DataRetrieval(statecode = "OR",
#'                               startDate = "2023-06-01",
#'                               endDate = "2023-06-15",
#'                               characteristicType = "Physical",
#'                               ask = FALSE)
#'
#' # Get saltfresh indicator based on TADA.MonitoringLocationTypeName,
#' # using TADA.MonitoringLocationIdentifier as location grouping
#'  TADA.SaltFreshRef <- TADA_GetSaltFreshRef(testdat,
#'                                            location_col = "ML",
#'                                            type_col = "TADA")
#'
#' # Assign saltfresh indicator to WQP data based on TADA.MonitoringLocationTypeName
#'  testdat.SaltFresh <- TADA_AssignSaltFreshIndicator(testdat,
#'                                                     location_col = "ML",
#'                                                     type_col = "TADA",
#'                                                     ref = TADA.SaltFreshRef)
#'
#' # Get ATTAINS water types to test data
#' testdat2 <- TADA_UpdateATTAINSWaterTypes(testdat, org_id = "OREGONDEQ")
#'
#' # Assign saltfresh indicator based on ATTAINS.WaterType with DEFAULT ref values,
#' # using TADA.MonitoringLocationIdentifier as location grouping
#' ATTAINS.example <- TADA_AssignSaltFreshIndicator(testdat2,
#'                                                  location_col = "ML",
#'                                                  type_col = "ATTAINS")
#' }
#'
TADA_AssignSaltFreshIndicator <- function(
  .data,
  location_col = "AU",
  type_col = "ATTAINS",
  ref = NULL
) {
  # convert sf to regular data frame if needed
  if (inherits(.data, "sf")) {
    .data <- sf::st_drop_geometry(.data)
  }

  # check arg input spelling
  if (location_col != "AU" & location_col != "ML") {
    stop("TADA_AssignSaltFreshIndicator: location_col must equal 'AU' or 'ML'.")
  }

  if (type_col != "ATTAINS" & type_col != "TADA") {
    stop(
      "TADA_AssignSaltFreshIndicator: type_col must equal 'ATTAINS' or 'TADA'."
    )
  }

  if ("TADA.SaltFreshIndicator" %in% colnames(.data)) {
    stop(
      'TADA_AssignSaltFreshIndicator: Your .data already contains the column - "TADA.SaltFreshIndicator".'
    )
  }

  # Determine expected input and crosswalk columns
  if (location_col == "AU") {
    loc_col <- "ATTAINS.AssessmentUnitIdentifier"
  } else {
    loc_col <- "TADA.MonitoringLocationIdentifier"
  }

  if (type_col == "ATTAINS") {
    type_in_col <- "ATTAINS.WaterType"
  } else {
    type_in_col <- "TADA.MonitoringLocationTypeName"
  }

  # Validate .data columns
  req_data_cols <- c(loc_col, type_in_col)
  missing_data_cols <- setdiff(req_data_cols, names(.data))
  if (length(missing_data_cols) > 0) {
    stop(
      paste0(
        "TADA_AssignSaltFreshIndicator: missing required column(s) in .data: ",
        paste(missing_data_cols, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  # Get reference table if not supplied
  if (is.null(ref)) {
    message(
      "TADA_AssignSaltFreshIndicator: No custom ref supplied. Using default crosswalk."
    )
    ref <- TADA_GetSaltFreshRef(
      .data,
      location_col = location_col,
      type_col = type_col
    )
  }

  # Validate reference columns
  req_ref_cols <- c(type_in_col, "TADA.SaltFreshIndicator")
  missing_ref_cols <- setdiff(req_ref_cols, names(ref))
  if (length(missing_ref_cols) > 0) {
    stop(
      paste0(
        "TADA_AssignSaltFreshIndicator: missing required column(s) in ref: ",
        paste(missing_ref_cols, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  # Join crosswalk to .data
  .data <- .data |> dplyr::left_join(ref, by = type_in_col)

  # Message row counts
  total_rows <- nrow(.data)
  unassigned_rows <- sum(is.na(.data$TADA.SaltFreshIndicator))
  message(
    "TADA_AssignSaltFreshIndicator: total rows = ",
    total_rows,
    "; rows without assigned TADA.SaltFreshIndicator = ",
    unassigned_rows
  )

  # Remove intermediate variable
  rm(req_ref_cols, missing_data_cols)
  # Return data with salt fresh indicator
  return(.data)
}
