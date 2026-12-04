initPregnancyCohort <- function(cdm, pregnancyCohortTableName, pregnancyCohortName, petTable, cohortDefinitionID) { # add arg
  cdm[[pregnancyCohortTableName]] <- cdm[[petTable]] %>%
    dplyr::mutate(
      cohort_definition_id = cohortDefinitionID,
      pregnancy_start_date = as.Date(.data$pregnancy_start_date),
      pregnancy_end_date = as.Date(.data$pregnancy_end_date)
    ) %>%
    dplyr::mutate(
      cohort_start_date = .data$pregnancy_start_date,
      cohort_end_date = .data$pregnancy_end_date
    ) %>%
    dplyr::rename(subject_id = "person_id") %>%
    dplyr::compute(name = pregnancyCohortTableName, temporary = FALSE, overwrite = TRUE) %>%
    omopgenerics::newCohortTable(.softValidation = TRUE)

  # update cohort_name in the cohort definition set
  cdm[[pregnancyCohortTableName]] <- cdm[[pregnancyCohortTableName]] %>%
    CohortConstructor::renameCohort(newCohortName = pregnancyCohortName)

  return(cdm)
}

inclusionAge <- function(tbl, minAge, maxAge, pregnancyCohortTableName) {
  tbl %>%
    PatientProfiles::addAge() %>%
    dplyr::filter(.data$age >= minAge & .data$age <= maxAge) %>%
    dplyr::compute(name = pregnancyCohortTableName, temporary = FALSE) %>%
    omopgenerics::recordCohortAttrition(
      reason = sprintf("Age at pregnancy start date in [%s, %s]", minAge, maxAge)
    )

  message(paste(getDateTime(), "Filtering: inclusionAge() filtering complete"))

  return(tbl)
}

inclusionSex <- function(tbl, sex, pregnancyCohortTableName) {
  tbl %>%
    PatientProfiles::addSex() %>%
    dplyr::filter(.data$sex %in% !!sex) %>%
    dplyr::compute(name = pregnancyCohortTableName, temporary = FALSE) %>%
    omopgenerics::recordCohortAttrition(reason = sprintf("Sex: %s", paste(sex, collapse = ", ")))

  message(paste(getDateTime(), "Filtering: inclusionSex() filtering complete"))

  return(tbl)
}

filterInObservationStart <- function(tbl, pregnancyCohortTableName) {
  tbl %>%
    PatientProfiles::addInObservation() %>%
    dplyr::filter(.data$in_observation == 1) %>%
    dplyr::select(-c("in_observation")) %>%
    dplyr::compute(name = pregnancyCohortTableName, temporary = FALSE) %>%
    omopgenerics::recordCohortAttrition(reason = "In observation at pregnancy start date")

  message(paste(getDateTime(), "Filtering: filterInObservationStart() filtering complete"))

  return(tbl)
}

filterInObservationEnd <- function(tbl, pregnancyCohortTableName) {
  tbl %>%
    PatientProfiles::addInObservation(indexDate = "cohort_end_date") %>%
    dplyr::filter(.data$in_observation == 1) %>%
    dplyr::select(-c("in_observation")) %>%
    dplyr::compute(name = pregnancyCohortTableName, temporary = FALSE) %>%
    omopgenerics::recordCohortAttrition(reason = "In observation at pregnancy end date")

  message(paste(getDateTime(), "Filtering: filterInObservationEnd() filtering complete"))

  return(tbl)
}

filterInObservation <- function(table, pregnancyCohortTableName) {
  table %>%
    filterInObservationStart(pregnancyCohortTableName) %>%
    filterInObservationEnd(pregnancyCohortTableName)
}

filterStartEndDate <- function(tbl, pregnancyCohortTableName) {
  tbl %>%
    dplyr::filter(.data$pregnancy_start_date <= .data$pregnancy_end_date) %>%
    dplyr::compute(name = pregnancyCohortTableName, temporary = FALSE) %>%
    omopgenerics::recordCohortAttrition(reason = "Pregnancy start date <= pregnancy end date")

  message(paste(getDateTime(), "Filtering: filterStartEndDate() filtering complete"))

  return(tbl)
}

filterGestationalLength <- function(tbl, nDays_min, nDays_max, pregnancyCohortTableName) {
  tbl %>%
    dplyr::filter(!!CDMConnector::datediff("pregnancy_start_date", "pregnancy_end_date") <= nDays_max) %>%
    dplyr::compute(name = pregnancyCohortTableName, temporary = FALSE) %>%
    omopgenerics::recordCohortAttrition(reason = sprintf("Gestational length <= %s days", nDays_max)) %>%
    dplyr::filter(!!CDMConnector::datediff("pregnancy_start_date", "pregnancy_end_date") >= nDays_min) %>%
    dplyr::compute(name = pregnancyCohortTableName, temporary = FALSE) %>%
    omopgenerics::recordCohortAttrition(reason = sprintf("Gestational length >= %s days ", nDays_min))

  message(paste(getDateTime(), "Filtering: filterGestationalLength() filtering complete"))

  return(tbl)
}

filterMultiplePregnancies <- function(cdm, samePregDiffDates, pregnancyCohortTableName) {

  tbl <- cdm[[pregnancyCohortTableName]]

  # 1 — DB‑safe grouping (no list column)
  grouped_base <- tbl %>%
    dplyr::group_by(
      .data$subject_id,
      .data$pregnancy_start_date,
      .data$pregnancy_end_date
    ) %>%
    dplyr::summarise(
      kept_pregnancy_id = min(.data$pregnancy_id, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::compute()

  # 1b — Collect both the grouped keys and all pregnancy_ids
  grouped_keys <- grouped_base %>% collect()

  all_ids_local <- tbl %>%
    dplyr::select(
      "subject_id",
      "pregnancy_start_date",
      "pregnancy_end_date",
      "pregnancy_id"
    ) %>%
    collect()

  # 1c — Reconstruct your original list column "all_ids"
  grouped <- grouped_keys %>%
    dplyr::group_by(
      subject_id,
      pregnancy_start_date,
      pregnancy_end_date
    ) %>%
    dplyr::mutate(
      all_ids = list(all_ids_local$pregnancy_id[
        all_ids_local$subject_id == .data$subject_id &
          all_ids_local$pregnancy_start_date == .data$pregnancy_start_date &
          all_ids_local$pregnancy_end_date == .data$pregnancy_end_date
      ])
    ) %>%
    dplyr::ungroup()

  # 2 — Extract removed IDs & insert pregnancy_duplicate_map into CDM
  removed_mapping <- grouped %>%
    dplyr::mutate(
      removed_ids = purrr::map2(all_ids, kept_pregnancy_id, ~ setdiff(.x, .y))
    ) %>%
    tidyr::unnest_longer(removed_ids, values_to = "removed_pregnancy_id") %>%
    dplyr::filter(!is.na(removed_pregnancy_id)) %>%
    dplyr::select(!all_ids) %>%
    dplyr::compute()

  cdm <- omopgenerics::insertTable(
    cdm = cdm,
    name = "pregnancy_duplicate_map",
    table = removed_mapping
  )

  # 3 — Keep only the canonical pregnancy IDs without collecting them into R.
  kept_ids <- grouped_base %>%
    dplyr::mutate(pregnancy_id = .data$kept_pregnancy_id) %>%
    dplyr::select("pregnancy_id")

  tbl <- tbl %>%
    dplyr::semi_join(kept_ids, by = dplyr::join_by(pregnancy_id)) %>%
    dplyr::distinct() %>%
    dplyr::compute(name = pregnancyCohortTableName, temporary = FALSE, overwrite = TRUE) %>%
    omopgenerics::recordCohortAttrition(
      reason = "One record per exactly duplicated pregnancy" # reduces identical pregnancy duplicates to just one record
    )

  message(paste(getDateTime(), "Filtering: filterMultiplePregnancies(), identical pregnancy duplicates filtering complete"))

  if (samePregDiffDates == "None") {
    tbl %>%
      dplyr::group_by(.data$subject_id, .data$pregnancy_id) %>%
      dplyr::filter(dplyr::n() == 1) %>%
      dplyr::ungroup() %>%
      dplyr::compute(name = pregnancyCohortTableName, temporary = FALSE, overwrite = TRUE) %>%
      omopgenerics::recordCohortAttrition(
        reason = "Pregnancy ID appears only once" # Removes identical pregnancies with differing dates
      )
  } else if (samePregDiffDates == "Earliest" | samePregDiffDates == "Latest") {
    if (samePregDiffDates == "Earliest") {
      sliceRecord <- dplyr::slice_min
    } else if (samePregDiffDates == "Latest") {
      sliceRecord <- dplyr::slice_max
    }

    tbl %>%
      dplyr::group_by(.data$subject_id, .data$pregnancy_id) %>%
      sliceRecord(.data$pregnancy_start_date, n = 1, with_ties = TRUE) %>% # keep ties if same start date
      dplyr::slice_max(!!CDMConnector::datediff("pregnancy_start_date", "pregnancy_end_date", interval = "day"), n = 1, with_ties = FALSE) %>% # use gest_length as tiebreaker
      dplyr::ungroup() %>%
      dplyr::compute(name = pregnancyCohortTableName, temporary = FALSE, overwrite = TRUE) %>%
      omopgenerics::recordCohortAttrition(reason = sprintf("%s start date for identical pregnancies with differing dates", samePregDiffDates)) # keeping only earliest/latest
  }

  message(paste(getDateTime(), "Filtering: filterMultiplePregnancies(), identical pregnancy with differing dates filtering complete"))

  tbl %>%
    PatientProfiles::addCohortIntersectCount(
      targetCohortTable = pregnancyCohortTableName,
      window = list(c(0, Inf)),
      indexDate = "pregnancy_start_date",
      censorDate = "pregnancy_end_date",
      targetStartDate = "pregnancy_start_date",
      targetEndDate = "pregnancy_end_date",
      nameStyle = "overlap"
    ) %>%
    dplyr::filter(.data$overlap <= 1) %>%
    dplyr::left_join(
      cdm$observation_period %>%
        dplyr::select(
          subject_id = "person_id", "observation_period_start_date", "observation_period_end_date"
        ), by = dplyr::join_by(subject_id)
    ) %>%
    dplyr::filter(
      .data$cohort_start_date >= .data$observation_period_start_date &
        .data$cohort_start_date <= .data$observation_period_end_date
    ) %>%
    dplyr::filter(
      .data$cohort_end_date >= .data$observation_period_start_date &
        .data$cohort_end_date <= .data$observation_period_end_date
    ) %>%
    dplyr::select(!c("observation_period_start_date", "observation_period_end_date")) %>%
    dplyr::compute(name = pregnancyCohortTableName, temporary = FALSE) %>%
    omopgenerics::recordCohortAttrition(reason = "Non-overlapping pregnancy records")

  message(paste(getDateTime(), "Filtering: filterMultiplePregnancies(), overlapping pregnancy records filtering complete"))

  return(cdm)
}

filterStudyPeriodMinMaxStart <- function(tbl, startDate, useMaxStartDate, maxStartDate, maxMessage) {
  if (!is.null(startDate) & isTRUE(useMaxStartDate)) {
    tbl <- tbl %>%
      dplyr::filter(
        .data$pregnancy_start_date >= as.Date(startDate),
        .data$pregnancy_start_date <= maxStartDate
      ) %>%
      omopgenerics::recordCohortAttrition(reason = sprintf("Pregnancy start >= %s and <= %s %s", startDate, maxStartDate, maxMessage))
  }

  return(tbl)
}

filterStudyPeriodMinStart <- function(tbl, startDate, useMaxStartDate) {
  if (!is.null(startDate) & isFALSE(useMaxStartDate)) {
    tbl <- tbl %>%
      dplyr::filter(
        .data$pregnancy_start_date >= as.Date(startDate)
      ) %>%
      omopgenerics::recordCohortAttrition(reason = sprintf("Pregnancy start >= %s", startDate))
  }

  return(tbl)
}

filterStudyPeriodMaxStart <- function(tbl, startDate, useMaxStartDate, maxStartDate, maxMessage) {
  if (is.null(startDate) & isTRUE(useMaxStartDate)) {
    tbl <- tbl %>%
      dplyr::filter(
        .data$pregnancy_start_date <= maxStartDate
      ) %>%
      omopgenerics::recordCohortAttrition(reason = sprintf("Pregnancy start <= %s %s", maxStartDate, maxMessage))
  }

  return(tbl)
}

filterStudyPeriod <- function(tbl, startDate, useMaxStartDate, maxStartDate, endDate, pregnancyCohortTableName) {

  if (is.null(startDate) & is.null(endDate) & isFALSE(useMaxStartDate)) {
    tbl %>%
      omopgenerics::recordCohortAttrition(reason = "Restrictions on pregnancy start and/or end date: NONE")
  }

  # If a maxStartDate should be used, but none has been provided
  if (isTRUE(useMaxStartDate) & is.null(maxStartDate)) {
    cdm <- attr(tbl, "cdm_reference")
    snap <- CDMConnector::snapshot(cdm = cdm)

    maxStartDate <- as.Date(snap$latest_observation_period_end_date) - 365
    maxMessage <- paste0("(end of database - 365 days)") # message for cohort attrition
  } else if (isTRUE(useMaxStartDate) & !is.null(maxStartDate)) {
    maxStartDate <- maxStartDate
    maxMessage <- ""
  }

  tbl <- tbl %>%
    filterStudyPeriodMinMaxStart(startDate, useMaxStartDate, maxStartDate, maxMessage) %>%
    filterStudyPeriodMinStart(startDate, useMaxStartDate) %>%
    filterStudyPeriodMaxStart(startDate, useMaxStartDate, maxStartDate, maxMessage)

  if (!is.null(endDate)) {
    tbl <- tbl %>%
      dplyr::filter(
        .data$pregnancy_end_date <= as.Date(endDate)
      ) %>%
      dplyr::compute(name = pregnancyCohortTableName, temporary = FALSE) %>%
      omopgenerics::recordCohortAttrition(reason = sprintf("Pregnancy end <= %s", endDate))
  }

  message(paste(getDateTime(), "Filtering: filterStudyPeriod() filtering complete"))

  tbl %>%
    dplyr::compute(name = pregnancyCohortTableName, temporary = FALSE)

  # could set tbl <- tbl only for endDate then keep one compute inside !is.null(startDate) and one outside of the if statements!
  # or set tbl <- tbl for both the !is.null() conditions and just keep one compute outside the if

  # Scenarios this covers:
  # 1. Null if statement + compute, works
  # 2. Only non-Null start + compute, works
  # 3. Only non-Null end + compute, works (setting of tbl <- tbl is redundant in this case)
  # 4. non-Null start + non-Null end, works (setting of tbl <- tbl is necessary here to apply then endDate filtering on the already startDate filtered tbl)
}

inclusionCriteria <- function(tbl, minAge, maxAge, sex, startDate, useMaxStartDate, maxStartDate, endDate, outcomeIds, pregnancyCohortTableName) {
  tbl %>%
    inclusionAge(minAge, maxAge, pregnancyCohortTableName) %>%
    inclusionSex(sex, pregnancyCohortTableName) %>%
    filterStudyPeriod(startDate, useMaxStartDate, maxStartDate, endDate, pregnancyCohortTableName) %>%
    filterPregnancyOutcome(outcomeIds, pregnancyCohortTableName)
}

filterPregnancyTable <- function(cdm, minGestationalDuration, maxGestationalDuration, samePregDiffDates, pregnancyCohortTableName, .softValidation) {
  if (isFALSE(.softValidation)) {
    cdm[[pregnancyCohortTableName]] <- cdm[[pregnancyCohortTableName]] %>%
      filterInObservation(pregnancyCohortTableName) %>%
      filterStartEndDate(pregnancyCohortTableName) %>%
      filterGestationalLength(nDays_min = minGestationalDuration, nDays_max = maxGestationalDuration, pregnancyCohortTableName = pregnancyCohortTableName)

    cdm <- filterMultiplePregnancies(cdm, samePregDiffDates, pregnancyCohortTableName)

    cdm[[pregnancyCohortTableName]] <- omopgenerics::newCohortTable(cdm[[pregnancyCohortTableName]])

  } else {

    cdm[[pregnancyCohortTableName]] <- omopgenerics::newCohortTable(cdm[[pregnancyCohortTableName]],
                                                                    .softValidation = TRUE) # don't use omopgenerics .softvalidation either!
  }

  return(cdm)
}

filterPregnancyOutcome <- function(tbl, outcomeIds, pregnancyCohortTableName) {
  if (!is.null(outcomeIds)) {
    outcomeIdsStr <- paste0(outcomeIds, collapse = ",")
    tbl %>%
      dplyr::filter(.data$pregnancy_outcome %in% outcomeIds) %>%
      dplyr::compute(name = pregnancyCohortTableName, temporary = FALSE) %>%
      omopgenerics::recordCohortAttrition(reason = sprintf("Filter pregnancies by outcomeIds %s", outcomeIdsStr))

    message(paste(getDateTime(), "Filtering: filterPregnancyOutcome() filtering complete"))

    return(tbl)
  } else {
    return(tbl)
  }
}

#' createPregnancyCohort
#'
#' Creates the pregnancy cohort from a specified pregnancy extension table (PET) in a specified schema
#'
#' @param cdm (`cdm_reference`) Created with i.e. `CDMConnector::cdmFromCon`.
#' @param petTable (`character(1)`) Name of the Pregnancy Extension Table.
#' @param petSchema (`character(1)`)  Name of the schema where the Pregnancy Extension Table resides
#' @param pregnancyCohortTableName (`character(1)`: `"pregnancy_cohort"`) Name to assign to to pregnancy cohort table
#' @param pregnancyCohortName (`character(1)`: `"pregnancy"`) Name to assign cohort_name in cohort definition set
#' @param samePregDiffDates (`character(1)`: `"None"`) In the case of same subject_id and pregnancy_id, but differing start/end dates, which record to keep? "None" will drop all records, "Earliest" will keep the record with the earliest pregnancy start date, and "latest" will keep the record with the latest start date. For selection of "Earliest" or "Latest", if there is more than one record with that start date, then the record with the greatest gestational duration for that start date will be kept.
#' @param cohortDefinitionID (`numeric(1)`: `101`) Cohort definition id to assign to newly created cohort
#' @param minGestationalDuration (`numeric(1)`: `0`) Minimum gestational duration (days) to include.
#' @param maxGestationalDuration (`numeric(1)`: `308`) Maximum gestational duration (days) to include.
#' @param minAge (`numeric(1)`: `12`) Minimum age to include.
#' @param maxAge (`numeric(1)`: `55`) Maximum age to include.
#' @param startDate (`Date(1)`: `NULL`) Earliest pregnancy start date to include, e.g. as.Date("2001-09-20", "%Y-%m-%d")
#' @param useMaxStartDate (`logical(1)`: `FALSE`) Should an upper limit be used for the start date? Default is FALSE!
#' @param maxStartDate (`Date(1)`: `NULL`) The maximum start date to include when useMaxStartDate is TRUE! If left NULL, maxStartDate will be calculated as end of database - 365.  Otherwise provide a date, e.g. as.Date("2001-09-20", "%Y-%m-%d")
#' @param endDate (`Date(1)`: `NULL`) Latest pregnancy end date to include, e.g as.Date("10/20/21", "%m/%d/%y")
#' @param sex (`character(2)`: `"Female"`) Sexes to include. One of or both `c("Female", "Male")`.
#' @param outcomeIds  (`numeric(n)`: `NULL`) Vector of IDs to filter pregnancy outcomes
#' @param .softValidation (`logical(1)`: `FALSE`) Should a softValidation be done? default = FALSE

#' @note A pregnancy of multiples will be recorded with one pregnancy record
#' - Multiple pregnancies of the same pregnancy_id these will be collapsed to one record.
#' - If a multiples pregnancy with different pregnancy_ids for a birthing parent is recognized, then this will be collapsed to one pregnancy record with the smallest pregnancy_id kept to represent it
#' @note A pregnancy which appears as multiple records with differing dates (same pregnancy_id, different dates) will be dropped
#' @returns (`cdm_reference`) Returns the CDM with the added cohort table.
#'
#' @export
#'
#' @examples
#' if (interactive()) {
#' # Example CDM with a pregnancy extension table
#' path <- system.file("exampleData", package = "PETConnector")
#'
#'cdm <- TestGenerator::patientsCDM(
#'  pathJson = path,
#'  testName = "example_patients",
#'  cdmVersion = "5.4"
#')
#'
#' # Create a pregnancy cohort on default parameters
#'PETConnector::createPregnancyCohort(
#'  cdm = cdm,
#'  petTable = "pregnancy",
#'  petSchema = "main"
#')
#'}
createPregnancyCohort <- function(
    cdm,
    petTable,
    petSchema,
    pregnancyCohortTableName = "pregnancy_cohort",
    pregnancyCohortName = "pregnancy",
    samePregDiffDates = "None",
    cohortDefinitionID = 101,
    minGestationalDuration = 0,
    maxGestationalDuration = 308,
    minAge = 12,
    maxAge = 55,
    startDate = NULL,
    useMaxStartDate = FALSE,
    maxStartDate = NULL,
    endDate = NULL,
    sex = "Female",
    outcomeIds = NULL,
    .softValidation = FALSE) {

  # Check inputs ----
  assertions <- checkmate::makeAssertCollection()

  checkmate::assertClass(x = cdm, classes = "cdm_reference", add = assertions)
  checkmate::assertClass(x = petTable, classes = "character", add = assertions) # don't need to check against names(cdm)
  checkmate::assertClass(x = petSchema, classes = "character", add = assertions) # don't need to check against (attr(cdm, "write_schema")
  checkmate::assertClass(x = pregnancyCohortTableName, classes = "character", add = assertions)
  checkmate::assertClass(x = pregnancyCohortName, classes = "character", add = assertions)
  checkmate::assertNumber(x = cohortDefinitionID, add = assertions)
  checkmate::assertNumber(x = minGestationalDuration, finite = TRUE, add = assertions)
  checkmate::assertNumber(x = maxGestationalDuration, finite = TRUE, add = assertions)
  checkmate::assertNumber(x = minAge, upper = maxAge, finite = TRUE, add = assertions) # shouldn't be larger than provided max age
  checkmate::assertNumber(x = maxAge, lower = minAge, finite = TRUE, add = assertions) # shouldn't be smaller than provided min age
  checkmate::assertDate(x = startDate, len = 1, null.ok = TRUE, add = assertions)
  checkmate::assertLogical(x = useMaxStartDate, len = 1, add = assertions)
  checkmate::assertDate(x = maxStartDate, len = 1, null.ok = TRUE, add = assertions)
  checkmate::assertDate(x = endDate, len = 1, null.ok = TRUE, add = assertions)
  checkmate::assertChoice(x = stringr::str_to_sentence(samePregDiffDates), choices = c("None", "Earliest", "Latest"), null.ok = FALSE, add = assertions)
  checkmate::assertSubset(x = stringr::str_to_sentence(sex), choices = c("Female", "Male"), empty.ok = FALSE, add = assertions) # throw error for null unlike assertChoice
  checkmate::assertNumeric(x = outcomeIds, null.ok = TRUE, add = assertions)
  checkmate::assertLogical(x = .softValidation, len = 1, add = assertions)

  checkmate::reportAssertions(assertions)

  # pregnancy_extension_table ----
  message(paste(getDateTime(), "Attaching pregnancy extension table"))

  cdm <- attachExtensionTable(
    cdm = cdm,
    table = petTable,
    tableSchema = petSchema
  )

  message(paste(getDateTime(), "Pregnancy extension table attached"))

  # pregnancy_cohort table ----
  message(paste(getDateTime(), "Initializing pregnancy cohort table"))

  cdm <- initPregnancyCohort(
    cdm = cdm,
    pregnancyCohortTableName = pregnancyCohortTableName,
    pregnancyCohortName = pregnancyCohortName,
    petTable = petTable,
    cohortDefinitionID = cohortDefinitionID
  )

  message(paste(getDateTime(), "Pregnancy cohort table initialized"))

  message(paste(getDateTime(), "Filtering pregnancy cohort table"))
  cdm <- filterPregnancyTable(
      cdm = cdm,
      minGestationalDuration = minGestationalDuration,
      maxGestationalDuration = maxGestationalDuration,
      samePregDiffDates = stringr::str_to_sentence(samePregDiffDates),
      pregnancyCohortTableName = pregnancyCohortTableName,
      .softValidation = .softValidation # alt to isTRUE(.softValidation) (connection to .softValidation as arg, arg FALSE returns FALSE, arg TRUE returns TRUE)
    )

  cdm[[pregnancyCohortTableName]] <- cdm[[pregnancyCohortTableName]] %>%
    inclusionCriteria(
      minAge = minAge,
      maxAge = maxAge,
      sex = stringr::str_to_sentence(sex),
      startDate = startDate,
      useMaxStartDate = useMaxStartDate,
      maxStartDate = maxStartDate,
      endDate = endDate,
      outcomeIds = outcomeIds,
      pregnancyCohortTableName = pregnancyCohortTableName
    )

  message(paste(getDateTime(), "Pregnancy cohort table filtered"))

  return(cdm)
}
