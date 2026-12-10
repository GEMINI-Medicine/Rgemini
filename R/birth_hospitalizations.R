#' @title
#' Derive Birth Hospitalizations flag
#'
#' @description
#' Flag encounters corresponding to birth hospitalizations and, optionally,
#' "healthy" birth hospitalizations.
#' A birth hospitalization is an encounter with a paediatric age in weeks of 0
#' (`paeds_age_weeks == 0`) and an admission category of `"N"`
#' (`admit_category == "N"`) in the `admdad` table, and at least one
#' diagnosis code starting with `"Z38"` in the `ipdiagnosis` table. The
#' admission category and diagnosis checks can each be disabled via
#' `admit_category_flag` and `diagnosis_flag`, respectively.
#' A healthy birth hospitalization is a birth hospitalization that
#' additionally meets all enabled "healthy" criteria: no in-hospital death
#' (`discharge_disposition` not in `c("72", "73", "74")`), a `"Z38"`
#' diagnosis code with `diagnosis_type == "M"` (if `healthy_mrdx_flag ==
#' TRUE`), no SCU touchpoint other than NICU Level 1 (`scu_unit_number ==
#' 51`) (if `healthy_scu_flag == TRUE`), and a length of stay of less than
#' `healthy_max_los` days (if `healthy_max_los` is not empty).
#'
#' @param dbcon (`DBIConnection`)\cr
#' A database connection to any GEMINI database.
#'
#' @param cohort (`data.table` or `data.frame`)\cr
#' Table with all relevant encounters of interest, where each row corresponds
#' to a single encounter. Must contain `genc_id`.
#'
#' @param admit_category_flag (`logical`)\cr
#' If `TRUE`, birth hospitalizations include those with
#' `admit_category == "N"`. Defaults to `TRUE`.
#'
#' @param diagnosis_flag (`logical`)\cr
#' If `TRUE`, birth hospitalizations include those with any
#' `diagnosis_code` beginning with `"Z38"`. Defaults to `TRUE`.
#'
#' @param healthy_mrdx_flag (`logical`)\cr
#' If `TRUE`, healthy birth hospitalizations include those with
#' `diagnosis_type` `"M"` and `diagnosis_code` beginning with `"Z38"`.
#' Defaults to `FALSE`.
#'
#' @param healthy_scu_flag (`logical`)\cr
#' If `TRUE`, healthy birth hospitalizations exclude those with any SCU
#' touchpoint, except for NICU Level 1 (`scu_unit_number == 51`). Defaults to
#' `FALSE`.
#'
#' @param healthy_max_los (`integer`)\cr
#' If not empty, healthy birth hospitalizations include those with
#' length-of-stay less than `healthy_max_los` (in days). Defaults to `NA`
#' (no maximum length-of-stay applied).
#'
#' @return (`data.table`)\cr
#' For each unique `genc_id` in the input `cohort`, returns the `genc_id` and
#' two derived logical columns:
#'
#' `birth_hospitalization`:
#' - `TRUE`: `paeds_age_weeks == 0` and `admit_category == "N"`
#'   (if `admit_category_flag == TRUE`) and a `"Z38"` diagnosis code found
#'   (if `diagnosis_flag == TRUE`).
#' - `FALSE`: at least one of the enabled criteria is not met.
#' - `NA`: a required value is missing and the flag cannot be determined
#'   (`paeds_age_weeks` missing, `admit_category` missing while
#'   `admit_category_flag == TRUE`, or no diagnosis codes found for the
#'   encounter while `diagnosis_flag == TRUE`).
#'
#' `healthy_birth_hospitalization`:
#' - `TRUE`: `birth_hospitalization == TRUE` and not in-hospital death
#'   (`discharge_disposition` not in `c("72", "73", "74")`), a `"Z38"`
#'   diagnosis code with `diagnosis_type == "M"` found (if
#'   `healthy_mrdx_flag == TRUE`), no SCU touchpoint other than
#'   `scu_unit_number == 51` (if `healthy_scu_flag == TRUE`), and
#'   length-of-stay less than `healthy_max_los` (if `healthy_max_los` is not
#'   empty).
#' - `FALSE`: at least one of the enabled criteria is not met.
#' - `NA`: `birth_hospitalization` is `NA`, or a required value is missing
#'   and the flag cannot be determined (`discharge_disposition` missing, or
#'   admission/discharge date-time missing while `healthy_max_los` is not
#'   empty).
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # establish a DB connection
#' drv <- dbDriver("PostgreSQL")
#' dbcon <- DBI::dbConnect(drv,
#'   dbname = "db",
#'   host = "domain_name.ca",
#'   port = 1234,
#'   user = "user",
#'   password = getPass("Enter password:")
#' )
#'
#' # flag birth hospitalizations for a cohort of encounters
#' birth_flags <- birth_hospitalizations(
#'   dbcon = dbcon, cohort = cohort,
#'   healthy_mrdx_flag = TRUE,
#'   healthy_scu_flag = TRUE,
#'   healthy_max_los = 3
#' )
#' }
#'
birth_hospitalizations <- function(dbcon,
                                   cohort,
                                   admit_category_flag = TRUE,
                                   diagnosis_flag = TRUE,
                                   healthy_mrdx_flag = FALSE,
                                   healthy_scu_flag = FALSE,
                                   healthy_max_los = NA) {
  ## check that cohort contains genc_ids
  check_input(cohort, c("data.table", "data.frame"), colnames = c("genc_id"))
  ## confirm other inputs are correct
  check_input(admit_category_flag, "logical", length = 1)
  check_input(diagnosis_flag, "logical", length = 1)
  check_input(healthy_mrdx_flag, "logical", length = 1)
  check_input(healthy_scu_flag, "logical", length = 1)
  if (!is.na(healthy_max_los)) {
    check_input(healthy_max_los, "integer", length = 1)
  }
  check_input(dbcon, "DBI")

  ## convert to data.table
  cohort <- coerce_to_datatable(cohort)

  ## create temp table of cohort
  temp_table(dbcon, unique(cohort[, .(genc_id)]))

  ## identify actual DB table names
  ## (HPC datacuts may use `_subset`-suffixed table names)
  ipdiagnosis_table <- find_db_tablename(dbcon, "ipdiagnosis", verbose = FALSE)
  admdad_table <- find_db_tablename(dbcon, "admdad", verbose = FALSE)

  ## pull ipdiagnosis
  ipdiagnosis <- dbGetQuery(
    dbcon,
    paste0(
      "select ip.genc_id, ip.diagnosis_code, ip.diagnosis_type from ",
      ipdiagnosis_table,
      " ip join rgemini_temp_table t on ip.genc_id = t.genc_id"
    )
  ) %>%
    data.table()

  ## pull admdad
  admdad <- dbGetQuery(
    dbcon,
    paste0(
      "select a.genc_id, a.paeds_age_weeks, a.admit_category, ",
      "a.discharge_disposition, a.admission_date_time, a.discharge_date_time ",
      "from ", admdad_table,
      " a join rgemini_temp_table t on a.genc_id = t.genc_id"
    )
  ) %>%
    data.table()

  ## if flagged, pull SCU touchpoints
  ## NICU Level 1 (unit 51) is allowed
  ipscu <- data.table(genc_id = character(), scu_unit_number = character())
  if (healthy_scu_flag == TRUE) {
    ipscu_table <- find_db_tablename(dbcon, "ipscu", verbose = FALSE)

    ipscu <- dbGetQuery(
      dbcon,
      paste0(
        "select distinct s.genc_id, s.scu_unit_number from ", ipscu_table,
        " s join rgemini_temp_table t on s.genc_id = t.genc_id"
      )
    ) %>%
      data.table()
  }

  ## genc_id sets used for the diagnosis criteria
  all_dx_ids <- unique(ipdiagnosis$genc_id)
  z38_ids <- unique(
    ipdiagnosis[
      grepl("^Z38", as.character(diagnosis_code), ignore.case = TRUE),
      genc_id
    ]
  )
  z38_m_ids <- unique(
    ipdiagnosis[
      grepl("^Z38", as.character(diagnosis_code), ignore.case = TRUE) &
        trimws(as.character(diagnosis_type)) == "M",
      genc_id
    ]
  )

  ## genc_ids with a disqualifying SCU touchpoint (any SCU unit other
  ## than NICU Level 1 (51))
  scu_disqualifying_ids <- unique(
    ipscu[
      !scu_unit_number %in%
        c("51"),
      genc_id
    ]
  )

  ## create output table (one row per unique genc_id in the cohort)
  res <- cohort %>%
    distinct(genc_id) %>%
    data.table()

  ## merge in admdad fields (admdad has one row per genc_id; de-duplicate to
  ## avoid any fan-out); encounters without an admdad row get NA fields
  res <- merge(res, unique(admdad), by = "genc_id", all.x = TRUE)

  ## components of the birth_hospitalization flag
  ## (NA if a required value is missing and the criterion cannot be determined)
  comp_age <- ifelse(is.na(res$paeds_age_weeks),
    NA,
    res$paeds_age_weeks == 0
  )

  ## create flags for admit category, if set to true
  ## otherwise all encounters are set to true
  comp_admit_category <- if (admit_category_flag == TRUE) {
    ifelse(is.na(res$admit_category),
      NA,
      trimws(as.character(res$admit_category)) == "N"
    )
  } else {
    rep(TRUE, nrow(res))
  }

  ## create flags for diagnoses, if set to true
  ## otherwise all encounters set to true
  comp_diagnosis <- if (diagnosis_flag == TRUE) {
    ifelse(!res$genc_id %in% all_dx_ids,
      NA, # no diagnosis codes found: flag cannot be determined
      res$genc_id %in% z38_ids
    )
  } else {
    rep(TRUE, nrow(res))
  }

  ## using above lists, create flag for birth_hospitalization
  res[, birth_hospitalization := comp_age & comp_admit_category & comp_diagnosis]

  ## components of the healthy_birth_hospitalization flag
  ## flag if encounter is NOT IN death discharge disposition
  ## codes
  comp_discharge <- ifelse(is.na(res$discharge_disposition),
    NA,
    res$discharge_disposition %ni% c("72", "73", "74")
  )

  ## flag if encounter is in list of genc_id with 
  ## z38 as m-type diagnosis
  comp_mrdx <- if (healthy_mrdx_flag == TRUE) {
    res$genc_id %in% z38_m_ids
  } else {
    rep(TRUE, nrow(res))
  }

  ## flag if encounter appears in genc_id that
  ## have icu touchpoint (excluding Unit no. 51)
  comp_scu <- if (healthy_scu_flag == TRUE) {
    !res$genc_id %in% scu_disqualifying_ids
  } else {
    rep(TRUE, nrow(res))
  }

  ## create flag for max los
  ## first convert admission/discharge date times
  ## take difference in days, compare against the
  ## set limit
  comp_los <- if (!is.na(healthy_max_los)) {
    adm_dt <- convert_dt(res$admission_date_time,
      dt_varname = "admission_date_time"
    )
    dis_dt <- convert_dt(res$discharge_date_time,
      dt_varname = "discharge_date_time"
    )
    los_days <- as.numeric(difftime(dis_dt, adm_dt, units = "days"))
    los_days < healthy_max_los
  } else {
    rep(TRUE, nrow(res))
  }

  ## create healthy birth using births, discharge list, mrdx list
  ## los list
  res[, healthy_birth_hospitalization := birth_hospitalization &
    comp_discharge & comp_mrdx & comp_scu & comp_los]

  ## keep only the output columns
  res <- res[, .(genc_id, birth_hospitalization, healthy_birth_hospitalization)]

  ## output
  return(res)
}
