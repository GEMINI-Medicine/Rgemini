#' @title
#' Identify complex chronic comorbidities (CCCs) for paediatric encounters
#'
#' @description
#' Identifies CCC categories for paediatric encounters using ICD-10-CA
#' diagnosis codes and Canadian Classification of Health Interventions
#' (CCI) intervention codes.
#'
#' CCC categories are identified by matching encounter-level diagnosis and
#' intervention codes against predefined CCC lookup tables. An optional
#' lookback window can be applied to identify CCCs using codes from previous
#' encounters belonging to the same patient.
#'
#' @param dbcon (`DBIConnection`)\cr
#' A database connection to any GEMINI database.
#'
#' @param cohort (`data.frame` or `data.table`)
#' Cohort table with all relevant encounters of interest, where
#' each row corresponds to a single encounter. Must contain
#' `genc_id` (GEMINI Encounter ID)
#'
#' @param lookback_window (`logical`)
#' Whether to apply a lookback window when identifying CCC
#' categories. Set to `FALSE` as default. The lookback window timeline
#' can be specified using the lookback_window_timeline
#' argument.
#'
#' @param lookback_window_timeline (`numeric`)
#' The number of days to look back from the encounter when identifying
#' CCC categories. Defaults to 730 days (2 years).
#' This argument is only applicable when `lookback_window = TRUE`.
#'
#' @returns `data.table`
#' A `data.table` with the same number of rows as `cohort`, with
#' `genc_id`, `n_ccc_codes` and logical columns for each CCC category:
#' * `ccc_neuro`, for Neurological Impairment;
#' * `ccc_cardio`, for Cardiovascular;
#' * `ccc_respir`, for Respiratory;
#' * `ccc_renuro`, for Renal Urologic;
#' * `ccc_gastro`, for Gastrointestinal;
#' * `ccc_hemimm`, for Hematologic Immunologic;
#' * `ccc_metab`, for Metabolic;
#' * `ccc_congen`, for Congenital;
#' * `ccc_neopl`, for Neoplasms;
#' * `ccc_miscnec`, for Miscellaneous conditions not elsewhere classified
#' Function also returns columns for subcategories under each CCC.
#'
#' @section Warning:
#' When applying a lookback window, the function will return NA for
#' encounters for which the full lookback period is unavailable due
#' to site-specific data limitations.
#'
#' #' @examples
#' \dontrun{
#' drv <- dbDriver("PostgreSQL")
#' dbcon <- DBI::dbConnect(drv,
#'   dbname = "db",
#'   host = "domain_name.ca",
#'   port = 1234,
#'   user = getPass("Enter user: "),
#'   password = getPass("Password: ")
#' )
#' # identify complex chronic comorbidities
#' cohort_dum <- data.table(
#'   genc_id = c(1, 2, 3))
#'
#' # without lookback
#' results <- ccc(dbcon, cohort)
#'
#' # with lookback
#' results <- ccc(dbcon, cohort, lookback_window=TRUE)
#'  }
#'
#' @export
#'

ccc <- function(dbcon,
                cohort,
                lookback_window = FALSE,
                lookback_window_timeline = 730,
                incl_subcategories = FALSE) {
  # input check
  check_input(dbcon, argtype = "DBI")

  check_input(cohort,
    argtype = c("data.table", "data.frame"),
    colnames = c("genc_id")
  )

  cohort <- suppressWarnings(coerce_to_datatable(cohort))
  data(ccc_data, package = "Rgemini")

  # find table names for ipdiagnosis & ipintervention tables
  ipdiagnosis_table <- find_db_tablename(dbcon, "ipdiagnosis", verbose = FALSE)
  ipintervention_table <- find_db_tablename(dbcon, "ipintervention", verbose = FALSE)

  ##### Utility function #####
  # function to match codes to lookup_ccc
  match_codes <- function(codes, lookup_type, lookup = lookup_ccc) {
    # Map code column name for each lookup type
    code_col <- c(ICD10 = "diagnosis_code", CCI = "intervention_code")[[lookup_type]]

    # keep only genc_id and code
    cohort_codes <- codes[, .(genc_id, code = get(code_col))]

    # Only the unique codes need to be matched
    unique_codes <- unique(cohort_codes$code)
    unique_codes <- unique_codes[!is.na(unique_codes)]

    # Restrict the lookup to ICD10 or CCI codes
    lookup <- lookup[code_type == lookup_type]

    # ---- Prefix matching ----
    prefix_lookup <- lookup[match_type == "prefix"]
    prefix_matches <- vector("list", nrow(prefix_lookup))

    for (i in seq_len(nrow(prefix_lookup))) {
      hit <- startsWith(unique_codes, prefix_lookup$prefix_code[i])

      if (any(hit)) {
        prefix_matches[[i]] <- data.table(
          code = unique_codes[hit],
          ccc_category = prefix_lookup$ccc_category[i],
          ccc_subcategory = prefix_lookup$ccc_subcategory[i]
        )
      }
    }

    # ---- Prefix + suffix matching ----
    prefix_suffix_lookup <- lookup[match_type == "prefix_suffix"]
    prefix_suffix_matches <- vector("list", nrow(prefix_suffix_lookup))

    for (i in seq_len(nrow(prefix_suffix_lookup))) {
      pref <- prefix_suffix_lookup$prefix_code[i]
      suff <- prefix_suffix_lookup$suffix_code[i]

      # The suffix should start 3 characters after the prefix
      hit <- startsWith(unique_codes, pref) &
        substr(unique_codes, nchar(pref) + 3L, nchar(pref) + 2L + nchar(suff)) == suff

      if (any(hit)) {
        prefix_suffix_matches[[i]] <- data.table(
          code = unique_codes[hit],
          ccc_category = prefix_suffix_lookup$ccc_category[i],
          ccc_subcategory = prefix_suffix_lookup$ccc_subcategory[i]
        )
      }
    }

    # ---- Regex matching ----
    regex_lookup <- lookup[match_type == "regex"]
    regex_matches <- vector("list", nrow(regex_lookup))

    for (i in seq_len(nrow(regex_lookup))) {
      hit <- grepl(regex_lookup$prefix_code[i], unique_codes)

      if (any(hit)) {
        regex_matches[[i]] <- data.table(
          code = unique_codes[hit],
          ccc_category = regex_lookup$ccc_category[i],
          ccc_subcategory = regex_lookup$ccc_subcategory[i]
        )
      }
    }

    # combine all match types
    code_lookup <- unique(rbindlist(
      c(prefix_matches, prefix_suffix_matches, regex_matches),
      use.names = TRUE
    ))

    # return empty table if no matches
    if (nrow(code_lookup) == 0L) {
      out <- cohort_codes[0L]
      out[, `:=`(ccc_category = character(), ccc_subcategory = character())]
      return(out)
    }

    # join matches back to the encounter-level table
    code_lookup[
      cohort_codes,
      on = "code",
      nomatch = 0L,
      allow.cartesian = TRUE,
      .(genc_id = i.genc_id, code, ccc_category, ccc_subcategory)
    ]
  }

  ##### Part 1: Query ipdiagnosis and ipintervention tables #####

  # initialize vector
  incomplete_data_ids <- cohort[0, genc_id]

  if (lookback_window) { # if lookback window = TRUE

    # get table names and hospital field name
    admdad_table <- find_db_tablename(dbcon, "admdad", verbose = FALSE)
    paeds_der_table <- find_db_tablename(dbcon, "paeds_derived_variables", verbose = FALSE)
    hosp_field <- return_hospital_field(dbcon)

    # write cohort genc_ids to the db and pull relevant information
    temp_table(dbcon, cohort[, .(genc_id)])

    admdad_info <- setDT(dbGetQuery(dbcon, paste0(
      "select genc_id, admit_category, patient_id_hashed, admission_date_time,
              discharge_date_time, ", hosp_field, "
       from ", admdad_table, " a
       where exists (
         select 1
         from rgemini_temp_table t
         where t.genc_id = a.genc_id
       )"
    )))


    # merge admdad_info to the cohort, replacing user supplied columns if there is overlap
    overlap <- setdiff(intersect(names(cohort), names(admdad_info)), "genc_id")
    if (length(overlap)) cohort <- cohort[, !overlap, with = FALSE]
    cohort <- merge(cohort, admdad_info, by = "genc_id", all.x = TRUE)

    # convert date times to correct format
    cohort[, discharge_date_time := as.POSIXct(discharge_date_time)]
    cohort[, admission_date_time := as.POSIXct(admission_date_time)]

    ### Flag encounters where enough lookback data is not present ###
    coverage <- unique(data.table(
      hosp = paeds_coverage[[hosp_field]],
      site_min = lubridate::ymd(paeds_coverage$min_date)
    ))

    setnames(coverage, "hosp", hosp_field)

    # merge hospital availability data with encounters
    cohort <- merge(
      cohort,
      coverage,
      by = hosp_field,
      all.x = TRUE
    )

    # Flag encounters with discharge date before hospital min_date + lookback window time
    lookback_check <- cohort[
      as.Date(discharge_date_time) < site_min + lookback_window_timeline
    ]

    # filter out newborns from flagged encounters
    lookback_check <- lookback_check[admit_category != "N"]

    # drop the first genc_id temp table
    if (DBI::dbExistsTable(dbcon, "rgemini_temp_table")) {
      DBI::dbRemoveTable(dbcon, "rgemini_temp_table")
    }

    # write temp table with genc_ids flagged for incomplete data
    temp_table(dbcon, lookback_check[, .(genc_id)])

    # pull ages for genc_ids that potentially do not have enough lookback data
    ages <- setDT(dbGetQuery(
      dbcon,
      paste(
        "select p.genc_id, p.paeds_age_weeks, p.paeds_age_months
           from", paeds_der_table, " p where exists (
         select 1
         from rgemini_temp_table t
         where t.genc_id = p.genc_id
       )"
      )
    ))

    lookback_check <- merge(lookback_check, ages, by = "genc_id", all.x = TRUE)

    # remove encounter from flagged list if patient estimated DOB is after the site minimum date
    # age in weeks is used to estimate DOB when available with age in months as fallback
    # encounters with paeds_age_weeks 0 are removed from flagged list
    incomplete_data <- lookback_check[{
      estimated_dob <- as.Date(admission_date_time) -
        fifelse(
          !is.na(paeds_age_weeks),
          paeds_age_weeks * 7,
          paeds_age_months * 30.4375
        )
      is.na(estimated_dob) | estimated_dob < site_min
    } & (is.na(paeds_age_weeks) | paeds_age_weeks != 0)]


    # remove encounters flagged as not having enough lookback data from cohort
    # these flagged encounters will have output columns set to NA
    incomplete_data_ids <- unique(incomplete_data$genc_id)
    complete_data <- cohort[!genc_id %in% incomplete_data_ids]

    # Warn user if any encounters have insufficient lookback data
    if (length(incomplete_data_ids) > 0L) {
      warning(
        sprintf(
          paste0(
            "CCCs cannot be computed for %d encounters due to ",
            "insufficient lookback window data. ",
            "Results for these encounters will be NA."
          ),
          length(incomplete_data_ids)
        ),
        call. = FALSE
      )
    }

    # only retain non empty patient_id_hashed
    valid_ids <- unique(complete_data[!patient_id_hashed %in% c("", NA), .(patient_id_hashed)])

    # drop previous temp table
    if (DBI::dbExistsTable(dbcon, "rgemini_temp_table")) {
      DBI::dbRemoveTable(dbcon, "rgemini_temp_table")
    }
    # write temp table with valid cohort patient_id_hashed
    temp_table(dbcon, valid_ids)

    # retrieve all encounters belonging to cohort patients
    lookback_encounters <- setDT(dbGetQuery(
      dbcon,
      paste(
        "select genc_id as historical_genc_id,
              patient_id_hashed,
              discharge_date_time as hist_discharge_date_time
       from", admdad_table, "a
       where exists (
         select 1
         from rgemini_temp_table t
         where t.patient_id_hashed = a.patient_id_hashed
       )"
      )
    ))

    # convert historical discharge date time to correct format
    lookback_encounters[, hist_discharge_date_time :=
      as.POSIXct(hist_discharge_date_time)]

    # merge lookback encounters with original cohort encounters
    lookback_encounters <- merge(
      complete_data[, .(genc_id, patient_id_hashed, discharge_date_time)],
      lookback_encounters,
      by = "patient_id_hashed",
      all.x = TRUE,
      allow.cartesian = TRUE
    )
    # assign genc_ids to encounters missing hist genc_id due to no valid patient_id_hashed
    lookback_encounters[
      is.na(historical_genc_id),
      `:=`(
        historical_genc_id = genc_id,
        hist_discharge_date_time = discharge_date_time
      )
    ]


    # calculate lookback window limit and retain eligible historical encounters
    lookback_encounters[
      ,
      lookback_limit := discharge_date_time -
        lubridate::days(lookback_window_timeline)
    ]

    # lookback encounters should be within the lookback limit and not past the original encounter discharge date
    lookback_encounters <- lookback_encounters[
      hist_discharge_date_time >= lookback_limit &
        hist_discharge_date_time <= discharge_date_time
    ]

    # drop previous temp table
    if (DBI::dbExistsTable(dbcon, "rgemini_temp_table")) {
      DBI::dbRemoveTable(dbcon, "rgemini_temp_table")
    }

    # write temp table with historical genc_ids
    temp_table(
      dbcon,
      unique(lookback_encounters[, .(genc_id = historical_genc_id)])
    )

    # retrieve diagnosis codes using all lookback encounters
    ipdiagnosis <- setDT(dbGetQuery(
      dbcon,
      paste(
        "select d.genc_id as historical_genc_id,
              d.diagnosis_code
       from", ipdiagnosis_table, "d
       where exists (
         select 1
         from rgemini_temp_table t
         where t.genc_id = d.genc_id
       )"
      )
    ))

    # retrieve intervention codes using all lookback encounters
    ipintervention <- setDT(dbGetQuery(
      dbcon,
      paste(
        "select i.genc_id as historical_genc_id,
              i.intervention_code
       from", ipintervention_table, "i
       where exists (
         select 1
         from rgemini_temp_table t
         where t.genc_id = i.genc_id
       )"
      )
    ))


    # match lookback codes back to original cohort encounters
    ipdiagnosis <- merge(
      lookback_encounters[, .(genc_id, historical_genc_id)],
      ipdiagnosis,
      by = "historical_genc_id",
      allow.cartesian = TRUE
    )


    ipintervention <- merge(
      lookback_encounters[, .(genc_id, historical_genc_id)],
      ipintervention,
      by = "historical_genc_id",
      allow.cartesian = TRUE
    )
  } else { # if lookback is FALSE
    # write temp table with cohort genc_ids
    temp_table(dbcon, cohort[, .(genc_id)])

    ipdiagnosis <- setDT(dbGetQuery(
      dbcon,
      paste(
        "select genc_id, diagnosis_code from", ipdiagnosis_table, "d where exists (select 1 from rgemini_temp_table t where t.genc_id=d.genc_id)"
      )
    ))

    ipintervention <- setDT(dbGetQuery(
      dbcon,
      paste(
        "select genc_id, intervention_code from", ipintervention_table, "i where exists (select 1 from rgemini_temp_table t where t.genc_id=i.genc_id)"
      )
    ))
  }

  ##### Part 2: Map ipdiagnosis and ipintervention to ccc categories #####
  dx_ccc <- match_codes(ipdiagnosis, "ICD10")
  int_ccc <- match_codes(ipintervention, "CCI")

  # Combine diagnosis and intervention matches
  all_ccc <- rbindlist(list(dx_ccc, int_ccc), use.names = TRUE)
  all_ccc <- unique(all_ccc)

  ##### Part 3: Clean and format final output #####

  # set order for ccc categories and subcategory columns
  ccc_levels <- sort(unique(lookup_ccc$ccc_category))
  sub_cols <- paste0(ccc_levels, "_subcategory")

  # return empty data frame if all_ccc is empty
  if (nrow(all_ccc) == 0L) {
    ccc_wide <- cohort[, .(genc_id)]
    ccc_wide[, n_ccc_codes := 0L]
    ccc_wide[, (ccc_levels) := FALSE]
    ccc_wide[, (sub_cols) := NA_character_]

    # Set encounters with incomplete lookback data to NA
    output_cols <- setdiff(names(ccc_wide), "genc_id")
    ccc_wide[genc_id %in% incomplete_data_ids, (output_cols) := NA]

    setcolorder(
      ccc_wide,
      c("genc_id", "n_ccc_codes", ccc_levels, sub_cols)
    )
    return(ccc_wide)
  }

  # extract n_ccc_codes per genc_id
  n_codes_dt <- all_ccc[, .(n_ccc_codes = uniqueN(code)), by = genc_id]

  # extract flags for ccc_categories for each genc_id
  flags <- unique(all_ccc[, .(genc_id, ccc_category)])
  flags[, present := TRUE]

  flags_wide <- dcast(
    flags,
    genc_id ~ ccc_category,
    value.var = "present",
    fill = FALSE
  )

  # add any category that did not occur in the data
  missing_flags <- setdiff(ccc_levels, names(flags_wide))
  if (length(missing_flags)) flags_wide[, (missing_flags) := FALSE]


  # extract values for subcategory columns
  sub_long <- unique(
    all_ccc[
      !is.na(ccc_subcategory) & nzchar(ccc_subcategory),
      .(genc_id, ccc_category, ccc_subcategory)
    ]
  )

  sub_agg <- sub_long[
    ,
    .(subcategory = paste(sort(ccc_subcategory), collapse = ", ")),
    by = .(genc_id, ccc_category)
  ]

  sub_wide <- dcast(sub_agg, genc_id ~ ccc_category, value.var = "subcategory")

  # Rename <category> to <category>_subcategory
  cat_cols <- setdiff(names(sub_wide), "genc_id")
  setnames(sub_wide, cat_cols, paste0(cat_cols, "_subcategory"))

  # Add any subcategory column that did not occur in the data
  missing_subs <- setdiff(sub_cols, names(sub_wide))
  if (length(missing_subs)) sub_wide[, (missing_subs) := NA_character_]


  # combine n_ccc_codes, category and subcategory columns
  ccc_wide <- merge(n_codes_dt, flags_wide, by = "genc_id", all.x = TRUE)
  ccc_wide <- merge(ccc_wide, sub_wide, by = "genc_id", all.x = TRUE)


  # Add all encounters from the cohort
  ccc_wide <- merge(cohort[, .(genc_id)], ccc_wide, by = "genc_id", all.x = TRUE)

  ccc_wide[is.na(n_ccc_codes), n_ccc_codes := 0L]
  ccc_wide[
    ,
    (ccc_levels) := lapply(.SD, function(x) fifelse(is.na(x), FALSE, x)),
    .SDcols = ccc_levels
  ]

  # Set column order
  setcolorder(
    ccc_wide,
    c("genc_id", "n_ccc_codes", ccc_levels, sub_cols)
  )


  output_cols <- setdiff(names(ccc_wide), "genc_id")
  ccc_wide[genc_id %in% incomplete_data_ids, (output_cols) := NA]
  return(ccc_wide)
}
