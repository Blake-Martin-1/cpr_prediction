### Data Prep for PICU Code Database ###
library(readr)
library(readxl)
library(lubridate)
library(dplyr)
library(tidyr)
library(stringr)

raw_adt <- read_csv("/phi/sbi/prospective_data/adt_export_pros_03312026.csv")

adt_df <- raw_adt %>% mutate(picu_adm_date_time = force_tz(intime, tz = "America/Denver"))
adt_df$outtime <- force_tz(adt_df$outtime, tz = "America/Denver")

raw_demo <- read_csv("/phi/sbi/prospective_data/demog_export_pros_03312026.csv")

demo_df <- raw_demo %>% mutate(hosp_adm_date_time = force_tz(hosp_admsn_time, tz = "America/Denver"))
demo_df <- demo_df %>% mutate(hosp_disch_time = na_if(hosp_disch_time, "NULL"), hosp_disch_time = ymd_hms(hosp_disch_time,
                          tz = "America/Denver", quiet = TRUE
                          )
                        )
demo_df$first_picu <- force_tz(demo_df$first_picu, tz = "America/Denver")
demo_df <- demo_df %>% mutate(death_date = na_if(death_date, "NULL")) %>% mutate(death_date = as.Date(death_date))

raw_endo <- read_csv("/phi/sbi/prospective_data/endo_export_pros_03312026.csv")
endo_df <- raw_endo %>% mutate(placement_dttm = force_tz(placement_dttm, "America/Denver"))
endo_df <- endo_df %>% mutate(removal_dttm = na_if(removal_dttm, "NULL")) %>%
                                mutate(removal_dttm = ymd_hms(removal_dttm, tz = "America/Denver"))

raw_codes <- readxl::read_xlsx(path = "/phi/sbi/lucy_files/picu_codes.xlsx")
codes_df <- raw_codes[, c(1:55)]
codes_df <- codes_df %>%
  dplyr::rename_with(~ as.character(unlist(codes_df[1, ]))) %>%
  dplyr::slice(-1)

codes_df <- codes_df %>% rename(pat_mrn_id = `Patient MRN`, dob = `Date of Birth`, arrest_date_time = `Event Date / Time`,
                                code_hosp_adm_date_time = `Date / Time of Patient Admission Definition:  In-Hospital Arrest cases = date/time patient admitted to inpatient service`,
                                event_description = `Brief description of event`)
codes_slim <- codes_df %>% dplyr::select(pat_mrn_id, dob, code_hosp_adm_date_time, arrest_date_time, event_description)

nrow(codes_slim) #234 rows / distinct arrest events
n_distinct(codes_slim$pat_mrn_id) #205 unique patients

raw_flo <- read_csv("/phi/sbi/prospective_data/flo_export_pros_03312026.csv")
flowsheet_df <- raw_flo %>% mutate(recorded_time = force_tz(recorded_time, tz = "America/Denver"))

raw_gcs <- read_csv("/phi/sbi/prospective_data/gcs_export_pros_03312026.csv")
gcs_df <- raw_gcs
colnames(gcs_df) <- str_to_lower(colnames(gcs_df))
gcs_df <- gcs_df %>% mutate(recorded_time = force_tz(recorded_time, tz = "America/Denver"))

raw_lab <- read_csv("/phi/sbi/prospective_data/lab_export_pros_03312026.csv")
labs_df <- raw_lab %>% mutate(order_time = force_tz(order_time, tz = "America/Denver"), specimn_taken_time = force_tz(specimn_taken_time, tz = "America/Denver"),
                              result_time = force_tz(result_time, tz = "America/Denver"))


raw_pressors <- read_csv("/phi/sbi/prospective_data/vasopressor_export_pros_03312026.csv")
pressors_df <- raw_pressors
colnames(pressors_df) <- str_to_lower(colnames(pressors_df))
pressors_df <- pressors_df %>% mutate(taken_time = force_tz(taken_time, tz = "America/Denver"))

raw_vitals <- read_csv("/phi/sbi/prospective_data/vitals_export_pros_03312026.csv")
vitals_df <- raw_vitals %>% mutate(hosp_admsn_time = force_tz(hosp_admsn_time, tz = "America/Denver"), arrival_time = force_tz(arrival_time, tz = "America/Denver"),
                                first_picu_time = force_tz(first_picu_time, tz = "America/Denver"), recorded_time = force_tz(recorded_time, tz = "America/Denver"))

# Split apart BP rows
vitals_df <- vitals_df %>%
  mutate(.original_row = row_number()) %>%
  {
    bind_rows(
      # Keep all non-BP rows unchanged
      filter(., vital_type != "bp") %>%
        mutate(.bp_order = 1L),

      # Split each BP row into separate SBP and DBP rows
      filter(., vital_type == "bp") %>%
        separate(
          meas_value,
          into = c("sbp", "dbp"),
          sep = "/",
          remove = TRUE,
          extra = "warn",
          fill = "right"
        ) %>%
        pivot_longer(
          cols = c(sbp, dbp),
          names_to = ".new_vital_type",
          values_to = "meas_value"
        ) %>%
        mutate(
          vital_type = .new_vital_type,
          disp_name  = .new_vital_type,
          .bp_order  = if_else(.new_vital_type == "sbp", 1L, 2L)
        ) %>%
        dplyr::select(-.new_vital_type)
    )
  } %>%
  arrange(.original_row, .bp_order) %>%
  dplyr::select(-.original_row, -.bp_order)

# Add remainin ids to various dataframes
three_ids <- demo_df %>% dplyr::select(pat_mrn_id, pat_enc_csn_id, hsp_account_id) %>% distinct()

adt_df <- adt_df %>% left_join(three_ids, by = "pat_enc_csn_id") # pat_enc_csn_id num
demo_df # has all three and all numeric
endo_df <- endo_df %>% left_join(three_ids %>% dplyr::select(-pat_mrn_id), by = "hsp_account_id") #just needs csn
flowsheet_df <- flowsheet_df %>% left_join(three_ids %>% dplyr::select(-pat_mrn_id), by = "hsp_account_id") # needs csn
gcs_df <- gcs_df %>% left_join(three_ids %>% dplyr::select(-pat_mrn_id), by = "pat_enc_csn_id") # just needs hsp_account_id
labs_df <- labs_df %>% left_join(three_ids %>% dplyr::select(-pat_mrn_id), by = "hsp_account_id") # just needs csn
pressors_df # has all three IDs
vitals_df <- vitals_df %>% left_join(three_ids %>% dplyr::select(-pat_mrn_id), by = "hsp_account_id")  # just needs csn

# Need to use windows to identify the appropriate csn and hsp_account_id for each arrest in the codes_slim df
# First fix time stamps
codes_slim <- codes_slim %>%
  mutate(
    arrest_date_time = ymd_hm(
      arrest_date_time,
      tz = "America/Denver"
    ),
    code_hosp_adm_date_time = ymd_hm(
      code_hosp_adm_date_time,
      tz = "America/Denver"
    )
  )

# Match each arrest to the hospital encounter whose admission window contains it.
# A missing discharge time represents an encounter that is still open. Keeping a
# row identifier during the join ensures that unmatched arrests remain in the
# result and that the original order of codes_slim is preserved.
attach_arrest_encounter_ids <- function(codes, encounters) {
  required_code_columns <- c("pat_mrn_id", "arrest_date_time")
  required_encounter_columns <- c(
    "pat_mrn_id", "pat_enc_csn_id", "hsp_account_id",
    "hosp_adm_date_time", "hosp_disch_time"
  )

  missing_code_columns <- setdiff(required_code_columns, names(codes))
  missing_encounter_columns <- setdiff(required_encounter_columns, names(encounters))
  if (length(missing_code_columns) > 0 || length(missing_encounter_columns) > 0) {
    stop(
      "Missing required columns: ",
      paste(c(missing_code_columns, missing_encounter_columns), collapse = ", "),
      call. = FALSE
    )
  }

  codes_with_row_id <- codes %>%
    mutate(
      .arrest_row_id = row_number(),
      pat_mrn_id = as.numeric(as.character(pat_mrn_id))
    )

  encounter_windows <- encounters %>%
    transmute(
      pat_mrn_id = as.numeric(as.character(pat_mrn_id)),
      pat_enc_csn_id = as.numeric(as.character(pat_enc_csn_id)),
      hsp_account_id = as.numeric(as.character(hsp_account_id)),
      hosp_adm_date_time,
      hosp_disch_time
    ) %>%
    distinct()

  matches <- codes_with_row_id %>%
    dplyr::select(.arrest_row_id, pat_mrn_id, arrest_date_time) %>%
    inner_join(encounter_windows, by = "pat_mrn_id") %>%
    filter(
      !is.na(arrest_date_time),
      !is.na(hosp_adm_date_time),
      arrest_date_time >= hosp_adm_date_time,
      is.na(hosp_disch_time) | arrest_date_time < hosp_disch_time
    )

  ambiguous_rows <- matches %>%
    count(.arrest_row_id, name = "number_of_matches") %>%
    filter(number_of_matches > 1)
  if (nrow(ambiguous_rows) > 0) {
    stop(
      "Overlapping hospital admission windows matched more than one encounter for ",
      nrow(ambiguous_rows), " arrest row(s).",
      call. = FALSE
    )
  }

  matched_ids <- matches %>%
    dplyr::select(.arrest_row_id, pat_enc_csn_id, hsp_account_id)

  codes_with_row_id %>%
    left_join(matched_ids, by = ".arrest_row_id") %>%
    arrange(.arrest_row_id) %>%
    dplyr::select(-.arrest_row_id)
}

codes_slim <- attach_arrest_encounter_ids(codes_slim, demo_df)

# Now add regular hospital admission time to codes_slim via demo_df
id_and_admit_time <- demo_df %>% dplyr::select(hsp_account_id, hosp_adm_date_time) %>% distinct()

cpr_df <- codes_slim %>% left_join(id_and_admit_time, by = "hsp_account_id")

# Ensure all dataframes have the hospital admission date and time to be able to
# express date/time columns relative to the hospital admission timepoint.
adt_df <- adt_df %>% left_join(id_and_admit_time, by = "hsp_account_id")
demo_df <- demo_df %>% dplyr::select(-hosp_admsn_time) %>% rename(hosp_dc_date_time = hosp_disch_time) # remove extraneous column and fix dc time column name
endo_df <- endo_df %>% left_join(id_and_admit_time, by = "hsp_account_id")
flowsheet_df <- flowsheet_df %>% left_join(id_and_admit_time, by = "hsp_account_id")
gcs_df <- gcs_df %>% left_join(id_and_admit_time, by = "hsp_account_id")
labs_df <- labs_df %>% left_join(id_and_admit_time, by = "hsp_account_id")
pressors_df <- pressors_df %>% left_join(id_and_admit_time, by = "hsp_account_id")
vitals_df <- vitals_df %>% left_join(id_and_admit_time, by = "hsp_account_id")

# Calculate age in years in demo_df
demo_df <- demo_df %>%
  mutate(
    dob = as.Date(dob),

    admission_date = as.Date(
      hosp_adm_date_time,
      tz = "America/Denver"
    ),

    birthday_in_admission_year =
      dob %m+% lubridate::years(
        lubridate::year(admission_date) - lubridate::year(dob)
      ),

    completed_years =
      lubridate::year(admission_date) - lubridate::year(dob) -
      as.integer(admission_date < birthday_in_admission_year),

    last_birthday =
      dob %m+% lubridate::years(completed_years),

    next_birthday =
      dob %m+% lubridate::years(completed_years + 1),

    age_years = round(
      completed_years +
        as.numeric(admission_date - last_birthday) /
        as.numeric(next_birthday - last_birthday),
      digits = 2
    )
  ) %>%
  dplyr::select(
    -birthday_in_admission_year,
    -completed_years,
    -last_birthday,
    -next_birthday
  )

demo_df <- demo_df %>%
  mutate(
    dob = as.Date(dob),
    death_date = as.Date(death_date),

    birthday_in_death_year =
      dob %m+% lubridate::years(
        lubridate::year(death_date) - lubridate::year(dob)
      ),

    completed_years_at_death =
      lubridate::year(death_date) - lubridate::year(dob) -
      as.integer(death_date < birthday_in_death_year),

    last_birthday =
      dob %m+% lubridate::years(completed_years_at_death),

    next_birthday =
      dob %m+% lubridate::years(completed_years_at_death + 1),

    age_at_death_years = round(
      completed_years_at_death +
        as.numeric(death_date - last_birthday) /
        as.numeric(next_birthday - last_birthday),
      digits = 2
    )
  ) %>%
  dplyr::select(
    -birthday_in_death_year,
    -completed_years_at_death,
    -last_birthday,
    -next_birthday
  )


# Replace selected timestamps with numeric minutes since hospital admission.
# difftime operates on the underlying instants, so intervals that cross daylight
# saving time boundaries are calculated correctly. Missing timestamps remain NA.
minutes_since_hospital_admission <- function(data, timestamp_columns) {
  required_columns <- c("hosp_adm_date_time", timestamp_columns)
  missing_columns <- setdiff(required_columns, names(data))
  if (length(missing_columns) > 0) {
    stop(
      "Missing required columns: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }

  non_datetime_columns <- required_columns[
    !vapply(data[required_columns], inherits, logical(1), what = "POSIXct")
  ]
  if (length(non_datetime_columns) > 0) {
    stop(
      "Columns must be POSIXct: ",
      paste(non_datetime_columns, collapse = ", "),
      call. = FALSE
    )
  }

  data %>%
    mutate(
      across(
        all_of(timestamp_columns),
        ~ as.numeric(difftime(.x, hosp_adm_date_time, units = "mins"))
      )
    )
}

adt_safe <- minutes_since_hospital_admission(
  adt_df,
  c("intime", "outtime", "picu_adm_date_time")
)

demo_safe <- minutes_since_hospital_admission(
  demo_df,
  c("hosp_dc_date_time", "first_picu")
)

endo_safe <- minutes_since_hospital_admission(
  endo_df,
  c("placement_dttm", "removal_dttm")
)

flowsheet_safe <- minutes_since_hospital_admission(flowsheet_df, "recorded_time")

gcs_safe <- minutes_since_hospital_admission(gcs_df, "recorded_time")

labs_safe <- minutes_since_hospital_admission(
  labs_df,
  c("order_time", "specimn_taken_time", "result_time")
)

pressors_safe <- minutes_since_hospital_admission(pressors_df, "taken_time")

vitals_safe <- minutes_since_hospital_admission(
  vitals_df,
  c("first_picu_time", "recorded_time")
)

cpr_safe <- minutes_since_hospital_admission(
  cpr_df,
  c("arrest_date_time")
)

# Assign unique identifiers for each pat_enc_csn_id
all_ids_df <- three_ids %>% mutate(study_id = row_number())

# Remove residual date/time columns, add study_id, and remove other patient identifiers
adt_safe <- adt_safe %>% left_join(all_ids_df %>% dplyr::select(hsp_account_id, study_id), by = "hsp_account_id")
cpr_safe <- cpr_safe %>% left_join(all_ids_df %>% dplyr::select(hsp_account_id, study_id), by = "hsp_account_id")
demo_safe <- demo_safe %>% left_join(all_ids_df %>% dplyr::select(hsp_account_id, study_id), by = "hsp_account_id")
endo_safe <- endo_safe %>% left_join(all_ids_df %>% dplyr::select(hsp_account_id, study_id), by = "hsp_account_id")
flowsheet_safe <- flowsheet_safe %>% left_join(all_ids_df %>% dplyr::select(hsp_account_id, study_id), by = "hsp_account_id")
gcs_safe <- gcs_safe %>% left_join(all_ids_df %>% dplyr::select(hsp_account_id, study_id), by = "hsp_account_id")
labs_safe <- labs_safe %>% left_join(all_ids_df %>% dplyr::select(hsp_account_id, study_id), by = "hsp_account_id")
pressors_safe <- pressors_safe %>% left_join(all_ids_df %>% dplyr::select(hsp_account_id, study_id), by = "hsp_account_id")
vitals_safe <- vitals_safe %>% left_join(all_ids_df %>% dplyr::select(hsp_account_id, study_id), by = "hsp_account_id")

adt_safe <- adt_safe %>% dplyr::select(-pat_enc_csn_id, -hsp_account_id, -pat_mrn_id, -hosp_adm_date_time) %>% relocate(study_id)
cpr_safe <- cpr_safe %>% dplyr::select(-pat_enc_csn_id, -hsp_account_id, -pat_mrn_id, -hosp_adm_date_time, -code_hosp_adm_date_time, -dob) %>% relocate(study_id)
demo_safe <- demo_safe %>% dplyr::select(-pat_enc_csn_id, -hsp_account_id, -pat_mrn_id, -hosp_adm_date_time, -dob, -death_date, -admission_date) %>% relocate(study_id)
endo_safe <- endo_safe %>% dplyr::select(-pat_enc_csn_id, -hsp_account_id, -pat_mrn_id, -hosp_adm_date_time) %>% relocate(study_id)
flowsheet_safe <- flowsheet_safe %>% dplyr::select(-pat_enc_csn_id, -hsp_account_id, -pat_mrn_id, -hosp_adm_date_time) %>% relocate(study_id)
gcs_safe <- gcs_safe %>% dplyr::select(-pat_enc_csn_id, -hsp_account_id, -pat_mrn_id, -hosp_adm_date_time) %>% relocate(study_id)
labs_safe <- labs_safe %>% dplyr::select(-pat_enc_csn_id, -hsp_account_id, -pat_mrn_id, -hosp_adm_date_time) %>% relocate(study_id)
pressors_safe <- pressors_safe %>% dplyr::select(-pat_enc_csn_id, -hsp_account_id, -pat_mrn_id, -hosp_adm_date_time, -order_inst) %>% relocate(study_id)
vitals_safe <- vitals_safe %>% dplyr::select(-pat_enc_csn_id, -hsp_account_id, -pat_mrn_id, -hosp_adm_date_time, -hosp_admsn_time, -arrival_time) %>% relocate(study_id)