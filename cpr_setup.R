### Data Prep for PICU Code Database ###
library(readr)
library(readxl)
library(lubridate)
library(dplyr)
library(tidyr)
library(stringr)

raw_adt <- read_csv("/phi/sbi/prospective_data/adt_export_pros_03312026.csv")

adt_df <- raw_adt %>% mutate(picu_adm_date_time = force_tz(intime, tz = "America/Denver"))
adt_dt$outtime <- force_tz(adt_df$outtime, tz = "America/Denver")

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
