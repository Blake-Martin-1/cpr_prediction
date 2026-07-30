### Data Prep for PICU Code Database ###
library(readr)
library(readxl)
library(lubridate)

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

