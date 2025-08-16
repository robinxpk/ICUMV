setwd("/home/icuanalyses")

patient = readRDS("consulting05-2025-mv/data/patient.Rds")
patient_long_robin = readRDS("consulting05-2025-mv/data/patient_long.Rds") |> dplyr::select(study_id, time, event_type)

# only select a small subset of columns for first model fitting
patient = patient |> dplyr::select(
    combined_id,
    hospital_admission_date,
    icu_admission_date,
    mv_start_date,
    mv_discontinued_date,
    icu_discharge_date,
    hospital_discharge_date,
    death_date,
    has_died,
    has_died_in_icu,
    icu_days,
    #sex,
    #age,
    #height,
    #weight,
    #bmi,
)



# -----+++++----- VERIFICATIONS -----+++++-----

# --------------- (1) verify has_died is correctly set up ---------------
# death date NA (i.e. didn't die), but has_died -> should be 0
patient |> dplyr::filter(is.na(death_date), has_died) |> nrow()
# looks good

# death date exists (i.e. died), but has_died not TRUE -> should be 0
patient |> dplyr::filter(!is.na(death_date), !has_died) |> nrow()
# looks good
# --------------- (1) verify has_died is correctly set up ---------------



# --------------- (2) verify has_died_in_icu is correctly set up ---------------
# text-book-definition of has_died_in_icu
# death date exists (i.e. died), was not discharged from ICU
patient |> dplyr::filter(!is.na(death_date), is.na(icu_discharge_date)) |> nrow()                           # A
patient |> dplyr::filter(has_died_in_icu) |> nrow()                                                         # B
# nrows are off by 3 -> investigate A \ B
test_1 = patient |> dplyr::filter((!is.na(death_date) & is.na(icu_discharge_date)), !has_died_in_icu)       # A \ B
# contains 28 rows, i.e. some overlap between the previous two lines' contents
# only contains patients with icu_days > 60 -> censorings -> this is fine
# looks good

# text-book-definition of has_died_in_icu, test now in direct conjunction with has_died_in_icu
# death date exists, was not discharged from ICU, and has_died_in_icu, should be same as has_died_in_icu
patient |> dplyr::filter(!is.na(death_date), is.na(icu_discharge_date), has_died_in_icu) |> nrow()                          # A
patient |> dplyr::filter(has_died_in_icu) |> nrow()                                                                         # B
# is off by 25 -> investigate B \ A
test_2 = patient |> dplyr::filter(has_died_in_icu, !(!is.na(death_date) & is.na(icu_discharge_date) & has_died_in_icu))     # B \ A
# icu_days ranging from 5.2 to 50.5, which initially looks strange
# but turns out that for all instances in test_2 icu_discharge_date == death_date
# -> we decided to make this consistent in load_data.R + test it with an assert check at the end
# looks good

# died in hospital
# death date exists, was discharged from ICU, and has_died_in_icu -> should be 0
patient |> dplyr::filter(!is.na(death_date), !is.na(icu_discharge_date), has_died_in_icu) |> nrow()
# is off by 25
test_3 = patient |> dplyr::filter(!is.na(death_date), !is.na(icu_discharge_date), has_died_in_icu)
# same as (2) test_2
# looks good

# TODO: if resolving the inconsistency detected in (2) test_2 and test_3, run the below again to see if those are still 0, as they rely on NAs in icu_discharge_date

# censored case, never died, never discharged from ICU
# death date NA, icu_discharge_date NA, and has_died_in_icu -> should be 0
patient |> dplyr::filter(is.na(death_date), is.na(icu_discharge_date), has_died_in_icu) |> nrow()
# looks good

# alive patient, never died, was discharged from ICU
# death date NA, was discharged from ICU, and has_died_in_icu -> should be 0
patient |> dplyr::filter(is.na(death_date), !is.na(icu_discharge_date), has_died_in_icu) |> nrow()
# looks good
# --------------- (2) verify has_died_in_icu is correctly set up ---------------



# --------------- (3) verify confusion matrix of has_died, has_died_in_icu is correct ---------------
# only verify has_died + has_died_in_icu, as general set up has already been verified in (1) + (2)

# didn't die, and didn't die in ICU -> should be same as didn't die
patient |> dplyr::filter(!has_died, !has_died_in_icu) |> nrow()
patient |> dplyr::filter(!has_died) |> nrow()
# looks good

# didn't die, but died in ICU -> should be 0
patient |> dplyr::filter(!has_died, has_died_in_icu) |> nrow()
# looks good

# died, but didn't die in ICU -> should be same as died minus died in ICU
patient |> dplyr::filter(has_died, !has_died_in_icu) |> nrow()
(patient |> dplyr::filter(has_died) |> nrow()) - (patient |> dplyr::filter(has_died_in_icu) |> nrow())
# looks good

# died, and died in ICU -> should be same as died in ICU
patient |> dplyr::filter(has_died, has_died_in_icu) |> nrow()
patient |> dplyr::filter(has_died_in_icu) |> nrow()
# looks good
# --------------- (3) verify confusion matrix of has_died, has_died_in_icu is correct ---------------