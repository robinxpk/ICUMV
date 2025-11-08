source("consulting05-2025-mv/code/load_data_config.R")
source("consulting05-2025-mv/code/load_data_functions.R")

patient <- haven::read_sas(paste0(sas_data_path, "patientinfo.sas7bdat"), encoding = sas_encoding) |>
    # Fix colnames
    rename_cols(rename_list = patient_rename_list)
excluded_cols_for_orig_prefix <- c(excluded_cols_for_orig_prefix, patient |> dplyr::select(contains("date")) |> names())
patient <- patient |>
    # Set all inital colnames to orig_* naming convention.
    # We create all relevant variables by ourselves, but these work as backup
    add_orig_prefix(excluded_cols = excluded_cols_for_orig_prefix) |>
    # Fix data encoding
    encode_cols(encoding_triplets = patient_encoding_triplets)

patient <- patient |> dplyr::select(!contains("orig_"))
patient <- remove_timp_stamps_from_date_cols(patient)



# Define test-cases
test_add_censored_columns_no_mv_discontinued_imputation <- function(patient, censor_horizon = 60) {
    # Do not allow any logic to impute dates
    impute <- FALSE

    # Create a base row from which I can derive the necessary cases I would like to test
    base_row <- patient |>
        dplyr::select(!contains("orig_")) |>
        remove_timp_stamps_from_date_cols() |>
        # Reduce whole df to a study ID which contains complete dates
        dplyr::filter(study_id == "2007_10001") |>
        dplyr::select(hospital_admission_date, icu_admission_date, mv_start_date, mv_discontinued_date, icu_discharge_date, hospital_discharge_date, death_date) |>
        dplyr::mutate(
            icu_admission_date = hospital_admission_date,
            mv_start_date = icu_admission_date
        ) |>
        dplyr::mutate(
            true_censored = FALSE,
            true_censored_type1 = FALSE,
            true_censored_type3 = FALSE,
            true_end_of_obs_date = NA,
            true_end_of_obs_event = NA,
            true_end_of_icu_date = NA,
            true_end_of_icu_date = NA,
            true_instant_discharge = FALSE
        )

    patient <- dplyr::bind_rows(
        list(
            ###
            ### --- Censored cases:
            ###
            ### -- Type1
            ### - 60+ days in hospital
            # row_index: 1
            # hosp_admission == icu_admission == mv_start_date -> mv_discontinued_date -> icu_discharge_date -> censored
            base_row |> dplyr::mutate(
                true_censored = TRUE, true_censored_type1 = TRUE,
                true_end_of_obs_date = icu_admission_date + censor_horizon - 1,
                true_end_of_obs_event = "censored_type1",
                true_end_of_icu_date = icu_discharge_date,
                true_end_of_icu_event = "icu_discharge",
                hospital_discharge_date = NA
            ),
            ### - 60+ days on ICU
            # row_index: 2
            # hosp_admission == icu_admission == mv_start_date -> mv_discontinued_date -> censored
            base_row |> dplyr::mutate(
                true_censored = TRUE, true_censored_type1 = TRUE,
                true_end_of_obs_date = icu_admission_date + censor_horizon - 1,
                true_end_of_obs_event = "censored_type1",
                true_end_of_icu_date = icu_admission_date + censor_horizon - 1,
                true_end_of_icu_event = "censored_type1",
                icu_discharge_date = NA, hospital_discharge_date = NA
            ),
            # row_index: 3
            # hosp_admission == icu_admission == mv_start_date -> censored
            base_row |> dplyr::mutate(
                true_censored = TRUE, true_censored_type1 = TRUE,
                true_end_of_obs_date = icu_admission_date + censor_horizon - 1,
                true_end_of_obs_event = "censored_type1",
                true_end_of_icu_date = icu_admission_date + censor_horizon - 1,
                true_end_of_icu_event = "censored_type1",
                mv_discontinued_date = NA, icu_discharge_date = NA, hospital_discharge_date = NA
            ),
            ###
            ### -- Type3
            # For each of the following cases, Wolfgang suggested a solution. However, I think that - statistically - some of these are not really clean
            # Thus, the following depends on if I allow for Wolfgang's solutions or not.
            # If Wolfgang's solutions are not applied, all following cases should be censored of type3
            ### - icu_discharge with mv:yes...
            # Wolfgang suggested to impute the mv_discontinued_date
            # Because we do not have valid data after a certain time point, I would prefer to censor these cases at that time point
            # Thus, make correct case dependent on if I would like Wolfgang's imputation to apply or not
            # row_index: 4
            # ... with hospital discharge within the 60 days
            # hosp_admission == icu_admission == mv_start_date -> icu_discharge_date -> hospital_discharge_date
            base_row |> dplyr::mutate(
                mv_discontinued_date = NA,
                true_censored = TRUE, true_censored_type3 = TRUE,
                true_end_of_obs_date = icu_discharge_date,
                true_end_of_obs_event = "censored_type3",
                true_end_of_icu_date = icu_discharge_date,
                true_end_of_icu_event = "censored_type3"
            ),
            # row_index: 5
            # ... with death within the 60 days
            # hosp_admission == icu_admission == mv_start_date -> icu_discharge_date -> death_date
            base_row |> dplyr::mutate(
                mv_discontinued_date = NA, death_date = hospital_discharge_date, hospital_discharge_date = NA,
                true_censored = TRUE, true_censored_type3 = TRUE,
                true_end_of_obs_date = icu_discharge_date,
                true_end_of_obs_event = "censored_type3",
                true_end_of_icu_date = icu_discharge_date,
                true_end_of_icu_event = "censored_type3"
            ),
            # row_index: 6
            # ... with no event in 60 days (i.e. would be censored type1, but is type3 bc mv:yes -> icu_discharge)
            # hosp_admission == icu_admission == mv_start_date -> icu_discharge_date -> 60+ days
            base_row |> dplyr::mutate(
                mv_discontinued_date = NA,
                true_censored = TRUE, true_censored_type3 = TRUE,
                true_end_of_obs_date = icu_discharge_date,
                true_end_of_obs_event = "censored_type3",
                true_end_of_icu_date = icu_discharge_date,
                true_end_of_icu_event = "censored_type3",
            ),
            # row_index: 7
            ### - icu_discharge_date == hospital_discharge_date...
            # ... with mv:yes -> icu_discharge_date == hospital_discharge_date
            base_row |> dplyr::mutate(
                mv_discontinued_date = NA, icu_discharge_date = hospital_discharge_date,
                true_censored = TRUE, true_censored_type3 = TRUE,
                true_end_of_obs_date = icu_discharge_date,
                true_end_of_obs_event = "censored_type3",
                true_end_of_icu_date = icu_discharge_date,
                true_end_of_icu_event = "censored_type3",
                true_instant_discharge = TRUE
            ),
            # row_index: 8
            # ... with mv:yes -> mv:no -> icu_discharge_date == hospital_discharge_date
            base_row |> dplyr::mutate(
                # Wolfgang suggested considering these as discharged alive.
                # Statitically, I would say these are censored. Thus, make correct case dependent on if I would like Wolfgang's logic to apply or not
                mv_discontinued_date = NA, icu_discharge_date = hospital_discharge_date,
                true_censored = TRUE, true_censored_type3 = TRUE,
                true_end_of_obs_date = icu_discharge_date,
                true_end_of_obs_event = "censored_type3",
                true_end_of_icu_date = icu_discharge_date,
                true_end_of_icu_event = "censored_type3",
                true_instant_discharge = TRUE
            ),
            ###
            ###
            ### --- Uncensored cases:
            # row_index: 9
            # hosp_admission == icu_admission == mv_start_date -> mv_discontinued_date -> icu_discharge_date -> hospital_discharge_date
            base_row |> dplyr::mutate(
                true_end_of_obs_date = hospital_discharge_date,
                true_end_of_obs_event = "hospital_discharge",
                true_end_of_icu_date = icu_discharge_date,
                true_end_of_icu_event = "icu_discharge"
            ),
            # row_index: 10
            # hosp_admission == icu_admission == mv_start_date -> mv_discontinued_date -> icu_discharge_date -> death
            base_row |> dplyr::mutate(
                death_date = hospital_discharge_date, hospital_discharge_date = NA,
                true_end_of_obs_date = death_date,
                true_end_of_obs_event = "death",
                true_end_of_icu_date = icu_discharge_date,
                true_end_of_icu_event = "icu_discharge"
            ),
            # row_index: 11
            # hosp_admission == icu_admission == mv_start_date -> mv_discontinued_date -> death
            base_row |> dplyr::mutate(
                death_date = icu_discharge_date, icu_discharge_date = NA, hospital_discharge_date = NA,
                true_end_of_obs_date = death_date,
                true_end_of_obs_event = "death",
                true_end_of_icu_date = death_date,
                true_end_of_icu_event = "death"
            ),
            # row_index: 12
            # hosp_admission == icu_admission == mv_start_date -> death
            base_row |> dplyr::mutate(
                death_date = mv_discontinued_date, mv_discontinued_date = NA, icu_discharge_date = NA, hospital_discharge_date = NA,
                true_end_of_obs_date = death_date,
                true_end_of_obs_event = "death",
                true_end_of_icu_date = death_date,
                true_end_of_icu_event = "death"
            ),
            ###
            ### Odd cases:
            # row_index: 13
            # hosp_admission -> icu_admission -> mv_start -> mv_discontinued == icu_discharge == hospital_discharge == death -----> death removes all other events
            patient |>
                dplyr::filter(study_id == "2007_17801") |>
                dplyr::select(hospital_admission_date, icu_admission_date, mv_start_date, mv_discontinued_date, icu_discharge_date, hospital_discharge_date, death_date) |>
                dplyr::mutate(
                    true_censored = FALSE, true_censored_type1 = FALSE, true_censored_type3 = FALSE, true_instant_discharge = FALSE,
                    true_end_of_obs_date = death_date,
                    true_end_of_obs_event = "death",
                    true_end_of_icu_date = death_date,
                    true_end_of_icu_event = "death"
                )
        )
    ) |>
        dplyr::mutate(
            study_id = as.factor(dplyr::row_number()),
            .before = 1
        )
    patient <- add_censored_columns(patient, censor_horizon, impute = impute)

    testthat::test_that(
        "CENSORED works properly",
        {
            testthat::expect_true(all(patient$censored == patient$true_censored))
        }
    )

    testthat::test_that(
        "CENSORED_TYPE1 works properly",
        {
            testthat::expect_true(all(patient$censored_type1 == patient$true_censored_type1))
        }
    )

    testthat::test_that(
        "CENSORED_TYPE3 works properly",
        {
            testthat::expect_true(all(patient$censored_type3 == patient$true_censored_type3))
        }
    )

    testthat::test_that(
        "END_OF_OBS_EVENT works properly",
        {
            testthat::expect_true(all(patient$end_of_obs_event == patient$true_end_of_obs_event))
        }
    )

    testthat::test_that(
        "END_OF_OBS_DATE works properly",
        {
            testthat::expect_true(all(patient$end_of_obs_date == patient$true_end_of_obs_date))
        }
    )

    testthat::test_that(
        "END_OF_ICU_EVENT works properly",
        {
            testthat::expect_true(all(patient$end_of_icu_event == patient$true_end_of_icu_event))
        }
    )

    testthat::test_that(
        "END_OF_ICU_DATE works properly",
        {
            testthat::expect_true(all(patient$end_of_icu_date == patient$true_end_of_icu_date))
        }
    )

    testthat::test_that(
        "INSTANT_DISCHARGE works properly",
        {
            testthat::expect_true(all(patient$instant_discharge == patient$true_instant_discharge))
        }
    )
}

test_add_days <- function(patient, impute, censor_horizon = 60) {
    base_row <- patient |>
        dplyr::select(!contains("orig_")) |>
        remove_timp_stamps_from_date_cols() |>
        # Reduce whole df to a study ID which contains complete dates
        dplyr::filter(study_id == "2007_10001") |>
        dplyr::select(hospital_admission_date, icu_admission_date, mv_start_date, mv_discontinued_date, icu_discharge_date, hospital_discharge_date, death_date) |>
        dplyr::mutate(
            icu_admission_date = hospital_admission_date,
            mv_start_date = icu_admission_date
        ) |>
        dplyr::mutate(
            true_hospital_days = NA,
            true_icu_days = NA
        )


    patient <- dplyr::bind_rows(
        list(
            ###
            ### --- Censored cases:
            ###
            ### -- Type1
            ### - 60+ days in hospital
            # row_index: 1
            # hosp_admission == icu_admission == mv_start_date -> mv_discontinued_date -> icu_discharge_date -> censored
            base_row |> dplyr::mutate(
                hospital_discharge_date = NA,
                true_hospital_days = censor_horizon,
                true_icu_days = as.numeric(difftime(icu_discharge_date, icu_admission_date, units = "days")) + 1
            ),
            ### - 60+ days on ICU
            # row_index: 2
            # hosp_admission == icu_admission == mv_start_date -> mv_discontinued_date -> censored
            base_row |> dplyr::mutate(
                icu_discharge_date = NA, hospital_discharge_date = NA,
                true_hospital_days = censor_horizon,
                true_icu_days = censor_horizon
            ),
            # row_index: 3
            # hosp_admission == icu_admission == mv_start_date -> censored
            base_row |> dplyr::mutate(
                mv_discontinued_date = NA, icu_discharge_date = NA, hospital_discharge_date = NA,
                true_hospital_days = censor_horizon,
                true_icu_days = censor_horizon
            ),
            ###
            ### -- Type3
            # For each of the following cases, Wolfgang suggested a solution. However, I think that - statistically - some of these are not really clean
            # Thus, the following depends on if I allow for Wolfgang's solutions or not.
            # If Wolfgang's solutions are not applied, all following cases should be censored of type3
            ### - icu_discharge with mv:yes...
            # Wolfgang suggested to impute the mv_discontinued_date
            # Because we do not have valid data after a certain time point, I would prefer to censor these cases at that time point
            # Thus, make correct case dependent on if I would like Wolfgang's imputation to apply or not
            # row_index: 4
            # ... with hospital discharge within the 60 days
            # hosp_admission == icu_admission == mv_start_date -> icu_discharge_date -> hospital_discharge_date
            base_row |> dplyr::mutate(
                mv_discontinued_date = NA,
                true_hospital_days = as.numeric(difftime(icu_discharge_date, icu_admission_date, units = "days")) + 1,
                true_icu_days = as.numeric(difftime(icu_discharge_date, icu_admission_date, units = "days")) + 1
            ),
            # row_index: 5
            # ... with death within the 60 days
            # hosp_admission == icu_admission == mv_start_date -> icu_discharge_date -> death_date
            base_row |> dplyr::mutate(
                mv_discontinued_date = NA, death_date = hospital_discharge_date, hospital_discharge_date = NA,
                true_hospital_days = as.numeric(difftime(icu_discharge_date, icu_admission_date, units = "days")) + 1,
                true_icu_days = as.numeric(difftime(icu_discharge_date, icu_admission_date, units = "days")) + 1
            ),
            # row_index: 6
            # ... with no event in 60 days (i.e. would be censored type1, but is type3 bc mv:yes -> icu_discharge)
            # hosp_admission == icu_admission == mv_start_date -> icu_discharge_date -> 60+ days
            base_row |> dplyr::mutate(
                mv_discontinued_date = NA,
                true_hospital_days = as.numeric(difftime(icu_discharge_date, icu_admission_date, units = "days")) + 1,
                true_icu_days = as.numeric(difftime(icu_discharge_date, icu_admission_date, units = "days")) + 1
            ),
            # row_index: 7
            ### - icu_discharge_date == hospital_discharge_date...
            # ... with mv:yes -> icu_discharge_date == hospital_discharge_date
            base_row |> dplyr::mutate(
                mv_discontinued_date = NA, icu_discharge_date = hospital_discharge_date,
                true_hospital_days = as.numeric(difftime(icu_discharge_date, icu_admission_date, units = "days")) + 1,
                true_icu_days = as.numeric(difftime(icu_discharge_date, icu_admission_date, units = "days")) + 1
            ),
            # row_index: 8
            # ... with mv:yes -> mv:no -> icu_discharge_date == hospital_discharge_date
            base_row |> dplyr::mutate(
                # Wolfgang suggested considering these as discharged alive.
                # Statitically, I would say these are censored. Thus, make correct case dependent on if I would like Wolfgang's logic to apply or not
                mv_discontinued_date = NA, icu_discharge_date = hospital_discharge_date,
                true_hospital_days = as.numeric(difftime(icu_discharge_date, icu_admission_date, units = "days")) + 1,
                true_icu_days = as.numeric(difftime(icu_discharge_date, icu_admission_date, units = "days")) + 1
            ),

            ###
            ###
            ### --- Uncensored cases:
            # row_index: 9
            # hosp_admission == icu_admission == mv_start_date -> mv_discontinued_date -> icu_discharge_date -> hospital_discharge_date
            base_row |> dplyr::mutate(
                true_hospital_days = as.numeric(difftime(hospital_discharge_date, icu_admission_date, units = "days")) + 1,
                true_icu_days = as.numeric(difftime(icu_discharge_date, icu_admission_date, units = "days")) + 1
            ),
            # row_index: 10
            # hosp_admission == icu_admission == mv_start_date -> mv_discontinued_date -> icu_discharge_date -> death
            base_row |> dplyr::mutate(
                death_date = hospital_discharge_date, hospital_discharge_date = NA,
                true_hospital_days = as.numeric(difftime(death_date, icu_admission_date, units = "days")) + 1,
                true_icu_days = as.numeric(difftime(icu_discharge_date, icu_admission_date, units = "days")) + 1
            ),
            # row_index: 11
            # hosp_admission == icu_admission == mv_start_date -> mv_discontinued_date -> death
            base_row |> dplyr::mutate(
                death_date = icu_discharge_date, icu_discharge_date = NA, hospital_discharge_date = NA,
                true_hospital_days = as.numeric(difftime(death_date, icu_admission_date, units = "days")) + 1,
                true_icu_days = as.numeric(difftime(death_date, icu_admission_date, units = "days")) + 1
            ),
            # row_index: 12
            # hosp_admission == icu_admission == mv_start_date -> death
            base_row |> dplyr::mutate(
                death_date = mv_discontinued_date, mv_discontinued_date = NA, icu_discharge_date = NA, hospital_discharge_date = NA,
                true_hospital_days = as.numeric(difftime(death_date, icu_admission_date, units = "days")) + 1,
                true_icu_days = as.numeric(difftime(death_date, icu_admission_date, units = "days")) + 1
            ),
            ###
            ### Odd cases:
            # row_index: 13
            # ... with: hospital_admission -> icu_admission == mv_start -> mv_discontinued -> icu_discharge == hospital_discharge
            patient |>
                dplyr::filter(study_id == "2008_31105") |>
                dplyr::select(hospital_admission_date, icu_admission_date, mv_start_date, mv_discontinued_date, icu_discharge_date, hospital_discharge_date, death_date) |>
                dplyr::mutate(
                    true_hospital_days = 60,
                    true_icu_days = 60
                ),
            patient |> dplyr::filter(study_id == "2008_43905") |> dplyr::select(hospital_admission_date, icu_admission_date, mv_start_date, mv_discontinued_date, icu_discharge_date, hospital_discharge_date, death_date) |>
                dplyr::mutate(
                    true_hospital_days = 60,
                    true_icu_days = 60
                )
        )
    ) |>
        dplyr::mutate(
            study_id = as.factor(dplyr::row_number()),
            .before = 1
        )

    patient <- patient |>
        add_censored_columns(censor_horizon, impute = impute) |>
        impute_mv_discontinued_dates(impute = impute) |>
        add_days()

    testthat::test_that(
        "HOSPITAL_DAYS works properly",
        {
            testthat::expect_true(all(patient$hospital_days == patient$true_hospital_days))
        }
    )

    testthat::test_that(
        "ICU_DAYS works properly",
        {
            testthat::expect_true(all(patient$icu_days == patient$true_icu_days))
        }
    )
}

test_add_booleans <- function(patient, impute, censor_horizon = 60) {
    base_row <- patient |>
        dplyr::select(!contains("orig_")) |>
        remove_timp_stamps_from_date_cols() |>
        # Reduce whole df to a study ID which contains complete dates
        dplyr::filter(study_id == "2007_10001") |>
        dplyr::select(hospital_admission_date, icu_admission_date, mv_start_date, mv_discontinued_date, icu_discharge_date, hospital_discharge_date, death_date) |>
        dplyr::mutate(
            icu_admission_date = hospital_admission_date,
            mv_start_date = icu_admission_date
        ) |>
        dplyr::mutate(
            true_has_died = FALSE,
            true_has_died_in_icu = FALSE,
            true_has_mv = FALSE,
            true_has_mv_before_icu = FALSE,
            true_mv_start_date = NA,
            true_mv_duration = 0
        )

    patient <- dplyr::bind_rows(
        list(
            ###
            ### --- Censored cases:
            ###
            ### -- Type1
            ### - 60+ days in hospital
            # row_index: 1
            # hosp_admission == icu_admission == mv_start_date -> mv_discontinued_date -> icu_discharge_date -> censored
            base_row |> dplyr::mutate(
                hospital_discharge_date = NA,
                true_has_died = FALSE,
                true_has_died_in_icu = FALSE,
                true_has_mv = TRUE,
                true_has_mv_before_icu = FALSE,
                true_mv_start_date = mv_start_date,
                true_mv_duration = as.numeric(difftime(mv_discontinued_date, mv_start_date, units = "days")) + 1
            ),
            ### - 60 + days in hospital, but had MV before icu_admission
            # row_index: 2
            # hosp_admission -> mv_start_date -> icu_admission -> mv_discontinued_date -> icu_discharge_date -> censored
            base_row |> dplyr::mutate(
                hospital_admission_date = hospital_admission_date - 2, mv_start_date = mv_start_date - 1, hospital_discharge_date = NA,
                true_has_died = FALSE,
                true_has_died_in_icu = FALSE,
                true_has_mv = TRUE,
                true_has_mv_before_icu = TRUE,
                true_mv_start_date = icu_admission_date,
                true_mv_duration = as.numeric(difftime(mv_discontinued_date, icu_admission_date, units = "days")) + 1
            ),
            ### - 60 + days in hospital, but had MV before icu_admission
            # row_index: 3
            # mv_start_date == NA; hosp_admission == icu_admission -> mv_discontinued_date -> icu_discharge_date -> censored
            base_row |> dplyr::mutate(
                mv_start_date = NA, hospital_discharge_date = NA,
                true_has_died = FALSE,
                true_has_died_in_icu = FALSE,
                true_has_mv = TRUE,
                true_has_mv_before_icu = FALSE,
                true_mv_start_date = icu_admission_date,
                true_mv_duration = as.numeric(difftime(mv_discontinued_date, icu_admission_date, units = "days")) + 1
            ),
            ### - 60+ days in hospital, but never received MV
            # row_index: 4
            # hosp_admission == icu_admission -> icu_discharge_date -> censored
            base_row |> dplyr::mutate(
                mv_start_date = NA, mv_discontinued_date = NA, hospital_discharge_date = NA,
                true_has_died = FALSE,
                true_has_died_in_icu = FALSE,
                true_has_mv = FALSE,
                true_has_mv_before_icu = FALSE,
                true_mv_start_date = NA,
                true_mv_duration = 0
            ),
            ### - 60+ days on ICU
            # row_index: 5
            # hosp_admission == icu_admission == mv_start_date -> mv_discontinued_date -> censored
            base_row |> dplyr::mutate(
                icu_discharge_date = NA, hospital_discharge_date = NA,
                true_has_died = FALSE,
                true_has_died_in_icu = FALSE,
                true_has_mv = TRUE,
                true_has_mv_before_icu = FALSE,
                true_mv_start_date = mv_start_date,
                true_mv_duration = as.numeric(difftime(mv_discontinued_date, mv_start_date, units = "days")) + 1
            ),
            ### - 60+ days on ICU, but MV before entering icu
            # row_index: 6
            # hosp_admission -> mv_start_date ->  icu_admission -> mv_discontinued_date -> censored
            base_row |> dplyr::mutate(
                hospital_admission_date = hospital_admission_date - 2, mv_start_date = mv_start_date - 1, icu_discharge_date = NA, hospital_discharge_date = NA,
                true_has_died = FALSE,
                true_has_died_in_icu = FALSE,
                true_has_mv = TRUE,
                true_has_mv_before_icu = TRUE,
                true_mv_start_date = icu_admission_date,
                true_mv_duration = as.numeric(difftime(mv_discontinued_date, true_mv_start_date, units = "days")) + 1
            ),
            # row_index: 7
            # hosp_admission == icu_admission == mv_start_date -> censored
            base_row |> dplyr::mutate(
                mv_discontinued_date = NA, icu_discharge_date = NA, hospital_discharge_date = NA,
                true_has_died = FALSE,
                true_has_died_in_icu = FALSE,
                true_has_mv = TRUE,
                true_has_mv_before_icu = FALSE,
                true_mv_start_date = mv_start_date,
                true_mv_duration = as.numeric(difftime(icu_admission_date + censor_horizon - 1, true_mv_start_date, units = "days")) + 1
            ),
            ### - 60+ days on ICU, but never received MV
            # row_index: 8
            # hosp_admission == icu_admission -> censored
            base_row |> dplyr::mutate(
                mv_start_date = NA, mv_discontinued_date = NA, icu_discharge_date = NA, hospital_discharge_date = NA,
                true_has_died = FALSE,
                true_has_died_in_icu = FALSE,
                true_has_mv = FALSE,
                true_has_mv_before_icu = FALSE,
                true_mv_start_date = NA,
                true_mv_duration = 0
            ),
            ###
            ### -- Type3
            ### - icu_discharge with mv:yes...
            # row_index: 9
            # ... with hospital discharge within the 60 days
            # hosp_admission == icu_admission == mv_start_date -> icu_discharge_date -> hospital_discharge_date
            base_row |> dplyr::mutate(
                mv_discontinued_date = NA,
                true_has_died = FALSE,
                true_has_died_in_icu = FALSE,
                true_has_mv = TRUE,
                true_has_mv_before_icu = FALSE,
                true_mv_start_date = mv_start_date,
                true_mv_duration = as.numeric(difftime(icu_discharge_date, true_mv_start_date, units = "days")) + 1
            ),
            # row_index: 10
            # ... with death within the 60 days
            # hosp_admission == icu_admission == mv_start_date -> icu_discharge_date -> death_date
            base_row |> dplyr::mutate(
                mv_discontinued_date = NA, death_date = hospital_discharge_date, hospital_discharge_date = NA,
                true_has_died = FALSE, # Bc censored of type3 before
                true_has_died_in_icu = FALSE,
                true_has_mv = TRUE,
                true_has_mv_before_icu = FALSE,
                true_mv_start_date = mv_start_date,
                true_mv_duration = as.numeric(difftime(icu_discharge_date, true_mv_start_date, units = "days")) + 1
            ),
            # row_index: 11
            # ... with no event in 60 days (i.e. would be censored type1, but is type3 bc mv:yes -> icu_discharge)
            # hosp_admission == icu_admission == mv_start_date -> icu_discharge_date -> 60+ days
            base_row |> dplyr::mutate(
                mv_discontinued_date = NA,
                true_has_died = FALSE,
                true_has_died_in_icu = FALSE,
                true_has_mv = TRUE,
                true_has_mv_before_icu = FALSE,
                true_mv_start_date = mv_start_date,
                true_mv_duration = as.numeric(difftime(icu_discharge_date, true_mv_start_date, units = "days")) + 1
            ),
            # row_index: 12 -- mv_start_date before icu with type3 censoring
            # hosp_admission -> mv_start_date -> icu_admission -> icu_discharge_date -> 60+ days
            base_row |> dplyr::mutate(
                hospital_admission_date = hospital_admission_date - 2, mv_start_date = mv_start_date - 1, mv_discontinued_date = NA,
                true_has_died = FALSE,
                true_has_died_in_icu = FALSE,
                true_has_mv = TRUE,
                true_has_mv_before_icu = TRUE,
                true_mv_start_date = icu_admission_date,
                true_mv_duration = as.numeric(difftime(icu_discharge_date, true_mv_start_date, units = "days")) + 1
            ),
            # row_index: 13
            ### - icu_discharge_date == hospital_discharge_date...
            # ... with mv:yes -> icu_discharge_date == hospital_discharge_date
            base_row |> dplyr::mutate(
                mv_discontinued_date = NA, icu_discharge_date = hospital_discharge_date,
                true_has_died = FALSE,
                true_has_died_in_icu = FALSE,
                true_has_mv = TRUE,
                true_has_mv_before_icu = FALSE,
                true_mv_start_date = icu_admission_date,
                true_mv_duration = as.numeric(difftime(icu_discharge_date, true_mv_start_date, units = "days")) + 1
            ),
            # row_index: 14
            # ... with mv:yes -> mv:no -> icu_discharge_date == hospital_discharge_date
            base_row |> dplyr::mutate(
                # Wolfgang suggested considering these as discharged alive.
                # Statitically, I would say these are censored. Thus, make correct case dependent on if I would like Wolfgang's logic to apply or not
                icu_discharge_date = hospital_discharge_date,
                true_has_died = FALSE,
                true_has_died_in_icu = FALSE,
                true_has_mv = TRUE,
                true_has_mv_before_icu = FALSE,
                true_mv_start_date = mv_start_date,
                true_mv_duration = as.numeric(difftime(mv_discontinued_date, true_mv_start_date, units = "days")) + 1
            ),
            # row_index: 15
            # ... with patient never having received MV:
            # hosp_admission == icu_admission --> icu_discharge_date == hospital_discharge_date
            base_row |> dplyr::mutate(
                mv_start_date = NA, mv_discontinued_date = NA, icu_discharge_date = hospital_discharge_date,
                true_has_died = FALSE,
                true_has_died_in_icu = FALSE,
                true_has_mv = FALSE,
                true_has_mv_before_icu = FALSE,
                true_mv_start_date = NA,
                true_mv_duration = 0
            ),
            ###
            ###
            ### --- Uncensored cases:
            # row_index: 16
            # hosp_admission == icu_admission == mv_start_date -> mv_discontinued_date -> icu_discharge_date -> hospital_discharge_date
            base_row |> dplyr::mutate(
                true_has_died = FALSE,
                true_has_died_in_icu = FALSE,
                true_has_mv = TRUE,
                true_has_mv_before_icu = FALSE,
                true_mv_start_date = mv_start_date,
                true_mv_duration = as.numeric(difftime(mv_discontinued_date, true_mv_start_date, units = "days")) + 1
            ),
            # row_index: 17
            # hosp_admission -> mv_start_date -> icu_admission -> mv_discontinued_date -> icu_discharge_date -> hospital_discharge_date
            base_row |> dplyr::mutate(
                hospital_admission_date = hospital_admission_date - 2, mv_start_date = mv_start_date - 1,
                true_has_died = FALSE,
                true_has_died_in_icu = FALSE,
                true_has_mv = TRUE,
                true_has_mv_before_icu = TRUE,
                true_mv_start_date = icu_admission_date,
                true_mv_duration = as.numeric(difftime(mv_discontinued_date, true_mv_start_date, units = "days")) + 1
            ),
            # row_index: 18 -- Hospital discharge, but no mv
            # hosp_admission == icu_admission -> icu_discharge_date -> hospital_discharge_date
            base_row |> dplyr::mutate(
                mv_start_date = NA, mv_discontinued_date = NA,
                true_has_died = FALSE,
                true_has_died_in_icu = FALSE,
                true_has_mv = FALSE,
                true_has_mv_before_icu = FALSE,
                true_mv_start_date = NA,
                true_mv_duration = 0
            ),
            # row_index: 19
            # hosp_admission == icu_admission == mv_start_date -> mv_discontinued_date -> icu_discharge_date -> death
            base_row |> dplyr::mutate(
                death_date = hospital_discharge_date, hospital_discharge_date = NA,
                true_has_died = TRUE,
                true_has_died_in_icu = FALSE,
                true_has_mv = TRUE,
                true_has_mv_before_icu = FALSE,
                true_mv_start_date = mv_start_date,
                true_mv_duration = as.numeric(difftime(mv_discontinued_date, true_mv_start_date, units = "days")) + 1
            ),
            # row_index: 20 -- Death, but no mv
            # hosp_admission == icu_admission -> icu_discharge_date -> death
            base_row |> dplyr::mutate(
                mv_start_date = NA, mv_discontinued_date = NA, death_date = hospital_discharge_date, hospital_discharge_date = NA,
                true_has_died = TRUE,
                true_has_died_in_icu = FALSE,
                true_has_mv = FALSE,
                true_has_mv_before_icu = FALSE,
                true_mv_start_date = NA,
                true_mv_duration = 0
            ),
            # row_index: 21
            # hosp_admission == icu_admission == mv_start_date -> mv_discontinued_date -> death
            base_row |> dplyr::mutate(
                death_date = icu_discharge_date, icu_discharge_date = NA, hospital_discharge_date = NA,
                true_has_died = TRUE,
                true_has_died_in_icu = TRUE,
                true_has_mv = TRUE,
                true_has_mv_before_icu = FALSE,
                true_mv_start_date = mv_start_date,
                true_mv_duration = as.numeric(difftime(mv_discontinued_date, true_mv_start_date, units = "days")) + 1
            ),
            # row_index: 22
            # hosp_admission == icu_admission == mv_start_date -> death
            base_row |> dplyr::mutate(
                death_date = mv_discontinued_date, mv_discontinued_date = NA, icu_discharge_date = NA, hospital_discharge_date = NA,
                true_has_died = TRUE,
                true_has_died_in_icu = TRUE,
                true_has_mv = TRUE,
                true_has_mv_before_icu = FALSE,
                true_mv_start_date = mv_start_date,
                true_mv_duration = as.numeric(difftime(death_date, true_mv_start_date, units = "days")) + 1
            ),
            # row_index: 23 -- death on icu, but no mv
            # hosp_admission == icu_admission -> death
            base_row |> dplyr::mutate(
                death_date = mv_discontinued_date, mv_discontinued_date = NA, icu_discharge_date = NA, hospital_discharge_date = NA, mv_start_date = NA,
                true_has_died = TRUE,
                true_has_died_in_icu = TRUE,
                true_has_mv = FALSE,
                true_has_mv_before_icu = FALSE,
                true_mv_start_date = NA,
                true_mv_duration = 0
            ),
            ###
            ### Odd cases:
            patient |>
                dplyr::filter(study_id == "2007_11310") |>
                dplyr::select(hospital_admission_date, icu_admission_date, mv_start_date, mv_discontinued_date, icu_discharge_date, hospital_discharge_date, death_date) |>
                dplyr::mutate(
                    true_has_died = TRUE,
                    true_has_died_in_icu = TRUE,
                    true_has_mv = TRUE,
                    true_has_mv_before_icu = FALSE,
                    true_mv_start_date = icu_admission_date,
                    true_mv_duration = as.numeric(difftime(death_date, true_mv_start_date, units = "days")) + 1
                )
        )
    ) |>
        dplyr::mutate(
            study_id = as.factor(dplyr::row_number()),
            .before = 1
        )

    patient <- add_censored_columns(patient, censor_horizon, impute = impute) |>
        add_days() |>
        impute_mv_discontinued_dates(impute = impute) |>
        add_booleans()

    testthat::test_that(
        "HAS_DIED works properly",
        {
            testthat::expect_true(all(patient$has_died == patient$true_has_died))
        }
    )

    testthat::test_that(
        "HAS_DIED_IN_ICU works properly",
        {
            testthat::expect_true(all(patient$has_died_in_icu == patient$true_has_died_in_icu))
        }
    )

    testthat::test_that(
        "HAS_MV works properly",
        {
            testthat::expect_true(all(patient$has_mv == patient$true_has_mv))
        }
    )

    testthat::test_that(
        "HAS_MV_BEFORE_ICU works properly",
        {
            testthat::expect_true(all(patient$has_mv_before_icu == patient$true_has_mv_before_icu))
        }
    )

    testthat::test_that(
        "MV_START_DATE works properly",
        {
            testthat::expect_true(all(DIZtools::equals2(patient$mv_start_date, patient$true_mv_start_date)))
        }
    )

    testthat::test_that(
        "MV_DURATION works properly",
        {
            testthat::expect_true(all(patient$mv_duration == patient$true_mv_duration))
        }
    )
}


test_impute_possible_mvno_transition <- function() {
    # Check imputation of icu_discharge_date in case of mv:yes -> hospital -> death / discharge alive / 60+
    # Logic:
    # - Impute mv_discontinued_date as mv_discontinued_date = icu_discharge_date
    # - Set icu_discharge_date = mv_discontinued_date + 1
    # Also, we filter cases where this imputation would cause instant transitions
    # --> Would be the case if patient has a transition at new icu_discharge_date
    # Test cases:
    # - Non-censored
    # discharge_alive: 2007_10001
    # death in hosp: 2007_10003
    # death on icu w/o mv: 2007_10010
    # death on icu w/ mv: 2007_10008
    # - Censored
    # (type3) mv:yes -> mv:no -> instant discharge: 2007_10005
    # (type3) mv:yes -> instant discharge: 2007_10012
    # (type1) mv:yes -> 60+: 2007_10404
    # (type1) mv:yes -> mv:no -> 60+: 2007_10716
    # (type1) mv:yes -> mv:no -> hospital -> 60+: 2007_10016
    # - Changed into...
    # ... death in hospital: 2007_10703
    # ... discharged alive: 2007_10304
    # ... type1 censoring (hosp -> 60+): 2007_12804
    # -- Due to change, some instant transition may occure. Deal with them depending on if instant transition to..
    # ... death --> Remove icu_discharge_date and treat as died on icu [65 cases]
    # study_id: 2007_10713
    # patient |> dplyr::filter(censored_type3, !instant_discharge) |> dplyr::filter(death_date == icu_discharge_date + 1)
    # ... hospital_discharge --> these cases should be type3 censored with instant_transition == T [42 cases]
    # patient |> dplyr::filter(censored_type3, !instant_discharge) |> dplyr::filter(hospital_discharge_date == icu_discharge_date + 1)
    # study_id: 2007_3807
    # Specific Addons due to failed assert-cases in load_data (edge cases only):
    # mv:yes -> mv:no (imputed) -> icu_discharge -> hospital -> censoring_horizon --> death
    # --> Patient is just censored (2007_10706, 2008_42219)
    # Patient has icu_discharge_date at censor horizon. Then we must not impute the +1 date. Instead, put icu_discharge_date to NA and leave mv_discontinued_date at NA
    # Thereby, these patients basically are censoring beeing MV'd: 2009_12312
    unittest_data_file_path <- "consulting05-2025-mv/data/unittests/"
    before_filepath <- paste0(unittest_data_file_path, "input_test_impute_mv_discontinued_date.csv")
    after_filepath <- paste0(unittest_data_file_path, "output_test_impute_mv_discontinued_date.csv")
    patient <- read.csv2(before_filepath) |> 
        dplyr::mutate(
            year = as.factor(year), 
            icu_id = as.factor(icu_id), 
            combined_icu_id = as.factor(combined_icu_id), 
            study_id = as.factor(study_id), 
            sistersite = as.factor(sistersite), 
            sex = as.factor(sex), 
            age = as.numeric(age), 
            hospital_admission_date = as.Date(hospital_admission_date), 
            icu_admission_date = as.Date(icu_admission_date), 
            mv_discontinued_date = as.Date(mv_discontinued_date), 
            mv_start_date = as.Date(mv_start_date), 
            admission_type = as.factor(admission_type), 
            primary_diagnosis = as.factor(primary_diagnosis), 
            apache_score = as.numeric(apache_score), 
            sofa_pf_ratio = as.numeric(sofa_pf_ratio), 
            sofa_score = as.numeric(sofa_score), 
            assessment_date = as.Date(assessment_date), 
            en_date = as.Date(en_date), 
            pn_date = as.Date(pn_date), 
            death_date = as.Date(death_date), 
            icu_discharge_date = as.Date(icu_discharge_date), 
            hospital_discharge_date = as.Date(hospital_discharge_date), 
            end_of_obs_event = as.factor(end_of_obs_event), 
            end_of_icu_event = as.factor(end_of_icu_event), 
            end_of_obs_date = as.Date(end_of_obs_date), 
            end_of_icu_date = as.Date(end_of_icu_date), 
            hospital_days = as.numeric(hospital_days), 
            icu_days = as.numeric(icu_days), 
            mv_duration = as.numeric(mv_duration)
        )

    true_patient <- read.csv2(after_filepath) |>
        dplyr::mutate(
            year = as.factor(year), 
            icu_id = as.factor(icu_id), 
            combined_icu_id = as.factor(combined_icu_id), 
            study_id = as.factor(study_id), 
            sistersite = as.factor(sistersite), 
            sex = as.factor(sex), 
            age = as.numeric(age), 
            hospital_admission_date = as.Date(hospital_admission_date, format = "%d.%m.%Y"), 
            icu_admission_date = as.Date(icu_admission_date, format = "%d.%m.%Y"), 
            mv_discontinued_date = as.Date(mv_discontinued_date, format = "%d.%m.%Y"), 
            mv_start_date = as.Date(mv_start_date, format = "%d.%m.%Y"), 
            admission_type = as.factor(admission_type), 
            primary_diagnosis = as.factor(primary_diagnosis), 
            apache_score = as.numeric(apache_score), 
            sofa_pf_ratio = as.numeric(sofa_pf_ratio), 
            sofa_score = as.numeric(sofa_score), 
            assessment_date = as.Date(assessment_date, format = "%d.%m.%Y"), 
            en_date = as.Date(en_date, format = "%d.%m.%Y"), 
            pn_date = as.Date(pn_date, format = "%d.%m.%Y"), 
            death_date = as.Date(death_date, format = "%d.%m.%Y"), 
            icu_discharge_date = as.Date(icu_discharge_date, format = "%d.%m.%Y"), 
            hospital_discharge_date = as.Date(hospital_discharge_date, format = "%d.%m.%Y"), 
            end_of_obs_event = as.factor(end_of_obs_event), 
            end_of_icu_event = as.factor(end_of_icu_event), 
            end_of_obs_date = as.Date(end_of_obs_date, format = "%d.%m.%Y"), 
            end_of_icu_date = as.Date(end_of_icu_date, format = "%d.%m.%Y"), 
            hospital_days = as.numeric(hospital_days), 
            icu_days = as.numeric(icu_days), 
            mv_duration = as.numeric(mv_duration)
        ) |>
        dplyr::rename_with(~ paste0("true_", .x), -study_id)


    patient <- impute_possible_mvno_transition(patient)

    patient = patient |>
        dplyr::left_join(
            true_patient,
            by = "study_id"
        )

    # Test if following variables have correct value after imputation:
    # icu_admission_date (ought not to be changed)
    testthat::test_that(
        "ICU_ADMISSION_DATE correct",
        {
            testthat::expect_equal(patient$icu_admission_date, patient$true_icu_admission_date)
        }
    )
    # mv_start_date (ought not to be changed)
    testthat::test_that(
        "MV_START_DATE correct",
        {
            testthat::expect_equal(patient$mv_start_date, patient$true_mv_start_date)
        }
    )
    # death_date (ought not to be changed)
    testthat::test_that(
        "DEATH_DATE correct",
        {
            testthat::expect_equal(patient$death_date, patient$true_death_date)
        }
    )
    # hospital_discharge_date (ought not to be changed)
    testthat::test_that(
        "HOSPITAL_DISCHARGE_DATE correct",
        {
            testthat::expect_equal(patient$hospital_discharge_date, patient$true_hospital_discharge_date)
        }
    )
    # mv_discontinued_date
    testthat::test_that(
        "MV_DISCONTINUED_DATE correct",
        {
            testthat::expect_equal(patient$mv_discontinued_date, patient$true_mv_discontinued_date)
        }
    )
    # icu_discharge_date
    testthat::test_that(
        "ICU_DISCHARGE_DATE correct",
        {
            testthat::expect_equal(patient$icu_discharge_date, patient$true_icu_discharge_date)
        }
    )
    # end_of_obs_event
    testthat::test_that(
        "END_OF_OBS_EVENT correct",
        {
            testthat::expect_equal(patient$end_of_obs_event, patient$true_end_of_obs_event)
        }
    )
    # end_of_icu_event
    testthat::test_that(
        "END_OF_ICU_EVENT correct",
        {
            testthat::expect_equal(patient$end_of_icu_event, patient$true_end_of_icu_event)
        }
    )
    # censored
    testthat::test_that(
        "CENSORED correct",
        {
            testthat::expect_equal(patient$censored, patient$true_censored)
        }
    )
    # censored_type1
    testthat::test_that(
        "CENSORED_TYPE1 correct",
        {
            testthat::expect_equal(patient$censored_type1, patient$true_censored_type1)
        }
    )
    # censored_type3
    testthat::test_that(
        "CENSORED_TYPE3 correct",
        {
            testthat::expect_equal(patient$censored_type3, patient$true_censored_type3)
        }
    )
    # icu_censored
    testthat::test_that(
        "ICU_CENSORED correct",
        {
            testthat::expect_equal(patient$icu_censored, patient$true_icu_censored)
        }
    )
    # end_of_obs_date
    testthat::test_that(
        "END_OF_OBS_DATE correct",
        {
            testthat::expect_equal(patient$end_of_obs_date, patient$true_end_of_obs_date)
        }
    )
    # end_of_icu_date
    testthat::test_that(
        "END_OF_ICU_DATE correct",
        {
            testthat::expect_equal(patient$end_of_icu_date, patient$true_end_of_icu_date)
        }
    )
    # hospital_days
    testthat::test_that(
        "HOSPITAL_DAYS correct",
        {
            testthat::expect_equal(patient$hospital_days, patient$true_hospital_days)
        }
    )
    # icu_days
    testthat::test_that(
        "ICU_DAYS correct",
        {
            testthat::expect_equal(patient$icu_days, patient$true_icu_days)
        }
    )
    # mv_duration
    testthat::test_that(
        "MV_DURATION correct",
        {
            testthat::expect_equal(patient$mv_duration, patient$true_mv_duration)
        }
    )
    # has_died
    testthat::test_that(
        "HAS_DIED correct",
        {
            testthat::expect_equal(patient$has_died, patient$true_has_died)
        }
    )
    # has_died_in_icu
    testthat::test_that(
        "HAS_DIED_IN_ICU correct",
        {
            testthat::expect_equal(patient$has_died_in_icu, patient$true_has_died_in_icu)
        }
    )
    # instant_discharge
    testthat::test_that(
        "INSTANT_DISCHARGE correct",
        {
            testthat::expect_equal(patient$instant_discharge, patient$true_instant_discharge)
        }
    )
}

test_correct_for_palliative_bias = function(bias_correction_threshold = 2){
    # Function correct_for_palliative_bias considers patients that die within "bias_correction_threshold" number of days after being mv_discontinued
    # For those patients, we assumed that they would have died anyway and their mv_discontinued did not suggest an improved health status - quite the opposite
        # i.e. this function should only change cases that died at all (data contains controle cases that are not supposed to change)
    # Quick check of potential cases:
    # patient |> 
    #     dplyr::filter(death_date <= mv_discontinued_date + 10) |> 
    #     dplyr::mutate(
    #         has_icu_discharge = !is.na(icu_discharge_date), 
    #         diff_death_icu_discharge = dplyr::if_else(has_icu_discharge, death_date - icu_discharge_date, NA)
    #     ) |> 
    #     dplyr::summarise(
    #         .by = c(has_icu_discharge),
    #         max_day_diff = max(diff_death_icu_discharge),
    #         n = dplyr::n()
    #     )
    # Cases: 
    # Since patients have to die at some point AND be mv_discontinued prior to this, the only possible case(s) is / are:
    # mv:yes -> mv:no (-> icu_discharge?) -> death 
    # Controle cases: hospital discharge, censored type1, censored type3, died during mv
    # mv:yes -> death [ID: 2007_10008]
    # mv:yes -> mv:no -> death (within 1 day) [ID: 2007_10014] [patient |> dplyr::filter(!is.na(mv_discontinued_date), is.na(icu_discharge_date), !is.na(death_date), death_date - mv_discontinued_date == 1)  |> dplyr::pull(study_id) |> head(1)]
    # mv:yes -> mv:no -> death (within 2 days) [ID: 2007_11220]
    # mv:yes -> mv:no -> death (within 3 days) [ID: 2007_10010]
    # mv:yes -> mv:no -> death (within 4 days) [ID: 2007_11418]
    # mv:yes -> mv:no -> censored_type3 (instant discharge) [ID: 2007_10005] 
    # mv:yes -> mv:no -> icu_discharge -> death (within 1 days) [No case] [patient |> dplyr::filter(!is.na(mv_discontinued_date), !is.na(icu_discharge_date), !is.na(death_date), death_date - mv_discontinued_date == 4)  |> dplyr::pull(study_id) |> head(1)]
    # mv:yes -> mv:no -> icu_discharge -> death (within 2 days) [ID: 2007_10705]
    # mv:yes -> mv:no -> icu_discharge -> death (within 3 days) [ID: 2007_10702]
    # mv:yes -> mv:no -> icu_discharge -> death (within 4 days) [ID: 2007_11117]
    # mv:yes -> mv:no -> icu_discharge -> discharge [ID: 2007_10001]
    # mv:yes -> mv_no -> icu_discharge -> censored_type1 [ID: 2007_10016]
    # NOTE: Usually, we add 1 for durations, however, we assumed that mv_discontinued happend towards the end of a day. Thus, the difference to death must not contain this add 1 term! 
    # To subselect in patient:
    # ids = c("2007_10008", 
        # "2007_10014",
        # "2007_11220", 
        # "2007_10010", 
        # "2007_11418", 
        # "2007_10005" , 
        # "2007_10705", 
        # "2007_10702", 
        # "2007_11117", 
        # "2007_10001", 
        # "2007_10016"
    # )

    unittest_data_file_path <- "consulting05-2025-mv/data/unittests/"
    before_filepath <- paste0(unittest_data_file_path, "input_test_pal_bias_correction.csv")
    after_filepath <- paste0(unittest_data_file_path, "output_test_pal_bias_correction.csv")

    patient <- read.csv2(before_filepath) |> 
        dplyr::mutate(
            year = as.factor(year), 
            icu_id = as.factor(icu_id), 
            combined_icu_id = as.factor(combined_icu_id), 
            study_id = as.factor(study_id), 
            sistersite = as.factor(sistersite), 
            sex = as.factor(sex), 
            age = as.numeric(age), 
            hospital_admission_date = as.Date(hospital_admission_date), 
            icu_admission_date = as.Date(icu_admission_date), 
            mv_discontinued_date = as.Date(mv_discontinued_date), 
            mv_start_date = as.Date(mv_start_date), 
            admission_type = as.factor(admission_type), 
            primary_diagnosis = as.factor(primary_diagnosis), 
            apache_score = as.numeric(apache_score), 
            sofa_pf_ratio = as.numeric(sofa_pf_ratio), 
            sofa_score = as.numeric(sofa_score), 
            assessment_date = as.Date(assessment_date), 
            en_date = as.Date(en_date), 
            pn_date = as.Date(pn_date), 
            death_date = as.Date(death_date), 
            icu_discharge_date = as.Date(icu_discharge_date), 
            hospital_discharge_date = as.Date(hospital_discharge_date), 
            end_of_obs_event = as.factor(end_of_obs_event), 
            end_of_icu_event = as.factor(end_of_icu_event), 
            end_of_obs_date = as.Date(end_of_obs_date), 
            end_of_icu_date = as.Date(end_of_icu_date), 
            hospital_days = as.numeric(hospital_days), 
            icu_days = as.numeric(icu_days), 
            mv_duration = as.numeric(mv_duration)
        )

    true_patient <- read.csv2(after_filepath) |>
        dplyr::mutate(
            year = as.factor(year), 
            icu_id = as.factor(icu_id), 
            combined_icu_id = as.factor(combined_icu_id), 
            study_id = as.factor(study_id), 
            sistersite = as.factor(sistersite), 
            sex = as.factor(sex), 
            age = as.numeric(age), 
            hospital_admission_date = as.Date(hospital_admission_date, format = "%d.%m.%Y"), 
            icu_admission_date = as.Date(icu_admission_date, format = "%d.%m.%Y"), 
            mv_discontinued_date = as.Date(mv_discontinued_date, format = "%d.%m.%Y"), 
            mv_start_date = as.Date(mv_start_date, format = "%d.%m.%Y"), 
            admission_type = as.factor(admission_type), 
            primary_diagnosis = as.factor(primary_diagnosis), 
            apache_score = as.numeric(apache_score), 
            sofa_pf_ratio = as.numeric(sofa_pf_ratio), 
            sofa_score = as.numeric(sofa_score), 
            assessment_date = as.Date(assessment_date, format = "%d.%m.%Y"), 
            en_date = as.Date(en_date, format = "%d.%m.%Y"), 
            pn_date = as.Date(pn_date, format = "%d.%m.%Y"), 
            death_date = as.Date(death_date, format = "%d.%m.%Y"), 
            icu_discharge_date = as.Date(icu_discharge_date, format = "%d.%m.%Y"), 
            hospital_discharge_date = as.Date(hospital_discharge_date, format = "%d.%m.%Y"), 
            end_of_obs_event = as.factor(end_of_obs_event), 
            end_of_icu_event = as.factor(end_of_icu_event), 
            end_of_obs_date = as.Date(end_of_obs_date, format = "%d.%m.%Y"), 
            end_of_icu_date = as.Date(end_of_icu_date, format = "%d.%m.%Y"), 
            hospital_days = as.numeric(hospital_days), 
            icu_days = as.numeric(icu_days), 
            mv_duration = as.numeric(mv_duration)
        ) |>
        dplyr::rename_with(~ paste0("true_", .x), -study_id)

    patient = correct_for_palliative_bias(patient, bias_correction_threshold)
    patient <- patient |>
        add_censored_columns(censor_horizon = 60) |>
        add_days() |>
        add_booleans()
    patient = impute_possible_mvno_transition(patient)

    patient = patient |>
        dplyr::left_join(
            true_patient,
            by = "study_id"
        )

    # Test if following variables have correct value after imputation:
    # icu_admission_date (ought not to be changed)
    testthat::test_that(
        "ICU_ADMISSION_DATE correct",
        {
            testthat::expect_equal(patient$icu_admission_date, patient$true_icu_admission_date)
        }
    )
    # mv_start_date (ought not to be changed)
    testthat::test_that(
        "MV_START_DATE correct",
        {
            testthat::expect_equal(patient$mv_start_date, patient$true_mv_start_date)
        }
    )
    # death_date (ought not to be changed)
    testthat::test_that(
        "DEATH_DATE correct",
        {
            testthat::expect_equal(patient$death_date, patient$true_death_date)
        }
    )
    # hospital_discharge_date (ought not to be changed)
    testthat::test_that(
        "HOSPITAL_DISCHARGE_DATE correct",
        {
            testthat::expect_equal(patient$hospital_discharge_date, patient$true_hospital_discharge_date)
        }
    )
    # mv_discontinued_date
    testthat::test_that(
        "MV_DISCONTINUED_DATE correct",
        {
            testthat::expect_equal(patient$mv_discontinued_date, patient$true_mv_discontinued_date)
        }
    )
    # icu_discharge_date
    testthat::test_that(
        "ICU_DISCHARGE_DATE correct",
        {
            testthat::expect_equal(patient$icu_discharge_date, patient$true_icu_discharge_date)
        }
    )
    # end_of_obs_event
    testthat::test_that(
        "END_OF_OBS_EVENT correct",
        {
            testthat::expect_equal(patient$end_of_obs_event, patient$true_end_of_obs_event)
        }
    )
    # end_of_icu_event
    testthat::test_that(
        "END_OF_ICU_EVENT correct",
        {
            testthat::expect_equal(patient$end_of_icu_event, patient$true_end_of_icu_event)
        }
    )
    # censored
    testthat::test_that(
        "CENSORED correct",
        {
            testthat::expect_equal(patient$censored, patient$true_censored)
        }
    )
    # censored_type1
    testthat::test_that(
        "CENSORED_TYPE1 correct",
        {
            testthat::expect_equal(patient$censored_type1, patient$true_censored_type1)
        }
    )
    # censored_type3
    testthat::test_that(
        "CENSORED_TYPE3 correct",
        {
            testthat::expect_equal(patient$censored_type3, patient$true_censored_type3)
        }
    )
    # icu_censored
    testthat::test_that(
        "ICU_CENSORED correct",
        {
            testthat::expect_equal(patient$icu_censored, patient$true_icu_censored)
        }
    )
    # end_of_obs_date
    testthat::test_that(
        "END_OF_OBS_DATE correct",
        {
            testthat::expect_equal(patient$end_of_obs_date, patient$true_end_of_obs_date)
        }
    )
    # end_of_icu_date
    testthat::test_that(
        "END_OF_ICU_DATE correct",
        {
            testthat::expect_equal(patient$end_of_icu_date, patient$true_end_of_icu_date)
        }
    )
    # hospital_days
    testthat::test_that(
        "HOSPITAL_DAYS correct",
        {
            testthat::expect_equal(patient$hospital_days, patient$true_hospital_days)
        }
    )
    # icu_days
    testthat::test_that(
        "ICU_DAYS correct",
        {
            testthat::expect_equal(patient$icu_days, patient$true_icu_days)
        }
    )
    # mv_duration
    testthat::test_that(
        "MV_DURATION correct",
        {
            testthat::expect_equal(patient$mv_duration, patient$true_mv_duration)
        }
    )
    # has_died
    testthat::test_that(
        "HAS_DIED correct",
        {
            testthat::expect_equal(patient$has_died, patient$true_has_died)
        }
    )
    # has_died_in_icu
    testthat::test_that(
        "HAS_DIED_IN_ICU correct",
        {
            testthat::expect_equal(patient$has_died_in_icu, patient$true_has_died_in_icu)
        }
    )
    # instant_discharge
    testthat::test_that(
        "INSTANT_DISCHARGE correct",
        {
            testthat::expect_equal(patient$instant_discharge, patient$true_instant_discharge)
        }
    )

}

# Run Tests
test_add_censored_columns_no_mv_discontinued_imputation(patient)
test_add_days(patient, impute = FALSE)
test_add_booleans(patient, impute = FALSE)
test_impute_possible_mvno_transition()
test_correct_for_palliative_bias(bias_correction_threshold = 2)

# Wenn cens, dann danach keine events mehr
# ! assertthat case einbauen / unittest
# NOTE: I think solving this issue with events after censoring is best solved when time is calculated
# Because then I do not need to worry about losing / removing the dates which is a lot simpler for when I implement Wolfgangs imputation
