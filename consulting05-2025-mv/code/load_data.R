load_data = function(){
    # Libraries and references --- 
    library(ggplot2)
    source("consulting05-2025-mv/code/load_data_config.R")
    source("consulting05-2025-mv/code/load_data_functions.R")

    lct <- Sys.getlocale("LC_TIME")
    Sys.setlocale("LC_TIME", "C")
    Sys.setlocale("LC_TIME", lct)

    ################################################## ICU ################################################## 
    # icu = haven::read_sas(paste0(sas_data_path, "icuinfo.sas7bdat"), encoding = sas_encoding) 
        # # Fix colnames
        # rename_cols(rename_list = patient_rename_list) |> 
        # # Fix data encoding
        # encode_cols(encoding_triplets = patient_encoding_triplets)

    ################################################## Patient ################################################## 
    # Following fully based on preproc-data Script. 
    # NOTE: This is not a general pipeline.
        # That is, e.g. I removed parts of the sanity checks where the original code could not find any cases. 

    patient = haven::read_sas(paste0(sas_data_path, "patientinfo.sas7bdat"), encoding = sas_encoding) |> 
        # Fix colnames
        rename_cols(rename_list = patient_rename_list)
    # Need to extend the column names to exclude from the orig_ prefix before proceeding
    excluded_cols_for_orig_prefix = c(excluded_cols_for_orig_prefix, patient |> dplyr::select(contains("date")) |> names())
    patient = patient |> 
        # Set all inital colnames to orig_* naming convention. 
        # We create all relevant variables by ourselves, but these work as backup
        add_orig_prefix(excluded_cols = excluded_cols_for_orig_prefix) |> 
        # Fix data encoding
        encode_cols(encoding_triplets = patient_encoding_triplets)
    # In case you want to check csv file containing the encodings (which is more easily to read)
    # describe_variables(df = patient, df_name = "patient", output_file = "describe_patient.csv")

    # Sanity Checks ---
    ## Patient - Data Set
    # Initially: 21_100 rows = patients
    removed_patient = tibble::tibble(
        combined_id = character(),
        cause = character(),
        comment = character()
    )

    # 1) MV discontinuation before or equal to MV start
    removed_patient = patient |> 
        dplyr::filter(mv_start_date >= mv_discontinued_date) |> 
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "inconsistent", 
            comment = "mv discontinuation before or equal to mv start"
        )

    # 2) ICU admission before hospital admission
    # -> 4 patient which we just remove
    removed_patient = patient |> 
        dplyr::filter(icu_admission_date < hospital_admission_date) |> 
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "inconsistent", 
            comment = "icu admission before hospital admission"
        )

    # 3) hospital discharge before icu discharge?
    # 5 patients discharged from hospital before being discharged from icu.
    # 2 seem to be just inaccurateley timed in the system. Keep them.
    patient |> 
        dplyr::filter(hospital_discharge_date < icu_discharge_date) |> 
        dplyr::select(combined_id, hospital_discharge_date, icu_discharge_date) |> 
        dplyr::mutate(time_diff = icu_discharge_date - hospital_discharge_date) 

    removed_patient = patient |> 
        dplyr::filter(hospital_discharge_date < icu_discharge_date) |> 
        dplyr::select(combined_id, hospital_discharge_date, icu_discharge_date) |> 
        dplyr::mutate(time_diff = icu_discharge_date - hospital_discharge_date) |> 
        dplyr::filter(time_diff > 3) |>  
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "inconsistent", 
            comment = "hospital discharge before icu discharge"
        )

    # 4) MV discontinuation before admission?
    removed_patient = patient |> 
        dplyr::filter(mv_discontinued_date < icu_admission_date) |> 
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "inconsistent", 
            comment = "mv discontinued before admission"
        )

    # 5) Missing BMI
    # TODO: Apply if necessary 
    patient |> 
        dplyr::filter(is.na(bmi))

    # 6) Missing AII Score
    # TODO: Apply if necessary
    patient |> 
        dplyr::filter(is.na(apache_score))

    # 7) Missing Sex (only 3 patient have missing sex. Just remove them.)
    removed_patient = patient |> 
        dplyr::filter(is.na(sex)) |> 
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "incomplete", 
            comment = "missing gender"
        )

    ### End Sanity Checks

    # Filter all patients to be removed:
    patient = patient |> 
        dplyr::filter(!combined_id %in% removed_patient$combined_id) 
    # Check if there are any duplicates in removed patients
    removed_patient |> dplyr::summarise(.by = combined_id, count = dplyr::n()) |> dplyr::filter(count > 1)

    # Create own new variables
    patient = patient |> 
        dplyr::mutate(
            # original icu days work pretty well to identify censored observations
            end_of_obs_event = as.factor(
                dplyr::case_when(
                    # Pretty much the same filter as above, but now note which event happend at the corresponding date:
                        # Either end of observing due to icu discharge or death
                    !is.na(death_date) & !is.na(icu_discharge_date) ~ dplyr::case_when(
                        death_date <= icu_discharge_date ~ dplyr::if_else(
                            as.numeric(difftime(death_date, icu_admission_date, units = "days")) <= 60, "death", "censored"
                        ),
                        death_date > icu_discharge_date ~ dplyr::if_else(
                            as.numeric(difftime(icu_discharge_date, icu_admission_date, units = "days")) <= 60, "icu_discharge", "censored"
                        ),
                        TRUE ~ NA
                    ),
                    !is.na(death_date) ~ dplyr::case_when(
                        death_date - icu_admission_date > 60 ~ "censored",
                        death_date - icu_admission_date <= 60 ~ "death",
                        TRUE ~ NA
                    ),
                    !is.na(icu_discharge_date) ~ dplyr::case_when(
                        icu_discharge_date - icu_admission_date > 60 ~ "censored",
                        icu_discharge_date - icu_admission_date <= 60 ~ "icu_discharge",
                        TRUE ~ NA
                    ),
                    is.na(death_date) & is.na(icu_discharge_date) ~ "censored",
                    TRUE ~ NA
                )
            ),
            censored = end_of_obs_event == "censored",
            orig_censored = orig_icu_days > 60, # Used internally to compare our censored cases with original ones. Curious..
            end_of_obs_date = dplyr::case_when(
                # A person is no longer of interest after icu discharge or after death:
                    # If both dates are given, use the smaller date
                    # If only one is NA, then the other marks the time of the corresponding event (discharge or death)
                    # If both are NA, the patient survivied longer than 60 days in the icu and is thus considered censored
                !is.na(death_date) & !is.na(icu_discharge_date) ~ dplyr::if_else(death_date <= icu_discharge_date, death_date, icu_discharge_date),
                !is.na(death_date) ~ death_date,
                !is.na(icu_discharge_date) ~ icu_discharge_date,
                censored ~ icu_admission_date + 61,
                TRUE ~ NA
            ),
            icu_days = as.numeric(difftime(end_of_obs_date, icu_admission_date, units = "days")),
            icu_calender_days = floor(icu_days), 
            has_died = !is.na(death_date),
            has_died_in_icu = end_of_obs_event == "death",
            has_mv = dplyr::case_when(
                # patient received mv if at least one of the dates mv_start_date or mv_discontinued_date is non-NA
                # Else, patient did not receive it
                is.na(mv_start_date) & is.na(mv_discontinued_date) ~ FALSE,
                TRUE ~ TRUE 
            ),
            has_mv_before_icu = dplyr::case_when(
                # mv before icu if mv start date is non-NA and date is before icu admission date
                # If we have no mv start date, but discontinued date, then mv started before icu (infered from orig_has_mv_before_icu)
                # If both are NA, mv was not applied i.e. no mv before icu
                !is.na(mv_start_date) ~ mv_start_date < icu_admission_date, # Note: icu_admission_date for everyone is not NA
                is.na(mv_start_date) & !is.na(mv_discontinued_date) ~ TRUE,
                !has_mv ~ FALSE,
                TRUE ~ NA
            ),
            mv_start_date = dplyr::if_else(has_mv_before_icu == TRUE, icu_admission_date, mv_start_date),
            mv_discontinued_date = dplyr::case_when(
                # Some have a non-NA mv_start_date, but a NA discontinued_date
                # For those, set discontinued date to end_of_obs_date 
                !is.na(mv_discontinued_date) ~ mv_discontinued_date,
                !is.na(mv_start_date) & is.na(mv_discontinued_date) ~ end_of_obs_date,
                TRUE ~ NA
            ),

            mv_duration = dplyr::case_when(
                # If neither date is NA, then mv_duration is time difference. Else, no mv took place and duration is 0
                !is.na(mv_discontinued_date) & !is.na(mv_start_date) ~ as.numeric(difftime(mv_discontinued_date, mv_start_date, units = "days")),
                is.na(mv_start_date) & is.na(mv_discontinued_date) ~ 0,
                TRUE ~ NA
            ),
            mv_duration_calender_days = floor(mv_duration)
        ) 

    # Check if MV duration is correct:
    # ... Plot does not work rn. Wtf.. 
    # patient |> 
    # dplyr::mutate(issue = mv_duration_calender_days > icu_calender_days) |> 
    # ggplot() + 
    # geom_point(aes(x = mv_duration_calender_days, y = icu_calender_days, color = issue)) + 
    # facet_wrap(~has_mv_before_icu)
    # Problem: ppl may be longer ventilated than they are on icu; At least it was possible last time I checked. lol. 
    # # Check this with the other data set :D 
    # patient |> 
    # dplyr::mutate(issue = mv_duration_calender_days > icu_calender_days) |> 
    # dplyr::filter(issue == T) |>  
    # dplyr::select(icu_admission_date, mv_start_date, icu_discharge_date, mv_discontinued_date, icu_calender_days, mv_duration) |> 
    # View()

    # Check how many missing events exist, i.e. for how many ppl we neither have a date of icu discharge nor a time of death
    patient |> 
    dplyr::filter(is.na(death_date), is.na(icu_discharge_date)) |> 
    nrow()
    # --> We have 1163 observations where patient has neither been discharge nor died
    # All of these cases are censored. 
    patient |> 
    dplyr::filter(is.na(death_date), is.na(icu_discharge_date), censored) |> 
    nrow()

    #check
    table(died = patient$has_died, died_in_icu = patient$has_died_in_icu)

    # Final cleaning or trafos
    # TODO: Filter if necessary:
    patient |> 
    dplyr::filter(apache_score > 71) |> 
    add_to_be_removed(
        df_base = removed_patient, 
        cause = "unrealistic", 
        comment = "ApachgeIIScore > 71"
    )

    # Set parameters for exclusion
    # parameters regarding time scale of survival (days after ICU admission)
    mindays_surv  = 5 # minimal number of days after ICU admission survived
    mindays_icu   = 4 # minimal number of days spent on ICU after ICU admission
    ## apply following exclusion criteria
    # - survival time shorter than 4 days or discharged alive from ICU within 4 days
    # - patients that have not reached age of at least 18

    # Filter those who did not spend at least 4 days in icu
    removed_patient = patient |> 
    dplyr::filter(icu_calender_days < mindays_icu) |> 
    add_to_be_removed(
        df_base = removed_patient, 
        cause = "excluded", 
        comment = paste0("number of days in icu below ", mindays_icu, " days")
    )

    # Filter those who died within the first 5 days of icu admission
    # i.e. Who died AND did not spend at least 5 days in icu
    removed_patient = patient |> 
    dplyr::filter(has_died == TRUE) |> 
    dplyr::filter(icu_calender_days < mindays_surv) |> 
    add_to_be_removed(
        df_base = removed_patient, 
        cause = "excluded", 
        comment = paste0("did not survive ", mindays_surv, " days in icu")
    )

    # Filter under age patients (none)
    patient |> 
    dplyr::filter(age < 18)

    # Remove: 
    # TODO: Out of interest: Check if there are duplicates in removed_patient i.e. multiple reasons for a patient to be removed. Curious.
    patient = patient |> 
        dplyr::filter(!combined_id %in% removed_patient$combined_id) 


    # TODO: 
    # Ask Wolfgang regarding the following filters:
        # Some have NA entries in has_mv_before_icu. That seems like incomplete data because has_mv_before_icu is boolean and either TRUE or FALSE 
        # --> Ask Wolfgang if we should keep them and if we keep them, what date to assume for mv_start_date
    patient = patient |> dplyr::filter(!is.na(has_mv_before_icu))

    # Think this is done by pammtools:
    # if death time is given and < 60 days, these are deaths, cause will be set to 2
    # death time > 60 days will be administratively censored

    # patient discharged from ICU before death are considered a competing risk for death
    # the time until event is set to discharge time and cause to 1

    # subjects where discharge time from icu is given but no information on death time
    # time until event is set to discharge time, cause is set to 1

    # remaining NAs are assumed to not have been discharged from ICU during the observation period
    # time until discharge will be set to 61, cause will be set to 0, i.e. censoring

    # in case there are further observations with time until event > 60
    # set time until event to 61, cause to 0, i.e. censored

    # Think all the info is already in the data set:
    # lol...


    # TODO: 
    # AssertCases: UNSERE Boolean sollten nie NA sein (alle has_Daten)
    # Asserts ---
    # Check that everyone has an icu_admission_date (i.e. everyone was in icu)
    NAs_in_icu_admission_date = (patient |> dplyr::filter(is.na(icu_admission_date)) |> nrow()) != 0
    assertthat::assert_that(!NAs_in_icu_admission_date, msg = "NAs in icu_admission_date")
    
    # Check that no NAs in censored flag
    NAs_in_censored_column = (patient |> dplyr::filter(is.na(censored)) |> nrow()) != 0
    assertthat::assert_that(!NAs_in_censored_column, msg = "NAs in censored variable")

    # Check that everyone has non-NA icu_days (since everyone was on icu, the duration must not be NA)
    NAs_in_icu_days = (patient |> dplyr::filter(is.na(censored)) |> nrow()) != 0
    assertthat::assert_that(!NAs_in_icu_days, msg = "NAs in icu_days")

    # Check that death_date and icu_discharge_date only both are NA if censored
    censored_if_dates_missing = patient |> 
        dplyr::filter(is.na(death_date), is.na(icu_discharge_date)) |> 
        dplyr::filter(combined_id %in% (patient |> dplyr::filter(censored))$combined_id) |> 
        nrow() != 0
    assertthat::assert_that(!censored_if_dates_missing, msg = "For at least 1 observation, both dates (death and icu discharge) are NA, but patient is not censored")

    # Check that end_of_obs_date and end_of_obs_event is non-NA
    NAs_in_end_of_obs_event  = (patient |> dplyr::filter(is.na(end_of_obs_event)) |> nrow()) != 0
    assertthat::assert_that(!NAs_in_end_of_obs_event, msg = "end_of_obs_event contains NAs")
    NAs_in_end_of_obs_date = (patient |> dplyr::filter(is.na(end_of_obs_date)) |> nrow()) != 0
    assertthat::assert_that(!NAs_in_end_of_obs_date, msg = "end_of_obs_date contains NAs")

    # Check has_mv and has_mv_before_icu is non-NA
    NAs_in_has_mv = (patient |> dplyr::filter(is.na(has_mv)) |> nrow()) != 0
    assertthat::assert_that(!NAs_in_has_mv, msg = "has_mv contains NAs")
    NAs_in_has_mv_before_icu = (patient |> dplyr::filter(is.na(has_mv_before_icu)) |> nrow()) != 0
    assertthat::assert_that(!NAs_in_has_mv_before_icu, msg = "has_mv_before_icu contains NAs")

    # Check mv_duration is non-NA (either 0 or non-zero)
    NAs_in_mv_duration = (patient |> dplyr::filter(is.na(mv_duration)) |> nrow()) != 0
    assertthat::assert_that(!NAs_in_mv_duration, msg = "Check mv_duration is non-NA (either 0 or non-zero)")

    # Check that everyone that is still alive on icu and not discharged yet, is censored
    is_censored_if_alive_and_not_discharged = (patient |> dplyr::filter(!has_died, is.na(icu_discharge_date), !censored) |> nrow()) == 0
    assertthat::assert_that(is_censored_if_alive_and_not_discharged, msg = "Check that everyone that is still alive on icu and not discharged yet, is censored")

    # General Check: None of our has_ variables is NA
    NAs_in_our_booleans = (patient |> dplyr::select(contains("has"), -contains("orig_")) |> dplyr::filter(dplyr::if_all(everything(), ~is.na(.))) |> nrow()) != 0
    assertthat::assert_that(!NAs_in_our_booleans, msg = "Some of the booleans we created are NA")

    # TODO: assert, dass has_died_in_icu entweder
    #       - immer mit icu_discharge_date == NA und nur death_date != NA ist oder
    #       - immer mit icu_discharge_date == death_date ist
    #       -> ersteres wäre semantisch intuitiver + im einklang mit der transition matrix in der docx
    #       aktuell inconsistent: manchmal ist has_died_in_icu mit na(icu_discharge_date), manchmal mit icu_discharge_date == death_date
    #       siehe code_simon/verifications.R (2) test_2, test_3

    # Finally, add time columns for the journey of a patient:
    # Course of a patient is fully described by:
        # 1) Hospital admission date: Date when we start recording his journey
        # 2) ICU admission date: Date when he is admitted to icu. This is where t = 0 
        # 3) optional: Start date of MV 
        # 4) optional: Date when MV discontinued
        # 5) icu discharge or death date: Date when person leaves icu (dead or alive...) and our consideration stops
        # 6) optional: hospital discharge date: Date when patient leaves hospital
    patient = patient |> 
        dplyr::mutate(
            # step 1)
            hospital_admission_time = as.numeric(difftime(hospital_admission_date, icu_admission_date, units = "days")),
            # step 2)
            icu_admission_time = as.numeric(difftime(icu_admission_date, icu_admission_date, units = "days")),       
            # step 3)
            mv_start_time = as.numeric(difftime(mv_start_date, icu_admission_date, units = "days")),            
            # step 4)
            mv_discontinued_time = as.numeric(difftime(mv_discontinued_date, icu_admission_date, units = "days")),     
            # step 5).1
            icu_discharge_time = as.numeric(difftime(icu_discharge_date, icu_admission_date, units = "days")),       
            # step 5).2
            death_time = as.numeric(difftime(death_date, icu_admission_date, units = "days")),               
            # step 6)
            hospital_discharge_time = as.numeric(difftime(hospital_discharge_date, icu_admission_date, units = "days")),
            # Bonus step: Also define the end_of_obs_time
                # end_of_obs_date is either death or icu discharge date already, depending on which occured first. 
                # For censored cases, end_of_obs_date is icu_admission_date + 61 days
            end_of_obs_time = as.numeric(difftime(end_of_obs_date, icu_admission_date, units = "days")),
        ) 


        # Long format ---
        patient_long = patient |> 
            # dplyr::mutate(root_time = icu_admission_date) |> # Added root_time to center time to it. Can drop it after that
            tidyr::pivot_longer(
                cols = c(
                    # Course of a patient is fully described by:
                        # 1) Hospital admission date: Date when we start recording his journey
                        # 2) ICU admission date: Date when he is admitted to icu. This is where t = 0 
                        # 3) optional: Start date of MV 
                        # 4) optional: Date when MV discontinued
                        # 5) icu discharge or death date: Date when person leaves icu (dead or alive...) and our consideration stops
                        # 6) optional: hospital discharge date: Date when patient leaves hospital
                    # Thus, we can elongate the whole df, filling an event_date column with each of these dates and we just drop rows where event_date is NA
                    # Thereby, we drop events that did not happend anyway resulting in a correctly ordered patient journey. Then, mutate the date to be t = 0 for icu_admission_date
                    "hospital_admission_time",  # step 1)
                    "icu_admission_time",       # step 2)
                    "mv_start_time",            # step 3)
                    "mv_discontinued_time",     # step 4)
                    "icu_discharge_time",       # step 5).1
                    "death_time",               # step 5).2
                    "hospital_discharge_time"   # step 6)
                ),
                names_to = "event_type", 
                names_pattern = "(.*)_time",
                values_to = "time",
                
            ) |> 
            dplyr::filter(!is.na(time))  # Filter rows where event_date is NA. These events did not happend then
            # dplyr::mutate(time = as.numeric(difftime(event_date, root_time, units = "days"))) |> 
            # dplyr::select(-root_time) 

    saveRDS(patient, file = "consulting05-2025-mv/data/patient.Rds")
    saveRDS(patient_long, file = "consulting05-2025-mv/data/patient_long.Rds")
    saveRDS(removed_patient, file = "consulting05-2025-mv/data/removed_patient.Rds")
}

load_data()
