load_data = function(
    # Set parameters for exclusion
    # parameters regarding time scale of survival (days after ICU admission)
    mindays_surv  = 5, # minimal number of days after ICU admission survived
    mindays_icu   = 4, # minimal number of days spent on ICU after ICU admission
    filter_orig_variables = TRUE, # There are a bunch of variables inside the data set. Some of them seem not correct or are just noise (for now). We used the prefix "orig_" for suspicious variables. This flag filters these variables if desired
    error_date_flag = as.Date("1111-01-01"), # Used as check for date variables. Because some dates may be NA, our assert section cannot rely on checking for NA values. Instead, we check for the error_date_flag
    censor_horizon = 60, # Number of days after which a subject is censored
    low_protein_threshold = 0.8, # Threshold for protein intake to not be considered as having low protein intake
    low_calorie_ratio_threshold = 0.7 # Threshold to identify if the caloric intake of a patient was low RELATIVE to his prescribed caloric intake
){
    # Libraries and references --- 
    library(ggplot2)
    source("consulting05-2025-mv/code/load_data_config.R")
    source("consulting05-2025-mv/code/load_data_functions.R")

    ################################################## ICU ################################################## 
    icu = haven::read_sas(paste0(sas_data_path, "icuinfo.sas7bdat"), encoding = sas_encoding) |> 
        # Fix colnames
        rename_cols(rename_list = icu_rename_list) |> 
        # # Fix data encoding
        encode_cols(encoding_triplets = icu_encoding_triplets)
    
    ################################################## DAILY ################################################## 
    # Data set containing info on the first 12 day in the ICU for each patient
    # Reduce to first 4 days to build variable of the (baseline) confounder model
    # NOTE: All these values refer to the end of a day
    daily = haven::read_sas("sasdata/obsinfo.sas7bdat", encoding = sas_encoding) |> 
        # Fix colnames
        rename_cols(rename_list = daily_rename_list) |> 
        # time is the renamed study_day which starts counting at 1. We start counting at time = 0. Thus, move time to start at 0 for daily data set, too
        dplyr::mutate(
            time = time - 1
        ) |> 
        # Reduce to first 4 days
        dplyr::filter(
            time <= 3
        ) |> 
        encode_cols(encoding_triplets = daily_encoding_triplets) |> 
        # Reduce daily to the relevant variables to not clutter the output df 
        dplyr::select(dplyr::all_of(relevant_variables_daily)) |> 
        # Propofol has NA values where no propofol was given. Replace these NAs with 0
        dplyr::mutate(
            propofol = dplyr::if_else(is.na(propofol), 0, propofol)
        )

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
    
    if (filter_orig_variables) patient = patient |> dplyr::select(!contains("orig_"))
    # In case you want to check csv file containing the encodings (which is more easily to read)
    # describe_variables(df = patient, df_name = "patient", output_file = "describe_patient.csv")

    # Remove the time stamps from the date columns
    patient = remove_timp_stamps_from_date_cols(patient)

    # Sanity Checks ---
    ## Patient - Data Set
    # Initially: 21_100 rows = patients
    removed_patient = tibble::tibble(
        study_id= character(),
        cause = character(),
        comment = character()
    )

    # 0) Remove patients with missing values in daily data set. All of the remaining variables in daily are relevant for the analysis
    removed_patient = daily[!complete.cases(daily), ] |> 
        dplyr::summarise(.by = study_id) |> 
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "missing values", 
            comment = "missing values in daily data set"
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
        dplyr::select(study_id, hospital_discharge_date, icu_discharge_date) |> 
        dplyr::mutate(time_diff = icu_discharge_date - hospital_discharge_date) 

    removed_patient = patient |> 
        dplyr::filter(hospital_discharge_date < icu_discharge_date) |> 
        dplyr::select(study_id, hospital_discharge_date, icu_discharge_date) |> 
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
    removed_patient = patient |> 
        dplyr::filter(is.na(bmi)) |> 
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "incomplete", 
            comment = "missing bmi"
        )

    # 6) Missing AII Score
    removed_patient = patient |> 
        dplyr::filter(is.na(apache_score)) |> 
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "incomplete", 
            comment = "missing apache score"
        )

    # 7) Missing Sex (only 3 patient have missing sex. Just remove them.)
    removed_patient = patient |> 
        dplyr::filter(is.na(sex)) |> 
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "incomplete", 
            comment = "missing gender"
        )


    # 8) Remove impossible Apache Scores
    removed_patient = patient |> 
    dplyr::filter(apache_score > 71) |> 
    add_to_be_removed(
        df_base = removed_patient, 
        cause = "unrealistic", 
        comment = "ApachgeIIScore > 71"
    )

    # 9) Filter under age patients (none)
    removed_patient = patient |> 
        dplyr::filter(age < 18) |> 
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "excluded", 
            comment = "under age patients"
        )
    
    # 10) Filter patients with events AFTER their death. These seem have some errorneous entries within their journey
    removed_patient = patient |> 
        dplyr::mutate(death = death_date) |> 
        tidyr::pivot_longer(
            cols = ends_with("date"),
            names_to = "event_type",
            values_to = "event_date"
        ) |> 
        dplyr::group_by(study_id) |> 
        dplyr::filter(event_date > death) |> 
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "inconsistent", 
            comment = paste0("event(s) after death")
        )
    
    # 11) Filter patients with events BEFORE hospital admission or AFTER hospital discharge
    removed_patient = patient |> 
        dplyr::mutate(admission = hospital_admission_date, discharge = hospital_discharge_date) |> 
        tidyr::pivot_longer(
            cols = ends_with("date"),
            names_to = "event_type",
            values_to = "event_date"
        ) |> 
        dplyr::group_by(study_id) |> 
        dplyr::filter(event_date < admission | event_date > discharge) |> 
        dplyr::select(study_id, admission, event_type, event_date) |> 
        dplyr::ungroup() |> 
        dplyr::summarise(.by = study_id) |> 
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "inconsistent", 
            comment = paste0("event(s) before hospital admission or after hospital discharge")
        )

    # 12) Filter patients that have mv_discontinued_date AFTER icu_discharge_date
    # NOTE: We give 1 day of possible deviation between the days. This difference may be due to inaccuracies in the times we removed
    # i.e. a difference by 1h at 23.30 would shift the day by one. To account for this, we allow 1 day difference
    # In those 1 day difference cases, we set the mv_discontinued_date to icu_discharge_date later on (not here)
    removed_patient = patient |> 
        dplyr::mutate(diff = as.numeric(difftime(mv_discontinued_date, icu_discharge_date, units = "days"))) |> 
        dplyr::filter(diff > 1) |> 
        dplyr::summarise(.by = study_id) |> 
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "inconsistent", 
            comment = paste0("mv_discontinued_date long after icu_discharge_date. Not possible")
        )
    
    # 13) Remove patients from year 2010 because data protocol was not followed
    removed_patient = patient |> 
        dplyr::filter(year == 2010) |> 
        dplyr::summarise(.by = study_id) |> 
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "excluded", 
            comment = paste0("remove patients from 2010 because data protocoll was not followed")
        )

    # FIRST Filter of all patients to reduce computational burden in following data setup
    patient = patient |> 
        dplyr::filter(!study_id %in% removed_patient$study_id) 

    # Create own new variables
    # NOTE: ALL durations are (date_end - date_start + 1) because we consider a state to occur at 00:00Uhr and go until 23:59. Thus, sames dates --> 1 day of duration
    patient = patient |> 
        # Variables regarding times and censorings
        dplyr::mutate(
            mv_discontinued_date = dplyr::case_when(
                # A patient can only be MV'd during his stay on the icu
                # If a patient is MV'd up to icu_discharge_date or beyond, we consider this patient to be censored with MV
                # Thus, mv_discontinued_date is set to NA.
                # The censoring logic is found in the (icu_)censored variable.
                mv_discontinued_date < icu_discharge_date ~ mv_discontinued_date,
                mv_discontinued_date >= icu_discharge_date ~ NA, 
                is.na(mv_discontinued_date) ~ NA,
                is.na(icu_discharge_date) ~ mv_discontinued_date, # Some have no icu_discharge_date.  
                TRUE ~ error_date_flag # Since mv_discontinued_date may be NA, use weird date to identify errors
            ),
            # --- Variable: end_of_obs_event ---
            # Last event of the patient.
            # This is an event somewhen afer icu_admission. 
            # It may be hospital_discharge, death or censored
            # !! We copy the 60 day censoring from the previous data approach
            # NOTE: The +1 is because we consider a patient to be in the state on the day of the event. This is due to how we calculate the time later on (see below)
            end_of_obs_event = as.factor(
                dplyr::case_when(
                    # A patient has either been discharged from the hospital, died or is censored
                    is.na(death_date) & is.na(hospital_discharge_date) ~ "censored", # If never transitioned into absorbing state, subject is censored for sure 
                    !is.na(death_date) ~ dplyr::case_when(
                        as.numeric(difftime(death_date, icu_admission_date, units = "days")) + 1  > censor_horizon ~ "censored", # Censored if event after 60 days of icu_admission
                        # death_date - icu_admission_date > censor_horizon ~ "censored", 
                        as.numeric(difftime(death_date, icu_admission_date, units = "days")) + 1 <= censor_horizon ~ "death",
                        # death_date - icu_admission_date <= censor_horizon ~ "death",
                        TRUE ~ NA
                    ),
                    !is.na(hospital_discharge_date) ~ dplyr::case_when(
                        as.numeric(difftime(hospital_discharge_date, icu_admission_date, units = "days")) + 1 > censor_horizon ~ "censored",
                        # hospital_discharge_date - icu_admission_date > censor_horizon ~ "censored",
                        as.numeric(difftime(hospital_discharge_date, icu_admission_date, units = "days")) + 1 <= censor_horizon ~ "hospital_discharge",
                        # hospital_discharge_date - icu_admission_date <= censor_horizon ~ "hospital_discharge",
                        TRUE ~ NA
                    ),
                    TRUE ~ NA
                )
            ),
            # --- Variable: end_of_icu_event ---
            # This event denotes the last (relevant) event of a patient during his ICU journey.
            # The ICU journey ends if a patient has either been icu_discharge, died or censored (after 60 days)
            end_of_icu_event = as.factor(
                dplyr::case_when(
                    # A patient has either died, is discharged from the icu or censored
                    !is.na(death_date) & !is.na(icu_discharge_date) ~ dplyr::case_when(
                        death_date <= icu_discharge_date ~ dplyr::if_else(
                            as.numeric(difftime(death_date, icu_admission_date, units = "days")) + 1 <= censor_horizon, "death", "censored"
                        ),
                        death_date > icu_discharge_date ~ dplyr::if_else(
                            as.numeric(difftime(icu_discharge_date, icu_admission_date, units = "days")) + 1  <= censor_horizon, "icu_discharge", "censored"
                        ),
                        TRUE ~ NA
                    ),
                    !is.na(death_date) ~ dplyr::case_when(
                        death_date - icu_admission_date  + 1 > censor_horizon ~ "censored",
                        death_date - icu_admission_date + 1 <= censor_horizon ~ "death",
                        TRUE ~ NA
                    ),
                    !is.na(icu_discharge_date) ~ dplyr::case_when(
                        icu_discharge_date - icu_admission_date + 1  > censor_horizon ~ "censored",
                        icu_discharge_date - icu_admission_date + 1 <= censor_horizon ~ "icu_discharge",
                        TRUE ~ NA
                    ),
                    is.na(mv_discontinued_date) & !is.na(icu_discharge_date) ~ "censored", # If mv was never discontinued, we censor the patient at icu_discharge_date
                    is.na(death_date) & is.na(icu_discharge_date) ~ "censored",
                    TRUE ~ NA
                )
            ),
            # --- Variable: (icu_)censored
            # Since we may consider different time frames, two censored states. 
            # censored: Is patient censored after 60days of icu_admission_date
            # icu_censored: Is patient censored while being on icu
            censored = dplyr::case_when(
                # Censor case: No hospital discharge date / no death or longer journey than 60 days. These are the cases censored for sure.
                end_of_obs_event == "censored" ~ TRUE,
                # If person dies on ICU, we can be sure not censored (because already set > 60 days to censored in previous step)
                end_of_icu_event == "death" ~ FALSE, # If person AFTER ALL THESE CHECKS just died on the icu, not censored
                # Censor case: icu_discharge_date == hospital_discharge date depends on when mv was discontinued
                icu_discharge_date == hospital_discharge_date ~ dplyr::case_when(
                    # a) mv_discontinued_date BEFORE icu_discharge_date (and icu_discharge_date == hospital_discharge_date), then do NOT censor observation, but treat as discharged 
                    mv_discontinued_date < icu_discharge_date ~ FALSE,
                    # b) mv_start_date exists, but mv never ended. Then, patient is discharged with MV which is not possible and thus we censor
                    !is.na(mv_start_date) & is.na(mv_discontinued_date) ~ TRUE,
                    # If no MV took place, discharge without censoring
                    is.na(mv_start_date) & is.na(mv_discontinued_date) ~ FALSE,
                    TRUE ~ NA
                ),
                # Censor case: mv_start_date exists, but no mv_discontinued_case exists. 
                # Then, a patient is censored for sure because we do not allow discharges from ICU without mv_discontinued
                # NOTE: From above: mv_discontinued_date can only be smaller than icu_discharge_date. Else, it is NA
                !is.na(mv_start_date) & is.na(mv_discontinued_date) ~ TRUE,
                # Censor case: mv_discontinued_date < icu_discharge_date < hospital_discharge_date or death_date are not censored
                mv_discontinued_date < icu_discharge_date & icu_discharge_date <= hospital_discharge_date ~ FALSE,
                mv_discontinued_date < icu_discharge_date & icu_discharge_date < death_date ~ FALSE,
                # end_of_icu_event == "death" ~ FALSE, # If person after all these checks has just died on ICU, he is not censored
                TRUE ~ NA
            ),
            # Differentiate between the type of censoring. We only have type 1 and type 3 censoring
            censored_type1 = dplyr::if_else(censored == TRUE & end_of_obs_event == "censored", TRUE, FALSE), # Censoring due to no event within 60 days
            censored_type3 = dplyr::if_else(censored == TRUE & end_of_obs_event != "censored", TRUE, FALSE), # Censoring due to inconsistent mv dates
            # --- Variable: icu_censored ---
            # Is patient censored during his icu journey
            # NOTE: Someone who is less than 60 days on the icu, but more than 60 in the hospital is NOT censored during icu journey 
            # Thus, we only check the end_of_icu_event
            icu_censored = dplyr::case_when(
                end_of_icu_event == "censored" ~ TRUE, # Someone who is less than 60 days on the icu, but more than 60 in the hospital is NOT censored during icu journey 
                end_of_icu_event != "censored" ~ FALSE,
                TRUE ~ NA
            ),
            # --- Variable:  instant_discharge ---
            # If icu_discharge_date == hospital_discharge_date, then patient is discharged from icu and hospital at the same date
            # This seems odd. And after talking to Wolfgang, we only censor the cases where mv:yes -> icu_discharge == hospital_discharge
            # However, even for mv:no -> icu_discharge == hospital_discharge, this seems odd. 
            # So we can later on use this flag to check extent the censored cases and check the effect on our results
            instant_discharge = icu_discharge_date == hospital_discharge_date & !is.na(icu_discharge_date) & !is.na(hospital_discharge_date),
            # --- Variable: end_of_obs_date ---
            # Date when we stop observing the patient's journey. It may due to death, hospital_discahrge or censoring after 60 days
            end_of_obs_date = dplyr::case_when(
                end_of_obs_event == "censored" ~ icu_admission_date + censor_horizon,
                !is.na(death_date) & !is.na(hospital_discharge_date) ~ dplyr::if_else(death_date <= hospital_discharge_date, death_date, hospital_discharge_date),
                !is.na(death_date) ~ death_date,
                !is.na(hospital_discharge_date) ~ hospital_discharge_date,
                TRUE ~ NA
            ),

            # --- Variable: end_of_icu_date
            # Date when the patient "leaves" icu. That may be to discharge, death or censoring
            end_of_icu_date = dplyr::case_when(
                # A person is no longer of interest after icu discharge or after death:
                    # If both dates are given, use the smaller date
                    # If only one is NA, then the other marks the time of the corresponding event (discharge or death)
                    # If both are NA, the patient survivied longer than 60 days in the icu and is thus considered censored
                icu_censored ~ icu_admission_date + censor_horizon,
                !is.na(death_date) & !is.na(icu_discharge_date) ~ dplyr::if_else(death_date <= icu_discharge_date, death_date, icu_discharge_date),
                !is.na(death_date) ~ death_date,
                !is.na(icu_discharge_date) ~ icu_discharge_date,
                TRUE ~ NA
            ),

            hospital_days_auxiliary = as.numeric(difftime(end_of_obs_date, icu_admission_date, units = "days")) + 1, 
            hospital_days = dplyr::if_else(hospital_days_auxiliary > censor_horizon, censor_horizon, hospital_days_auxiliary),
            icu_days_auxiliary= as.numeric(difftime(end_of_icu_date, icu_admission_date, units = "days")) + 1,
            icu_days = dplyr::if_else(icu_days_auxiliary > censor_horizon, censor_horizon, icu_days_auxiliary),
            # NOTE: has_died is ONLY True if patient dies within the censoring horizon (i.e. 60 days)
            has_died = end_of_obs_event == "death",
            has_died_in_icu = end_of_icu_event == "death",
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
            mv_duration = dplyr::case_when(
                # If neither date is NA, then mv_duration is time difference. Else, no mv took place and duration is 0
                !is.na(mv_discontinued_date) & !is.na(mv_start_date) ~ dplyr::case_when(
                    icu_censored ~ pmin(as.numeric(difftime(end_of_icu_date, mv_start_date, units = "days")) + 1, icu_days),
                    # Use max function to have at least 1 day of ventilation. IF both dates are not NA. Since removing the time stamps, start and end date may be identical. Then, duration is 0. But it really is not
                    !icu_censored ~ pmin(as.numeric(difftime(mv_discontinued_date, mv_start_date, units = "days")) + 1, icu_days), 
                    TRUE ~ NA
                ),
                # !is.na(mv_start_date) & !is.na(mv_discontinued_date) ~ as.numeric(difftime(end_of_obs_date, mv_start_date, units = "days")),
                !is.na(mv_start_date) & is.na(mv_discontinued_date) ~ pmin(as.numeric(difftime(end_of_icu_date, mv_start_date, units = "days")) + 1, icu_days),
                is.na(mv_start_date) & is.na(mv_discontinued_date) ~ 0,
                TRUE ~ NA
            )
        ) 

    # Patients cannot go from mv:yes->icu_discharge, but this is observed in the data
    # This is probably an error in the data. The above logic assigned a censored_type3 flag for those observations:
    # For understanding, check: 
        # patient |> dplyr::filter(censored) |> dplyr::summarise(.by = c(end_of_obs_event, censored, censored_type1, censored_type3), n = dplyr::n()) 
        # patient |> dplyr::filter(censored_type3) |> dplyr::summarise(.by = end_of_icu_event)
    # Solutions:
    # 1) Wolfgang suggested to impute a mv_discontinued data which removes the censored state. We choose the day right before the icu_discharge_date to be the mv_discontinued_date to avoid instant transitions
        # --> Sets the censored flag to FALSE [keep censored_type3 anyway - see 2)]
    # 2) We keep the censored_type3 flag such that we can do a "sensivity analysis" where we just censor those type3 censored patients
    # patient = patient |> 
    #     dplyr::mutate(
    #         mv_discontinued_date = dplyr::if_else(censored_type3, icu_discharge_date - 1, mv_discontinued_date),
    #         censored = dplyr::if_else(censored_type3, FALSE, censored)
    #     ) 

    # Filter those who did not spend at least mindays_icu days in icu
    removed_patient = patient |> 
        dplyr::filter(icu_days < mindays_icu) |> 
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "excluded", 
            comment = paste0("number of days in icu below ", mindays_icu, " days")
        )

    # Filter those who died within the first mindays_surv days of icu admission
    # i.e. Who died AND did not spend at least mindays_surv days in icu
    removed_patient = patient |> 
        dplyr::filter(has_died == TRUE) |> 
        dplyr::filter(icu_days < mindays_surv) |> 
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "excluded", 
            comment = paste0("did not survive ", mindays_surv, " days in icu")
        )


    # Remove patients who never had mv
    removed_patient = patient |> 
        dplyr::filter(!has_mv) |> 
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "excluded", 
            comment = paste0("patient never had mv")
        )

    # (SECOND TIME) Remove patients we identified to have a reason for exclusion
    patient = patient |> 
        dplyr::filter(!study_id %in% removed_patient$study_id) 


    # TODO: Would be nice to put this into an extra function. Looks messy
    # --- INTO FUNC START
    # Set every date to NA that is exactly the same as the death date
    # Death is an absolute state and there should not be any other event taking place at this time. 
    # Thereby, cases like mv -> no_mv AND death simplify to no mv -> death which makes more sense
    entries_to_na_long = patient |> 
        dplyr::rename(death = death_date) |> 
        tidyr::pivot_longer(
            cols = ends_with("date"),
            names_to = "event",
            values_to = "event_date"
        ) |>
        dplyr::filter(event != "end_of_obs_date") |>  # This date was only used to identify censored observations
        dplyr::rename(death_date = death) |> 
        dplyr::filter(event_date == death_date) |> 
        dplyr::select(study_id, death_date, event, event_date) 
    # Quick summary:
    # entires_to_na |> dplyr::summarise(.by = event_type, count = dplyr::n()) 

    colnames_to_replace = entries_to_na_long |> 
        dplyr::summarise(.by = event) |> unlist() |> unname()

    # NOTE: To replace the corresponding ectires with NA, we do not use dplyr::rowwise(), we apply dplyr::join bc rowwise if often pretty inefficient
    # entires_to_na contains the event and the date which takes place at the same time as death
    # ONLY these are supposed to be replaced in the original data set. 
    # This has to be considered when using tidyr::pivot_wider() because this function implicitly creates NAs by widening the long data
    entries_to_na = entries_to_na_long |> 
        dplyr::mutate(event_date = TRUE) |> # As flag for the join
        dplyr::select(-death_date) |> 
        tidyr::pivot_wider(
            names_from = event, 
            values_from = event_date,
            values_fill = FALSE
        ) 
    
    entries_with_na = entries_to_na |> 
        dplyr::left_join(
            patient |> dplyr::select(study_id, colnames_to_replace), # Join with patient data set to get all date columns
            by = "study_id",
            suffix = c("", "_lookup")
        ) |> 
        dplyr::mutate(
            dplyr::across(
                # Apply to all date columns of the entires_to_na df (!! These contain booleans! Either True --> Replace with NA or False --> keep original date)
                .cols = dplyr::ends_with("_date"), 
                .fns = ~ dplyr::if_else(.x, lubridate::NA_Date_, get(paste0(dplyr::cur_column(), "_lookup"))) # look up current date value
            )
        ) 
    
    # ### Sanity check:
    # # ONLY for those cases where entries_to_na is TRUE, the date values should be changed to NA
    # # !! NOTE: Date values may be NA from before anyway
    # temp_view = entries_with_na |> dplyr::left_join(entries_to_na, by = "combined_id", suffix = c("", "_cntrl")) 
    # temp_view = temp_view |> dplyr::select(all_of(sort(names(temp_view)))) 
    # temp_view |> View()
    # # If _cntrl is True, then date must be NA and _lookup is non-NA
    # # If _cntrl is False, then date must be identical to _lookup
    # # Check cases, where this is violated:
    # # Violation in ...
    #     # ... discontinued date:
    # temp_view |> 
    #     dplyr::select(contains("mv")) |> 
    #     dplyr::filter(
    #         # If _cntrl is TRUE, then date must be NA and _lookup is non-NA
    #         !(mv_discontinued_date_cntrl & is.na(mv_discontinued_date) & !is.na(mv_discontinued_date_lookup))  
    #     ) |> 
    #     dplyr::filter(
    #         # If _cntrl is FALSE, then date must be identical to _lookup
    #         !(!mv_discontinued_date_cntrl & mv_discontinued_date == mv_discontinued_date_lookup) 
    #     )
    #     # ... icu_discharge_date:
    # temp_view |> 
    #     dplyr::select(contains("icu")) |> 
    #     dplyr::filter(
    #         # If _cntrl is TRUE, then date must be NA and _lookup is non-NA
    #         !(icu_discharge_date_cntrl & is.na(icu_discharge_date) & !is.na(icu_discharge_date_lookup))  
    #     ) |> 
    #     dplyr::filter(
    #         # If _cntrl is FALSE, then date must be identical to _lookup
    #         !(!icu_discharge_date_cntrl & icu_discharge_date == icu_discharge_date_lookup) 
    #     )
    #     # ...hospital_discharge_date:
    # temp_view |> 
    #     dplyr::select(contains("hospital")) |> 
    #     dplyr::filter(
    #         # If _cntrl is TRUE, then date must be NA and _lookup is non-NA
    #         !(hospital_discharge_date_cntrl & is.na(hospital_discharge_date) & !is.na(hospital_discharge_date_lookup))  
    #     ) |> 
    #     dplyr::filter(
    #         # If _cntrl is FALSE, then date must be identical to _lookup
    #         !(!hospital_discharge_date_cntrl & hospital_discharge_date == hospital_discharge_date_lookup) 
    #     )
    # --- INTO FUNC END
    
    # Replace the date with NA where date is same as at death date
    patient[patient$study_id %in% entries_with_na$study_id, colnames_to_replace] = entries_with_na[, colnames_to_replace]

    # Asserts ---
    # TODO: Add assert case to check everything went fine here    
    # Check that mv_discontinued_date is 1 day before icu_discharge_date where censored_type3 and no NAs and no censored

    # Check that none of the date columns contain an error_date_flag (value that singals something went wrong in the variable assignment)
    has_error_date_flag  = (patient |> dplyr::filter(dplyr::if_any(dplyr::ends_with("_date"), ~.x == error_date_flag)) |> nrow()) != 0
    assertthat::assert_that(!has_error_date_flag, msg = paste("at least one date column contains the error date flag value:", error_date_flag))

    # Check that mv_discontinued_date does not come AFTER icu_discharge_date
    has_mv_discontinued_date_after_icu_discharge_date = (patient |> dplyr::filter(mv_discontinued_date > icu_discharge_date) |> nrow()) != 0
    assertthat::assert_that(!has_mv_discontinued_date_after_icu_discharge_date, msg = ("some patients have a mv_discontinued_date AFTER icu_discharge_date"))

    # Check that all patients, who leave the icu with mv:yes, are censored (i.e. who have mv_discontinued and icu_discharge at same date OR no mv_discontinued at all BUT a icu_discharge_date)
        # a) mv_discontinued is non-NA, but AFTER icu_discharge. These cases must be censored
    is_censored_if_patient_leaves_icu_with_mv = patient |> dplyr::filter(mv_discontinued_date >= icu_discharge_date) |> nrow ()  == patient |> dplyr::filter(censored, mv_discontinued_date >= icu_discharge_date) |> nrow () 
    assertthat::assert_that(is_censored_if_patient_leaves_icu_with_mv, msg = ("some patients leave icu with status mv:yes WITHOUT being censored (case: mv_discontinued_date >= icu_discharge_date)"))
        # b) mv_discontinued never appeared in the data, but the patient has an icu_discharge_date
    is_censored_if_patient_leaves_icu_with_mv = patient |> dplyr::filter(!is.na(mv_start_date), is.na(mv_discontinued_date), !is.na(icu_discharge_date)) |> nrow ()  == patient |> dplyr::filter(censored, !is.na(mv_start_date), is.na(mv_discontinued_date), !is.na(icu_discharge_date)) |> nrow () 
    assertthat::assert_that(is_censored_if_patient_leaves_icu_with_mv, msg = ("some patients leave icu with status mv:yes WITHOUT being censored (case: has mv_start_date and icu_discharge_date, but not mv_discontinued_date)"))

    # End of obs date always >= end of icu obs date
    has_end_of_icu_date_after_end_of_obs_date  = (patient |> dplyr::filter(end_of_obs_date < end_of_icu_date) |> nrow()) != 0
    assertthat::assert_that(!has_end_of_icu_date_after_end_of_obs_date, msg = ("some patients have their end_of_icu_date AFTER end_of_obs_date"))

    # Check that no hospital_days > 60
    has_hospital_days_larger_60 = (patient |> dplyr::filter(hospital_days > 60) |> nrow()) != 0
    assertthat::assert_that(!has_hospital_days_larger_60, msg = paste("some patients have hospital_days larger", censor_horizon))

    # Check that no icu_days > 60
    has_icu_days_larger_60 = (patient |> dplyr::filter(icu_days > 60) |> nrow()) != 0
    assertthat::assert_that(!has_icu_days_larger_60, msg = paste("some patients have hospital_days larger", censor_horizon))

    # Check that everyone has minimal mv_duration (i.e. has been ventilated at all). 
        # Since discrete time, minimal duration is 1 one
        # NOTE: During data creation, non-zero duration are 
    has_mv_duration_smaller_1 = patient |> dplyr::filter(mv_duration < 1) |> nrow() != 0
    assertthat::assert_that(!has_mv_duration_smaller_1, msg = "mv_duration is smaller than 1 for some patients")

    # Check that mv_duration is not larger than icu_days
    has_mv_duration_longer_than_icu_days = (patient |> dplyr::filter(mv_duration > icu_days) |> nrow()) != 0
    assertthat::assert_that(!has_mv_duration_longer_than_icu_days, msg = "some patients have a longer mv_duration than icu_days")
    # patient |> 
    # dplyr::mutate(issue = mv_duration > icu_days) |> 
    # ggplot() + 
    # geom_point(aes(x = mv_duration, y = icu_days, color = issue)) + 
    # facet_wrap(~end_of_icu_event)

    # Check how many missing events exist, i.e. for how many ppl we neither have a date of icu discharge nor a time of death. All these cases have to be censored
    is_censored_if_absorbing_states_NA = patient |> 
        dplyr::filter(is.na(death_date), is.na(icu_discharge_date)) |> 
        nrow() == 
        # All of these cases are censored. 
        patient |> 
        dplyr::filter(is.na(death_date), is.na(icu_discharge_date), censored) |> 
        nrow()
    assertthat::assert_that(is_censored_if_absorbing_states_NA, msg = "there are subjects without an absorbing state date who are not censored")

    # Check: survivors do not have died_in_icu == TRUE
    has_survivors_who_died_in_icu = (patient |> dplyr::filter(!has_died, has_died_in_icu) |> nrow()) != 0
    assertthat::assert_that(!has_survivors_who_died_in_icu, msg = "patients who have not died (has_died == F) have the flag has_died_in_icu == T")

    # Check that no icu_day is longer than 61
    has_icu_days_larger_than_60 = patient |> dplyr::filter(icu_days > censor_horizon) |> nrow() != 0
    assertthat::assert_that(!has_icu_days_larger_than_60, msg = paste0("icu_days for some patients is larger than ", censor_horizon, ". This is not allowed because we censor after ", censor_horizon, " after icu_admission_date"))

    # Check that no mv_duration is longer than 61
    has_mv_duration_larger_than_60 = patient |> dplyr::filter(mv_duration > censor_horizon) |> nrow() != 0
    assertthat::assert_that(!has_mv_duration_larger_than_60, msg = paste0("mv_duration for some patients is larger than ", censor_horizon, ". This is not allowed because we censor after ", censor_horizon, " after icu_admission_date"))

    # Check that no patients from 2010 are contained in the data
    has_patients_from_2010 = (patient |> 
        dplyr::filter(year == 2010) |> 
        nrow()) != 0
    assertthat::assert_that(!has_patients_from_2010, msg = "Data set contains patients from 2010. These should be removed")

    # Check that there are no patients with events BEFORE hospital admission or AFTER hospital discharge
    has_events_outside_observation_frame = (patient |> 
            dplyr::mutate(admission = hospital_admission_date, discharge = hospital_discharge_date) |> 
            tidyr::pivot_longer(
                cols = ends_with("date"),
                names_to = "event_type",
                values_to = "event_date"
            ) |> 
            dplyr::group_by(study_id) |> 
            dplyr::filter(event_date < admission | event_date > discharge) |> 
            dplyr::select(study_id, admission, event_type, event_date) |> 
            dplyr::ungroup() |> 
            dplyr::summarise(.by = study_id) |> 
            nrow()) != 0
    assertthat::assert_that(!has_events_outside_observation_frame, msg = "Patients have events BEFORE hospital admission or AFTER hospital discharge")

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
        dplyr::filter(is.na(death_date), is.na(hospital_discharge_date)) |> 
        dplyr::filter(!censored) |> 
        nrow() != 0
    assertthat::assert_that(!censored_if_dates_missing, msg = "For at least 1 observation, both dates (death and hospital discharge) are NA, but patient is not censored")

    # Check that death_date and icu_discharge_date only both are NA if censored
    censored_if_icu_dates_missing = patient |> 
        dplyr::filter(is.na(death_date), is.na(icu_discharge_date)) |> 
        dplyr::filter(!icu_censored) |> 
        nrow() != 0
    assertthat::assert_that(!censored_if_icu_dates_missing, msg = "For at least 1 observation, both dates (death and icu discharge) are NA, but patient is not censored")

    # Check that end_of_obs_date and end_of_obs_event is non-NA
    NAs_in_end_of_obs_event  = (patient |> dplyr::filter(is.na(end_of_obs_event)) |> nrow()) != 0
    assertthat::assert_that(!NAs_in_end_of_obs_event, msg = "end_of_obs_event contains NAs")
    NAs_in_end_of_obs_date = (patient |> dplyr::filter(is.na(end_of_obs_date)) |> nrow()) != 0
    assertthat::assert_that(!NAs_in_end_of_obs_date, msg = "end_of_obs_date contains NAs")

    # Check boolean variables do not contain NAs
    NAs_in_booleans = (patient |> 
        dplyr::select(contains("censored"), contains("has_")) |> 
        dplyr::filter(dplyr::if_any(dplyr::everything(), ~ is.na(.x))) |> 
        nrow()) != 0
    assertthat::assert_that(!NAs_in_booleans, msg = "at least one boolean variable contains NA")

    # Check mv_duration is non-NA (either 0 or non-zero)
    NAs_in_mv_duration = (patient |> dplyr::filter(is.na(mv_duration)) |> nrow()) != 0
    assertthat::assert_that(!NAs_in_mv_duration, msg = "Check mv_duration is non-NA (either 0 or non-zero)")

    # Check mv_duration is strictly positive (only include patients that were mechanically ventilated)
    nonpositive_vals_in_mv_duration = (patient |> dplyr::filter(mv_duration <= 0) |> nrow()) != 0
    assertthat::assert_that(!nonpositive_vals_in_mv_duration, msg = "Check mv_duration is > 0")

    # Check that everyone that is still alive on icu and not discharged yet, is censored
    is_censored_if_alive_and_not_discharged = (patient |> dplyr::filter(!has_died, is.na(icu_discharge_date), !censored) |> nrow()) == 0
    assertthat::assert_that(is_censored_if_alive_and_not_discharged, msg = "Check that everyone that is still alive on icu and not discharged yet, is censored")

    # General Check: None of our has_ variables is NA
    NAs_in_our_booleans = (patient |> dplyr::select(contains("has"), -contains("orig_")) |> dplyr::filter(dplyr::if_all(everything(), ~is.na(.))) |> nrow()) != 0
    assertthat::assert_that(!NAs_in_our_booleans, msg = "Some of the booleans we created are NA")

    # Check that no patient is censored if he died within the 60 days
    censored_patient_died = patient |> dplyr::filter(has_died, censored) |> nrow() == 0
    assertthat::assert_that(censored_patient_died, msg = "At least one censored patient died within the 60 days. Thus, this patient must not be censored.")

    # Check that no patient has an event after they died 
    has_no_events_after_death = (patient |> 
            dplyr::mutate(death = death_date) |> 
            tidyr::pivot_longer(
                cols = ends_with("date"),
                names_to = "event_type",
                values_to = "event_date"
            ) |> 
            dplyr::group_by(study_id) |> 
            dplyr::filter(event_date > death) |> 
            nrow()) == 0
    assertthat::assert_that(has_no_events_after_death, msg = "There are subjects with events after death.")

    # Check that no patient has any event at the same time as their time of death
    has_no_simultaneous_event_with_death = patient |> 
        dplyr::select(study_id, death = death_date, ends_with("_date"), -end_of_obs_date) |> 
        dplyr::filter(
            dplyr::if_any(
                ends_with("_date"), 
                ~ .x == death
            )
        ) |> nrow() == 0
    assertthat::assert_that(has_no_simultaneous_event_with_death, msg = "There are subjects with events at the same time as their time of death.")

    # Check that only patients with mv are in the data set
    has_only_patients_with_mv = (patient |> 
        dplyr::filter(!has_mv) |> 
        nrow()) == 0
    assertthat::assert_that(has_only_patients_with_mv, msg = "There are patients without MV in the data set.")
    

    # Finally, add time columns for the journey of a patient:
    # NOTE: We assume that each transition takes place at 23.59 o'clock of the corresponding day
    # That means: If a patient has the same mv_start_date and mv_discontinued_date, the mv duration is 1 day
    # !! -- NOTE: In general: 
    # If time > 60, this implies the event took place after censoring! Thus, we can set all times that are larger than 60 to NA because - for our consideration - these events did not take place 

    # Course of a patient is fully described by:
        # 0) Hospital admission date: Date when we start recording his journey
        # 1) ICU admission date: Date when he is admitted to icu. This is where t = 0 
        # 2) Start date of MV (data set only contains patient who received MV)
        # 3) optional: Date when MV discontinued (may no exist e.g. if patient dies)
        # 4) icu discharge or death date: Date when person leaves icu or dies
        # 5) hospital discharge or death date: Date when patient leaves hospital or dies
    patient = patient |> 
        # TODO: Put this logic into a nice function and not ugly code..
        dplyr::mutate(
            # step 0)
            # Maybe the following variable is interesting for analysis
            # i.e. do all patients go from hos -> icu? Or are there some remaining longer in the hospital and are then moved to icu? --> Would that contain (model) relevant information
            time_until_icu = abs(as.numeric(difftime(hospital_admission_date, icu_admission_date, units = "days"))),
            # step 1)
            icu_admission_time = 0,
            # step 2)
            mv_start_time = as.numeric(difftime(mv_start_date, icu_admission_date, units = "days")),            
            mv_start_time = dplyr::if_else(mv_start_time > censor_horizon, NA, mv_start_time),
            # step 3)
            # To ensure that we account for the ceiling approach used in mv_duration, we use mv_duration to define mv_discontinued_time
            # mv_discontinued_time = mv_start_time + mv_duration, 
            mv_discontinued_time = as.numeric(difftime(mv_discontinued_date, icu_admission_date, units = "days")) + 1,       
            mv_discontinued_time = dplyr::if_else(mv_discontinued_time> censor_horizon, NA, mv_discontinued_time),
            # step 4).1
            icu_discharge_time = as.numeric(difftime(icu_discharge_date, icu_admission_date, units = "days")) + 1,       
            icu_discharge_time = dplyr::if_else(icu_discharge_time > censor_horizon, NA, icu_discharge_time),
            # step 4).2
            death_time = as.numeric(difftime(death_date, icu_admission_date, units = "days")) + 1,               
            death_time = dplyr::if_else(death_time > censor_horizon, NA, death_time),
            # step 5)
            hospital_discharge_time = as.numeric(difftime(hospital_discharge_date, icu_admission_date, units = "days")) + 1,
            hospital_discharge_time = dplyr::if_else(hospital_discharge_time > censor_horizon, NA, hospital_discharge_time)
        ) 

    # TODO: Put this into the above mutat call
    # Following the censoring logic, we have cases where a patient's journey is censored even before reaching the censorig horizon
    # This is the case if patient is discharged while mv:yes
    # Thus, remove icu_discharge_time and hospital_discharge_time for those cases
    patient = patient |> 
        dplyr::group_by(study_id) |> 
        dplyr::mutate(
            censored_time  = dplyr::case_when(
                !censored ~ NA,
                censored_type1 ~ censor_horizon,
                # min() function throws a warning if empty input is given which happens if both dates are NA
                # This should not happen due to the case selection logic, but the code still seems to evaluate the min() function? 
                # Thus, use flag 99 to later on filter for errors
                censored_type3 ~ min(icu_discharge_time, hospital_discharge_time, 99, na.rm = TRUE), 
                TRUE ~ -1 # Flag to check if everything went right
            ),
            .after = hospital_discharge_time
        ) |> 
        dplyr::ungroup() |> 
        dplyr::mutate(
            icu_discharge_time = dplyr::if_else(
                censored_type3 == TRUE,
                NA, icu_discharge_time
            ),
            hospital_discharge_time = dplyr::if_else(
                censored_type3 == TRUE,
                NA, hospital_discharge_time
            )
        )
    
    # 
    
    # Check that censored_time was created correctly
    # 1) No 99 in censored_time
    has_99_in_censored_time = (patient |> dplyr::filter(censored_time == 99) |> nrow()) != 0
    assertthat::assert_that(!has_99_in_censored_time, msg = "99 in censored_time. This indicates that min() function was applied to an empty set. This should not happen during variable creation.")
    # 2) No -1 in censored_time
    has_neg1_in_censored_time = (patient |> dplyr::filter(censored_time == -1) |> nrow()) != 0
    assertthat::assert_that(!has_neg1_in_censored_time, msg = "-1 in censored_time. This indicates that no case of the case_when() in variable creation.")

    # Check that no time is larger than the censoring horizon
    has_time_larger_censor_horizon = (patient |> dplyr::filter(dplyr::if_any(ends_with("_time"), ~ .x > censor_horizon)) |> nrow()) != 0
    assertthat::assert_that(!has_time_larger_censor_horizon, msg = paste0("At least one time variable is larger than the censoring horizon of ", censor_horizon, " days."))

    patient = patient |>
        # TODO: Comment following line for more info in output df if needed
        dplyr::select(-c(contains("_date"), contains("_event"), contains("_auxiliary"))) |> 
        dplyr::select(study_id, contains("id"), contains("_time"), everything()) 

    # The View() function may display NAs as "Invalid Number". This is supposed to be due to how View displays values
    # However, "Invalid Number"-values may be NAs, NaNs, or Infs. To Ensure we just have one type of missingness, run Check
    # As sanity check: 
    is_all_NAs_df = patient |> 
        dplyr::summarise(
            across(
            ends_with("_time"),
            list(
                any_na   = ~ any(is.na(.x)),
                any_nan  = ~ any(is.nan(.x)),
                any_inf  = ~ any(is.infinite(.x))
            ),
            .names = "{.col}_{.fn}"
            )
        ) |> 
        tidyr::pivot_longer(
            cols = contains("any"),
            names_to = c("event", "check"),
            names_pattern = "(.*)_time_any_(.*)",
            values_to = "contains"
        )  
        # dplyr::summarise(
        #     .by = check,
        #     na = any(contains),
        #     nan = any(contains),
        #     inf = any(contains)
        # ) 
    is_all_NAs = any(is_all_NAs_df$contains[is_all_NAs_df$check == "na"]) && !any(is_all_NAs_df$contains[is_all_NAs_df$check %in% c("nan", "inf")])
    assertthat::assert_that(is_all_NAs, msg = "During time creation on the patient data set, some NAN or Inf values were created.")

    ### Append ICU data on patient
    # Reduce ICU data set to relevant columns 
    icu = icu |> dplyr::select(
        icu_id, hospital_name, hospital_beds, city, country_id
    )

    # So far, the relevant columns in icu did not contain any NAs 
    # General Assert case to check if adding a column introduces NAs: 
    has_NA_in_any_icu_column = anyNA(icu)
    assertthat::assert_that(!has_NA_in_any_icu_column, msg = "CAUTION: Selected variables of the icu data set contain NA. So far, this was not the case. Make sure this doesnt break the code!")

    # Left join icu onto patient
    patient = patient |> 
        dplyr::left_join(
            icu,
            by = "icu_id",
            suffix = c("", "_from_icu_df")
        )
    has_same_names_patient_and_icu = any(stringi::stri_detect_fixed(names(patient), "_from_icu_df"))
    assertthat::assert_that(!has_same_names_patient_and_icu, msg = "During left_join of icu onto patient, there appeared to be identical column names. Check if this is redundant information and remove or fix the name clash")

    # --- patient long format ---
    patient_long = patient |> 
        tidyr::pivot_longer(
            # cols = c(
            #     # Course of a patient is fully described by:
            #         # 1) Hospital admission date: Date when we start recording his journey
            #         # 2) ICU admission date: Date when he is admitted to icu. This is where t = 0 
            #         # 3) optional: Start date of MV 
            #         # 4) optional: Date when MV discontinued
            #         # 5) icu discharge or death date: Date when person leaves icu (dead or alive...) and our consideration stops
            #         # 6) optional: hospital discharge date: Date when patient leaves hospital
            #     # Thus, we can elongate the whole df, filling an event_date column with each of these dates and we just drop rows where event_date is NA
            #     # Thereby, we drop events that did not happend anyway resulting in a correctly ordered patient journey. Then, mutate the date to be t = 0 for icu_admission_date
            #     # "hospital_admission_time",  # step 1)
            #     "icu_admission_time",       # step 2)
            #     "mv_start_time",            # step 3)
            #     "mv_discontinued_time",     # step 4)
            #     "icu_discharge_time",       # step 5).1
            #     "death_time",               # step 5).2
            #     "hospital_discharge_time",   # step 6)
            #     "censored_time"            # step 7) time when observation is censored (if ever)
            # ),
            cols = ends_with("time"),
            names_to = "event_type", 
            names_pattern = "(.*)_time",
            values_to = "time"
        ) |> 
        dplyr::filter(!is.na(time)) |>      # Filter rows where event_date is NA. These events did not happend then
        dplyr::arrange(study_id, time) |>   # Ensure events are ordered correctly
        dplyr::select(study_id, contains("id"), time, event_type, , everything()) 

        # Create time-varying mv_duration
        # To avoid identical time scale, consider the mv_duration AFTER MV has been discontinued! 
        # That is, the time varying variable does not track the duration of MV so far, but tracks the total duration of MV after MV has been discontinued
        # TODO: Put into function
        patient_long = patient_long |> 
            dplyr::group_by(study_id) |> 
            # For each patient, identify the time at which mv was discontinued (if ever)
            dplyr::mutate(
                # Set mv_discontinued_time to a value larger than censoring_horizon if mv was never discontinued. This ensures that min() always returns a value
                mv_discontinued_time = dplyr::if_else(event_type == "mv_discontinued", time, censor_horizon + 1),
                mv_discontinued_time = min(mv_discontinued_time),
            ) |> 
            # Use mv_discontinued_time to create time varying mv_duration
            # NOTE: If mv was never discontinued, mv_discontinued_time is NA and thus, commpleted_mv_duration is always 0
            dplyr::mutate(
                # If mv was never discontinued, completed_mv_duration is always 0 because we set time to 99 in those cases
                completed_mv_duration = dplyr::if_else(time >= mv_discontinued_time, mv_duration, 0), 
            ) |> 
            dplyr::ungroup() |> 
            dplyr::select(-mv_discontinued_time)
    
    # Check that completed_mv_duration is non-NA
    NAs_in_completed_mv_duration = (patient_long |> dplyr::filter(is.na(completed_mv_duration)) |> nrow()) != 0
    assertthat::assert_that(!NAs_in_completed_mv_duration, msg = "NAs in completed_mv_duration")


    ##########################################################################################################
    ########################################## Merge DAILY into patient / patient_long #######################
    ##########################################################################################################
    # TODO: Check that no NAs where other asserts are
    # TODO: Check that nutrition route only contains oral or parenteral 

    # Reduce daily to the study_ids that remain relevant
    daily = daily |> 
        dplyr::filter(study_id %in% patient$study_id) 

    # NOTE: We filtered incomplete cases before, such that daily only consists of complete cases

    # Create / fix variables of interest
    daily = daily |> 
        dplyr::summarise(
            .by = study_id, 
        # - weight: use for "per kg" variables
            weight_kg = mean(weight_kg), # weight should not really vary over the 4 days anyway
        # - route of nutrition (number of days with oral or parenteral nutrition between days 0-4 post admission) 
            # Variable: oral_nutrition_yn 
            # TODO: Put into categorical variable: oral, parenteral, missing 
            n_days_oral_nutrition_d1_4 = sum(has_oral_nutrition),
        # - number of days with protein intake < 0.8 g/kg day 
            # Variable: totalprotein !! RENAME (missing at 2426 cases: daily |> dplyr::filter(is.na(totalprotein)) |> dplyr::summarise(.by = study_id) |> nrow())
            # TODO: totalprotein / kg
            n_days_low_protein_intake_d1_4 = sum(total_protein_g / weight_kg < low_protein_threshold),
        # - numer of days with a calorie intake > 70% of target between days 0-4 post admission
            # Variable: totalcalories !! RENAME
            n_days_low_calorie_intake_d1_4 = sum(total_calories_kcal / goal_calories_kcal < low_calorie_ratio_threshold),
        # - number of days with propofol therapy between days 0-4 post admission
            # Variable: propofol_yn (25 missing)
            n_days_propofol_d1_4 = sum(propofol > 0)
        )

        # dplyr::mutate(
        #     nutrition_route = as.factor(dplyr::case_when(
        #         has_oral_nutrition == TRUE ~ "oral",
        #         has_oral_nutrition == FALSE ~ "parenteral",
        #         is.na(has_oral_nutrition) ~ "missing",  # Should not appear
        #         TRUE ~ NA                               # Should not appear
        #     ))
        # ) |> 
        # # ! Nutze Anteile an beobachteten Tagen, weil NAs in Tagen möglich und dann cumsum NAs oder 0 für Nas 
        # dplyr::mutate(
        #     n_days_propofol_tv = cumsum(propofol > 0),

        #     # For how many of the passed days was the protein consumption low? 
        #     # ISSUE: How to deal with NAs? --> Either NAs are counted as day of high enough protein intake (NA as 1) or not (NA as 0)
        #     # SOLUTION: Use ratio of low protein days relative to number of recorded days
        #         # Not sure if I should also include the number of days I have information on... 
        #         # bc then: ratio = 0.5 for 2 days is different to 0.5 for 4 days
        #     has_protein = !is.na(total_protein_g),
        #     n_days_protein_measured = cumsum(has_protein),
        #     # Was protein consumption below the threshold on a given day
        #     low_protein = total_protein_g / weight_kg < low_protein_threshold, 
        #     n_days_low_protein_tv = cumsum(tidyr::replace_na(low_protein, 0)),
        #     # --- Variable of interest --- 
        #     # Of how many of the measured days was the protein low
        #     low_protein_day_ratio_tv = n_days_low_protein_tv / n_days_protein_measured,

        #     # Same logic as above...
        #     has_calories = !is.na(total_calories_kcal),
        #     n_days_calories_measured = cumsum(has_calories),
        #     low_calories = total_calories_kcal / goal_calories_kcal < low_calorie_ratio_threshold,
        #     n_days_low_calories_tv = cumsum(tidyr::replace_na(low_calories, 0)),
        #     low_calorie_day_ratio_tv = n_days_low_calories_tv / n_days_calories_measured,

        #     .by = study_id
        # )  
        # # dplyr::select(
        # #     -c(has_oral_nutrition, n_days_protein_measured, n_days_calories_measured)
        # # )

    # MAYBE: Impute missing values using total_calories or goal_calories? And then put probability of having reaching the limit? 
    # Add probability to days; maybe also include disease or something? Not sure... Also, how does that behave with future model I fit? Do I need to consider the uncertainty somehow? (Bayes? lol)
    # Use imputation (paper) and then argue that the resulting error is not too relavent bc relatively little number of cases have missing info BUT can I quantify this error somehow? Espeically the error on top of the final result? 
    # ISSUE: Some total_protein_g values are unreasonably low, I guess... 
    # That is, some values are below 1 while total_calories_kcal are well above 500. Wtf.. 
    # Idea FOR NOW: Also impute these values which seem rather odd BECAUSE these are pretty low...
    # Check:  daily |> dplyr::mutate(low = total_protein_g < 1) |> ggplot(aes(x = total_calories_kcal, y = total_protein_g, color = nutrition_route)) + geom_point() + facet_wrap(~low, scales = "free")

    # TODO: REMOVE:
    # For now, filter IDs where protein_g or calories are missing

    # has_NA_in_factor_variable = any(daily |> dplyr::summarise(across(where(is.factor), ~ anyNA(.), .names = "has_NA_{.col}")))
    # assertthat::assert_that(!has_NA_in_factor_variable, msg = "The DAILY data set contains NAs in a factor variable. This should not be the case. Instead, use factor 'missing' to replace NAs.")

    # Clean relevant variables


    ## 2) Assert cases for daily

    # 3) Merge daily and patient long
    # Note: Add to LONG format because new variables may be time-varying 
    # Also: Use LOCF join bc not all c(study_id, time) combinatios may exist in the patient_long 
    # patient_info_not_in_daily = setdiff(names(patient_long), names(daily))
    # daily_info_not_in_patient = setdiff(names(daily), names(patient_long))


    # TODO: Put this check into one function call. Should be pretty easy there
    # Check if this code removes NAs in patient_long where NAs should actually be... 
        # Not sure if this might fill NAs where observations are actually missing
    # has_NA_prior_patient_long = is.na(patient_long)
    # patient_long_prior_names = names(patient_long)
    # patient_long_prior_rows = (patient_long |> dplyr::mutate(row_id = paste0("id:", study_id, "_t:", time)))$row_id

    patient_long = patient_long |> 
        dplyr::left_join(
            daily,
            by = "study_id",
            suffix = c("", "_daily")
        ) 
        # dplyr::full_join(
        #     daily,
        #     by = c("study_id", "time"),
        #     suffix = c("", "_daily")
        # ) |> 
        # dplyr::arrange(study_idime) |> 
        # dplyr::group_by(study_id) |> 
        # # Fill now missing entries with above value. 
        # # NOTE: All subjects have an event at time = 0 and daily starts at 1 s.t. all patients have one row to copy from
        # tidyr::fill(.direction = "down", patient_info_not_in_daily) |> 
        # tidyr::fill(.direction = "down", daily_info_not_in_patient) |> 
        # dplyr::ungroup() 
    
    # has_same_patient_NAs = all(has_NA_prior_patient_long == is.na(patient_long |> dplyr::filter(paste0("id:", study_id, "_t:", time) %in% patient_long_prior_rows) |> dplyr::select(dplyr::all_of(patient_long_prior_names))))
    # TODO assertthat...
    # TODO has_same_NAs_daily = 
    # TODO Check that no _daily in resulting df. Else, name clash --> redundant info or different info, but resolve name clash
    # TODO: has_oral_nutrition contains NA bc we actually have no information here... How do I handle this? 

    # remove = daily |> dplyr::filter(is.na(total_protein_g) | is.na(total_calories_kcal)) |> dplyr::summarise(.by = study_id)
    # patient = patient |> dplyr::filter(!study_id %in% remove$study_id)
    # patient_long = patient_long |> dplyr::filter(!study_id %in% remove$study_id)


    ## 4) Assert Cases for newly created variables
    has_NA_in_factor_variable = any(patient_long |> dplyr::summarise(across(where(is.factor), ~ anyNA(.), .names = "has_NA_{.col}")))
    assertthat::assert_that(!has_NA_in_factor_variable, msg = "The final patient_long data set contains NAs in a factor variable. This should not be the case. Instead, use factor 'missing' to replace NAs.")
 

    saveRDS(patient, file = "consulting05-2025-mv/data/patient.Rds")
    saveRDS(patient_long, file = "consulting05-2025-mv/data/patient_long.Rds")
    saveRDS(removed_patient, file = "consulting05-2025-mv/data/removed_patient.Rds")


    # Print Info message and how many and for what reason were deleted. 
    # Also mention if someone fulfilled multiple filter reasons
    print_removed_patient_infomessage(removed_patient)
}
