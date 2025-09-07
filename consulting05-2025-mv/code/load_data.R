load_data = function(
    # Set parameters for exclusion
    # parameters regarding time scale of survival (days after ICU admission)
    mindays_surv  = 5, # minimal number of days after ICU admission survived
    mindays_icu   = 4, # minimal number of days spent on ICU after ICU admission
    filter_orig_variables = TRUE, # There are a bunch of variables inside the data set. Some of them seem not correct or are just noise (for now). We used the prefix "orig_" for suspicious variables. This flag filters these variables if desired
    censor_horizon = 60 # Number of days after which a subject is censored
){
    # Libraries and references --- 
    library(ggplot2)
    source("consulting05-2025-mv/code/load_data_config.R")
    source("consulting05-2025-mv/code/load_data_functions.R")

    # !!!! NOTE: 
    # Patient is censored after 60 days from icu_admission_date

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
    
    if (filter_orig_variables) patient = patient |> dplyr::select(!contains("orig_"))
    # In case you want to check csv file containing the encodings (which is more easily to read)
    # describe_variables(df = patient, df_name = "patient", output_file = "describe_patient.csv")

    # Remove the time stamps from the date columns
    patient = remove_timp_stamps_from_date_cols(patient)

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
        dplyr::group_by(combined_id) |> 
        dplyr::filter(event_date > death) |> 
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "inconsistent", 
            comment = paste0("event(s) after death")
        )
    
    # 11) Filter patients with events BEFORE hospital admission or AFTER hospital discharge
    # TODO: Assert that there are no such patients left
    removed_patient = patient |> 
        dplyr::mutate(admission = hospital_admission_date, discharge = hospital_discharge_date) |> 
        tidyr::pivot_longer(
            cols = ends_with("date"),
            names_to = "event_type",
            values_to = "event_date"
        ) |> 
        dplyr::group_by(combined_id) |> 
        dplyr::filter(event_date < admission | event_date > discharge) |> 
        dplyr::select(combined_id, admission, event_type, event_date) |> 
        dplyr::ungroup() |> 
        dplyr::summarise(.by = combined_id) |> 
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
        dplyr::summarise(.by = combined_id) |> 
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "inconsistent", 
            comment = paste0("mv_discontinued_date long after icu_discharge_date. Not possible")
        )

    # FIRST Filter of all patients to reduce computational burden in following data setup
    patient = patient |> 
        dplyr::filter(!combined_id %in% removed_patient$combined_id) 

    # TODO: Assert:
    # No hospital_days > 60, no icu_days > 60
    # End of obs date always >= end of icu obs date
    # Create own new variables
    patient = patient |> 
        dplyr::mutate(
            mv_discontinued_date = dplyr::case_when(
                mv_discontinued_date <= icu_discharge_date ~ mv_discontinued_date,
                mv_discontinued_date == icu_discharge_date + 1 ~ icu_discharge_date,
                TRUE ~ mv_discontinued_date
            ),
            # --- Variable: end_of_obs_event ---
            # Last event of the patient.
            # This is an event somewhen afer icu_admission. 
            # It may be hospital_discharge, death or censored
            # !! We copy the 60 day censoring from the previous data approach
            end_of_obs_event = as.factor(
                dplyr::case_when(
                    # A patient has either been discharged from the hospital, died or is censored
                    is.na(death_date) & is.na(hospital_discharge_date) ~ "censored", # If neither is given, subject is censored for sure
                    !is.na(death_date) ~ dplyr::case_when(
                        death_date - icu_admission_date > censor_horizon ~ "censored", # Censored if event after 60 days of icu_admission
                        death_date - icu_admission_date <= censor_horizon ~ "death",
                        TRUE ~ NA
                    ),
                    !is.na(hospital_discharge_date) ~ dplyr::case_when(
                        icu_discharge_date - icu_admission_date > censor_horizon ~ "censored",
                        icu_discharge_date - icu_admission_date <= censor_horizon ~ "hospital_discharge",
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
                            as.numeric(difftime(death_date, icu_admission_date, units = "days")) <= censor_horizon, "death", "censored"
                        ),
                        death_date > icu_discharge_date ~ dplyr::if_else(
                            as.numeric(difftime(icu_discharge_date, icu_admission_date, units = "days")) <= censor_horizon, "icu_discharge", "censored"
                        ),
                        TRUE ~ NA
                    ),
                    !is.na(death_date) ~ dplyr::case_when(
                        death_date - icu_admission_date > censor_horizon ~ "censored",
                        death_date - icu_admission_date <= censor_horizon ~ "death",
                        TRUE ~ NA
                    ),
                    !is.na(icu_discharge_date) ~ dplyr::case_when(
                        icu_discharge_date - icu_admission_date > censor_horizon ~ "censored",
                        icu_discharge_date - icu_admission_date <= censor_horizon ~ "icu_discharge",
                        TRUE ~ NA
                    ),
                    is.na(death_date) & is.na(icu_discharge_date) ~ "censored",
                    TRUE ~ NA
                )
            ),
            # --- Variable: (icu_)censored
            # Since we may consider different time frames, two censored states. 
            # censored: Is patient censored after 60days of icu_admission_date
            # icu_censored: Is patient censored while being on icu
            censored = end_of_obs_event == "censored",
            icu_censored = end_of_icu_event == "censored", # Someone who is less than 60 days on the icu, but more than 60 in the hospital is NOT censored during icu journey 

            # --- Variable: end_of_obs_date ---
            # Date when we stop observing the patient's journey. It may due to death, hospital_discahrge or censoring after 60 days
            end_of_obs_date = dplyr::case_when(
                censored ~ icu_admission_date + censor_horizon,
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

            hospital_days_uncensored = as.numeric(difftime(end_of_obs_date, icu_admission_date, units = "days")),
            hospital_days = dplyr::if_else(hospital_days_uncensored > censor_horizon, censor_horizon, hospital_days_uncensored),
            icu_days_uncensored = as.numeric(difftime(end_of_icu_date, icu_admission_date, units = "days")),
            icu_days = dplyr::if_else(icu_days_uncensored > censor_horizon, censor_horizon, icu_days_uncensored),
            has_died = !is.na(death_date),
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
                    icu_censored ~ as.numeric(difftime(end_of_icu_date, mv_start_date, units = "days")),
                    # Use max function to have at least 1 day of ventilation. IF both dates are not NA. Since removing the time stamps, start and end date may be identica. Then, duration is 0. But it really is not
                    !icu_censored ~ max(as.numeric(difftime(mv_discontinued_date, mv_start_date, units = "days")), 1, na.rm = TRUE), 
                    TRUE ~ NA
                ),
                # !is.na(mv_start_date) & !is.na(mv_discontinued_date) ~ as.numeric(difftime(end_of_obs_date, mv_start_date, units = "days")),
                !is.na(mv_start_date) & is.na(mv_discontinued_date) ~ as.numeric(difftime(end_of_icu_date, mv_start_date, units = "days")),
                is.na(mv_start_date) & is.na(mv_discontinued_date) ~ 0,
                TRUE ~ NA
            ),
        ) 
    # # Usually only this subset of variables is relevant:
    # test = patient |> 
    #     dplyr::select(
    #         year, study_id,
    #         icu_days, hospital_days, mv_duration,
    #         hospital_admission_date, icu_admission_date, mv_start_date, mv_discontinued_date, icu_discharge_date, end_of_icu_date, death_date, hospital_discharge_date, end_of_obs_date,
    #         end_of_icu_event, end_of_obs_event, icu_censored, censored
    #     ) 
    # # TODO: Add this as filter to the data: icu_days < mv_duration should not be possible
    # # TODO: Assert mv_duration is non-NA (at least 0); But these should be filtered too. So at least 1
    # # TODO: mv_discontinued_date should not be AFTER icu_discharge_date
    # # Check if MV duration is correct:
    # patient |> 
    # dplyr::mutate(issue = mv_duration > icu_days) |> 
    # ggplot() + 
    # geom_point(aes(x = mv_duration, y = icu_days, color = issue)) + 
    # facet_wrap(~end_of_icu_event)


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
        dplyr::filter(!combined_id %in% removed_patient$combined_id) 

    browser()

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
        dplyr::select(combined_id, death_date, event, event_date) 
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
            patient |> dplyr::select(combined_id, colnames_to_replace), # Join with patient data set to get all date columns
            by = "combined_id",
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
    patient[patient$combined_id %in% entries_with_na$combined_id, colnames_to_replace] = entries_with_na[, colnames_to_replace]

    # Asserts ---
    # TODO: Add Assert:
    # Check how many missing events exist, i.e. for how many ppl we neither have a date of icu discharge nor a time of death
    patient |> 
    dplyr::filter(is.na(death_date), is.na(icu_discharge_date)) |> 
    nrow()
    # --> We have 1127 observations where patient has neither been discharge nor died
    # All of these cases are censored. 
    patient |> 
    dplyr::filter(is.na(death_date), is.na(icu_discharge_date), censored) |> 
    nrow()

    # TODO: Move to assert section
    # Check: none who has died has not died_in_icu == TRUE
    table(died = patient$has_died, died_in_icu = patient$has_died_in_icu)


    # TODO
    # Check that no icu_day is longer than 61

    # TODO
    # Check that no mv_duration is longer than 61

    # TODO
    # Check that everyone has mv_duration > 0, DONE, cf. Strg + F nach "nonpositive_vals_in_mv_duration" + "has_only_patients_with_mv"

    # TODO: Check that all events happen during the patient being in the hospital
    # patient |> 
    #         dplyr::select(combined_id, start= hospital_admission_date, end = hospital_discharge_date, ends_with("_date"), -end_of_obs_date) |> 
    #         dplyr::filter(
    #             dplyr::if_any(
    #                 ends_with("_date"), 
    #                 ~ .x >= start & .x <= end 
    #             )
    #         ) |> View() 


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

    # Check has_mv and has_mv_before_icu is non-NA
    NAs_in_has_mv = (patient |> dplyr::filter(is.na(has_mv)) |> nrow()) != 0
    assertthat::assert_that(!NAs_in_has_mv, msg = "has_mv contains NAs")
    NAs_in_has_mv_before_icu = (patient |> dplyr::filter(is.na(has_mv_before_icu)) |> nrow()) != 0
    assertthat::assert_that(!NAs_in_has_mv_before_icu, msg = "has_mv_before_icu contains NAs")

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

    # Check that no patient has an event after they died 
    has_no_events_after_death = (patient |> 
            dplyr::mutate(death = death_date) |> 
            tidyr::pivot_longer(
                cols = ends_with("date"),
                names_to = "event_type",
                values_to = "event_date"
            ) |> 
            dplyr::group_by(combined_id) |> 
            dplyr::filter(event_date > death) |> 
            nrow()) == 0
    assertthat::assert_that(has_no_events_after_death, msg = "There are subjects with events after death.")

    # Check that no patient has any event at the same time as their time of death
    has_no_simultaneous_event_with_death = patient |> 
        dplyr::select(combined_id, death = death_date, ends_with("_date"), -end_of_obs_date) |> 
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


    # Print Info message and how many and for what reason were deleted. 
    # Also mention if someone fulfilled multiple filter reasons
    print_removed_patient_infomessage(removed_patient)
}
