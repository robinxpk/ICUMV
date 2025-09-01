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
            icu_days_uncensored = as.numeric(difftime(end_of_obs_date, icu_admission_date, units = "days")),
            icu_days = dplyr::if_else(icu_days_uncensored > 60, 61, icu_days_uncensored),
            icu_calender_days = floor(icu_days), 
            has_died = !is.na(death_date),
            has_died_in_icu = end_of_obs_event == "death",
            has_mv = dplyr::case_when(
                # patient received mv if at least one of the dates mv_start_date or mv_discontinued_date is non-NA
                # Else, patient did not receive it
                is.na(mv_start_date) & is.na(mv_discontinued_date) ~ FALSE, 
                icu_admission_date == mv_discontinued_date ~ FALSE, # We are only interested in patients that were ventilated for at least some time while on icu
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
    removed_patient = patient |> 
        dplyr::filter(age < 18) |> 
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "excluded", 
            comment = "under age patients"
        )
    
    # Filter patients with events AFTER their death. These seem have some errorneous entries within their journey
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
            cause = "excluded", 
            comment = paste0("events after death")
        )
    
    # Filter patients with events BEFORE hospital admission
    removed_patient = patient |> 
        dplyr::mutate(admission = hospital_admission_date) |> 
        tidyr::pivot_longer(
            cols = ends_with("date"),
            names_to = "event_type",
            values_to = "event_date"
        ) |> 
        dplyr::group_by(combined_id) |> 
        dplyr::filter(event_date < admission) |> 
        dplyr::select(combined_id, admission, event_type, event_date) |> 
        dplyr::ungroup() |> 
        dplyr::summarise(.by = combined_id) |> 
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "excluded", 
            comment = paste0("events before hospital admission")
        )

    # As long as hospital discharge not relevant, skip this filter:
    # # Filter patients with events after hospital discharge
    # removed_patient = patient |> 
    #     dplyr::mutate(discharge = hospital_discharge_date) |> 
    #     tidyr::pivot_longer(
    #         cols = ends_with("date"),
    #         names_to = "event_type",
    #         values_to = "event_date"
    #     ) |> 
    #     dplyr::group_by(combined_id) |> 
    #     dplyr::filter(event_date > discharge) |> 
    #     dplyr::select(combined_id, discharge, event_type, event_date)  |> 
    #     dplyr::ungroup() |> 
    #     dplyr::summarise(.by = combined_id) |> 
    #     add_to_be_removed(
    #         df_base = removed_patient, 
    #         cause = "excluded", 
    #         comment = paste0("events after hospital discharge")
    #     )

    # Remove patients who never had mv
    removed_patient = patient |> 
        dplyr::filter(!has_mv) |> 
        add_to_be_removed(
            df_base = removed_patient, 
            cause = "excluded", 
            comment = paste0("patient never had mv")
        )

    # Remove patients we identified to have a reason for exclusion
    patient = patient |> 
        dplyr::filter(!combined_id %in% removed_patient$combined_id) 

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

    # TODO: 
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

    # TODO
    # Check that no icu_day is longer than 61

    # Check that no mv_duration is longer than 61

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
