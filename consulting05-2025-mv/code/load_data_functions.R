add_to_be_removed <- function(df_to_add, df_base, cause, comment = NULL, id_colname = "study_id", filter_correct = TRUE) {
    # Function used to add the study_id of patient that are supposed to be removed onto the removed_patient data.frame
    # Inputs:
    # df_to_add: rows to be removed from the original data frame. That means, just use dplyr::filter() statements as input to this function
    # df _base: is the current data.frame containing all rows of ppl that ought to be removed
    return(
        rbind(
            df_base,
            df_to_add |>
                dplyr::select(all_of(id_colname)) |>
                dplyr::mutate(
                    cause = cause,
                    comment = comment,
                    filter_correct = filter_correct
                )
        )
    )
}

rename_cols <- function(df, rename_list) {
    # Rename the columns of the data frame `df` using the rename_list.
    # rename_list is expected to have the shape:
    # rename_list = list(
    #     "old_name" = "new_name",
    #     ...
    # )
    names(df)[names(df) %in% names(rename_list)] <- rename_list[names(df)[names(df) %in% names(rename_list)]]
    return(df)
}


add_orig_prefix <- function(df, excluded_cols) {
    # We decided to use an orig_ prefix on the (most of the) initial variables.
    # This allows us to distinguish variables created by us from the already existing ones.
    # However, some variables do not require this prefix (like year or id).
    df |>
        dplyr::rename_with(
            ~ paste0("orig_", .), # Function applied to each column
            .cols = setdiff(names(df), excluded_cols) # Subselection of the columns NOT contained in excluded_cols
        )
}

describe_variables <- function(df, df_name = "df_name", output_file = "test.csv") {
    info <- tibble::tibble(
        df_name = df_name,
        variable = names(df),
        encoding = sapply(df, function(x) class(x)[1]),
        label = sapply(
            df,
            function(x) {
                lbl <- attr(x, "label") |>
                    unname() |>
                    unlist()
                if (is.null(lbl)) "" else lbl
            }
        )
    )
    write.csv2(info, file = output_file)
}

encode_cols <- function(df, encoding_triplets) {
    "
    Function to deal with the variable encoding of data sets.
    Inputs:
        - df: Input data frame which variables will be applied
        - encoding_triplets: Triplet containing the information of which variable / column, the target encoding and - if neccessary - a lookup list to translate the variable values
    "
    for (triplet in encoding_triplets) {
        # Extract the vector of variable values of interest
        entries <- df[, triplet$col] |> unlist()

        # Check if lookup_list is non-NA. If it is not, then use it to replace the current values with the new ones
        if (!is.null(triplet$lookup_list)) entries <- lookup_entries(entries, triplet$lookup_list)

        # If the target encoding is factor, enforce it
        if (triplet$type == "factor") {
            entries <- factor(entries, levels = c(unique(entries), triplet$default))
        } # If target encoding is logical (boolean), enforce it
        else if (triplet$type == "logical") entries <- as.logical(entries)

        # Replace all NAs with the specified default value
        if (any(is.na(entries)) & !is.null(triplet$default)) {
            message(paste0(triplet$col), " has ", length(entries[is.na(entries)]), " NAs which will be replaced by '", triplet$default, "'.")
            entries[is.na(entries)] <- triplet$default
        }

        df[, triplet$col] <- entries
    }

    return(df)
}

lookup_entries <- function(entries, lookup_list) {
    sapply(
        lookup_list[as.character(entries)],
        function(x) if (!is.null(x)) x else NA
    ) |>
        unlist() |>
        unname()
}


remove_timp_stamps_from_date_cols <- function(
  df,
  date_col_identifier = "_date",
  debug = TRUE
) {
    debug_compare_columns <- function(df, df_init) {
        # Compare all non-touched columns are still identical
        has_untouched_identical <- all.equal(
            current = df |> dplyr::select(!contains(date_col_identifier)),
            target = df_init |> dplyr::select(!contains(date_col_identifier))
        )
        assertthat::assert_that(has_untouched_identical)

        # Check if touched columns are identical in terms of their date
        has_touched_identical <- all.equal(
            current = df |> dplyr::select(contains(date_col_identifier)),
            target = df_init |>
                dplyr::select(contains(date_col_identifier)) |>
                dplyr::mutate(
                    across(
                        contains(date_col_identifier),
                        ~ as.Date(.x, format = "%Y-%M-%D")
                    )
                ),
            check.attributes = FALSE # Use to not have all.equal compare attributes. These differ because different code used to identify the date
        )
        assertthat::assert_that(has_touched_identical)
    }
    # Accepts full data frame and uses the date_col_identifier to remove all time stamps from those columns
    if (debug) df_init <- df

    # 1) Identify date columns
    date_cols <- df |>
        dplyr::select(contains(date_col_identifier)) |>
        names()
    # # 2) Convert to Date class
    df[, date_cols] <- df |>
        dplyr::select(date_cols) |>
        dplyr::mutate(dplyr::across(
            .cols = dplyr::everything(),
            .fns = ~ as.Date(lubridate::date(.x))
        ))

    # Check if function worked properly
    if (debug) debug_compare_columns(df, df_init)

    return(df)
}


print_removed_patient_infomessage <- function(
  removed_patient,
  write_log_file = TRUE,
  data_dir = "consulting05-2025-mv/data/",
  log_file_name = "log_removed_patient.log",
  log_file_encoding = "UTF-8"
) {
    msg <- paste0(
        "\n--- INFO on removed patients ---\n",
        "In total, ", removed_patient |> dplyr::summarise(.by = study_id) |> nrow(), " subjects have been removed.\n",
        "\nConsider the following table for reasons why subjects have been removed.\n",
        "NOTE: One patient may occure multiple times for different reasons\n"
    )
    write_log(msg = msg, open = "w", target_dir = data_dir, log_file_name = log_file_name, log_file_encoding = log_file_encoding)

    # Info on all removed patients by reason
    msg_df <- removed_patient |>
        dplyr::summarise(
            .by = c(cause, comment),
            n = dplyr::n()
        ) |>
        dplyr::arrange(cause, desc(n)) |>
        dplyr::select(cause, n, comment)
    write_log(
        target_dir = data_dir, log_file_name = log_file_name, log_file_encoding = log_file_encoding,
        msg = knitr::kable(msg_df, format = "simple")
    )

    # Check if there are any duplicates in removed patients
    msg_df <- removed_patient |>
        dplyr::summarise(.by = study_id, count = dplyr::n()) |>
        dplyr::filter(count > 1)
    write_log(
        target_dir = data_dir, log_file_name = log_file_name, log_file_encoding = log_file_encoding,
        msg = paste0("\nThere are ", nrow(msg_df), " patients that have multiple reasons to be removed.\n")
    )

    msg_df <- msg_df |>
        dplyr::summarise(.by = count, n = dplyr::n()) |>
        dplyr::rename(number_of_reasons = count, subjects = n)
    write_log(
        target_dir = data_dir, log_file_name = log_file_name, log_file_encoding = log_file_encoding,
        msg = knitr::kable(msg_df, format = "simple")
    )
}

write_log <- function(msg, target_dir, log_file_name, log_file_encoding, open = "a") {
    withr::with_connection(list(con = file(paste0(target_dir, log_file_name), open = open, encoding = log_file_encoding)), {
        writeLines(as.character(msg), con)
    })
}

add_censored_columns <- function(patient, censor_horizon, error_date_flag = as.Date("1111-01-01")) {
    # Before taking care of dates clashing with death, check if mv_discontinued_date is !NA for patients with an NA mv_start_date
    # Here, we first have to replace mv_start_date with icu_admission_date to ensure we do not conclude to "not MV'd"
    patient <- patient |>
        dplyr::mutate(
            mv_start_date = dplyr::if_else(is.na(mv_start_date) & !is.na(mv_discontinued_date), icu_admission_date, mv_start_date)
        )

    # Set every date to NA that is exactly the same as the death date
    # Death is an absolute state and there should not be any other event taking place at this time.
    # Thereby, cases like mv -> no_mv AND death simplify to no mv -> death which makes more sense
    # ALSO: Remove any date that takes place after 60 days of icu admission
    entries_to_na_long <- patient |>
        dplyr::rename(death = death_date) |>
        dplyr::mutate(date_limit = icu_admission_date + censor_horizon - 1) |>
        tidyr::pivot_longer(
            # NOTE: the starts_with flag is necessary for unit tests to work
            cols = ends_with("date") & !starts_with("true"),
            names_to = "event",
            values_to = "event_date"
        ) |>
        dplyr::rename(death_date = death) |>
        # Remove dates that are exactly at death date OR any event that is after censoring time
        dplyr::filter(event_date == death_date | event_date > date_limit) |>
        # dplyr::filter(event_date == death_date) |>
        dplyr::select(study_id, death_date, event, event_date)
    # Quick summary:
    # entries_to_na_long |> dplyr::summarise(.by = event, count = dplyr::n())

    colnames_to_replace <- entries_to_na_long |>
        dplyr::summarise(.by = event) |>
        unlist() |>
        unname()

    # NOTE: To replace the corresponding ectires with NA, we do not use dplyr::rowwise(), we apply dplyr::join bc rowwise if often pretty inefficient
    # entires_to_na contains the event and the date which takes place at the same time as death
    # ONLY these are supposed to be replaced in the original data set.
    # This has to be considered when using tidyr::pivot_wider() because this function implicitly creates NAs by widening the long data
    entries_to_na <- entries_to_na_long |>
        dplyr::mutate(event_date = TRUE) |> # As flag for the join
        dplyr::select(-death_date) |>
        tidyr::pivot_wider(
            names_from = event,
            values_from = event_date,
            values_fill = FALSE
        )

    entries_with_na <- entries_to_na |>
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
    # Replace the date with NA where date is same as at death date
    patient[patient$study_id %in% entries_with_na$study_id, colnames_to_replace] <- entries_with_na[, colnames_to_replace]
    # --- INTO FUNC END

    # Remove any event, that takes place after 60 days after icu_admission
    # patient |>
    #     dplyr::mutate(date_limit = icu_admission_date + censor_horizon - 1) |>
    #     tidyr::pivot_longer(
    #         cols = dplyr::contains("_date"),
    #         names_to = "event",
    #         values_to = "date"
    #     ) |>
    #     dplyr::group_by(study_id) |>
    #     dplyr::


    # Contains the logic of when a patient is being censored
    # As auxiliary variable, the end_of_obs_event is introduced
    patient <- patient |>
        # Variables regarding times and censorings
        dplyr::mutate(
            mv_discontinued_date = dplyr::case_when(
                # A patient can only be MV'd during his stay on the icu
                # If a patient is MV'd up to icu_discharge_date or beyond, we consider this patient to be censored with MV [See censored_type3 case 1) below]
                # Thus, mv_discontinued_date is set to NA.
                # The censoring logic is found in the (icu_)censored variable.
                mv_discontinued_date < icu_discharge_date ~ mv_discontinued_date,
                mv_discontinued_date >= icu_discharge_date ~ NA,
                is.na(mv_discontinued_date) ~ NA,
                is.na(icu_discharge_date) ~ mv_discontinued_date, # Some have no icu_discharge_date.
                TRUE ~ error_date_flag # Since mv_discontinued_date may be NA, use odd date as error flag
            )
        ) |>
        dplyr::mutate(
            # --- Variable:  instant_discharge ---
            # If icu_discharge_date == hospital_discharge_date, then patient is discharged from icu and hospital at the same date
            # This seems odd. And after talking to Wolfgang, we only censor the cases where mv:yes -> icu_discharge == hospital_discharge
            # However, even for mv:no -> icu_discharge == hospital_discharge, this seems odd.
            # So we can later on use this flag to check extent the censored cases and check the effect on our results
            # Also, make sure these happend during the observation period
            instant_discharge = icu_discharge_date == hospital_discharge_date & !is.na(icu_discharge_date) & !is.na(hospital_discharge_date),
            # --- Variable: end_of_obs_event ---
            # Last event of the patient.
            # This is an event somewhen afer icu_admission.
            # It may be hospital_discharge, death or censored
            # !! We copy the 60 day censoring from the previous data approach
            # NOTE: The +1 is because we consider a patient to be in the state on the day of the event. This is due to how we calculate the time later on (see below)
            end_of_obs_event = as.factor(
                # Variable that encodes the reason why a patient's journey ended: either transitioned into an absorbing state, or due to censoring
                # Possible censorings:
                # type1 censoring: Patient did not transition into absorbing state after 60 days (days = days after icu admission)
                # type3 censoring:
                # 1) Patient is being discharged from icu with ongoing MV. This is not possible and we flag the patient to be censored.
                # 2) A patient has the same ICU and hospital discharge date. It seems implausible that an ICU patient is being discharged alive right when he leaves the ICU
                # NOTE: These two type3 censoring cases can always be differed by checking if (instant_discharge == TRUE & censoring_type3 == TRUE)
                #   This is relevant as Wolfgang suggested we could impute an mv_discontinued_date for case 1) [see below]
                #   When mv_discontinued_date was set to NA (See above), Wolfgang's approach is also applied to these cases
                dplyr::case_when(
                    # type3 censoring case 1):
                    !is.na(mv_start_date) & is.na(mv_discontinued_date) & !is.na(icu_discharge_date) ~ "censored_type3",
                    # If never transitioned into absorbing state and no violation of icu_discharge with ongoin MV, subject is censored for sure
                    is.na(death_date) & is.na(hospital_discharge_date) ~ "censored_type1",
                    # If patient died
                    !is.na(death_date) ~ dplyr::case_when(
                        # Death took place after 60 days of ICU admission. Then, this (terminal) event took place after we censor a patient
                        as.numeric(difftime(death_date, icu_admission_date, units = "days")) + 1 > censor_horizon ~ "censored_type1",
                        # Death took place within the 60 days of observing the patient
                        as.numeric(difftime(death_date, icu_admission_date, units = "days")) + 1 <= censor_horizon ~ "death",
                        TRUE ~ NA
                    ),
                    # If patient was discharged alive
                    !is.na(hospital_discharge_date) ~ dplyr::case_when(
                        # Type3 censoring case 2)
                        hospital_discharge_date == icu_discharge_date ~ "censored_type3",
                        # Patient spends more than 60 days in hospital
                        as.numeric(difftime(hospital_discharge_date, icu_admission_date, units = "days")) + 1 > censor_horizon ~ "censored_type1",
                        # Patient is discharged within the 60 days we observe them
                        as.numeric(difftime(hospital_discharge_date, icu_admission_date, units = "days")) + 1 <= censor_horizon ~ "hospital_discharge",
                        TRUE ~ NA
                    ),
                    TRUE ~ NA
                )
            ),
            # ),
            # --- Variable: end_of_icu_event ---
            # This event denotes the last (relevant) event of a patient during his ICU journey.
            # The ICU journey ends if a patient has either been icu_discharge, died or censored (after 60 days)
            end_of_icu_event = as.factor(
                dplyr::case_when(
                    # A patient has either died, is discharged from the icu or censored
                    !is.na(icu_discharge_date) ~ dplyr::case_when(
                        # First, check if any censored-case applies:
                        # type3 censored due to non-probable discharge combination during observation time
                        icu_discharge_date == hospital_discharge_date & icu_discharge_date - icu_admission_date + 1 < censor_horizon ~ "censored_type3",
                        # type1 censored due to more than 60 days in icu
                        icu_discharge_date - icu_admission_date + 1 > censor_horizon ~ "censored_type1",
                        # type3 censoring because discharge with mv:yes
                        is.na(mv_discontinued_date) ~ "censored_type3",
                        # If death date is present too, check what took place first
                        !is.na(death_date) & death_date <= icu_discharge_date ~ dplyr::if_else(
                            as.numeric(difftime(death_date, icu_admission_date, units = "days")) + 1 <= censor_horizon, "death", "censored_type1"
                        ),
                        !is.na(death_date) & death_date > icu_discharge_date ~ dplyr::if_else(
                            as.numeric(difftime(icu_discharge_date, icu_admission_date, units = "days")) + 1 <= censor_horizon, "icu_discharge", "censored_type1"
                        ),
                        icu_discharge_date - icu_admission_date + 1 <= censor_horizon ~ "icu_discharge",
                        TRUE ~ NA
                    ),
                    !is.na(death_date) ~ dplyr::case_when(
                        death_date - icu_admission_date + 1 > censor_horizon ~ "censored_type1",
                        death_date - icu_admission_date + 1 <= censor_horizon ~ "death",
                        TRUE ~ NA
                    ),
                    is.na(mv_discontinued_date) & !is.na(icu_discharge_date) ~ "censored_type1", # If mv was never discontinued, we censor the patient at icu_discharge_date
                    is.na(death_date) & is.na(icu_discharge_date) ~ "censored_type1",
                    TRUE ~ NA
                )
            ),
            # --- Variable: (icu_)censored
            # Since we may consider different time frames, two censored states.
            # censored: Is patient censored after 60days of icu_admission_date
            # icu_censored: Is patient censored while being on icu
            censored = grepl("censored", end_of_obs_event, fixed = TRUE),
            censored_type1 = end_of_obs_event == "censored_type1", # Censoring due to no event within 60 days
            censored_type3 = end_of_obs_event == "censored_type3", # Censoring due to inconsistent mv dates
            # --- Variable: icu_censored ---
            # Is patient censored during his icu journey
            # NOTE: Someone who is less than 60 days on the icu, but more than 60 in the hospital is NOT censored during icu journey
            # Thus, we only check the end_of_icu_event
            # NOTE: Someone who is less than 60 days on the icu, but more than 60 in the hospital is NOT censored during icu journey
            icu_censored = grepl("censored", end_of_icu_event, fixed = TRUE),
            # --- Variable: end_of_obs_date ---
            # Date when we stop observing the patient's journey. It may due to death, hospital_discahrge or censoring after 60 days
            end_of_obs_date = dplyr::case_when(
                censored_type1 ~ icu_admission_date + censor_horizon - 1,
                # If type3 censored, then always due to non-allowed icu_discharge_dates. Thus, censor from there
                # NOTE: There are 2 edge cases that are of type3 censoring due to instant discharges, but lead to 61days hospital days
                # Thus, make type3 censoring deal with potential type1 censoring
                censored_type3 ~ pmin(icu_discharge_date, icu_admission_date + censor_horizon - 1),
                # !is.na(death_date) & !is.na(hospital_discharge_date) ~ dplyr::if_else(death_date <= hospital_discharge_date, death_date, hospital_discharge_date),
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
                icu_censored & end_of_icu_event == "censored_type1" ~ icu_admission_date + censor_horizon - 1, # Minus 1 because the first day is already contained in icu_admission_date
                icu_censored & end_of_icu_event == "censored_type3" ~ pmin(icu_discharge_date, icu_admission_date + censor_horizon - 1),
                !is.na(death_date) & !is.na(icu_discharge_date) ~ dplyr::if_else(death_date <= icu_discharge_date, death_date, icu_discharge_date),
                !is.na(death_date) ~ death_date,
                !is.na(icu_discharge_date) ~ icu_discharge_date,
                TRUE ~ NA
            )
        )

    return(patient)
}


add_days <- function(patient) {
    patient <- patient |>
        dplyr::mutate(
            # Due to determination of end_of_obs_date bzw. end_of_icu_date, no day count surpasses the 60days
            # NOTE: Add +1 to include the last day in the number of days
            hospital_days = as.numeric(difftime(end_of_obs_date, icu_admission_date, units = "days")) + 1,
            icu_days = as.numeric(difftime(end_of_icu_date, icu_admission_date, units = "days")) + 1
        )

    return(patient)
}

add_booleans <- function(patient) {
    patient <- patient |>
        dplyr::mutate(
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
                !is.na(mv_discontinued_date) & !is.na(mv_start_date) ~ pmin(
                    as.numeric(difftime(mv_discontinued_date, mv_start_date, units = "days")) + 1,
                    as.numeric(difftime(end_of_icu_date, mv_start_date, units = "days")) + 1
                ),
                # !is.na(mv_start_date) & !is.na(mv_discontinued_date) ~ as.numeric(difftime(end_of_obs_date, mv_start_date, units = "days")),
                !is.na(mv_start_date) & is.na(mv_discontinued_date) ~ pmin(as.numeric(difftime(end_of_icu_date, mv_start_date, units = "days")) + 1, icu_days),
                is.na(mv_start_date) & is.na(mv_discontinued_date) ~ 0,
                TRUE ~ NA
            )
        )
    return(patient)
}

impute_possible_mvno_transition <- function(
    patient, 
    date_cols_to_check = c("mv_discontinued_date","icu_discharge_date", "hospital_discharge_date","death_date") # Check for specific cols that no instant transitions emerged during this imputation
) {
    # This function imputes the date of mv_discontinued in case a patient has no mv_discontinued_date, but remains in the hospital
    # i.e. has no instant discharge and is thus not moved to another hospital or smth.
    # NOTE: This may cause instant transitions. 
    # - case 1: instant transition icu_discharge_date == death_date: death dominates, set icu_discharge_date to NA and dont impute mv_discontinued_date
    # - case 2: instant transition icu_discharge_date == hospital_discharge_date: set instant_transition == TRUE and censored (type3)
    # The relevant patient-subgroup is who is not discharged instantly, but has type3 censoring. Because, from previous step, these cases are type3 censored bc they were discharged without having a mv_discontinued_date
    # Due to imputation, different cases may appear:
    # - Common patient jounry in hospital (i.e. patient can die, be discharged alive, or live longer than 60+ in hospital --> censored_type1)
    # - Patient dies on next day which would be icu_discharge_date due to imputation. For these patients, we drop icu_discharge_date and consider them having died DURING mv:yes TODO: Change this in unittest-file
    # - Patient is discharged on next day. Then, he has instant_discharge == T --> type3 censoring due to instant discharge
    
    type3_censored_patients <- patient |>
        dplyr::filter(censored_type3) |>
        dplyr::summarise(.by = instant_discharge, n = dplyr::n())
    
    # gather the ids of different groups
    # ids where the discharge happens on day 60: just set icu_discharge to NA
    ids_dis_60 <- patient |> 
        dplyr::filter(has_mv, is.na(mv_discontinued_date), !is.na(icu_discharge_date), icu_discharge_date == icu_admission_date + 59) |>
        dplyr::pull(study_id)
    # ids from every patient that will get mv_discontinued imputed without creating instant transitions
    ids_no_instant_transitions <- patient |> 
        dplyr::filter(has_mv, is.na(mv_discontinued_date), !is.na(icu_discharge_date), !instant_discharge, (!(death_date == icu_discharge_date + 1) | is.na(death_date)), (!(hospital_discharge_date == icu_discharge_date + 1) | is.na(hospital_discharge_date)), !(icu_discharge_date == icu_admission_date + 59)) |>
        dplyr::pull(study_id)
    # ids from instant transitions to death
    ids_death <- patient |> 
        dplyr::filter(has_mv, is.na(mv_discontinued_date), !is.na(icu_discharge_date), !instant_discharge, death_date == icu_discharge_date + 1) |>
        dplyr::pull(study_id)
    # instant transitions to hospital discharge
    ids_hospital <- patient |> 
        dplyr::filter(has_mv, is.na(mv_discontinued_date), !is.na(icu_discharge_date), !instant_discharge, (!(death_date == icu_discharge_date + 1) | is.na(death_date)), hospital_discharge_date == icu_discharge_date + 1) |> 
        dplyr::pull(study_id)
    # all ids where mv_discontined will be imputed i.e. no instant transitions to death (instant transitions to hospital discharge allowed)
    ids_impute <- patient |> 
        dplyr::filter(has_mv, is.na(mv_discontinued_date), !is.na(icu_discharge_date), !instant_discharge, (!(death_date == icu_discharge_date + 1) | is.na(death_date)), !(icu_discharge_date == icu_admission_date + 59)) |>
        dplyr::pull(study_id)
    # all ids where we change anything in this function
    ids_all <- patient |>
        dplyr::filter(has_mv, is.na(mv_discontinued_date), !is.na(icu_discharge_date), !instant_discharge) |>
        dplyr::pull(study_id)

    # impute mv_discontinued_date
    patient <- patient |> dplyr::mutate(
        mv_discontinued_date = dplyr::case_when(
            study_id %in% ids_impute ~ icu_discharge_date, 
            TRUE ~ mv_discontinued_date
        )
    )

    # change icu_discharge_date
    patient <- patient |> dplyr::mutate(
        icu_discharge_date = dplyr::case_when(
            study_id %in% ids_death ~ as.Date(NA), # set to NA so the transition is from mv:yes to death and there are no instant transitions
            study_id %in% ids_dis_60 ~ as.Date(NA), 
            study_id %in% ids_impute ~ icu_discharge_date + 1, 
            TRUE ~ icu_discharge_date
        )
    )

    # deal with instant transitions to hospital discharge
    patient <- patient |> dplyr::mutate(
        instant_discharge = dplyr::case_when(
            study_id %in% ids_hospital ~ TRUE, 
            TRUE ~ instant_discharge
        ), 
        censored_type3 = dplyr::case_when(
            study_id %in% ids_hospital ~ TRUE, 
            TRUE ~ censored_type3
        ), 
        censored = dplyr::case_when(
            study_id %in% ids_hospital ~ TRUE, 
            TRUE ~ censored
        )
    )

    # update other variables
    # censored type 3
    patient <- patient |> dplyr::mutate(
        censored_type3 = dplyr::case_when(
            study_id %in% ids_all & !(study_id %in% ids_hospital) ~ FALSE, 
            TRUE ~ censored_type3 # alreday set it to TRUE for ids_hospital before
        )
    )

    # censored type 1 
    patient <- patient |> dplyr::mutate(
        censored_type1 = dplyr::case_when(
            study_id %in% ids_all & 
            (is.na(hospital_discharge_date) | (!is.na(hospital_discharge_date) & hospital_discharge_date > icu_admission_date + 59)) & 
            (is.na(death_date) | (!is.na(death_date) & death_date > icu_admission_date + 59)) ~ TRUE, 
            TRUE ~ censored_type1
        )
    )

    # icu_censored 
    patient <- patient |> dplyr::mutate(
        icu_censored = dplyr::case_when(
            study_id %in% ids_all & !(study_id %in% ids_hospital | study_id %in% ids_dis_60) ~ FALSE, 
            study_id %in% ids_hospital ~ TRUE,
            study_id %in% ids_dis_60 ~ TRUE,
            TRUE ~ icu_censored
        )
    )
    
    # censored
    patient <- patient |> dplyr::mutate(
        censored = dplyr::case_when(
            study_id %in% ids_all & (censored_type1 | censored_type3) ~ TRUE, 
            study_id %in% ids_all & !(censored_type1 | censored_type3) ~ FALSE, 
            TRUE ~ censored
        )
    )

    # end_of_icu_event
    patient <- patient |> dplyr::mutate(
        end_of_icu_event = factor(dplyr::case_when(
            study_id %in% ids_hospital ~ "censored_type3", 
            study_id %in% ids_death ~ "death",
            study_id %in% ids_no_instant_transitions ~ "icu_discharge", 
            study_id %in% ids_dis_60 ~ "censored_type1", 
            TRUE ~ as.character(end_of_icu_event)
        ), levels = levels(end_of_icu_event))
    )

    # end_of_icu_date
    patient <- patient |> dplyr::mutate(
        end_of_icu_date = dplyr::case_when(
            study_id %in% ids_impute ~ icu_discharge_date, 
            study_id %in% ids_death ~ death_date, 
            TRUE ~ end_of_icu_date
        )
    )

    # end_of_obs_event
    patient <- patient |> dplyr::mutate(
        end_of_obs_event = factor(dplyr::case_when( 
            study_id %in% ids_all & censored_type1 ~ "censored_type1", 
            study_id %in% ids_all & censored_type3 ~ "censored_type3", 
            study_id %in% ids_all & !censored & !is.na(death_date) ~ "death",
            study_id %in% ids_all ~ "hospital_discharge", 
            TRUE ~ as.character(end_of_obs_event)
        ), levels = levels(end_of_obs_event))
    )

    # end_of_obs_date
    patient <- patient |> dplyr::mutate(
        end_of_obs_date = dplyr::case_when(
            study_id %in% ids_all & censored_type1 ~ icu_admission_date + 59, 
            study_id %in% ids_all & censored_type3 ~ hospital_discharge_date, 
            study_id %in% ids_all & !is.na(death_date) ~ death_date, 
            study_id %in% ids_all & !is.na(hospital_discharge_date) ~ hospital_discharge_date, 
            study_id %in% ids_all & !is.na(icu_discharge_date) ~ icu_discharge_date, 
            TRUE ~ end_of_obs_date
        )
    )

    # has_died
    patient <- patient |> dplyr::mutate(
        has_died = dplyr::case_when(
            study_id %in% ids_all & !is.na(death_date) & !censored ~ TRUE, 
            study_id %in% ids_all & is.na(death_date) ~ FALSE, 
            study_id %in% ids_all & censored ~ FALSE, 
            TRUE ~ has_died
        )
    )

    # has_died_in_icu
    patient <- patient |> dplyr::mutate(
        has_died_in_icu = dplyr::case_when(
            study_id %in% ids_death ~ TRUE, 
            study_id %in% ids_impute ~ FALSE, 
            TRUE ~ has_died_in_icu
        )
    )

    # hospital_days
    patient <- patient |> dplyr::mutate(
        hospital_days = dplyr::case_when(
            study_id %in% ids_all ~ as.numeric(end_of_obs_date - icu_admission_date + 1), 
            TRUE ~ hospital_days
        )
    )

    # icu_days
    patient <- patient |> dplyr::mutate(
        icu_days = dplyr::case_when(
            study_id %in% ids_all ~ as.numeric(end_of_icu_date - icu_admission_date + 1), 
            TRUE ~ icu_days
        )
    )

    # mv duration
    patient <- patient |> dplyr::mutate(
        mv_duration = dplyr::case_when(
            study_id %in% ids_impute ~ as.numeric(mv_discontinued_date - mv_start_date + 1), 
            study_id %in% ids_death ~ as.numeric(death_date - mv_start_date + 1), 
            TRUE ~ mv_duration
        )
    )

    # assert that there are no instant transitions
        # Use date_cols_to_check from user input
    specific_date_cols_check = patient |> 
        dplyr::rowwise() |> 
        dplyr::mutate(
            n_dates = sum(!is.na(dplyr::c_across(dplyr::all_of(date_cols_to_check)))),
            n_unique = dplyr::n_distinct(dplyr::c_across(dplyr::all_of(date_cols_to_check)), na.rm = TRUE),
            dup_within = n_unique < n_dates
        ) |> 
        dplyr::ungroup() |> 
        dplyr::filter(!censored, dup_within) |> 
        dplyr::select(all_of(date_cols_to_check))
    has_no_instant_trans = nrow(specific_date_cols_check) == 0


    assertthat::assert_that(has_no_instant_trans, msg = "During Imputation of mv_discontinued_dates: Instant transition occured")

    message(
        paste0(
            "=== Imputation message:\n",
            "Total of ",
            sum(type3_censored_patients$n),
            " patients are type3 censored. Of these, ",
            type3_censored_patients |>
                dplyr::filter(instant_discharge) |>
                dplyr::pull(n),
            " have an instant discharge and are thus assumed to be moved to another hospital. These cannot be imputed. The remaining ",
            type3_censored_patients |> dplyr::filter(!instant_discharge) |> dplyr::pull(n),
            " patients were imputed."
        )
    )

    return(patient)
}


correct_for_palliative_bias <- function(patient, threshold) {
    # three general cases, with (3) being rather unlikely:
    # (1) mv -> death
    # (2) mv -> icu_discharge -> death
    # (3) mv -> icu_discharge -> hospital discharge -> death 
        # -> Must be error in data as these states are mututally exclusive
        # Solution: Remove hospital_discharge_date and use death 

    # (a) filters relevant for (1), (2), (3):
    #   !is.na(mv_discontinued_date)
    #   !is.na(death_date)
    #   death_date <= mv_discontinued_date + threshold
    # -> set mv_discontinued_date = NA

    # (b) filter additionally relevant for (2), (3)
    #   !is.na(icu_discharge_date)
    # -> set icu_discharge_date = NA

    # (c) filter additionally relevant only for (3)
    #   !is.na(hospital_discharge_date)
    # -> set hospital_discharge_date = NA

    # (b) is not necessary: if (a) is true -> checks if icu_discharge_date is not NA, if it is not, sets NA, otherwise leaves it as NA -> no effect
    # (c) necessary again, as it requires (a) AND (b) (which itself can be left out or not for (a) and (b) to be fulfilled, but for (c) is required)

    # -> leave both in: makes the logic easier to understand later on and will not affect the data negatively if our assumption of (b), (c) being redundant is true
    #                   if our assumption of their redundancy is incorrect (in case we missed a corner case), will adjust the data to be correct
    # -> hence no adverse effect of leaving in, but gives additional security in case I missed something when assuming their redundancy :)))

    message("=== Applying palliative bias correction...")

    patient = patient |>
        dplyr::mutate(
            palliative_extubation = dplyr::case_when(
                !is.na(mv_discontinued_date) &
                    !is.na(death_date) &
                    death_date <= mv_discontinued_date + threshold
                    ~ TRUE,
                TRUE ~ FALSE
            ),
            # go from most granular to least granular to not mutate mv_discontinued_date first and then do the succeeding if-else statements based on the mutated values
            hospital_discharge_date = dplyr::case_when(
                !is.na(mv_discontinued_date) &
                    !is.na(death_date) &
                    death_date <= mv_discontinued_date + threshold &
                    !is.na(icu_discharge_date) &
                    !is.na(hospital_discharge_date)
                    ~ NA,
                TRUE ~ hospital_discharge_date
            ),
            icu_discharge_date = dplyr::case_when(
                !is.na(mv_discontinued_date) &
                    !is.na(death_date) &
                    death_date <= mv_discontinued_date + threshold &
                    !is.na(icu_discharge_date)
                    ~ NA,
                TRUE ~ icu_discharge_date
            ),
            mv_discontinued_date = dplyr::case_when(
                !is.na(mv_discontinued_date) &
                    !is.na(death_date) &
                    death_date <= mv_discontinued_date + threshold
                    ~ NA,
                TRUE ~ mv_discontinued_date
            ),
        )
    
    cat('adjusted patients:', sum(patient$palliative_extubation), '\n')

    patient
}