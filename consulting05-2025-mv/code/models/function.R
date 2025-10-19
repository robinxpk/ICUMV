create_model_df =  function(
    patient_long,
    # Mapping from event_type to state names
    # E.g. "mv_start" and "mv_discontinued" both map to "mv:yes" and "mv:no", respectively
    # NOTE: All states that are not mentioned in the mapping remain the same
    # NOTE: Ensure that the states are named such that they are valid R names (e.g. no spaces)
    # NOTE: Ensure that the states are named such that they can be ordered properly (e.g. "mv:no" < "mv:yes" < "hospital" < "discharge" < "death")
    #       This is relevant for pammtools::add_counterfactual_transitions() which orders the states alphabetically
    #       (i.e. use prefixes like "01_", "02_", ... or "mv:no", "mv:yes", ...)
    #       The order is relevant for the visualization of the transition matrix and the interpretation of the model results
    #       (i.e. which states are considered "better" or "worse")
    state_mapping = list(
        "icu_admission" = "mv:no",
        "mv_start" = "mv:yes",
        "mv_discontinued" = "mv:no",
        "icu_discharge" = "hospital",
        "hospital_discharge" = "discharge",
        "death" = "death",
        "censored" = "censored"
    ),
    # Specify some columns to be renamed. Rest remains the same
    # Format: list("old_name" = "new_name", ...)
    rename_mapping = list()
){
    "
        Based on the patient_long data frame (i.e. patient in long format), create a df containing the transitions
    "

    # --- 0) Deal with death time
    # If there are different states taking place at same time as death, remove all other states but death
    patient_transitions = patient_long |>
        dplyr::mutate(time_of_death = dplyr::if_else(event_type == "death", time, NA_real_), .after = time) |> 
        dplyr::group_by(study_id) |> 
        # Note: Use mean here because there is only one death time and mean()-function deals well with all NAs in case patient did not die
        dplyr::mutate(time_of_death = mean(time_of_death, na.rm = TRUE)) |> 
        dplyr::ungroup() |> 
        dplyr::filter(is.na(time_of_death) | !(time == time_of_death & event_type != "death")) |> 
        dplyr::select(-time_of_death)
    
    # --- 2.1) Vorgezogen: Deal with instant transitions
    # Some patients have transitions at the same date they are censored. 
    # For these patients, we remove the transition at the censoring date 
    # This is easiert to do before applying the state mapping
    # Relevant cases:
        #       transition      censored censored_type1 censored_type3 instant_discharge     n
            #   <fct>           <lgl>    <lgl>          <lgl>          <lgl>             <int>
            # 1 mv:no -> censo… TRUE     TRUE           FALSE          FALSE                14
            # 2 hospital -> ce… TRUE     TRUE           FALSE          FALSE                 7
    # Remove event times that take place at the same time as censoring
    patient_transitions = patient_transitions |> 
        dplyr::group_by(study_id) |> 
        dplyr::mutate(
            # Set mv_discontinued_time to a value larger than censoring_horizon if mv was never discontinued. This ensures that min() always returns a value
            censored_time = dplyr::if_else(event_type == "censored", time, NA),
            censored_time= mean(censored_time, na.rm = TRUE)
        ) |> 
        dplyr::filter(
            time != censored_time | is.na(censored_time) | event_type == "censored"
        ) |> 
        dplyr::ungroup() |>
        dplyr::select(-censored_time)
    
    # --- 1) Apply state mapping ---
    patient_transitions = patient_transitions |> 
        dplyr::group_by(study_id) |> 
        dplyr::mutate(
            tstart = time, 
            tstop = dplyr::lead(time),
            state = get_state(event_type, state_mapping = state_mapping),
            next_state = dplyr::lead(state),
            transition = paste0(state, " -> ", next_state),
            .keep = "unused"
        ) |> 
        dplyr::filter(
            # Using lead() produced two NAs. We can drop this row containing because there is no more transition after 
            !is.na(tstop), # Removing NAs due to lead()
        ) |> 
        dplyr::select(study_id, tstart, tstop, state, next_state, transition, contains("censored"), everything()) |> 
        dplyr::ungroup() |>
        dplyr::mutate(transition = as.factor(transition)) 


    # --- 2.2) Deal with instant transitions ---
        # Relevant cases:
            # 2.2.a) mv:no -> mv:yes
                # If patient has an instant transition from mv:no to mv:yes at time 0, remove this transition
                # Thereby, the patient just starts with mv:yes at time 0
            # 2.2.b) hospital -> discharge
                # These only appear for patients that have mv:no and are then discharged from icu and hospital at the same time
                # For now, we filter these patients. Use instant_discharge variable to ensure the are actually the cases we expect them to be 
        # Help: If instant transitions are of interest, stop after ungroup statement and run the following code:
            # patient_transitions |> dplyr::filter(tstart == tstop) |> dplyr::summarise(.by = c(transition, censored, censored_type1, censored_type3, instant_discharge), n = dplyr::n())
            # patient_transitions |> dplyr::filter(tstart == tstop, transition == "hospital -> discharge") |> View()
    patient_transitions = patient_transitions |> 
        dplyr::filter(
            # 2.2.a) mv:no -> mv:yes:
            # Filter these transitions
            !(transition == "mv:no -> mv:yes" & tstart == 0 & tstop == 0)
        )
    
        # 2.2.b) hospital -> discharge
        # Filter these patients
    instant_transitions = patient_transitions |>
        dplyr::filter(
            transition == "hospital -> discharge" & instant_discharge == TRUE
        ) |> 
        dplyr::summarise(.by = study_id)
    patient_transitions = patient_transitions |> dplyr::filter(!study_id %in% instant_transitions$study_id)

    # --- 3) Add status variable 
    # status = 1 if transition is observed, 0 if censored
    # NOTE: If a patient is censored, only their last transition is censored, all previous transitions are observed
    patient_transitions = patient_transitions |> 
        dplyr::mutate(
            status = dplyr::if_else(next_state == "censored", 0, 1)
        ) 
    # Change status to 0 if current and next state are the same. This may happend if time varying variable is present
    patient_transitions = patient_transitions |> 
        dplyr::mutate(
            status = dplyr::if_else(state == next_state, 0, status)
        )


    # Check that there are no instant transitions left
    has_instant_transitions = patient_transitions |> dplyr::filter(tstart == tstop) |> nrow() != 0
    assertthat::assert_that(!has_instant_transitions, msg = "There remain instant transitions in the data frame. Please handle them before proceeding.")

    # Check that no transition from censored state to another
    transition_from_cens = patient_transitions |> 
        dplyr::filter(grepl("censored", transition)) |> 
        dplyr::summarise(.by = transition, n = dplyr::n()) |> 
        dplyr::mutate(transition_from_cens = grepl("^censored", transition)) |> 
        dplyr::summarise(error = any(transition_from_cens)) 
    assertthat::assert_that(!transition_from_cens$error, msg = "There are transitions from censored state. This should not happen.")


    # --- 5) Rename columns ---
    # NOTE: As last step to ensure that all previous steps work with the original column names
    patient_transitions = patient_transitions |> 
        dplyr::rename_with(.fn = ~ rename_mapping |> unlist() |> unname(), .cols = names(rename_mapping))

    # TODO: Remove this and deal with it after asking Wolfgang how to handle these cases
    error_ids = patient_transitions |> dplyr::filter(transition == "mv:yes -> hospital") |> dplyr::summarise(.by = id)
    patient_transitions = patient_transitions |> dplyr::filter(!id %in% error_ids$id)
    message(paste0("TODO: Remove the filter where mv:yes -> hospital is removed. Removed "), error_ids |> nrow(), " patients.")


    message(paste0("Removed ", nrow(instant_transitions), " patients with instant transitions."))
    return(patient_transitions)
}

get_state = function(
        event_type,
        state_mapping 
    ){
    return(state_mapping[event_type] |> unlist() |> unname())
}


# TODO: ensure "cens" transitions / to-states are handled properly, currently if they were to occur as a state (not as extra variable 'censored'), they would create a new model
create_per_transition_single_state_task = function(task_multi_state, .transition, .transition_num) {
    TaskSurv$new(
        paste('icu', .transition_num, .transition),
        backend = task_multi_state$clone()$data() |> dplyr::filter(transition_num == .transition_num) |> dplyr::mutate(
            status = dplyr::case_when(
                censored ~ 0,
                TRUE ~ 1
            )
        ),
        time = 'tstop',
        event = 'status'
    )
}