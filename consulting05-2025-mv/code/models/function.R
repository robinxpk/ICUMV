create_model_df =  function(
    patient_long,
    absorbing_states = c("icu_discharge", "death"),
    state_mapping = list(
        "icu_admission" = "mv:no",
        "mv_start" = "mv:yes",
        "mv_discontinued" = "mv:no",
        "icu_discharge" = "hospital",
        "hospital_discharge" = "discharge",
        "death" = "death"
    )
){
    reduced_patient_long = patient_long |> 
        dplyr::group_by(study_id) |> 
        # # Create index after which no more events are considered as the absorbing event took place
        # dplyr::mutate(
        #     index = dplyr::row_number(),
        #     absorbing_index = get_absorbing_index(event_type, absorbing_states)
        # ) |> 
        # # Remove all rows that have the same event time as the absorbing states BUT are non-absorbing states
        dplyr::filter(
        #     # 1) Deal with instant transitions:
        #     time != get_absorbing_time(event_type, time, absorbing_states) # Keep all rows that have different event times than the absorbing states
        #     | event_type %in% absorbing_states, # Keep the absorbing states
        #     # 2) Deal with events after absorbing states
        #     #   NOTE: Put this into extra filter statement to ensure dplyr::row_number() is not being funny
        #     index <= absorbing_index,
        #     # 3) Remove hospital_admission:
            event_type != "hospital_admission"
        ) |> 
        dplyr::ungroup() 
        # dplyr::select(-c(index, absorbing_index))
    

    patient_transitions = reduced_patient_long |> 
        dplyr::group_by(study_id) |> 
        dplyr::mutate(
            tstart = time, 
            tstop = dplyr::lead(time),
            # state = dplyr::case_when(
            #     event_type == "icu_admission" ~ "icu_no_mv",
            #     event_type == "mv_start" ~ "icu_with_mv",
            #     event_type == "mv_discontinued" ~ "icu_no_mv",
            #     TRUE ~ event_type
            # ),
            state = get_state(event_type, state_mapping = state_mapping),# state_mapping[event_type][[1]],
            next_state = dplyr::lead(state),
            transition = paste0(state, " -> ", next_state)
        ) |> 
        dplyr::filter(
            # Using lead() produced two NAs. We can drop this row containing because there is no more transition after 
            !is.na(tstop), # Removing NAs due to lead()
        ) |> 
        #dplyr::select(study_id, tstart, tstop, state, next_state, transition, censored) |> 
        dplyr::ungroup() |>
        dplyr::filter(
            !(tstart == 0 & tstop == 0) # Removed rendundancy at t = 0
        )
    
    return(patient_transitions)
}

get_state = function(
        event_type,
        state_mapping 
    ){
    return(state_mapping[event_type] |> unlist() |> unname())
}

get_absorbing_index = function(event_type, absorbing_states){
    return(min(which(event_type %in% absorbing_states)))
}

get_absorbing_time = function(event_type, time, absorbing_states){
    absorbing_state_index = get_absorbing_index(event_type, absorbing_states)
    return(time[absorbing_state_index])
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