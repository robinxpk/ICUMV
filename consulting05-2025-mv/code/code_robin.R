patient = readRDS("consulting05-2025-mv/data/patient.Rds")
patient_long = readRDS("consulting05-2025-mv/data/patient_long.Rds")

### Baseline Model
# (As in lecture)
## Assumptions: 
#
## Fit:
# For now, only focus on icu part. 
# Thus, filter every event that is not taking place within relevant time frame (i.e. on icu)
reduced_patient_long = patient_long |> 
    dplyr::filter(
        event_type != "hospital_admission", # Because sometimes the dates are identical, the previous filters to not fully cover everything....
        event_type != "hospital_discharge"
    ) 

# Check how this df looks like
reduced_patient_long |> 
    dplyr::filter(study_id == "2007_10001") |> 
    dplyr::select(time, end_of_obs_time, event_type, end_of_obs_event)
# NOTE: icu_admission and mv_discontinued represent both the same state: icu without mv
reduced_patient_long$event_type |> unique()

states = c("icu_no_mv", "icu_with_mv", "icu_discharge", "death")

transition_matrix = matrix(
    FALSE, 
    length(states), length(states), 
    dimnames = list(states, states)
)
# icu_discharge and death are absorbing
# can transition from no_mv to anywhere 
transition_matrix["icu_no_mv", 2:length(states)] = TRUE
# with_mv to no_mv or to death
transition_matrix["icu_with_mv", c("icu_no_mv", "death")] = TRUE
transition_matrix

patient_transitions = reduced_patient_long |> 
    dplyr::group_by(study_id) |> 
    dplyr::mutate(
        tstart = time, 
        tstop = dplyr::lead(time),
        state = dplyr::case_when(
            event_type == "icu_admission" ~ "icu_no_mv",
            event_type == "mv_start" ~ "icu_with_mv",
            event_type == "mv_discontinued" ~ "icu_no_mv",
            TRUE ~ event_type
        ),
        next_state = dplyr::lead(state),
        transition = paste0(state, " -> ", next_state)
    ) |> 
    dplyr::filter(
        # Using lead() produced two NAs. We can drop this row containing because there is no more transition after 
        !is.na(tstop), # Removing NAs due to lead()
        # Same filter:
        # !is.na(next_state), # Removing NAs due to lag()
    ) |> 
    dplyr::select(study_id, tstart, tstop, state, next_state, transition, censored) |> 
    dplyr::ungroup() 
patient_transitions

# Check if there is any next_state that does match the coming state
patient_transitions |> 
    dplyr::group_by(study_id) |> 
    dplyr::filter(next_state != dplyr::lead(state))

# ULTRA komisch:
    # Hier gibt es patienten, die mitten in ihrem Verlauf tstop > 60 bzw. tstart > 60 haben
    # Keine Ahnung warum. Erstmal raus mit denen
issues = patient_transitions |> dplyr::filter(tstop > 60, !censored)
patient_transitions |> dplyr::filter(study_id %in% issues$study_id) |> print(n = 100)

patient_transitions = patient_transitions |> dplyr::filter(!study_id %in% issues$study_id)


# It may happen that patients transition between states immedeatly (like icu admission and mv start).
# Not sure if these cases break the code
# patient_transitions = patient_transitions |> 
#     dplyr::filter(
#         !tstart == tstop
#     )


# Finally, if patient is censored, their last transitions must be to censorship as it is exptected by mva
patient_transitions |> dplyr::filter(censored)
# Remove rows with tstart > 60. These are not relevant bc censored
rows_to_remove_due_to_censoring = patient_transitions |> dplyr::filter(tstart > 60)
patient_transitions = patient_transitions |> dplyr::anti_join(rows_to_remove_due_to_censoring) 

df_mvna = patient_transitions |> 
    dplyr::mutate(
        entry = tstart,
        exit = tstop, 
        from = as.factor(state),
        to = as.factor(dplyr::if_else(tstop <= 60, next_state, "cens"))
    ) |> 
    dplyr::select(entry, exit, from, to)
nelaal = mvna::mvna(df_mvna, setdiff(c(states, "cens")), transition_matrix, "cens")


### Extensions:
## Testing simplest model
test = survival::coxph(
    survival::Surv(time = icu_calender_days, event = event) ~ strata(has_died_in_icu),
    data = patient |> dplyr::mutate(event = 1)
)
plot(survival::survfit(test))

