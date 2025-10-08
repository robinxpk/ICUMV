source("consulting05-2025-mv/code/load_data.R")
load_data()
# Set option to have nice terminal data.frame display
options(tibble.print_min = 10, tibble.print_max = 20)

patient = readRDS("consulting05-2025-mv/data/patient.Rds")
patient_old = readRDS("consulting05-2025-mv/data/patient_full_dates.Rds")
# Patients with mv_duration < 1; which gave motivation to remove those patients
patient_old |> dplyr::filter(mv_duration < 1) |> nrow()
patient_long = readRDS("consulting05-2025-mv/data/patient_long.Rds")
patient_long_old = readRDS("consulting05-2025-mv/data/patient_long_full_dates.Rds")
# Patients with exactly the same date and time. These would cause the issue of instant transitions
patient_long_old |> dplyr::summarise(.by = time, n = dplyr::n()) |> dplyr::filter(n > 1, time >= 1)
























###################################################### old stuff ######################################################
# 1) To handle cases where mv_discontinued are set to the same time points as death / icu_discharge:
#   Remove lines with the same time point as the absorbing state:
# 2) Also, only consider the duration in the icu. Thus, we need to cut all potential events following an absorbing state
#   e.g. after icu discharge, a patient might still die or leave the hospital eventually
#   For death in icu, this is easier because no other events will follow
# TODO: Somehow put this into the patient_long creation. Not sure how, yet...
absorbing_states = c("icu_discharge", "death")
# reduced_patient_long = patient_long |> 
#     dplyr::group_by(study_id) |> 
#     # Create index after which no more events are considered as the absorbing event took place
#     dplyr::mutate(
#         index = dplyr::row_number(),
#         absorbing_index = get_absorbing_index(event_type, absorbing_states)
#     ) |> 
#     # Remove all rows that have the same event time as the absorbing states BUT are non-absorbing states
#     dplyr::filter(
#         # 1) Deal with instant transitions:
#         time != get_absorbing_time(event_type, time, absorbing_states) # Keep all rows that have different event times than the absorbing states
#         | event_type %in% absorbing_states, # Keep the absorbing states
#         # 2) Deal with events after absorbing states
#         #   NOTE: Put this into extra filter statement to ensure dplyr::row_number() is not being funny
#         index <= absorbing_index,
#         # 3) Remove hospital_admission:
#         event_type != "hospital_admission"
#     ) |> 
#     dplyr::ungroup() |> 
#     dplyr::select(-c(index, absorbing_index))
reduced_patient_long = create_model_df(patient_long)

# NOTE: icu_admission and mv_discontinued represent both the same state: icu without mv
reduced_patient_long$event_type |> unique()
state_mapping = list(
    "icu_admission" = "icu_no_mv",
    "mv_start" = "icu_with_mv",
    "mv_discontinued" = "icu_no_mv",
    "icu_discharge" = "icu_discharge",
    "death" = "death"
)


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
        state = get_state(event_type),# state_mapping[event_type][[1]],
        next_state = dplyr::lead(state),
        transition = paste0(state, " -> ", next_state)
    ) |> 
    dplyr::filter(
        # Using lead() produced two NAs. We can drop this row containing because there is no more transition after 
        !is.na(tstop), # Removing NAs due to lead()
    ) |> 
    dplyr::select(study_id, tstart, tstop, state, next_state, transition, censored) |> 
    dplyr::ungroup() 
# Issue: There may be a transition without any time passing, e.g.:
#    study_id   tstart tstop state         next_state    transition       censored
#    <fct>       <dbl> <dbl> <chr>         <chr>         <chr>            <lgl>   
#  1 2007_10001   0     0    icu_no_mv     icu_with_mv   icu_no_mv -> ic… FALSE   
#  2 2007_10001   0     9.00 icu_with_mv   icu_no_mv     icu_with_mv -> … FALSE   
#  3 2007_10001   9.00 17.2  icu_no_mv     icu_discharge icu_no_mv -> ic… FALSE   
# Ratio of cases affected by this: 
patient_transitions |> 
    dplyr::filter(tstart == tstop) |> 
    dplyr::summarise(.by = study_id) |> 
    nrow() / 
    patient_transitions |> 
    dplyr::summarise(.by = study_id) |> 
    nrow() 
# Solution:
# 1) Instant transitions at t = 0:
#       Logically, the data are read in such that icu_admission is always first
#       Thus, if instantaneous transition, then the icu_admission at t = 0 can be removed as it is "redundant"
# 2) Instan transitions at time of death / icu_discharge
#       The data contains cases where discontinued of mv and death / discharge are at the same time
#       In this cases, the mv_discontinued state is removed already in the patient_long data set. 
#       This implies that these patient go from being MV'd to death / discharge immedeatly --> @Wolfgang: Sollte nicht möglich sein
#       An example study_id is: 2007_10316: 
#           mv_discontinued and icu_discharge at the same time (AND hospital discharge?? wtf)
patient_transitions = patient_transitions |> 
    dplyr::filter(
        !(tstart == 0 & tstop == 0) # Removed rendundancy at t = 0
    )
# Check if there is any next_state that does match the coming state
patient_transitions |> 
    dplyr::group_by(study_id) |> 
    dplyr::filter(next_state != dplyr::lead(state))

states = state_mapping |> unlist() |> unique()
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
# TODO: This should not be allowed, but is contained in data: Transition icu_with_mv -> icu_discharge
transition_matrix["icu_with_mv", "icu_discharge"] = TRUE
transition_matrix


# Some subjects have a wrong time within their journey. Thus, the event times go crazy. Filter these for now...
# TODO: Specify this for load_data function
issues = patient_transitions |> dplyr::filter(tstop > 60, !censored)
patient_transitions |> 
    dplyr::filter(study_id %in% issues$study_id) |> 
    print(n = 20)
patient |> dplyr::filter(study_id %in% issues$study_id) |> dplyr::select(study_id, icu_admission_date, mv_discontinued_date, icu_discharge_date, death_date, icu_days, end_of_obs_event, censored)
patient_transitions |> dplyr::filter(study_id %in% issues$study_id) |> print(n = 100)

patient_transitions = patient_transitions |> dplyr::filter(!study_id %in% issues$study_id)


# Finally, if patient is censored, their last transitions must be to censorship as it is exptected by mva
patient_transitions |> dplyr::filter(censored)
# Remove rows with tstart > 60. These are not relevant bc censored
rows_to_remove_due_to_censoring = patient_transitions |> dplyr::filter(tstart > 60)
patient_transitions = patient_transitions |> dplyr::anti_join(rows_to_remove_due_to_censoring) 

df_mvna = patient_transitions |> 
    dplyr::mutate(
        id = study_id,
        entry = tstart,
        exit = tstop, 
        from = as.factor(state),
        to = as.factor(dplyr::if_else(tstop <= 60, next_state, "cens"))
    ) |> 
    dplyr::select(id, entry, exit, from, to)
# Issue: There are some people where entry > exit 
#   This does not make any sense... Filter them out for now
#   TODO: Check why that is the case. Measurement Error?; Should put this into load_data function, too. Also as a check
entry_gt_exit_ids = df_mvna |> 
    dplyr::filter(entry > exit) 
df_mvna = df_mvna |> dplyr::filter(!id %in% entry_gt_exit_ids$id)

# Remaining data:
df_mvna |> 
    dplyr::summarise(
        .by = id,
    ) |> nrow()
# Nelson Aalen Model:
nelaal = mvna::mvna(
    data = df_mvna, 
    state.names = states, 
    tra = transition_matrix, 
    cens.name = "cens"
)
plot(nelaal)
lattice::xyplot(nelaal)

# Aalen-Johansen Estimator:
aj = etm::etm(df_mvna, states, transition_matrix, "cens", s = 0)
plot(aj)
lattice::xyplot(aj)
