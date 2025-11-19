# nohup R CMD BATCH ./consulting05-2025-mv/code/code_robin.R &
# PID: 4017087
####################################
# Load data section
####################################
# Before any changes: test = readRDS("consulting05-2025-mv/data/patient_beforetype3.Rds") --> Pretty dumb name, cause this df also contains type3, but not in a good way - I guess
# Before any changes: test = readRDS("consulting05-2025-mv/data/patient_addingtype3_noimputation.Rds") --> data set that only contains censored type3, but not yet the possibility to allow to impute the type3 censoring as Wolfgang suggested
source("consulting05-2025-mv/code/models/function.R")
source("consulting05-2025-mv/code/load_data.R")
# load_data()

# # Set option to have nice terminal data.frame display
patient <- readRDS("consulting05-2025-mv/data/patient.Rds")
# patient_old <- readRDS("consulting05-2025-mv/data/patient_full_dates.Rds")
# # Patients with mv_duration < 1; which gave motivation to remove those patients
# patient_old |>
#     dplyr::filter(mv_duration < 1) |>
#     nrow()
patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds") |> 
    dplyr::mutate(
        n_days_low_calorie_intake_d1_4 = as.factor(n_days_low_calorie_intake_d1_4),
        n_days_propofol_d1_4 = as.factor(n_days_propofol_d1_4),
        n_days_low_protein_intake_d1_4 = as.factor(n_days_low_protein_intake_d1_4),
        n_days_oral_nutrition_d1_4 = as.factor(n_days_oral_nutrition_d1_4)
    )
# The right kind of wrong
# 1) Draw subsample of IDs from patient
# 2) Draw those from patient_long, but ONLY their starting point at tstart = 0
# 3) Run Sim

baseline_filename <- "consulting05-2025-mv/code/models/dumps/baseline_model.Rds"
baseline_filename_sim <- "consulting05-2025-mv/code/models/dumps/baseline_sim_model.Rds"
model_mgcv_filename <- "consulting05-2025-mv/code/models/dumps/model_mgcv.Rds"
model_mgcv_filename_sim <- "consulting05-2025-mv/code/models/dumps/model_sim_mgcv.Rds"

dgp = readRDS(model_mgcv_filename)
baseline = readRDS(baseline_filename)

print(dgp$formula)

# Original df:
# ped |> dplyr::filter(tstart == 0) |> nrow()
# --- sim
initial_size = 100000
rows = sample.int(nrow(patient), size = initial_size, replace = TRUE)
ids = patient$study_id[rows]

patient_transitions <- create_model_df(patient_long)
ped <- create_ped_data(patient_transitions) |> 
  dplyr::mutate(
    trans_1_4 = as.numeric(transition == "1->4"),
    trans_1_5 = as.numeric(transition == "1->5"),
    trans_2_1 = as.numeric(transition == "2->1"),
    trans_2_5 = as.numeric(transition == "2->5")
  )

subsample = ped |> 
    # dplyr::filter(id %in% ids, tstart == 0) |>
    # I just use whole patient data set and re-draw everyone#s hospital journey
    dplyr::filter(tstart == 0) |>
    dplyr::select(
        id, tend, completed_mv_duration, age, apache_score, bmi, 
        n_days_oral_nutrition_d1_4, n_days_low_protein_intake_d1_4, n_days_low_calorie_intake_d1_4, n_days_propofol_d1_4,
        year, primary_diagnosis, admission_type, sex, country_id, icu_id,
        trans_1_4, trans_1_5, trans_2_1, trans_2_5
    ) |> 
    dplyr::mutate(trans_1_4 = 0, trans_1_5 = 0, trans_2_1 = 0, trans_2_5 = 0) |> 
    unique() |> 
    # If I wan to allow to start from multiple different states, filter by start date and join sub-DFs --> solves multistate with any transition structure
    dplyr::mutate(
        ped_status = NA, # Use NA as flag --> If NA, something is off
        current_state = "3"
    )  #! Make sure the current_state is a string; bc it is used as identificator within the transitions list. If its an int, then the position is used, not the current name of the transition
    #  transition     transition_label      
    #  1->4           hospital->discharge   
    #  1->5           hospital->death       
    #  2->1           mv:no->hospital       
    #  2->5              mv:no->death       
    #  3->2             mv:yes->mv:no       
    #  3->5             mv:yes->death 
transitions = list(
    # Structure: "current_state" = list(allowed_transitions)
    # From mv:yes (state 3): 3->2 (mv:yes->mv:no) or 3->5 (mv:yes->death)
    "3" = c("3->2", "3->5"),
    # From mv:no (state 2):  2->1(mv:no->hospital) or 2->5(mv:no->death)
    "2" = c("2->1", "2->5"),
    # From hospital (state 3): 1->4(hospital->discharge) or 1->5(hospital->death)
    "1" = c("1->4", "1->5")
)

run_sim = function(subsample, dgp, transitions, debug = FALSE, censoring_horizon = 57, absorbing_states = c("4", "5")){
    # ! Nutze tend als Zeit Index, daher:
    # Wenn event passiert, dann muss ped_status für die jeweilige iteration auf 1 gesetzt werden, da die sim sich auf (tstart, tend] bezieht 
    if (max(subsample$tend) == censoring_horizon + 1) return(data.frame())

    initial_sample_names = names(subsample)

    # Check if incoming sample contains subjects that transitions to absobing state 
    absorbed_ids = subsample |> 
        dplyr::filter(current_state %in% absorbing_states) |>
        dplyr::pull(id)
    absorbed_df = data.frame()
    subsample = subsample |> dplyr::filter(! id %in% absorbed_ids)
    # If all subjects transitioned to an absorbing state, return absorbed_df
    if (nrow(subsample) == 0) return(absorbed_df)

    # For every ID, check the current state and extract the possible transitions by extending the df by one row for each poissble transitions
    subsample$transition = unlist(lapply(transitions[subsample$current_state], paste0, collapse = ";"), use.names = FALSE)
    # Now, separate rows by using these transitions to obtain one row per allowed transition which we can feed in the model
    subsample = subsample |> 
        tidyr::separate_rows(
            transition , sep = ";"
        ) 
    # Using the model, get cause specific hazards (bc transition is used as covariate):
    subsample = subsample |> 
        dplyr::mutate(
            trans_1_4 = as.numeric(transition == "1->4"),
            trans_1_5 = as.numeric(transition == "1->5"),
            trans_2_1 = as.numeric(transition == "2->1"),
            trans_2_5 = as.numeric(transition == "2->5")
        ) |> 
        dplyr::mutate(hazard_specific = predict(dgp, newdata = subsample, type = "response")) |> 
        # Replace all with 0 again to not worry about "unique" not working
        dplyr::mutate(
            trans_1_4 = 0,
            trans_1_5 = 0,
            trans_2_1 = 0,
            trans_2_5 = 0
        ) 


    has_transition_df = subsample |> 
        dplyr::summarise(.by = id, hazard_all = sum(hazard_specific)) 

    has_transition_df = has_transition_df |> 
        dplyr::mutate(
            unif = runif(nrow(has_transition_df)), 
            has_transition = unif <= hazard_all
        ) 

    if (debug) has_transition_df[c(1, 2), "has_transition"] = c(FALSE, TRUE)

    if (!any(has_transition_df$has_transition)) {
        # If no transitions took place, run next day
        subsample = dplyr::bind_rows(
            subsample |> dplyr::select(initial_sample_names) |> unique() |> 
                dplyr::mutate(
                    ped_status = 0,
                    tstart = tend - 1, 
                    transition = paste0(current_state, "->", current_state), 
                    # This is not necessary, but it triggers me that the output is so odd if this is not included:
                    trans_1_4 = as.numeric(transition == "1->4"),
                    trans_1_5 = as.numeric(transition == "1->5"),
                    trans_2_1 = as.numeric(transition == "2->1"),
                    trans_2_5 = as.numeric(transition == "2->5")
                ) |> dplyr::select(-current_state),
            run_sim(
                subsample = subsample |> dplyr::mutate(tend = tend + 1) |> dplyr::select(initial_sample_names) |> unique(),
                dgp = dgp, 
                transitions = transitions,
                censoring_horizon = censoring_horizon,
                absorbing_states = absorbing_states
            )
        )
        return(dplyr::bind_rows(subsample, absorbed_df))
    }

    subsample$possible_to_state = sub(pattern = "(.*)->", replacement = "", subsample$transition)
    has_transition_df = subsample |> 
        dplyr::filter(id %in% has_transition_df[has_transition_df$has_transition, ]$id) |> 
        dplyr::summarise(.by = c(id, possible_to_state, hazard_specific)) |> 
        dplyr::left_join(has_transition_df, by = "id") |> 
        dplyr::mutate(
            .by = id, 
            conditional_hazard_specific = hazard_specific / hazard_all,
            # NOTE: sample draws once and recycles for all rows of id
            to_state = sample(possible_to_state, size = 1, prob = conditional_hazard_specific)
        )  
    
    subsample = subsample |> 
        dplyr::filter(! id %in% absorbed_ids) |> 
        dplyr::left_join(
            has_transition_df |> dplyr::select(id, to_state) |> unique(), 
            by = "id"
        ) |> 
        dplyr::mutate(to_state = dplyr::if_else(is.na(to_state), current_state, to_state)) |> 
        dplyr::select(initial_sample_names, to_state) |> 
        unique() 

    subsample = dplyr::bind_rows(
        # Interval [tend - 1, tend) 
        subsample |> 
            dplyr::mutate(
                tstart = tend - 1, 
                transition = paste0(current_state, "->", to_state), 
                ped_status = as.numeric(current_state != to_state),
                current_state = to_state, 
                # This is not necessary, but it triggers me that the output is so odd if this is not included:
                trans_1_4 = as.numeric(transition == "1->4"),
                trans_1_5 = as.numeric(transition == "1->5"),
                trans_2_1 = as.numeric(transition == "2->1"),
                trans_2_5 = as.numeric(transition == "2->5")
            ) |> 
            dplyr::select(-c(to_state, current_state)),
        run_sim(
            subsample = subsample |> 
                dplyr::mutate(
                    completed_mv_duration = dplyr::if_else(current_state == "3" & to_state == "2", tend, completed_mv_duration), 
                    tend = tend + 1, 
                    current_state = to_state
                ) |> dplyr::select(initial_sample_names) |> unique(),
            dgp = dgp, 
            transitions = transitions,
            censoring_horizon = censoring_horizon,
            absorbing_states = absorbing_states
        )
    )
    return(dplyr::bind_rows(subsample, absorbed_df))
}

sim = run_sim(
    subsample = subsample, dgp = dgp, transitions = transitions,
    debug = FALSE, censoring_horizon = 57, absorbing_states = c("4", "5")
) |> 
    dplyr::arrange(id, tend)

saveRDS(sim, "sim_data.Rds")
# Check that ped_status only 1 if transition and that only 1 transition took place
sim |> 
    dplyr::filter(ped_status == 1) |> 
    dplyr::summarise(.by = c(id, ped_status, transition), n = dplyr::n())

# Check that tend only once per subject
sim |> dplyr::summarise(.by = c(id, tend), n = dplyr::n())

# Comparison between data sets:
# NOTE: Discrepancies between these may already hint to parts the initial model was not really able to grasp
sim |> 
    dplyr::summarise(.by = transition, events = sum(ped_status)) |> 
    dplyr::filter(events != 0) |> 
    dplyr::arrange(transition) |> 
    dplyr::left_join(
    ped |> 
        dplyr::summarise(.by =transition, events = sum(ped_status)) |> 
        dplyr::arrange(transition),
    by = "transition", 
    suffix = c("_sim", "_raw")
    )

cbind(
    sim |> 
        dplyr::summarise(.by = id, tend = max(tend)) |> 
        dplyr::summarise(avg_max_time_sim = mean(tend)),
    patient_long |> 
        dplyr::summarise(.by = study_id, tend = max(time)) |> 
        dplyr::summarise(avg_max_time_raw = mean(tend))
)

sim |> dplyr::summarise(.by = c(id, transition, completed_mv_duration)) |> dplyr::arrange(id, transition) |> head(20)
sim |> dplyr::summarise(.by = transition, min(completed_mv_duration)) |> head(20)


# Fit mgcv and baseline on sim: 
ped_sim = create_ped_from_sim(sim)

baseline_sim <- mgcv::bam(
    formula = baseline$formula,
    discrete = TRUE,
    select = TRUE,
    family = binomial(),
    data = ped_sim,
    method = "fREML"
)
saveRDS(baseline_sim, file = baseline_filename_sim)
  
model_mgcv_sim <- fit_mgcv(ped = ped_sim)
# mgcv::bam(
#     formula = dgp$formula,
#     family   = binomial(),          
#     discrete = TRUE,
#     method   = "fREML",
#     data     = ped_sim
# )
saveRDS(model_mgcv_sim, file = model_mgcv_filename_sim)

summary(baseline)
summary(baseline_sim)

summary(dgp)
summary(model_mgcv_sim)