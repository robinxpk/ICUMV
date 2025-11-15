# nohup R CMD BATCH ./consulting05-2025-mv/code/code_robin.R &
# PID: 1903320
####################################
# Load data section
####################################
# Before any changes: test = readRDS("consulting05-2025-mv/data/patient_beforetype3.Rds") --> Pretty dumb name, cause this df also contains type3, but not in a good way - I guess
# Before any changes: test = readRDS("consulting05-2025-mv/data/patient_addingtype3_noimputation.Rds") --> data set that only contains censored type3, but not yet the possibility to allow to impute the type3 censoring as Wolfgang suggested
source("consulting05-2025-mv/code/load_data.R")
# load_data()

# # Set option to have nice terminal data.frame display
# options(tibble.print_min = 10, tibble.print_max = 20)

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
# patient_long_old <- readRDS("consulting05-2025-mv/data/patient_long_full_dates.Rds")
# # Patients with exactly the same date and time. These would cause the issue of instant transitions
# patient_long_old |>
#     dplyr::summarise(.by = time, n = dplyr::n()) |>
#     dplyr::filter(n > 1, time >= 1)


# ####
# # Model Comparison
# ####
# mdl <- readRDS("consulting05-2025-mv/results/TensorMVdurationTime/DEFAULT.Rds")
# mdl$aic
# plt <- pammtools::gg_tensor(mdl)
# print(plt)

# test <- readRDS("consulting05-2025-mv/results/TimeVaryingMVdurationCoef/DEFAULT.Rds")
# test$aic

# ####################################
# # Bayesian Model
# ####################################
# # Load libraries and functions
# library(survival)
# library(ggplot2)

# # Bayesian model fitting
# # Goal: Latent variable implementation
source("consulting05-2025-mv/code/models/function.R")

# # Variables
# draw_subsample <- FALSE
# n_subsample <- 100
# model_filename <- "consulting05-2025-mv/code/models/dumps/bayes.Rds"

# # Script to fit a piecewise exponential model (PEM) using the pammtools package
# patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds")
# patient_transitions <- create_model_df(
#     patient_long,
#     rename_mapping = list(
#         "study_id" = "id",
#         "state" = "from",
#         "next_state" = "to"
#     )
# ) |>
#     dplyr::mutate(
#         transition = dplyr::if_else(grepl("censored", transition), "cens", transition)
#     )

# # Use pammtools to add counterfactual transitions for every id
# patient_transitions <- patient_transitions |>
#     pammtools::add_counterfactual_transitions(
#         from_col = "from",
#         to_col = "to",
#         transition_col = "transition"
#     )
# # TODO: ISSUE --- pammtools related ---
# # Internally, the package uses numbers for transitions, not the factor levels
# ### That is, internally something like as.numeric(transition) is used. This will produce error when applied to a factor with non-numeric levels
# # Thus, map factors to integers
# states <- sort(unique(c(patient_transitions$from, patient_transitions$to)))
# state_id <- setNames(seq_along(states), states)
# state_id_inv <- setNames(names(state_id), state_id)
# ### --- TODO: Mit anderen die Zahlen klären
# patient_transitions <- patient_transitions |>
#     tidyr::separate(transition, into = c("from_lab", "to_lab"), sep = "->", remove = FALSE) |>
#     dplyr::mutate(
#         transition_label = transition,
#         from = state_id[from_lab],
#         to = state_id[to_lab],
#         transition = paste(from, to, sep = "->")
#     )

# # TODO: For now, use subsample; remove later
# if (draw_subsample) {
#     sample_ids <- sample(unique(patient_transitions$id), n_subsample)
#     patient_transitions <- patient_transitions |> dplyr::filter(id %in% sample_ids)
# }

# ped <- pammtools::as_ped(
#     data = patient_transitions,
#     formula = Surv(tstart, tstop, status) ~ nutrition_route + n_days_low_protein_tv + n_days_low_calories_tv + n_days_propofol_tv + year + apache_score + primary_diagnosis + admission_type + age + sex + bmi + completed_mv_duration + icu_id, # + RANDOM EFFECT (FRAILTY)
#     transition = "transition",
#     id = "id",
#     cut = seq(from = 0, to = 60, by = 1)
# )
# ped$transition <- factor(ped$transition, levels = unique(ped$transition))

# # Fit Bayesian model
# # install.packages("brms")
# # For now, keep the model super simple and use subset of data
# bam <-
#     n_iters <- 5000
# n_cores <- 4
# n_chains <- 4
# # See: https://cran.r-project.org/web/packages/brms/refman/brms.html#brm
# mdl <- brms::brm(
#     formula = ped_status ~ s(tend, by = transition, bs = "cr") + # bs = "tp" vs. bs = "cr"? Seems to be data set size related. See: Wood - GAMs p. 219
#         transition +
#         # Time varying variables
#         n_days_low_protein_tv + n_days_low_calories_tv + n_days_propofol_tv + completed_mv_duration + # Numerical
#         # Time constant variables
#         nutrition_route + year + primary_diagnosis + admission_type + sex + # Factor / Categorical
#         s(apache_score) + s(age) + s(bmi) + # Numerical
#         # Random ICU Effect (frailty)
#         s(icu_id, bs = "re"),
#     # discrete = TRUE, # ADDED: Not in fitted model
#     family = brms::bernoulli(link = "logit"),
#     chains = n_chains,
#     iter = getOption("brms.iter", n_iters),
#     cores = getOption("brms.cores", n_cores),
#     # control = list(adapt_delta = 0.9), # TODO: Check again what this does
#     data = ped
# )
# saveRDS(mdl, file = model_filename)
# mdl <- readRDS(file = model_filename)

# # Reduce transitions to only contain transitions into new state
# observed_transitions <- unique(ped$transition)
# transition_str_len <- unique(nchar(as.character(observed_transitions)))
# transitions_to_new_state <- observed_transitions[!substr(observed_transitions, 1, 1) == substr(observed_transitions, transition_str_len, transition_str_len)]
# ref_year <- 2013
# ref_diagnosis <- "sepsis"
# ref_icu_id <- 110
# ndf <- pammtools::make_newdata(
#     ped,
#     tend = unique(ped$tend),
#     transition = transitions_to_new_state,
#     nutrition_route = unique(ped$nutrition_route),
#     n_days_low_protein_tv = quantile(ped$n_days_low_protein_tv, prob = 0.5, na.rm = T),
#     n_days_low_calories_tv = quantile(ped$n_days_low_protein_tv, prob = 0.5, na.rm = T),
#     n_days_propofol_tv = quantile(ped$n_days_low_protein_tv, prob = 0.5, na.rm = T),
#     year = ref_year,
#     icu_id = ref_icu_id,
#     apache_score = mean(apache_score, na.rm = T),
#     primary_diagnosis = ref_diagnosis,
#     admission_type = unique(ped$admission_type),
#     bmi = mean(ped$bmi),
#     completed_mv_duration = mean(completed_mv_duration),
#     age = mean(ped$age),
#     sex = unique(ped$sex)
# )

# ndf$pred <- exp(
#     colMeans(brms::posterior_linpred(mdl, newdata = ndf, ndraws = 10))
# )

# ndf |>
#     ggplot(aes(x = tend, y = pred, color = admission_type, linetype = nutrition_route)) +
#     geom_line() +
#     facet_grid(sex ~ transition)




# #########################################
# ############## GAMSEL ###################
# #########################################
# # https://cran.r-project.org/web/packages/gamsel/gamsel.pdf
# # https://cran.r-project.org/web/packages/gamsel/gamsel.pdf

# # gamsel::gamsel() Example:
# # data = readRDS(system.file("extdata/gamsel_example.RDS", package = "gamsel"))
# # attach(data)
# # bases = gamsel::pseudo.bases(X,degree=10,df=6)

# # gamsel.out=gamsel::gamsel(X,y,bases=bases)













# ###################################################### old stuff ######################################################
# # 1) To handle cases where mv_discontinued are set to the same time points as death / icu_discharge:
# #   Remove lines with the same time point as the absorbing state:
# # 2) Also, only consider the duration in the icu. Thus, we need to cut all potential events following an absorbing state
# #   e.g. after icu discharge, a patient might still die or leave the hospital eventually
# #   For death in icu, this is easier because no other events will follow
# # TODO: Somehow put this into the patient_long creation. Not sure how, yet...
# absorbing_states <- c("icu_discharge", "death")
# # reduced_patient_long = patient_long |>
# #     dplyr::group_by(study_id) |>
# #     # Create index after which no more events are considered as the absorbing event took place
# #     dplyr::mutate(
# #         index = dplyr::row_number(),
# #         absorbing_index = get_absorbing_index(event_type, absorbing_states)
# #     ) |>
# #     # Remove all rows that have the same event time as the absorbing states BUT are non-absorbing states
# #     dplyr::filter(
# #         # 1) Deal with instant transitions:
# #         time != get_absorbing_time(event_type, time, absorbing_states) # Keep all rows that have different event times than the absorbing states
# #         | event_type %in% absorbing_states, # Keep the absorbing states
# #         # 2) Deal with events after absorbing states
# #         #   NOTE: Put this into extra filter statement to ensure dplyr::row_number() is not being funny
# #         index <= absorbing_index,
# #         # 3) Remove hospital_admission:
# #         event_type != "hospital_admission"
# #     ) |>
# #     dplyr::ungroup() |>
# #     dplyr::select(-c(index, absorbing_index))
# reduced_patient_long <- create_model_df(patient_long)

# # NOTE: icu_admission and mv_discontinued represent both the same state: icu without mv
# reduced_patient_long$event_type |> unique()
# state_mapping <- list(
#     "icu_admission" = "icu_no_mv",
#     "mv_start" = "icu_with_mv",
#     "mv_discontinued" = "icu_no_mv",
#     "icu_discharge" = "icu_discharge",
#     "death" = "death"
# )


# patient_transitions <- reduced_patient_long |>
#     dplyr::group_by(study_id) |>
#     dplyr::mutate(
#         tstart = time,
#         tstop = dplyr::lead(time),
#         # state = dplyr::case_when(
#         #     event_type == "icu_admission" ~ "icu_no_mv",
#         #     event_type == "mv_start" ~ "icu_with_mv",
#         #     event_type == "mv_discontinued" ~ "icu_no_mv",
#         #     TRUE ~ event_type
#         # ),
#         state = get_state(event_type), # state_mapping[event_type][[1]],
#         next_state = dplyr::lead(state),
#         transition = paste0(state, " -> ", next_state)
#     ) |>
#     dplyr::filter(
#         # Using lead() produced two NAs. We can drop this row containing because there is no more transition after
#         !is.na(tstop), # Removing NAs due to lead()
#     ) |>
#     dplyr::select(study_id, tstart, tstop, state, next_state, transition, censored) |>
#     dplyr::ungroup()
# # Issue: There may be a transition without any time passing, e.g.:
# #    study_id   tstart tstop state         next_state    transition       censored
# #    <fct>       <dbl> <dbl> <chr>         <chr>         <chr>            <lgl>
# #  1 2007_10001   0     0    icu_no_mv     icu_with_mv   icu_no_mv -> ic… FALSE
# #  2 2007_10001   0     9.00 icu_with_mv   icu_no_mv     icu_with_mv -> … FALSE
# #  3 2007_10001   9.00 17.2  icu_no_mv     icu_discharge icu_no_mv -> ic… FALSE
# # Ratio of cases affected by this:
# patient_transitions |>
#     dplyr::filter(tstart == tstop) |>
#     dplyr::summarise(.by = study_id) |>
#     nrow() /
#     patient_transitions |>
#         dplyr::summarise(.by = study_id) |>
#         nrow()
# # Solution:
# # 1) Instant transitions at t = 0:
# #       Logically, the data are read in such that icu_admission is always first
# #       Thus, if instantaneous transition, then the icu_admission at t = 0 can be removed as it is "redundant"
# # 2) Instan transitions at time of death / icu_discharge
# #       The data contains cases where discontinued of mv and death / discharge are at the same time
# #       In this cases, the mv_discontinued state is removed already in the patient_long data set.
# #       This implies that these patient go from being MV'd to death / discharge immedeatly --> @Wolfgang: Sollte nicht möglich sein
# #       An example study_id is: 2007_10316:
# #           mv_discontinued and icu_discharge at the same time (AND hospital discharge?? wtf)
# patient_transitions <- patient_transitions |>
#     dplyr::filter(
#         !(tstart == 0 & tstop == 0) # Removed rendundancy at t = 0
#     )
# # Check if there is any next_state that does match the coming state
# patient_transitions |>
#     dplyr::group_by(study_id) |>
#     dplyr::filter(next_state != dplyr::lead(state))

# states <- state_mapping |>
#     unlist() |>
#     unique()
# transition_matrix <- matrix(
#     FALSE,
#     length(states), length(states),
#     dimnames = list(states, states)
# )
# # icu_discharge and death are absorbing
# # can transition from no_mv to anywhere
# transition_matrix["icu_no_mv", 2:length(states)] <- TRUE
# # with_mv to no_mv or to death
# transition_matrix["icu_with_mv", c("icu_no_mv", "death")] <- TRUE
# # TODO: This should not be allowed, but is contained in data: Transition icu_with_mv -> icu_discharge
# transition_matrix["icu_with_mv", "icu_discharge"] <- TRUE
# transition_matrix


# # Some subjects have a wrong time within their journey. Thus, the event times go crazy. Filter these for now...
# # TODO: Specify this for load_data function
# issues <- patient_transitions |> dplyr::filter(tstop > 60, !censored)
# patient_transitions |>
#     dplyr::filter(study_id %in% issues$study_id) |>
#     print(n = 20)
# patient |>
#     dplyr::filter(study_id %in% issues$study_id) |>
#     dplyr::select(study_id, icu_admission_date, mv_discontinued_date, icu_discharge_date, death_date, icu_days, end_of_obs_event, censored)
# patient_transitions |>
#     dplyr::filter(study_id %in% issues$study_id) |>
#     print(n = 100)

# patient_transitions <- patient_transitions |> dplyr::filter(!study_id %in% issues$study_id)


# # Finally, if patient is censored, their last transitions must be to censorship as it is exptected by mva
# patient_transitions |> dplyr::filter(censored)
# # Remove rows with tstart > 60. These are not relevant bc censored
# rows_to_remove_due_to_censoring <- patient_transitions |> dplyr::filter(tstart > 60)
# patient_transitions <- patient_transitions |> dplyr::anti_join(rows_to_remove_due_to_censoring)

# df_mvna <- patient_transitions |>
#     dplyr::mutate(
#         id = study_id,
#         entry = tstart,
#         exit = tstop,
#         from = as.factor(state),
#         to = as.factor(dplyr::if_else(tstop <= 60, next_state, "cens"))
#     ) |>
#     dplyr::select(id, entry, exit, from, to)
# # Issue: There are some people where entry > exit
# #   This does not make any sense... Filter them out for now
# #   TODO: Check why that is the case. Measurement Error?; Should put this into load_data function, too. Also as a check
# entry_gt_exit_ids <- df_mvna |>
#     dplyr::filter(entry > exit)
# df_mvna <- df_mvna |> dplyr::filter(!id %in% entry_gt_exit_ids$id)

# # Remaining data:
# df_mvna |>
#     dplyr::summarise(
#         .by = id,
#     ) |>
#     nrow()
# # Nelson Aalen Model:
# nelaal <- mvna::mvna(
#     data = df_mvna,
#     state.names = states,
#     tra = transition_matrix,
#     cens.name = "cens"
# )
# plot(nelaal)
# lattice::xyplot(nelaal)

# # Aalen-Johansen Estimator:
# aj <- etm::etm(df_mvna, states, transition_matrix, "cens", s = 0)
# plot(aj)
# lattice::xyplot(aj)








# ############ Presentation setup
# source("consulting05-2025-mv/code/models/function.R")

# patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds")
# ped <- create_ped_data(patient_long, draw_subsample = FALSE)
# ped <- ped |>
#     # Categorical:
#     dplyr::mutate(
#         n_days_low_protein_after_day4 = after_day4_indicator * n_days_low_protein_tv,
#         n_days_low_calories_after_day4 = after_day4_indicator * n_days_low_calories_tv,
#         n_days_propofol_after_day4 = after_day4_indicator * n_days_propofol_tv,
#         # Nutrition route: oral, parenteral(reference)
#         nutrition_route_oral = dplyr::if_else(nutrition_route == "oral", 1, 0),
#         # Year: 2007 2008 2009 2011 2013 2014
#         year_2008 = dplyr::if_else(year == 2008, 1, 0),
#         year_2009 = dplyr::if_else(year == 2009, 1, 0),
#         year_2011 = dplyr::if_else(year == 2011, 1, 0),
#         year_2013 = dplyr::if_else(year == 2013, 1, 0),
#         year_2014 = dplyr::if_else(year == 2014, 1, 0),
#         # Primary diagnosis: respiratory(reference), sepsis, cardio-vascular, neurologic, metabolic, gastrointestinal, missing, orthopedic/trauma, renal
#         primary_diagnosis_sepsis = dplyr::if_else(primary_diagnosis == "sepsis", 1, 0),
#         primary_diagnosis_cardio_vascular = dplyr::if_else(primary_diagnosis == "cardio-vascular", 1, 0),
#         primary_diagnosis_neurologic = dplyr::if_else(primary_diagnosis == "neurologic", 1, 0),
#         primary_diagnosis_metabolic = dplyr::if_else(primary_diagnosis == "metabolic", 1, 0),
#         primary_diagnosis_gastrointestinal = dplyr::if_else(primary_diagnosis == "gastrointestinal", 1, 0),
#         primary_diagnosis_missing = dplyr::if_else(primary_diagnosis == "missing", 1, 0),
#         primary_diagnosis_orthopedic_trauma = dplyr::if_else(primary_diagnosis == "orthopedic/trauma", 1, 0),
#         primary_diagnosis_renal = dplyr::if_else(primary_diagnosis == "renal", 1, 0),
#         # Admission type: surgical elective, medical, surgical emergency (reference)
#         admission_type_medical = dplyr::if_else(admission_type == "medical", 1, 0),
#         admission_type_elective = dplyr::if_else(admission_type == "surgical elective", 1, 0),
#         # Sex: male (reference), female
#         sex_female = dplyr::if_else(sex == "female", 1, 0),
#         transition_starts_from_mv_no = dplyr::if_else(grepl("5->", transition), 1, 0) # Transition numbers are based on the order of the levels of the transition factor
#     )

# mdl_path <- "consulting05-2025-mv/results/"

# # Smooth terms for time-constant numerical variables
# smooth_numericals <- readRDS(paste0(mdl_path, "SmoothNumericalByTransition/smoothTimeConstNumericals.Rds"))
# summary(smooth_numericals)
# pammtools::gg_smooth(ped, smooth_numericals, "completed_mv_duration")

# # Coefficient of mvduration allowed to vary over time
# time_varying_mvduration <- readRDS(paste0(mdl_path, "TimeVaryingMVdurationCoef/DEFAULT.Rds"))
# summary(time_varying_mvduration)

# # Tensor product smooth of mvduration and time
# tensor_mvduration_time <- readRDS(paste0(mdl_path, "TensorMVdurationTime/DEFAULT.Rds"))
# summary(tensor_mvduration_time)



# # model selection for time varying 4 days
# mdl_path <- "consulting05-2025-mv/results/n_days_model_comparison/"

# all_in_one <- readRDS(paste0(mdl_path, "all_in_one_variable/", "discrete_time_model.Rds"))
# all_in_one$aic


# after_only <- readRDS(paste0(mdl_path, "only_time_const_after4/", "discrete_time_model.Rds"))
# after_only$aic

# before_only <- readRDS(paste0(mdl_path, "only_time_varying_first4/", "discrete_time_model.Rds"))
# before_only$aic

# separate_vars <- readRDS(paste0(mdl_path, "separate_variables/", "discrete_time_model.Rds"))
# summary(separate_vars)
# separate_vars$aic


# The right kind of wrong
# 1) Draw subsample of IDs from patient
# 2) Draw those from patient_long, but ONLY their starting point at tstart = 0
# 3) Run Sim

model_mgcv_filename <- "consulting05-2025-mv/code/models/dumps/model_mgcv.Rds"
dgp = readRDS(model_mgcv_filename)
print(dgp$formula)

# Original df:
ped |> dplyr::filter(tstart == 0) |> nrow()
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
    dplyr::filter(id %in% ids, tstart == 0) |>
    dplyr::select(
        id, tend, completed_mv_duration, age, apache_score, bmi, 
        n_days_oral_nutrition_d1_4, n_days_low_protein_intake_d1_4, n_days_low_calorie_intake_d1_4, n_days_propofol_d1_4,
        year, primary_diagnosis, admission_type, sex, country_id, icu_id,
        trans_1_4, trans_1_5, trans_2_1, trans_2_5
    ) |> 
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

# Check that ped_status only 1 if transition and that only 1 transition took place
sim |> 
    dplyr::filter(ped_status == 1) |> 
    dplyr::summarise(.by = c(id, ped_status, transition), n = dplyr::n())

# Check that tend only once per subject
sim |> dplyr::summarise(.by = c(id, tend), n = dplyr::n())

saveRDS(sim, "sim_data.Rds")