# Load libraries and functions
library(survival)
library(ggplot2)
source("consulting05-2025-mv/code/models/function.R")

# Variables
refit_model = FALSE
draw_subsample = FALSE
n_subsample = 100
model_filename = "consulting05-2025-mv/code/models/dumps/discrete_time_model.Rds"
model_filename_linear = "consulting05-2025-mv/code/models/dumps/discrete_time_model_wRE_linear.Rds"
model_filename_woRE = "consulting05-2025-mv/code/models/dumps/discrete_time_model_woRE.Rds"

# Script to fit a piecewise exponential model (PEM) using the pammtools package
patient_long = readRDS("consulting05-2025-mv/data/patient_long.Rds") 
ped = create_ped_data(patient_long, draw_subsample = draw_subsample, n_subsample = n_subsample)

# Trying to figuring out what strata are necessary
# The following functions creates the Schoenfeld residuals to check the PH assumption for each variable
# Check the plots in the results folder for Analysis
select_strata(
    ped = ped,
    save_mdl = TRUE,
    mdl_path = "consulting05-2025-mv/results/",
    mdl_name = "DEFAULT",
    save_plots = TRUE,
    plt_path = "consulting05-2025-mv/results/"
)
# Take aways so far: 
    # 1) 
    # Assuming PH for every variable is totally implausible and looks awful. But assuming PH for all variables kind of shows that mainly transitions from mv:no seem to violate the PH assumption
    # Thus, maybe I can stratify only for transitions from mv:no
    # 2) Based on pretty much all residuals, completed_mv_duration has a time varying effect. Thus, should include a spline for that variable over time
    


# patient_transitions = create_model_df(
#     patient_long,
#     rename_mapping = list(
#             "study_id" = "id", 
#             "state" = "from",
#             "next_state" = "to"
#         )
#     ) |> 
#     dplyr::mutate(
#         transition = dplyr::if_else(grepl("censored", transition), "cens", transition)
#     )

# # Use pammtools to add counterfactual transitions for every id 
# patient_transitions = patient_transitions |>     
#     pammtools::add_counterfactual_transitions(
#         from_col = "from",
#         to_col = "to",
#         transition_col = "transition"
#     )
# # TODO: ISSUE --- pammtools related ---
# # Internally, the package uses numbers for transitions, not the factor levels
# ### That is, internally something like as.numeric(transition) is used. This will produce error when applied to a factor with non-numeric levels
# # Thus, map factors to integers
# states = sort(unique(c(patient_transitions$from, patient_transitions$to)))
# state_id = setNames(seq_along(states), states)
# state_id_inv <- setNames(names(state_id), state_id) 
# ### --- TODO: Mit anderen die Zahlen klären
# patient_transitions = patient_transitions |> 
#     tidyr::separate(transition, into = c("from_lab", "to_lab"), sep = "->", remove = FALSE) |>
#     dplyr::mutate(
#         transition_label = transition,
#         from = state_id[from_lab],
#         to   = state_id[to_lab],
#         transition = paste(from, to, sep = "->")
#     ) 

# patient_transitions = patient_transitions |> 
#     dplyr::mutate(
#         day4_indicator = dplyr::if_else(tstop <= 3, TRUE, FALSE) # NOTE: Use time <= 3 bc time starts at 0
#     )
# patient_transitions |> dplyr::filter(!day4_indicator) |> dplyr::summarise(.by = c(id, n_days_low_protein_tv))

# # TODO: For now, use subsample; remove later
# if (draw_subsample){
#     sample_ids = sample(unique(patient_transitions$id), n_subsample)
#     patient_transitions = patient_transitions |> dplyr::filter(id %in% sample_ids)
# }


# ped = pammtools::as_ped(
#     data = patient_transitions,
#     formula = Surv(tstart, tstop, status) ~ nutrition_route + n_days_low_protein_tv + n_days_low_calories_tv + n_days_propofol_tv + year + apache_score + primary_diagnosis + admission_type + age + sex + bmi + completed_mv_duration + icu_id + day4_indicator,  # + RANDOM EFFECT (FRAILTY)
#     transition = "transition",
#     id = "id",
#     cut = seq(from = 0, to = 60, by = 1)
# ) 
# ped$transition = factor(ped$transition, levels = unique(ped$transition))


# Compare models with 4days included differently

if (refit_model) {
    mdl = mgcv::bam(
        formula = ped_status ~ s(tend, by = transition, bs = "cr") + # bs = "tp" vs. bs = "cr"? Seems to be data set size related. See: Wood - GAMs p. 219
                                transition +  
                                # Time varying variables
                                s(n_days_low_protein_tv, by = transition) + s(n_days_low_calories_tv, by = transition) + s(n_days_propofol_tv, by = transition) + s(completed_mv_duration, by = transition) +   # Numerical
                                # Time constant variables
                                nutrition_route + year + primary_diagnosis + admission_type + sex +                             # Factor / Categorical
                                s(apache_score, by = transition) + s(age, by = transition) + s(bmi, by = transition) +          # Numerical
                                # Random ICU Effect (frailty)
                                s(icu_id, bs = "re"),  
        discrete = TRUE, # ADDED: Not in fitted model
        family = binomial(),
        # Gompertz: 
        # family = binomial(link = "cloglog"),
        data = ped,
        method = "fREML" 
    )

    saveRDS(mdl, file = model_filename)
}

mdl = readRDS(file = model_filename)
mdl_lin = readRDS(file = model_filename_linear)
woRE= readRDS(file = model_filename_woRE)
summary(mdl)

# Visualization of hazard / trans_probs
# Generate new data for plotting / prediction
ci_alpha = 0.025
# ref_gender = as.factor("male") # gender: male, female, c(male, female)
# ref_year = as.factor("2009")
# ref_admission_type = as.factor("medical")
# ref_nutrition_route = as.factor("oral")

# Reduce transitions to only contain transitions into new state
observed_transitions = unique(ped$transition)
transition_str_len = unique(nchar(as.character(observed_transitions)))
transitions_to_new_state = observed_transitions[!substr(observed_transitions, 1, 1) == substr(observed_transitions, transition_str_len, transition_str_len)]

# NOTE: Viz separately for sex to reduce number of plots (for now, focus on males)
ndf = pammtools::make_newdata(
        ped, 
        tend = unique(ped$tend), 
        transition = transitions_to_new_state,
        nutrition_route = unique(ped$nutrition_route),
        n_days_low_protein_tv = quantile(ped$n_days_low_protein_tv, prob = 0.5, na.rm = T),
        n_days_low_calories_tv = quantile(ped$n_days_low_protein_tv, prob = 0.5, na.rm = T), 
        n_days_propofol_tv = quantile(ped$n_days_low_protein_tv, prob = 0.5, na.rm = T),
        year = unique(ped$year),
        apache_score = mean(apache_score, na.rm = T),
        primary_diagnosis = unique(ped$primary_diagnosis),
        admission_type = unique(ped$admission_type),
        bmi = mean(ped$bmi),
        completed_mv_duration = mean(completed_mv_duration), 
        age = mean(ped$age),
        sex = unique(ped$sex) 
    ) 
# Add plot relevant values (transitions_probs and hazard) and tidy the data frame
# NOTE: If error due to "new factor", check pam$xlevels as model most likely did not use information of the data
ndf = ndf |> 
    dplyr::group_by(transition) |> 
    dplyr::arrange(transition, tend) |>
    pammtools::add_hazard(
        mdl,
        # ci = TRUE
    ) |> 
    pammtools::add_trans_prob(
        mdl,
        # !! data set needs to be grouped for each categorical variable --> Why our probabilities do not work properly
        # ci = TRUE, # Somehow the CIs no longer work?
    )  |> 
    tidyr::separate(transition, into = c("from", "to"), sep = "->", remove = FALSE) |>
    dplyr::mutate(
        from_lab = state_id_inv[from],
        to_lab   = state_id_inv[to],
        transition_lab = paste(from_lab, "->", to_lab)
    ) 

### Plots
# TODO: Add CI

# Hazard
ndf |> 
    # Add super large identifier for category to get a feeling for how different the results are over all the categorical variables
    dplyr::mutate(categories = as.factor(paste0(year, sex, primary_diagnosis, admission_type, nutrition_route))) |> 
    ggplot(aes(x = tend)) + 
    geom_line(aes(y = hazard, color = categories)) + 
    # geom_ribbon(aes(ymax = ci_upper, ymin = ci_lower, group = mv_duration, fill = mv_duration, color = mv_duration), xmin = 0, xmax = 61, alpha = 0.1, fill = "blue") +
    facet_wrap(~transition_lab, ncol = 3) +
    theme(legend.position = "none")

# Transition Probabilities
# TODO: Why do these not differ?
ndf |> 
    # Add super large identifier for category to get a feeling for how different the results are over all the categorical variables
    dplyr::mutate(categories = as.factor(paste0(year, sex, primary_diagnosis, admission_type, nutrition_route))) |> 
    ggplot(aes(x = tend)) + 
    geom_line(aes(y = transprob, color = categories)) + 
    facet_wrap(~transition_lab, ncol = 3) + 
    theme(legend.position = "none")

# Display of model results? 


### Diagnostics
# gam.check takes super long! 
# mgcv::gam.check(mdl)
# mgcv::qq.gam(mdl)


# (S06)
pammtools::gg_re(mdl)
pammtools::gg_smooth(ped, mdl, "age")
pammtools::gg_smooth(ped, mdl, "bmi")
pammtools::gg_smooth(ped, mdl, "apache_score")

# Takes quite some time:
# GGally::ggpairs(patient |> dplyr::select(age, bmi, apache_score))


# s(tend, by = transition, bs = "cr") + # bs = "tp" vs. bs = "cr"? Seems to be data set size related. See: Wood - GAMs p. 219
# transition +  
# # Time varying variables
# n_days_low_protein_tv + n_days_low_calories_tv + n_days_propofol_tv + completed_mv_duration +   # Numerical
# # Time constant variables
# nutrition_route + year + primary_diagnosis + admission_type + sex +                             # Factor / Categorical
# apache_score + age + bmi +                                                                      # Numerical
# # Random ICU Effect (frailty)
# s(icu_id, bs = "re")


# TODO: compare model results like S06 towards the end? 