# Load libraries and functions
library(survival)
library(ggplot2)
source("consulting05-2025-mv/code/models/function.R")

# Variables
refit_model = TRUE
draw_subsample = FALSE
n_subsample = 1000
model_filename = "consulting05-2025-mv/code/models/dumps/discrete_time_model.Rds"

# Script to fit a piecewise exponential model (PEM) using the pammtools package
patient_long = readRDS("consulting05-2025-mv/data/patient_long.Rds")
patient_transitions = create_model_df(
    patient_long,
    rename_mapping = list(
            "study_id" = "id", 
            "state" = "from",
            "next_state" = "to"
        )
    ) |> 
    dplyr::mutate(
        transition = dplyr::if_else(grepl("censored", transition), "cens", transition)
    )

# Use pammtools to add counterfactual transitions for every id 
patient_transitions = patient_transitions |>     
    pammtools::add_counterfactual_transitions(
        from_col = "from",
        to_col = "to",
        transition_col = "transition"
    )
# TODO: ISSUE --- pammtools related ---
# Internally, the package uses numbers for transitions, not the factor levels
### That is, internally something like as.numeric(transition) is used. This will produce error when applied to a factor with non-numeric levels
# Thus, map factors to integers
states = sort(unique(c(patient_transitions$from, patient_transitions$to)))
state_id = setNames(seq_along(states), states)
state_id_inv <- setNames(names(state_id), state_id) 
### --- TODO: Mit anderen die Zahlen klären
patient_transitions = patient_transitions |> 
    tidyr::separate(transition, into = c("from_lab", "to_lab"), sep = "->", remove = FALSE) |>
    dplyr::mutate(
        transition_label = transition,
        from = state_id[from_lab],
        to   = state_id[to_lab],
        transition = paste(from, to, sep = "->")
    ) 

# TODO: For now, use subsample; remove later
if (draw_subsample){
    sample_ids = sample(unique(patient_transitions$id), n_subsample)
    patient_transitions = patient_transitions |> dplyr::filter(id %in% sample_ids)
}

ped = pammtools::as_ped(
    data = patient_transitions,
    formula = Surv(tstart, tstop, status) ~ nutrition_route + n_days_low_protein_tv + n_days_low_calories_tv + n_days_propofol_tv + year + apache_score + primary_diagnosis + admission_type + age + sex + bmi + completed_mv_duration,  # + RANDOM EFFECT (FRAILTY)
    transition = "transition",
    id = "id",
    cut = seq(from = 0, to = 60, by = 1)
) 
ped$transition = factor(ped$transition, levels = unique(ped$transition))
head(ped)


if (refit_model) {
    # # Using pammtools (ensures ped format and selects family)
    pam = pammtools::pamm(
        formula = ped_status ~ s(tend, by = transition) + transition + nutrition_route + n_days_low_protein_tv + n_days_low_calories_tv + n_days_propofol_tv + strata(year) + apache_score + strata(primary_diagnosis) + strata(admission_type) + age + strata(sex) + bmi + completed_mv_duration,  # + RANDOM EFFECT (FRAILTY)
        data = ped,
        method = "fREML",
        engine = "bam"
    )
    saveRDS(pam, file = model_filename)
}
pam = readRDS(file = model_filename)
summary(pam)
plot(pam)

# Visualization of hazard / trans_probs
# Generate new data for plotting / prediction
ci_alpha = 0.025
ref_gender = as.factor("male") # gender: male, female, c(male, female)
ref_year = as.factor("2009")
ref_admission_type = as.factor("medical")
ref_nutrition_route = as.factor("oral")
# NOTE: Viz separately for sex to reduce number of plots (for now, focus on males)
ndf = pammtools::make_newdata(
        ped, 
        tend = unique(ped$tend), 
        transition = unique(ped$transition),
        nutrition_route = ref_nutrition_route,
        n_days_low_protein_tv = quantile(ped$n_days_low_protein_tv, prob = 0.5, na.rm = T),
        n_days_low_calories_tv = quantile(ped$n_days_low_protein_tv, prob = 0.5, na.rm = T), 
        n_days_propofol_tv = quantile(ped$n_days_low_protein_tv, prob = 0.5, na.rm = T),
        year = ref_year,
        apache_score = mean(apache_score, na.rm = T),
        primary_diagnosis = unique(ped$primary_diagnosis),
        admission_type = ref_admission_type,
        bmi = mean(ped$bmi),
        completed_mv_duration = mean(completed_mv_duration), 
        age = mean(ped$age),
        sex = ref_gender
    ) |> 
    dplyr::arrange(sex, transition, tend) 
# Add plot relevant values (transitions_probs and hazard) and tidy the data frame
ndf = ndf |> 
    dplyr::group_by(transition) |> 
    dplyr::arrange(transition, tend) |>
    pammtools::add_hazard(
        pam,
        ci = TRUE
    ) |> 
    pammtools::add_trans_prob(
        pam,
        # ci = TRUE # Somehow the CIs no longer work?
    )  |> 
    tidyr::separate(transition, into = c("from", "to"), sep = "->", remove = FALSE) |>
    dplyr::mutate(
        from_lab = state_id_inv[from],
        to_lab   = state_id_inv[to],
        transition_lab = paste(from_lab, "->", to_lab)
    ) 

# Hazard
ndf |> 
    ggplot(aes(x = tend)) + 
    geom_line(aes(y = hazard, color = sex)) + 
    # geom_ribbon(aes(ymax = ci_upper, ymin = ci_lower, group = mv_duration, fill = mv_duration, color = mv_duration), xmin = 0, xmax = 61, alpha = 0.1, fill = "blue") +
    facet_wrap(~transition_lab, ncol = 3) 

# Transition Probabilities
ndf |> 
    ggplot(aes(x = tend)) + 
    geom_line(aes(y = trans_prob, group = sex, color = sex)) + 
    facet_wrap(~transition_lab, ncol = 3) 
