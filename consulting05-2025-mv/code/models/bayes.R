# Load libraries and functions
library(survival)
library(ggplot2)
source("consulting05-2025-mv/code/models/function.R")

# Variables
refit_model = FALSE
draw_subsample = TRUE
n_subsample = 100
model_filename = "consulting05-2025-mv/code/models/dumps/bayes.Rds"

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
    # formula = Surv(tstart, tstop, status) ~ nutrition_route + n_days_low_protein_tv + n_days_low_calories_tv + n_days_propofol_tv + year + apache_score + primary_diagnosis + admission_type + age + sex + bmi + completed_mv_duration + icu_id,  # + RANDOM EFFECT (FRAILTY)
    formula = Surv(tstart, tstop, status) ~ nutrition_route + n_days_low_protein_tv + n_days_low_calories_tv + n_days_propofol_tv + year + apache_score + primary_diagnosis + admission_type + age + sex + bmi + completed_mv_duration + icu_id + weight_kg + total_protein_g + low_protein + total_calories_kcal,  
    transition = "transition",
    id = "id",
    cut = seq(from = 0, to = 60, by = 1)
) 
ped$transition = factor(ped$transition, levels = unique(ped$transition))

# For now, stick to simple model and compare bayes result vs gam / bam result
n_iters = 1000
n_cores = 4
n_chains = 4
# See: https://cran.r-project.org/web/packages/brms/refman/brms.html#brm
# BRMS model
bpriors = brms::set_prior("uniform(-100000,1000000)", class = "b", coef = "total_calories_kcal")
bayes = brms::brm(
        formula = low_protein ~ total_calories_kcal,
        family = brms::bernoulli(link = "logit"),
        chains = n_chains,
        iter = getOption("brms.iter", n_iters),
        cores = getOption("brms.cores", n_cores),
        # control = list(adapt_delta = 0.9), # TODO: Check again what this does
        prior = bpriors,
        data = ped
)

# JAGS model
jags_string = "
model {
# ==============
# = Likelihood =
# ==============

for (i in 1:N){
    Y[i] ~ dbern(p)
}

# ==============
# === Priors ===
# ==============

p ~ dbeta(1, 1)
}"
jags_data = list(
    Y = ped$low_protein,
    N = nrow(ped)
)

# GAM model
gam = mgcv::gam(
    formula = low_protein ~ total_calories_kcal,
    family = binomial(link = "logit"),
    data = ped
)




# Comparison
brms::posterior_summary(bayes)
summary(gam)
# Fitted values
data.frame(
    bayes = predict(bayes)[, 1],
    gam   = mgcv::predict.gam(gam, type = "response")
) |> 
    ggplot() +
    geom_point(aes(x = bayes, y = gam)) +
    geom_abline(slope = 1, intercept = 0, color = "red")
