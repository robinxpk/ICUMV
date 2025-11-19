# nohup R CMD BATCH ./consulting05-2025-mv/code/models/pem_fit_mboost.R &
# PID: 1763493
# NOTE: The complexity of the Model selection algortihm may be too much...
lubridate::now()
# Solution could be to fit a super complex model and check the edf of the splines if linear or smth..

# Load libraries and functions
library(mboost)
library(survival)
library(ggplot2)
source("consulting05-2025-mv/code/models/function.R")

# Variables
refit_model <- FALSE
baseline_filename <- "consulting05-2025-mv/code/models/dumps/baseline_model.Rds"
model_mgcv_filename <- "consulting05-2025-mv/code/models/dumps/model_mgcv.Rds"
model_mboost_filename = "consulting05-2025-mv/code/models/dumps/model_mboost.Rds"
cvm_mboost_filename = "consulting05-2025-mv/code/models/dumps/cvm_mboost.Rds"

# Script to fit a piecewise exponential model (PEM) using the pammtools package
patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds") |>
  dplyr::mutate(
    n_days_low_calorie_intake_d1_4 = as.factor(n_days_low_calorie_intake_d1_4),
    n_days_propofol_d1_4 = as.factor(n_days_propofol_d1_4),
    n_days_low_protein_intake_d1_4 = as.factor(n_days_low_protein_intake_d1_4),
    n_days_oral_nutrition_d1_4 = as.factor(n_days_oral_nutrition_d1_4)
  )
patient_transitions <- create_model_df(patient_long)
ped <- create_ped_data(patient_transitions) |> 
  dplyr::mutate(
    trans_1_4 = as.numeric(transition == "1->4"),
    trans_1_5 = as.numeric(transition == "1->5"),
    trans_2_1 = as.numeric(transition == "2->1"),
    trans_2_5 = as.numeric(transition == "2->5")
  )

if (refit_model) {
  # Fit model using mboost
  # Specifically use intercept in model (Like mboost paper p.20) --> !!!!! Remove intercept from all baselearner!
  ped_mean_centered = ped |> 
    dplyr::mutate(
      tend = tend - mean(tend),
      apache_score = apache_score - mean(apache_score),
      age = age - mean(age), 
      bmi = bmi - mean(bmi),
      completed_mv_duration = completed_mv_duration - mean(completed_mv_duration)
    )
  ped_mean_centered$intercept = rep(1, nrow(ped))
  ped_mean_centered$icu_id = droplevels(ped_mean_centered$icu_id)
  min_df = length(unique(ped$transition))
  model_mboost = mboost::gamboost(
    formula = as.factor(ped_status) ~ bols(intercept, intercept = FALSE) + 
      # Transition specific 
      bols(transition, intercept = FALSE) + 
      bols(tend, by = transition, intercept = FALSE) + 
      bbs(tend, by = transition, center = TRUE, df = 1) + 

      # ------- Numericals: For all, imply an unpenalized linear effect
        # Penalize the smooth term and decompose potential tensor (here: spatial effects)
      # --- completed MV duration main effect (per transition)
      # bols(completed_mv_duration, intercept = FALSE) + # Unpenalized, linear effect; Same for all transitions (PH)
      # bols(tend, by = completed_mv_duration, intercept = FALSE) + # beta * c * t --> Join linear effect (PH) linear deviation from PH assumption via own linear terms per transition
      # NOTE: This interaction-like call works, but I am not certain that this is what I want...
      # (bspatial(tend, completed_mv_duration, center = TRUE, df = 1) %X% bols(transition, intercept = FALSE)) + # Smooth time-varying effect by transition. Penalize deviations from join linear fit
      bspatial(tend, completed_mv_duration, by = trans_1_4, df = 5, knots = list(tend = 8, completed_mv_duration = 8)) + 
      bspatial(tend, completed_mv_duration, by = trans_1_5, df = 5, knots = list(tend = 8, completed_mv_duration = 8)) + 
      bspatial(tend, completed_mv_duration, by = trans_2_1, df = 5, knots = list(tend = 8, completed_mv_duration = 8)) + 
      bspatial(tend, completed_mv_duration, by = trans_2_5, df = 5, knots = list(tend = 8, completed_mv_duration = 8)) + 

      # --- Time-varying effects for baseline covariates:
      # main effects of confounders: 
      # For apache score, allow time varying, non-linear effect. For remaining confounders, allow only non-linear
      bols(apache_score, intercept = FALSE) + 
      bbs(apache_score, by = transition, knots = 10, center = TRUE, df = 1) + # penalize deviation from linear effect
      # bspatial(tend, apache_score, by = transition, df = 50, knots = list(tend = 20, apache_score = 20)) + # Smooth time-varying effect by transition. Penalize deviations from join linear fit

      bols(age, intercept = FALSE) + 
      bbs(age, by = transition, knots = 10, center = TRUE, df = 1) + # penalize deviation from linear effect

      bols(bmi, intercept = FALSE) + 
      bbs(bmi, by = transition, knots = 10, center = TRUE, df = 1) + # penalize deviation from linear effect

      # --- Early nutrition summary (numeric, parametric to start)
      bols(n_days_oral_nutrition_d1_4, intercept = FALSE)      +  
      bols(n_days_low_protein_intake_d1_4, intercept = FALSE)  +  
      bols(n_days_low_calorie_intake_d1_4, intercept = FALSE)  +  
      bols(n_days_propofol_d1_4, intercept = FALSE)            +  

      # --- Categorical covariates
      bols(year, intercept = FALSE)                  +  
      bols(year:transition, intercept = FALSE)       +
      bols(primary_diagnosis, intercept = FALSE)     +  
      bols(primary_diagnosis:transition, intercept = FALSE)       +
      bols(admission_type, intercept = FALSE)        +  
      bols(admission_type:transition, intercept = FALSE)       +
      bols(sex, intercept = FALSE)                   +
      bols(sex:transition, intercept = FALSE)       +

      # --- Random ICU effect 
      # brandom(country_id, by = transition) + 
      brandom(icu_id, by = transition),
    data = ped_mean_centered ,
    family = Binomial(link = "logit"), 
    control = boost_control(
      mstop = 100000,
      nu = 0.1, 
      trace = FALSE
    )
  )
  
  saveRDS(model_mboost, file = model_mboost_filename)
}

model_mboost = readRDS(file = model_mboost_filename)
cvm = cvrisk(model_mboost, grid = seq(2000, 100000, by = 2000), folds = cv(model.weights(model_mboost), type = "kfold", B = 5))
saveRDS(cvm, file = cvm_mboost_filename)
best_m = mstop(cvm)
print(mstop(cvm))
summary(model_mboost[best_m])
