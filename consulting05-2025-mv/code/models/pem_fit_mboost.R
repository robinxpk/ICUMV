# nohup R CMD BATCH ./consulting05-2025-mv/code/models/pem_fit_mboost.R &
# PID: 4107776
# NOTE: The complexity of the Model selection algortihm may be too much...
# Solution could be to fit a super complex model and check the edf of the splines if linear or smth..

# Load libraries and functions
library(mboost)
library(survival)
library(ggplot2)
source("consulting05-2025-mv/code/models/function.R")

# Variables
refit_baseline <- TRUE
refit_model <- TRUE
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

# Trying to figuring out what strata are necessary
# The following functions creates the Schoenfeld residuals to check the PH assumption for each variable
# Check the plots in the results folder for Analysis
# select_strata(
#     ped = ped,
#     save_mdl = TRUE,
#     mdl_path = "consulting05-2025-mv/results/",
#     mdl_name = "DEFAULT",
#     save_plots = TRUE,
#     plt_path = "consulting05-2025-mv/results/"
# )
# Take aways so far:
# 1)
# Assuming PH for every variable is totally implausible and looks awful. But assuming PH for all variables kind of shows that mainly transitions from mv:no seem to violate the PH assumption
# Thus, maybe I can stratify only for transitions from mv:no
# 2) Based on pretty much all residuals, completed_mv_duration has a time varying effect. Thus, should include a spline for that variable over time

# if (refit_baseline) {
#   baseline <- mgcv::bam(
#     formula = ped_status ~ transition +
#       s(tend, by = transition, bs = "cr") +
#       # Time varying variables
#       completed_mv_duration +
#       # Time constant variables
#       ## -- Summary of first 4 days info (all numerical - discrete)
#       n_days_oral_nutrition_d1_4 + n_days_low_protein_intake_d1_4 + n_days_low_calorie_intake_d1_4 + n_days_propofol_d1_4 +
#       ## -- Variables at admission
#       apache_score + age + bmi + # Numerical
#       year + primary_diagnosis + admission_type + sex + # Factor / Categorical
#       # Random ICU Effect (frailty)
#       s(icu_id, bs = "re"),
#       # s(country_id, bs = "re"),
#     discrete = TRUE,
#     select = TRUE,
#     # gamma = log(nrow(ped)) / 2, 
#     family = binomial(),
#     data = ped,
#     method = "fREML"
#   )

#   saveRDS(baseline, file = baseline_filename)
# }

# if (refit_model) {
#   ### Aparently, mgcv allows shrinkage towards 0 using bs = "ts" and with shrinkage = TRUE keyword (equates to double shrinkage)
#   # See: https://cran.r-project.org/web/packages/mgcv/mgcv.pdf
#   # > "ts" penalizes 0 space (p. 290)
#   # > select can shrink to 0 (p. 59)
#   ### For categorical interactions, cannot use this spline = "ts" approach. 
#   # Instead, use Ridge-like penalty using paraPen
#   # > Ridge like pen (p. 85)
#   # SEE Exmaple at: https://stat.ethz.ch/R-manual/R-devel/RHOME/library/mgcv/html/gam.models.html
#   # (Also: https://stats.stackexchange.com/questions/340387/gam-selection-when-both-smooth-and-parametric-terms-are-present)
#   # NOTE: "The paraPen argument should be a list with elements having names corresponding to the terms being penalized" --> use model.matrix! 

#   # Fit model:
#   model_mgcv <- mgcv::bam(
#     ped_status ~ 
#       #   transition    transition_label
#       # 1       1->4 hospital->discharge
#       # 2       1->5     hospital->death
#       # 3       2->1     mv:no->hospital
#       # 4       2->5        mv:no->death
#       # 5       3->2       mv:yes->mv:no
#       # 6       3->5       mv:yes->death
#       transition +          # parametric main effect
#       # --- Time main effect (per transition)
#       s(tend, by = transition, bs = "ts", k = 20) +

#       # --- completed MV duration main effect (per transition)
#       # History - completed_mv_duration:
#       # 1) pem_fit_3rd: Allowed smooth effect of completed_mv_duration by transition. EDF suggest linear fit, so we include linearly
#       # s(completed_mv_duration, by = trans_1_4, bs = "ts", k = 20) +
#       # s(completed_mv_duration, by = trans_1_5, bs = "ts", k = 20) +
#       # s(completed_mv_duration, by = trans_2_1, bs = "ts", k = 20) +
#       # s(completed_mv_duration, by = trans_2_5, bs = "ts", k = 20) +
#       # 2) Fit transition specific linear effect 
#       # ! Do not include completed_mv_duration as overall linear effect to make sure mv:yes->... transitions are excluded
#       I(completed_mv_duration * trans_1_4) + 
#       I(completed_mv_duration * trans_1_5) + 
#       I(completed_mv_duration * trans_2_1) + 
#       I(completed_mv_duration * trans_2_5) + 

#       # --- Pure interaction: time × completed MV duration (per transition)
#       # History - tensor tend x completed_mv_duration: 
#       # 1) pem_fit_3rd: [Same model as history - completed_mv_duration 1)]
#         # For ti(tend,completed_mv_duration):trans_2_1, EDFs are 9.007e+00 
#       # ti(tend, completed_mv_duration, by = trans_1_4, bs = c("ts","ts"), k = c(10,10)) +
#       # ti(tend, completed_mv_duration, by = trans_1_5, bs = c("ts","ts"), k = c(10,10)) +
#       # ti(tend, completed_mv_duration, by = trans_2_1, bs = c("ts","ts"), k = c(10,10)) +
#       # ti(tend, completed_mv_duration, by = trans_2_5, bs = c("ts","ts"), k = c(10,10)) +
#       # Approach: Allow for more flexibility
#       # ti(tend, completed_mv_duration, by = trans_1_4, bs = c("ts","ts"), k = c(20,20)) +
#       # Same as for linear term: Include once without stratification for reference cateogry
#       ti(tend, completed_mv_duration, by = trans_1_4, bs = c("ts","ts"), k = c(20,20)) +
#       ti(tend, completed_mv_duration, by = trans_1_5, bs = c("ts","ts"), k = c(20,20)) +
#       ti(tend, completed_mv_duration, by = trans_2_1, bs = c("ts","ts"), k = c(20,20)) +
#       ti(tend, completed_mv_duration, by = trans_2_5, bs = c("ts","ts"), k = c(20,20)) +

#       # --- Time-varying effects for baseline covariates:
#       # main effects of confounders: 

#       s(apache_score, by = transition, bs = "ts", k = 20) +
#       ti(tend, apache_score, by = transition, bs = c("ts","ts"), k = c(10,10)) +
#       s(age,          by = transition, bs = "ts", k = 20) +
#       s(bmi,          by = transition, bs = "ts", k = 20) +

#       # --- Early nutrition summary (numeric, parametric to start)
#       n_days_oral_nutrition_d1_4      +  
#       n_days_low_protein_intake_d1_4  +  
#       n_days_low_calorie_intake_d1_4  +  
#       n_days_propofol_d1_4            +  

#       # --- Categorical covariates
#       year                  +  
#       primary_diagnosis     +  
#       admission_type        +  
#       sex                   +  

#       # --- Random ICU effect 
#       # Country random effect: transition:(country > icu_id)
#       # NOTE: Because icu ids are unique per icu already, adding hierarchy in mgcv is simply adding 
#       s(country_id, bs = "re", by = transition) + 
#       # Random ICU Effect (frailty)
#       s(icu_id, bs = "re", by = transition),
#     ,
#     family   = binomial(),          
#     discrete = TRUE,
#     select   = TRUE,               # double-penalty enables near-dropping of smooths
#     method   = "fREML",
#     data     = ped 
#   )

#   saveRDS(model_mgcv, file = model_mgcv_filename)
# }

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
      bspatial(tend, completed_mv_duration, by = trans_1_4, df = 50, knots = list(tend = 20, completed_mv_duration = 20)) + 
      bspatial(tend, completed_mv_duration, by = trans_1_5, df = 50, knots = list(tend = 20, completed_mv_duration = 20)) + 
      bspatial(tend, completed_mv_duration, by = trans_2_1, df = 50, knots = list(tend = 20, completed_mv_duration = 20)) + 
      bspatial(tend, completed_mv_duration, by = trans_2_5, df = 50, knots = list(tend = 20, completed_mv_duration = 20)) + 

      # --- Time-varying effects for baseline covariates:
      # main effects of confounders: 
      # For apache score, allow time varying, non-linear effect. For remaining confounders, allow only non-linear
      # bols(apache_score, intercept = FALSE) + 
      # bols(tend, by = apache_score, intercept = FALSE) + # beta * a * t --> Join linear effect
      bspatial(tend, apache_score, by = transition, df = 50, knots = list(tend = 20, apache_score = 20)) + # Smooth time-varying effect by transition. Penalize deviations from join linear fit

      bols(age, intercept = FALSE) + 
      bbs(age, by = transition, knots = 20, center = TRUE, df = 1) + # penalize deviation from linear effect

      bols(bmi, intercept = FALSE) + 
      bbs(bmi, by = transition, knots = 20, center = TRUE, df = 1) + # penalize deviation from linear effect

      # --- Early nutrition summary (numeric, parametric to start)
      bols(n_days_oral_nutrition_d1_4, intercept = FALSE)      +  
      bols(n_days_low_protein_intake_d1_4, intercept = FALSE)  +  
      bols(n_days_low_calorie_intake_d1_4, intercept = FALSE)  +  
      bols(n_days_propofol_d1_4, intercept = FALSE)            +  

      # --- Categorical covariates
      bols(year, intercept = FALSE)                  +  
      bols(primary_diagnosis, intercept = FALSE)     +  
      bols(admission_type, intercept = FALSE)        +  
      bols(sex, intercept = FALSE)                   +

      # --- Random ICU effect 
      brandom(country_id, by = transition) + 
      brandom(icu_id, by = transition),
    data = ped_mean_centered ,
    family = Binomial(link = "logit"), 
    control = boost_control(
      mstop = 10000,
      nu = 0.1, 
      trace = FALSE
    )
  )
  
  saveRDS(model_mboost, file = model_mboost_filename)
}

# baseline <- readRDS(file = baseline_filename)
# summary(baseline)

# model_mgcv <- readRDS(file = model_mgcv_filename)
# summary(model_mgcv)

model_mboost = readRDS(file = model_mboost_filename)
cvm = cvrisk(model_mboost)
saveRDS(cvm, file = cvm_mboost_filename)
best_m = mstop(cvm)
print(mstop(cvm))
summary(model_mboost[best_m])
