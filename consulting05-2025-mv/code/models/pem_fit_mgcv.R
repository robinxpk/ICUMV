# nohup R CMD BATCH ./consulting05-2025-mv/code/models/pem_fit_mgcv.R &
# PID: 3133657
# NOTE: The complexity of the Model selection algortihm may be too much...
# Solution could be to fit a super complex model and check the edf of the splines if linear or smth..

# Load libraries and functions
library(mboost)
library(survival)
library(ggplot2)
setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")

# Variables
refit_baseline <- FALSE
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

if (refit_baseline) {
  baseline <- mgcv::bam(
    formula = ped_status ~ transition +
      s(tend, by = transition, bs = "cr") +
      # Time varying variables
      completed_mv_duration +
      # Time constant variables
      ## -- Summary of first 4 days info (all numerical - discrete)
      n_days_oral_nutrition_d1_4 + n_days_low_protein_intake_d1_4 + n_days_low_calorie_intake_d1_4 + n_days_propofol_d1_4 +
      ## -- Variables at admission
      apache_score + age + bmi + # Numerical
      year + primary_diagnosis + admission_type + sex + # Factor / Categorical
      # Random ICU Effect (frailty)
      s(icu_id, bs = "re", by = transition),
      # s(country_id, bs = "re"),
    discrete = TRUE,
    select = TRUE,
    # gamma = log(nrow(ped)) / 2, 
    family = binomial(),
    data = ped,
    method = "fREML"
  )

  saveRDS(baseline, file = baseline_filename)
}

if (refit_model) {
  ### Aparently, mgcv allows shrinkage towards 0 using bs = "ts" and with shrinkage = TRUE keyword (equates to double shrinkage)
  # See: https://cran.r-project.org/web/packages/mgcv/mgcv.pdf
  # > "ts" penalizes 0 space (p. 290) --> This does not seem to work at all... So I go back to cr splines since there I can display EDFs in summary
  # > select can shrink to 0 (p. 59)
  ### For categorical interactions, cannot use this spline = "ts" approach. 
  # Instead, use Ridge-like penalty using paraPen
  # > Ridge like pen (p. 85)
  # SEE Exmaple at: https://stat.ethz.ch/R-manual/R-devel/RHOME/library/mgcv/html/gam.models.html
  # (Also: https://stats.stackexchange.com/questions/340387/gam-selection-when-both-smooth-and-parametric-terms-are-present)
  # NOTE: "The paraPen argument should be a list with elements having names corresponding to the terms being penalized" --> use model.matrix! 

  # Fit model:
  model_mgcv <- mgcv::bam(
    ped_status ~ 
      #  transition     transition_label      events
      #  1->4           hospital->discharge     7945
      #  1->5           hospital->death          924
      #  2->1           mv:no->hospital        10902
      #  2->5              mv:no->death          636
      #  3->2             mv:yes->mv:no        11340
      #  3->5             mv:yes->death         2384
      transition +          # parametric main effect
      # --- Time main effect (per transition)
      ti(tend, by = transition, bs = "ts", k = 10) +

      # --- completed MV duration main effect (per transition)
      # History - completed_mv_duration:
      # 1) pem_fit_3rd: Allowed smooth effect of completed_mv_duration by transition. EDF suggest linear fit, so we include linearly
      ti(completed_mv_duration, by = trans_1_4, bs = "ts", k = 10) +
      ti(completed_mv_duration, by = trans_1_5, bs = "ts", k = 10) +
      ti(completed_mv_duration, by = trans_2_1, bs = "ts", k = 10) +
      ti(completed_mv_duration, by = trans_2_5, bs = "ts", k = 10) +
      # 2) Fit transition specific linear effect 
      # ! Do not include completed_mv_duration as overall linear effect to make sure mv:yes->... transitions are excluded
      # I(completed_mv_duration * trans_1_4) + 
      # I(completed_mv_duration * trans_1_5) +
      # I(completed_mv_duration * trans_2_1) + 
      # I(completed_mv_duration * trans_2_5) + 

      # --- Pure interaction: time × completed MV duration (per transition)
      # History - tensor tend x completed_mv_duration: 
      # 1) pem_fit_3rd: [Same model as history - completed_mv_duration 1)]
        # For ti(tend,completed_mv_duration):trans_2_1, EDFs are 9.007e+00 
      # ti(tend, completed_mv_duration, by = trans_1_4, bs = c("ts","ts"), k = c(10,10)) +
      # ti(tend, completed_mv_duration, by = trans_1_5, bs = c("ts","ts"), k = c(10,10)) +
      # ti(tend, completed_mv_duration, by = trans_2_1, bs = c("ts","ts"), k = c(10,10)) +
      # ti(tend, completed_mv_duration, by = trans_2_5, bs = c("ts","ts"), k = c(10,10)) +
      # Approach: Allow for more flexibility
      # ti(tend, completed_mv_duration, by = trans_1_4, bs = c("ts","ts"), k = c(20,20)) +
      # Same as for linear term: Include once without stratification for reference cateogry
      ti(tend, completed_mv_duration, by = trans_1_4, bs = c("ts","ts"), k = c(10,10)) +
      ti(tend, completed_mv_duration, by = trans_1_5, bs = c("ts","ts"), k = c(10,10)) +
      ti(tend, completed_mv_duration, by = trans_2_1, bs = c("ts","ts"), k = c(10,10)) +
      ti(tend, completed_mv_duration, by = trans_2_5, bs = c("ts","ts"), k = c(10,10)) +

      # --- Time-varying effects for baseline covariates:
      # main effects of confounders: 

      # s(apache_score, by = transition, bs = "ts", k = 10) +
      ti(apache_score, by = transition, bs = "ts", k = 10) + 
      ti(tend, apache_score, by = transition, bs = c("ts","ts"), k = c(10,10)) +
      s(age,          by = transition, bs = "ts", k = 10) +
      s(bmi,          by = transition, bs = "ts", k = 10) +

      # --- Early nutrition summary (numeric, parametric to start)
      n_days_oral_nutrition_d1_4      +  
      n_days_low_protein_intake_d1_4  +  
      n_days_low_calorie_intake_d1_4  +  
      n_days_propofol_d1_4            +  

      # --- Categorical covariates
      year                  +  
      primary_diagnosis     +  
      admission_type        +  
      sex                   +  

      # --- Random ICU effect 
      # Country random effect: transition:(country > icu_id)
      # NOTE: Because icu ids are unique per country already, adding hierarchy in mgcv is simply adding 
      # s(country_id, bs = "re", by = transition) + 
      # Random ICU Effect (frailty)
      s(icu_id, bs = "re", by = transition),
    ,
    family   = binomial(link = "cloglog"),          
    discrete = TRUE,
    select   = TRUE,               # double-penalty enables near-dropping of smooths
    method   = "fREML",
    data     = ped 
  )

  saveRDS(model_mgcv, file = model_mgcv_filename)
}

baseline <- readRDS(file = baseline_filename)
summary(baseline)

model_mgcv <- readRDS(file = model_mgcv_filename)
summary(model_mgcv)


mgcv::concurvity(model_mgcv, full = TRUE)