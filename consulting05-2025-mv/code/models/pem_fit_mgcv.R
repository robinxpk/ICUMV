# nohup R CMD BATCH ./consulting05-2025-mv/code/models/pem_fit_mgcv.R &
# PID: 3292670
lubridate::now()
# NOTE: The complexity of the Model selection algortihm may be too much...
# Solution could be to fit a super complex model and check the edf of the splines if linear or smth..
Sys.setenv(OMP_NUM_THREADS = "10", MKL_NUM_THREADS = "10")

# If linked to BLAS with threads:
library(RhpcBLASctl)
blas_set_num_threads(10)
omp_set_num_threads(10)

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
#       s(icu_id, bs = "re", by = transition),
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

if (refit_model) {
  model_mgcv = fit_mgcv(ped = ped)
  saveRDS(model_mgcv, file = model_mgcv_filename)
}

model_mgcv <- readRDS(file = model_mgcv_filename)
summary(model_mgcv)


# # mgcv::concurvity(model_mgcv, full = TRUE)
# # mgcv model blueprint
# mgcv_bp = fit_mgcv(ped = ped, fit_model = FALSE)

# X_df <- as.data.frame(mgcv_bp$X)  # convert to data frame
# names(X_df) <- paste0("x", seq_len(ncol(X_df)))  # clean names

# gee_dat <- cbind(ped[, c("ped_status", "icu_id")], X_df)

# # Step 2: fit GEE on that basis
# gee_fit <- geeglm(
#   ped_status ~ . - icu_id,   # all columns of X_df as covariates
#   family = binomial,
#   id     = icu_id,
#   corstr = "exchangeable",   # or "ar1", etc.
#   data   = gee_dat
# )