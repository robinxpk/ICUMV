# nohup R CMD BATCH ./consulting05-2025-mv/code/models/pem_diagnostics.R &
# PID: 1909570
# NOTE: The complexity of the Model selection algortihm may be too much...
# Solution could be to fit a super complex model and check the edf of the splines if linear or smth..

# Load libraries and functions
library(mboost)
library(survival)
library(ggplot2)
setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")

# Variables
plot_dir = "consulting05-2025-mv/images/diagnostics/"
baseline_filename <- "consulting05-2025-mv/code/models/dumps/baseline_model.Rds"
baseline_sim_filename <- "consulting05-2025-mv/code/models/dumps/baseline_sim_model.Rds"
model_mgcv_filename <- "consulting05-2025-mv/code/models/dumps/model_mgcv.Rds"
model_mgcv_sim_filename <- "consulting05-2025-mv/code/models/dumps/model_sim_mgcv.Rds"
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
sim = readRDS("sim_data.Rds")
ped_sim = create_ped_from_sim(sim)

baseline = readRDS(baseline_filename)
baseline_sim = readRDS(baseline_sim_filename)
model_mgcv = readRDS(model_mgcv_filename)
model_mgcv_sim = readRDS(model_mgcv_sim_filename)



# Residuals: 
# Idea: Check residuals for each transition
# I need ANY residuals to plot against the whole model fit to potentially identify underlying missing structure
# I mean, thats why I did the sim. 
# So I consider the right kind of wrong using GAM residuals? 
# TODO: Compare gam deviance vs empirical deviance
get_gam_resid = function(model, ped_data, plot_title = "GAM Deviance vs time"){
  ped_data$deviance = residuals(model, type = "deviance")

  p = ggplot(ped_data, aes(x = tend, y = deviance)) + 
    geom_point() + 
    facet_wrap(~transition) 
    # theme(title = "test")

  ggsave(plot = p, filename = paste0(plot_dir, "gam_deviance.png"))
}
#! Model has to be fitted on the same data that is provided to reliably calculate the residuals
get_gam_resid(model = model_mgcv_sim, ped_data = ped_sim, plot_title = "mgcv_ped")

# Modelfit: Cox-Snell [overall-fit]: Comparison of empirical KM and theoretical Survival [Check that sim model fits perfectly as it should...]
calc_cox_snell_resid = function(model, ped_data){
  ped_cs = ped_data |>
    dplyr::arrange(transition, id, tend) 
  
  ped_cs$h_hat = predict(model, newdata = ped_cs, type = "response")  
  
  ped_cs = ped_cs |>
    dplyr::group_by(transition, id) |>
    dplyr::mutate(
      S_hat = cumprod(1 - h_hat),      # discrete survival up to each row
      Lambda_hat = -log(S_hat)
    ) |>
    dplyr::ungroup()

  cs_subject = ped_cs |>
    dplyr::group_by(transition, id) |>
    dplyr::slice_tail(n = 1) |>
    dplyr::ungroup() |>
    dplyr::transmute(
        transition,
        id,
        R      = Lambda_hat,           # Cox–Snell residual
        event  = as.integer(ped_status == 1)  # 1 = transition occurred, 0 = censored
    ) |> 
    dplyr::arrange(transition, id)

    # cumulative hazard vs residual -> should be 45° line if model is ok
  fit_cs = survival::survfit(survival::Surv(R, event) ~ transition, data = cs_subject)
  R_range = range(cs_subject$R, na.rm = TRUE)
  R_grid  = seq(R_range[1], R_range[2], length.out = 200)
  sf <- summary(fit_cs, times = R_grid, extend = TRUE)

  plot_df = data.frame(
    R         = sf$time,
    surv      = sf$surv,
    lower_ci  = sf$lower,
    upper_ci  = sf$upper,
    transition = factor(sub("^transition=", "", sf$strata))
  )

  p = plot_df |> 
    dplyr::mutate(S_theory = 1 - pexp(R, rate = 1)) |> 
    ggplot(aes(x = R)) + 
    geom_ribbon(aes(ymin = lower_ci, ymax = upper_ci), fill = "blue", alpha = .2) + 
    geom_line(aes(y = surv)) + 
    geom_line(aes(y = S_theory), color = "red") + 
    facet_wrap(~transition)

  p |> ggsave(filename = paste0(plot_dir, "cox_snell.png"))
}
calc_cox_snell_resid(model = model_mgcv_sim, ped_data = ped_sim)

# Martingale residuals [For completed_mv_duration: Comparison to sim?]
# Plot against covariates. Reason: Only 1 residual per subject..
plot_martingale_resid(ped_data = ped_sim, model = model_mgcv_sim, variable = "completed_mv_duration")
