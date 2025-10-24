# Load libraries and functions
library(survival)
library(ggplot2)
source("consulting05-2025-mv/code/models/function.R")

# Variables
refit_baseline = TRUE
baseline_filename = "consulting05-2025-mv/code/models/dumps/baseline_model.Rds"
refit_model = TRUE 
model_filename = "consulting05-2025-mv/code/models/dumps/discrete_time_model.Rds"

# Script to fit a piecewise exponential model (PEM) using the pammtools package
patient_long = readRDS("consulting05-2025-mv/data/patient_long.Rds") 
ped = create_ped_data(patient_long)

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
    baseline = mgcv::bam(
        formula = ped_status ~  transition + 
                                s(tend, by = transition, bs = "cr") + 
                                # Time varying variables
                                completed_mv_duration + 
                                # Time constant variables
                                ## -- Summary of first 4 days info (all numerical - discrete)
                                n_days_oral_nutrition_d1_4 + n_days_low_protein_intake_d1_4 + n_days_low_calorie_intake_d1_4 + n_days_propofol_d1_4 +   
                                ## -- Variables at admission
                                apache_score + age + bmi +                          # Numerical
                                year + primary_diagnosis + admission_type + sex +   # Factor / Categorical
                                # Random ICU Effect (frailty)
                                s(icu_id, bs = "re"),  
        discrete = TRUE, # ADDED: Not in fitted model
        family = binomial(),
        # Gompertz: 
        # family = binomial(link = "cloglog"),
        data = ped,
        method = "fREML" 
    )

    saveRDS(baseline, file = baseline_filename)
}
baseline = readRDS(file = baseline_filename)
summary(baseline)

# Visualization of hazard / trans_probs
# Generate new data for plotting / prediction
mdl = baseline
ci_alpha = 0.025

ref_primary_diagnosis = ped$primary_diagnosis[[1]]
ref_admission_type = ped$admission_type[[1]]
ref_sex = "male"
ref_year = "2011"

ndf = pammtools::make_newdata(
    ped, 
    transition = unique(ped$transition),
    tend = unique(ped$tend), 
    completed_mv_duration = mean(completed_mv_duration), 
    n_days_oral_nutrition_d1_4 = quantile(ped$n_days_oral_nutrition_d1_4, prob = 0.5, na.rm = T),
    n_days_low_protein_intake_d1_4 = quantile(ped$n_days_low_protein_intake_d1_4, prob = 0.5, na.rm = T),
    n_days_low_calorie_intake_d1_4 = quantile(ped$n_days_low_calorie_intake_d1_4, prob = 0.5, na.rm = T), 
    n_days_propofol_d1_4 = quantile(ped$n_days_propofol_d1_4, prob = 0.5, na.rm = T),
    apache_score = mean(apache_score, na.rm = T),
    age = mean(ped$age),
    bmi = mean(ped$bmi),
    # Categoricals
    # year = unique(ped$year),
    year = ref_year,
    # primary_diagnosis = unique(ped$primary_diagnosis),
    primary_diagnosis = ref_primary_diagnosis,
    # admission_type = unique(ped$admission_type),
    admission_type = ref_admission_type, 
    # sex = unique(ped$sex) 
    sex = ref_sex
  ) |> 
  # Group ndf by all categorical data
  dplyr::group_by(transition, year, primary_diagnosis, admission_type, sex) |> 
  # Add values of interest
  pammtools::add_hazard(mdl, ci = TRUE) |> 
  pammtools::add_cumu_hazard(mdl, ci = TRUE) |> 
  pammtools::add_trans_prob(mdl, ci = TRUE) |> 
  # NOTE: using add_hazard BEFORE add_cumu_hazard and add_trans_prob just breaks calculation. What??
  # pammtools::add_hazard(mdl, ci = TRUE) |> 
  dplyr::ungroup()


### Plots
# Hazard
ndf |> 
    ggplot(aes(x = tend)) + 
    geom_line(aes(y = hazard)) + 
    geom_ribbon(aes(ymax = ci_upper, ymin = ci_lower), xmin = 0, xmax = 61, alpha = 0.1, fill = "blue") +
    facet_wrap(~transition, ncol = 3) 
  
# Cumu Hazard
ndf |> 
  ggplot(aes(x = tend)) + 
  geom_line(aes(y = cumu_hazard)) + 
  geom_ribbon(aes(ymax = cumu_upper, ymin = cumu_lower), xmin = 0, xmax = 61, alpha = 0.1, fill = "blue") +
  facet_wrap(~transition, ncol = 3) 

# Transition Probabilities
ndf |> 
    ggplot(aes(x = tend)) + 
    geom_ribbon(aes(ymax = trans_upper, ymin = trans_upper), xmin = 0, xmax = 61, alpha = 0.1, fill = "blue") +
    geom_line(aes(y = trans_prob, color = year)) +
    facet_wrap(~transition, ncol = 3) 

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

# TODO: compare model results like S06 towards the end? 