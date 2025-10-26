# Load libraries and functions
library(survival)
library(ggplot2)

setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")

# Variables
refit_baseline = TRUE
baseline_filename = "consulting05-2025-mv/code/models/dumps/baseline_model_simon.Rds"
refit_model = TRUE 
model_filename = "consulting05-2025-mv/code/models/dumps/discrete_time_model_simon.Rds"

# Script to fit a piecewise exponential model (PEM) using the pammtools package
patient_long = readRDS("consulting05-2025-mv/data/patient_long.Rds") 
patient_transitions = create_model_df(
    patient_long,
    rename_mapping = list(
            "study_id" = "id", 
            "state" = "from",
            "next_state" = "to"
        )
    ) 
### Confounder Model: 
# -	n_days_oral_nutrition_d1_4: number of days with oral or parenteral nutrition between days 0-4 post admission
# -	n_days_low_protein_intake_d1_4: number of days with protein intake < 0.8 g/kg day 
# -	n_days_low_calorie_intake_d1_4: numer of days with a calorie intake > 70% of target between days 0-4 post admission
# -	n_days_propofol_d1_4: number of days with propofol therapy between days 0-4 post admission
# -	year: year of therapy
# -	apache_score: Apache II score at admission
# -	primary_diagnosis: admission diagnosis
# -	admission_type: admission category (surgical elective/emergency, medical)
# -	age: age
# -	sex: sex
# -	bmi: BMI 
# -	icu_id: a random ICU effect 
#ped_formula = n_days_oral_nutrition_d1_4 + n_days_low_protein_intake_d1_4 + n_days_low_calorie_intake_d1_4 + n_days_propofol_d1_4 + 
#              year + apache_score + primary_diagnosis + admission_type + age + sex + bmi + icu_id +  
#              completed_mv_duration + country_id
#ped = create_ped_data(patient_transitions, ped_formula)
ped = readRDS(file = "consulting05-2025-mv/data/temp_ped.Rds")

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
        discrete = TRUE,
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
  # pammtools::add_hazard(mdl, ci = TRUE) |> 
  pammtools::add_cumu_hazard(mdl, ci = TRUE) |> 
  pammtools::add_trans_prob(mdl, ci = TRUE) |> 
  # NOTE: using add_hazard BEFORE add_cumu_hazard and add_trans_prob just breaks calculation. What??
  pammtools::add_hazard(mdl, ci = TRUE) |> 
  dplyr::ungroup() |> 
  dplyr::mutate(transition_label = attr(ped, "transition_mapping")[transition])


### Plots
# Hazard
ndf |> 
    ggplot(aes(x = tend)) + 
    geom_line(aes(y = hazard)) + 
    geom_ribbon(aes(ymax = ci_upper, ymin = ci_lower), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
    facet_wrap(~transition_label, ncol = 3) 
  
# Cumu Hazard
ndf |> 
  ggplot(aes(x = tend)) + 
  geom_line(aes(y = cumu_hazard)) + 
  geom_ribbon(aes(ymax = cumu_upper, ymin = cumu_lower), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
  facet_wrap(~transition_label, ncol = 3) 

# Transition Probabilities
# WHAT is going on??? 
ndf |> dplyr::filter(trans_upper < trans_prob)  |> dplyr::summarise(.by = c(trans_lower, trans_prob, trans_upper))
## ---
ndf |> 
  ggplot(aes(x = tend)) + 
  geom_ribbon(aes(ymax = trans_upper, ymin = trans_lower), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
  geom_line(aes(y = trans_prob)) +
  facet_wrap(~transition_label, ncol = 3) 
# ### Manual calculation to compare results
# # Use upper and lower ci from cumu_hazard bc they look fine 
# ped |> dplyr::filter(tstart == 0) |> tidyr::separate(transition, into = c("from"), sep = "->.*")  |> dplyr::summarise(.by = from, n = sum(ped_status)) |> dplyr::mutate(p = n / sum(n))
# initial_distribution = c(0.0844803, 0.6236355, 0.2918842, 0, 0)

# test = ndf |> 
#   dplyr::group_by(transition, tend) |> 
#   tidyr::separate(transition, into = c("from","to"), sep = "->", convert = TRUE) |> 
#   dplyr::select(from, to, cumu_lower, cumu_hazard, cumu_upper)

# m = max(test$from, test$to)
# times = sort(unique(test$tend))
# M = array(
#   0, dim = c(m, m, length(times)), 
#   dimnames = list(from = seq_len(m), to = seq_len(m), tend = times)
# )
# for (t in seq_along(times)){
#   sl = test |> dplyr::filter(tend == times[t])
#   M[cbind(sl$from, sl$to, t)] = sl$cumu_hazard
#   diag(M[,, t]) = 1 - rowSums(M[,,t])
# }

# new = data.frame() 
# current = initial_distribution
# for (t in seq_along(times)){
#   new = rbind(
#     new, c(t, current)
#   )
#   current = current %*% M[,,1]
# }
# names(new) = c("t", 1:5)

# new |> 
#   ggplot(aes(x = t, y = `5`)) + 
#   geom_line()
# # Display of model results? 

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



# Diagnostics


ped |> 
  dplyr::mutate(transition_label = attr(ped, "transition_mapping")[transition]) |> 
  dplyr::summarise(.by = c(transition_label, transition), n = dplyr::n(), events = sum(ped_status)) 
