# Load libraries and functions
library(survival)
library(ggplot2)
source("consulting05-2025-mv/code/models/function.R")

# Variables
refit_baseline = FALSE
baseline_filename = "consulting05-2025-mv/code/models/dumps/baseline_model.Rds"
refit_model = TRUE 
model_filename = "consulting05-2025-mv/code/models/dumps/discrete_time_model.Rds"

# Script to fit a piecewise exponential model (PEM) using the pammtools package
patient_long = readRDS("consulting05-2025-mv/data/patient_long.Rds") 
patient_transitions = create_model_df(patient_long) 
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
ped = create_ped_data(patient_transitions)

# Generate new data for plotting / prediction
quantiles = c(0.05, 0.25, 0.5, 0.75, 0.95)
n_days_d1_4 = 1:3

ref_year = "2011"
ref_primary_diagnosis = unique(ped$primary_diagnosis)[[1]]

ndf = pammtools::make_newdata(
    ped, 
    transition = unique(ped$transition),
    tend = unique(ped$tend), 
    completed_mv_duration = quantile(ped$completed_mv_duration, prob = quantiles), 
    n_days_oral_nutrition_d1_4 = n_days_d1_4,
    n_days_low_protein_intake_d1_4 = n_days_d1_4,
    n_days_low_calorie_intake_d1_4 = n_days_d1_4, 
    n_days_propofol_d1_4 = n_days_d1_4,
    apache_score = mean(ped$apache_score),
    age = mean(ped$age),
    bmi = mean(ped$bmi),
    # Categoricals
    year = ref_year, 
    # year = unique(ped$year),
    # primary_diagnosis = unique(ped$primary_diagnosis),
    primary_diagnosis = ref_primary_diagnosis,
    admission_type = unique(ped$admission_type), 
    sex = unique(ped$sex)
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

if (refit_model) {
    model = mgcv::bam(
        formula = ped_status ~  transition + 
                                s(tend, by = transition, bs = "cr") + 
                                # Time varying variables
                                completed_mv_duration + 
                                # s(completed_mv_duration, by = transition) + 
                                # te(tend, completed_mv_duration, by = transition) + 
                                # Time constant variables
                                ## -- Summary of first 4 days info (all numerical - discrete)
                                n_days_oral_nutrition_d1_4 + n_days_low_protein_intake_d1_4 + n_days_low_calorie_intake_d1_4 + n_days_propofol_d1_4 +   
                                ## -- Variables at admission
                                apache_score + age + bmi +                          # Numerical
                                # s(apache_score, by = transition) + s(age, by = transition) + s(bmi, by = transition) +                          # Numerical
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

    saveRDS(model, file = model_filename)
}
model = readRDS(file = model_filename)
summary(model)

# TODO: Put this into a function
### Plots
mdl = model 
pammtools::gg_smooth(
  ped, mdl, 
  terms = c(
    "completed_mv_duration", 
    "age", "bmi", "apache_score"
  )
)

ci_alpha = 0.025

plot_df = ndf |> 
    # reduce ndf complexity for display and reduce calculation burden 
    # dplyr::filter(
      # completed_mv_duration,
      # n_days_oral_nutrition_d1_4 == 0,
      # n_days_low_protein_intake_d1_4 == 0,
      # n_days_low_calorie_intake_d1_4  == 0,
      # n_days_propofol_d1_4  == 0,
      # apache_score 
      # age 
      # bmi 
      # year == "2011",
      # admission_type 
      # primary_diagnosis == "sepsis", 
      # sex == "male"
    # ) |> 
  # !! Group ndf by all categorical data BEFORE calculating values of interest
  dplyr::group_by(transition, year, primary_diagnosis, admission_type, sex) |> 
  # Add values of interest
  # TODO: What level of confidence are these ci?
  pammtools::add_cumu_hazard(mdl, ci = TRUE) |> 
  # Adding transition probabilities causes some problems. Also, the ci are odd anyway...
  # pammtools::add_trans_prob(mdl, ci = TRUE) |> 
  # NOTE: using add_hazard BEFORE add_cumu_hazard and add_trans_prob just breaks calculation. What??
  pammtools::add_hazard(mdl, ci = TRUE) |> 
  dplyr::ungroup() |> 
  dplyr::select(-transition_label) |> # These are not the ones we are looking for 
  dplyr::left_join(
    patient_transitions |> dplyr::select(transition, transition_label) |> unique(),
    by = "transition"
  )

label_info = ped |> 
  dplyr::summarise(
    .by = c(transition_label, transition), 
    n = dplyr::n(), 
    events = sum(ped_status), 
    ratio = events / n, 
    edf_ratio = NA
  )  |> 
  # Arrange by transition laben bc then order is as facet_grid applies it
  dplyr::arrange(transition_label)

# https://ggplot2.tidyverse.org/reference/labellers.html
global_labeller = labeller(
  transition_label = ~ paste0(.x, "[", round(label_info$ratio, 3),"]")
)

# Hazard
plot_df |> 
    ggplot(aes(x = tend, color = as.factor(completed_mv_duration))) + 
    geom_line(aes(y = hazard)) + 
    geom_ribbon(aes(ymax = ci_upper, ymin = ci_lower), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
    # facet_grid(sex~transition_label, labeller = labeller(transition_label= ~paste0(.x, " [", round(n_events$ratio, 2) ,"]")))
    facet_grid(admission_type~transition_label, labeller = global_labeller)
  
# Cumu Hazard
plot_df |> 
  ggplot(aes(x = tend)) + 
  geom_line(aes(y = cumu_hazard)) + 
  geom_ribbon(aes(ymax = cumu_upper, ymin = cumu_lower), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
  facet_wrap(~transition_label, ncol = 3) 

# Transition Probabilities
# WHAT is going on??? 
plot_df |> dplyr::filter(trans_upper < trans_prob)  |> dplyr::summarise(.by = c(trans_lower, trans_prob, trans_upper))
## ---
plot_df |> 
  ggplot(aes(x = tend)) + 
  geom_ribbon(aes(ymax = trans_upper, ymin = trans_lower), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
  geom_line(aes(y = trans_prob)) +
  facet_wrap(~transition_label, ncol = 3) 

# (S06)
# pammtools::gg_re(mdl)
# Takes quite some time:
# GGally::ggpairs(patient |> dplyr::select(age, bmi, apache_score))

# TODO: Write Code to fit an array of different models over night. This takes ages... wtf
    # And create ndf / plot df right away cause that takes ages as well and is pretty damn large, too
    # Also, save some model diagnostics (schoenfeld?) or IC value somewhere
      # --> Need to evaluate schoenfeld based on fitted model, too...


# Run model selection
base_model = mgcv::bam(
    formula = ped_status ~  transition + 
                            s(tend, by = transition, bs = "cr"),
                            # # Time varying variables
                            # completed_mv_duration + 
                            # # Time constant variables
                            # ## -- Summary of first 4 days info (all numerical - discrete)
                            # n_days_oral_nutrition_d1_4 + n_days_low_protein_intake_d1_4 + n_days_low_calorie_intake_d1_4 + n_days_propofol_d1_4 +   
                            # ## -- Variables at admission
                            # apache_score + age + bmi +                          # Numerical
                            # year + primary_diagnosis + admission_type + sex +   # Factor / Categorical
                            # Random ICU Effect (frailty)
                            # s(icu_id, bs = "re"),  
    discrete = TRUE,
    family = binomial(),
    # Gompertz: 
    # family = binomial(link = "cloglog"),
    data = ped,
    method = "fREML" 
)

n_cores = 2


run_parallel_model_selection(
  base_model = base_model, 
  data = ped,
  direction = "both",
  n_cores = 2, 
  addons = c(
    'completed_mv_duration',
    's(completed_mv_duration, bs="cr")'
    # 's(completed_mv_duration, by=transition, bs="cr")',
    # 's(completed_mv_duration, by=tend, bs="cr")',
    # 's(tend, by=completed_mv_duration, bs="cr")',  # is this equivalent for the above?
    # 's(tend, completed_mv_duration, by=transition)',
    # 'te(tend, completed_mv_duration, by=transition)',  # is this equivalent for the above?

    # 'n_days_oral_nutrition_d1_4',
    # 's(n_days_oral_nutrition_d1_4, bs="cr")',
    # 's(n_days_oral_nutrition_d1_4, by=transition, bs="cr")',
    # 's(n_days_oral_nutrition_d1_4, by=tend, bs="cr")',
    # 's(tend, by=n_days_oral_nutrition_d1_4, bs="cr")',  # is this equivalent for the above?
    # 's(tend, n_days_oral_nutrition_d1_4, by=transition)',
    # 'te(tend, n_days_oral_nutrition_d1_4, by=transition)',  # is this equivalent for the above?

    # 'n_days_low_protein_intake_d1_4',
    # 's(n_days_low_protein_intake_d1_4, bs="cr")',
    # 's(n_days_low_protein_intake_d1_4, by=transition, bs="cr")',
    # 's(n_days_low_protein_intake_d1_4, by=tend, bs="cr")',
    # 's(tend, by=n_days_low_protein_intake_d1_4, bs="cr")',  # is this equivalent for the above?
    # 's(tend, n_days_low_protein_intake_d1_4, by=transition)',
    # 'te(tend, n_days_low_protein_intake_d1_4, by=transition)',  # is this equivalent for the above?

    # 'n_days_low_calorie_intake_d1_4',
    # 's(n_days_low_calorie_intake_d1_4, bs="cr")',
    # 's(n_days_low_calorie_intake_d1_4, by=transition, bs="cr")',
    # 's(n_days_low_calorie_intake_d1_4, by=tend, bs="cr")',
    # 's(tend, by=n_days_low_calorie_intake_d1_4, bs="cr")',  # is this equivalent for the above?
    # 's(tend, n_days_low_calorie_intake_d1_4, by=transition)',
    # 'te(tend, n_days_low_calorie_intake_d1_4, by=transition)',  # is this equivalent for the above?

    # 'n_days_propofol_d1_4',
    # 's(n_days_propofol_d1_4, bs="cr")',
    # 's(n_days_propofol_d1_4, by=transition, bs="cr")',
    # 's(n_days_propofol_d1_4, by=tend, bs="cr")',
    # 's(tend, by=n_days_propofol_d1_4, bs="cr")',  # is this equivalent for the above?
    # 's(tend, n_days_propofol_d1_4, by=transition)',
    # 'te(tend, n_days_propofol_d1_4, by=transition)',  # is this equivalent for the above?

    # 'apache_score',
    # 's(apache_score, bs="cr")',
    # 's(apache_score, by=transition, bs="cr")',
    # 's(apache_score, by=tend, bs="cr")',
    # 's(tend, by=apache_score, bs="cr")',  # is this equivalent for the above?
    # 's(tend, apache_score, by=transition)',
    # 'te(tend, apache_score, by=transition)',  # is this equivalent for the above?

    # 'age',
    # 's(age, bs="cr")',
    # 's(age, by=transition, bs="cr")',
    # 's(age, by=tend, bs="cr")',
    # 's(tend, by=age, bs="cr")',  # is this equivalent for the above?
    # 's(tend, age, by=transition)',
    # 'te(tend, age, by=transition)',  # is this equivalent for the above?

    # 'bmi',
    # 's(bmi, bs="cr")',
    # 's(bmi, by=transition, bs="cr")',
    # 's(bmi, by=tend, bs="cr")',
    # 's(tend, by=bmi, bs="cr")',  # is this equivalent for the above?
    # 's(tend, bmi, by=transition)',
    # 'te(tend, bmi, by=transition)',  # is this equivalent for the above?

    # 'year',
    # 'year:transition',
    # 'primary_diagnosis',
    # 'primary_diagnosis:transition',
    # 'admission_type',
    # 'admission_type:transition',
    # 'sex',
    # 'sex:transition'
    )
)
