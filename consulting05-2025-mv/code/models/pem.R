# nohup R CMD BATCH ./consulting05-2025-mv/code/models/pem.R &
# PID: 2397600
# NOTE: The complexity of the Model selection algortihm may be too much...
# Solution could be to fit a super complex model and check the edf of the splines if linear or smth..

# Load libraries and functions
library(survival)
library(ggplot2)
source("consulting05-2025-mv/code/models/function.R")

# Variables
plot_dir = "consulting05-2025-mv/code/models/dumps/"
refit_baseline <- TRUE
baseline_filename <- "consulting05-2025-mv/code/models/dumps/baseline_model.Rds"
refit_model <- TRUE
model_filename <- "consulting05-2025-mv/code/models/dumps/discrete_time_model.Rds"

# Script to fit a piecewise exponential model (PEM) using the pammtools package
patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds") |>
  dplyr::mutate(
    n_days_low_calorie_intake_d1_4 = as.factor(n_days_low_calorie_intake_d1_4),
    n_days_propofol_d1_4 = as.factor(n_days_propofol_d1_4),
    n_days_low_protein_intake_d1_4 = as.factor(n_days_low_protein_intake_d1_4),
    n_days_oral_nutrition_d1_4 = as.factor(n_days_oral_nutrition_d1_4)
  )
patient_transitions <- create_model_df(patient_long)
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
ped <- create_ped_data(patient_transitions)

# Generate new data for plotting / prediction
quantiles <- c(0.05, 0.25, 0.5, 0.75, 0.95)
n_days_d1_4 <- 1:3

ref_year <- "2011"
ref_primary_diagnosis <- unique(ped$primary_diagnosis)[[1]]

ndf <- pammtools::make_newdata(
  ped,
  transition = unique(ped$transition),
  tend = unique(ped$tend),
  completed_mv_duration = quantile(ped$completed_mv_duration, prob = quantiles),
  n_days_oral_nutrition_d1_4 = as.factor(1), # n_days_d1_4,
  n_days_low_protein_intake_d1_4 = as.factor(1), # n_days_d1_4,
  n_days_low_calorie_intake_d1_4 = as.factor(1), # n_days_d1_4,
  n_days_propofol_d1_4 = as.factor(1), # n_days_d1_4,
  apache_score = mean(ped$apache_score),
  age = mean(ped$age),
  bmi = mean(ped$bmi),
  # Categoricals
  year = as.factor(ref_year),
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
      s(icu_id, bs = "re"),
      # s(country_id, bs = "re"),
    discrete = TRUE,
    select = TRUE,
    gamma = log(nrow(ped)) / 2, 
    family = binomial(),
    # Gompertz:
    # family = binomial(link = "cloglog"),
    data = ped,
    method = "fREML"
  )

  saveRDS(baseline, file = baseline_filename)
}
baseline <- readRDS(file = baseline_filename)
summary(baseline)

if (refit_model) {
  ### Aparently, mgcv allows shrinkage towards 0 using bs = "ts" and with shrinkage = TRUE keyword (equates to double shrinkage)
  # See: https://cran.r-project.org/web/packages/mgcv/mgcv.pdf
  # > "ts" penalizes 0 space (p. 290)
  # > select can shrink to 0 (p. 59)
  ### For categorical interactions, cannot use this spline = "ts" approach. 
  # Instead, use Ridge-like penalty using paraPen
  # > Ridge like pen (p. 85)
  # SEE Exmaple at: https://stat.ethz.ch/R-manual/R-devel/RHOME/library/mgcv/html/gam.models.html
  # (Also: https://stats.stackexchange.com/questions/340387/gam-selection-when-both-smooth-and-parametric-terms-are-present)
  # NOTE: "The paraPen argument should be a list with elements having names corresponding to the terms being penalized" --> use model.matrix! 
  pen_oral_transition = model.matrix(~n_days_oral_nutrition_d1_4:transition - 1, data = ped)
  pen_protein_transition = model.matrix(~n_days_low_protein_intake_d1_4:transition - 1, data = ped)
  pen_calorie_transition = model.matrix(~n_days_low_calorie_intake_d1_4:transition - 1, data = ped)
  pen_propofol_transition = model.matrix(~n_days_propofol_d1_4:transition - 1, data = ped)
  pen_year_transition = model.matrix(~year:transition - 1, data = ped)
  pen_diag_transition = model.matrix(~primary_diagnosis:transition - 1, data = ped)
  pen_admission_transition = model.matrix(~admission_type:transition - 1, data = ped)
  pen_sex_transition = model.matrix(~sex:transition - 1, data = ped)

  # Fit model:
  model <- mgcv::bam(
    ped_status ~ 
      transition +                                   # parametric main effect
      # --- Time main effect (per transition)
      s(tend, by = transition, bs = "ts", k = 10) +

      # --- completed MV duration main effect (per transition)
      s(completed_mv_duration, by = transition, bs = "ts", k = 10) +
      # --- Pure interaction: time × completed MV duration (per transition)
      ti(tend, completed_mv_duration, by = transition, bs = c("ts","ts"), k = c(10,10)) +

      # --- Time-varying effects for baseline covariates:
      # main effects
      s(apache_score, by = transition, bs = "ts", k = 10) +
      s(age,          by = transition, bs = "ts", k = 10) +
      s(bmi,          by = transition, bs = "ts", k = 10) +
      # pure interactions with time 
      ti(tend, apache_score, by = transition, bs = c("ts","ts"), k = c(10,10)) +
      ti(tend, age,          by = transition, bs = c("ts","ts"), k = c(10,10)) +
      ti(tend, bmi,          by = transition, bs = c("ts","ts"), k = c(10,10)) +

      # --- Early nutrition summary (numeric, parametric to start)
      n_days_oral_nutrition_d1_4      + pen_oral_transition     + # n_days_oral_nutrition_d1_4     : transition +
      n_days_low_protein_intake_d1_4  + pen_protein_transition  + # n_days_low_protein_intake_d1_4 : transition +
      n_days_low_calorie_intake_d1_4  + pen_calorie_transition  + # n_days_low_calorie_intake_d1_4 : transition +
      n_days_propofol_d1_4            + pen_propofol_transition + # n_days_propofol_d1_4           : transition +

      # --- Categorical covariates
      year                  + pen_year_transition       + # year              : transition + 
      primary_diagnosis     + pen_diag_transition       + # primary_diagnosis : transition +
      admission_type        + pen_admission_transition  + # admission_type    : transition + 
      sex                   + pen_sex_transition        + # sex               : transition +

      # --- Random ICU effect 
      s(icu_id, bs = "re")
      # + s(country_id, bs = "re")  # Seems more relvant than icu_id I think
    ,
    family   = binomial(),          
    discrete = TRUE,
    select   = TRUE,               # double-penalty enables near-dropping of smooths
    method   = "fREML",
    data     = ped,
    # Ridge penalty on interaction terms
    paraPen  = list(
      pen_oral_transition = list(diag(ncol(pen_oral_transition))),
      pen_protein_transition = list(diag(ncol(pen_protein_transition))),
      pen_calorie_transition = list(diag(ncol(pen_calorie_transition))),
      pen_propofol_transition = list(diag(ncol(pen_propofol_transition))),
      pen_year_transition = list(diag(ncol(pen_year_transition))),
      pen_diag_transition = list(diag(ncol(pen_diag_transition))),
      pen_admission_transition = list(diag(ncol(pen_admission_transition))),
      pen_sex_transition = list(diag(ncol(pen_sex_transition)))
    )
  )

  saveRDS(model, file = model_filename)
}
model <- readRDS(file = model_filename)
summary(model)
mgcv::concurvity(model)

# TODO: Put this into a function
# Check also: https://adibender.github.io/pammtools/articles/multi-state.html
# TODO: Compare fit to AJ
### Plots
mdl <- baseline
pammtools::gg_smooth(
  ped, mdl,
  terms = c(
    "completed_mv_duration",
    "age", "bmi", "apache_score"
  )
)

ci_alpha <- 0.025

plot_df <- ndf |>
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
  dplyr::arrange(transition, year, primary_diagnosis, admission_type, sex, tend) |>
  # Add values of interest
  # TODO: What level of confidence are these ci?
  pammtools::add_cumu_hazard(mdl, ci = TRUE) |>
  # Adding transition probabilities causes some problems. Also, the ci are odd anyway...
  pammtools::add_trans_prob(mdl, ci = TRUE) |>
  # NOTE: using add_hazard BEFORE add_cumu_hazard and add_trans_prob just breaks calculation. What??
  pammtools::add_hazard(mdl, ci = TRUE) |>
  dplyr::ungroup() |>
  dplyr::select(-transition_label) |> # These are not the ones we are looking for
  dplyr::left_join(
    patient_transitions |> dplyr::select(transition, transition_label) |> unique(),
    by = "transition"
  )

label_info <- ped |>
  dplyr::summarise(
    .by = c(transition_label, transition),
    n = dplyr::n(),
    events = sum(ped_status),
    ratio = events / n,
    edf_ratio = NA
  ) |>
  # Arrange by transition laben bc then order is as facet_grid applies it
  dplyr::arrange(transition_label)

# https://ggplot2.tidyverse.org/reference/labellers.html
global_labeller <- labeller(
  transition_label = ~ paste0(.x, "[", round(label_info$ratio, 3), "]")
)

# Hazard
haz = plot_df |>
  ggplot(aes(x = tend, color = as.factor(completed_mv_duration))) +
  geom_ribbon(aes(ymax = ci_upper, ymin = ci_lower), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
  geom_line(aes(y = hazard)) +
  # facet_grid(sex~transition_label, labeller = labeller(transition_label= ~paste0(.x, " [", round(n_events$ratio, 2) ,"]")))
  facet_grid(admission_type ~ transition_label, labeller = global_labeller)
ggsave(filename = paste0(plot_dir, "haz.png"), plot = haz)

# Cumu Hazard
cumhaz = plot_df |>
  ggplot(aes(x = tend)) +
  geom_line(aes(y = cumu_hazard)) +
  geom_ribbon(aes(ymax = cumu_upper, ymin = cumu_lower), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
  facet_wrap(~transition_label, ncol = 3)
ggsave(filename = paste0(plot_dir, "cumhaz.png"), plot = cumhaz)

# Transition Probabilities
# WHAT is going on???
plot_df |>
  dplyr::filter(trans_upper < trans_prob) |>
  dplyr::summarise(.by = c(trans_lower, trans_prob, trans_upper))
## ---
transprobs = plot_df |>
  # categorical Variables:
  dplyr::filter(
    # Confounder-model-variables:
    # completed_mv_duration: numerical
    # n_days_oral_nutrition_d1_4: categorical
    n_days_oral_nutrition_d1_4 == 1,
    # n_days_low_protein_intake_d1_4: categorical
    n_days_low_protein_intake_d1_4 == 1,
    # n_days_low_calorie_intake_d1_4: categorical
    n_days_low_calorie_intake_d1_4 == 1,
    # n_days_propofol_d1_4: categorical
    n_days_propofol_d1_4 == 1,
    # apache_score: numerical
    # age: numerical
    # bmi: numerical
    # year: categorical
    year == "2011",
    # primary_diagnosis: categorical
    # primary_diagnosis == "sepsis",
    # admission_type: categorical
    # sex: categorical
    sex == "male"
  ) |>
  ggplot(aes(x = tend, color = as.factor(completed_mv_duration))) +
  geom_ribbon(aes(ymax = trans_upper, ymin = trans_lower), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
  geom_line(aes(y = trans_prob)) +
  facet_grid(admission_type ~ transition_label, labeller = global_labeller)
ggsave(filename = paste0(plot_dir, "transprobs.png"), plot = transprobs)

# (S06)
# pammtools::gg_re(mdl)
# Takes quite some time:
# GGally::ggpairs(patient |> dplyr::select(age, bmi, apache_score))

# TODO: Write Code to fit an array of different models over night. This takes ages... wtf
# And create ndf / plot df right away cause that takes ages as well and is pretty damn large, too
# Also, save some model diagnostics (schoenfeld?) or IC value somewhere
# --> Need to evaluate schoenfeld based on fitted model, too...

kc <- mgcv::k.check(fit)    # returns the k-index results
write.csv(kc, "gam_kcheck.csv", row.names = FALSE)

png(paste0(plot_dir, "gam_check.png"), width = 1600, height = 1400, res = 200)
par(mfrow = c(2, 2))        # optional: ensure a 2x2 layout
mgcv::gam.check(fit)        # replace 'fit' with your model object
dev.off()


pdf(paste0(plot_dir, "gam_check.pdf"), width = 7, height = 6)
par(mfrow = c(2, 2))
mgcv::gam.check(fit)
dev.off()







