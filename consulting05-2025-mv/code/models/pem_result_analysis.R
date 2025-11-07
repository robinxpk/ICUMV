# nohup R CMD BATCH ./consulting05-2025-mv/code/models/pem_result_analysis.R &
# PID: 
library(mboost)
library(survival)
library(ggplot2)

plot_dir = "consulting05-2025-mv/code/models/dumps/"


# Viz

# Generate new data for plotting / prediction
quantiles <- c(0.05, 0.25, 0.5, 0.75, 0.95)
n_days_d1_4 <- 1:3

ref_year <- "2011"
ref_primary_diagnosis <- unique(ped$primary_diagnosis)[[1]]

ndf <- pammtools::make_newdata(
  ped,
  icu_id = as.factor(27),
  transition = unique(transition),
  tend = unique(tend),
  # completed_mv_duration = quantile(completed_mv_duration, prob = quantiles),
  completed_mv_duration = ped |> 
    dplyr::filter(completed_mv_duration != 0)  |> 
    dplyr::summarise(completed_mv_duration = quantile(completed_mv_duration, prob = quantiles)) |> 
    dplyr::pull(completed_mv_duration),
  n_days_oral_nutrition_d1_4 = as.factor(1), # n_days_d1_4,
  n_days_low_protein_intake_d1_4 = as.factor(1), # n_days_d1_4,
  n_days_low_calorie_intake_d1_4 = as.factor(1), # n_days_d1_4,
  n_days_propofol_d1_4 = as.factor(1), # n_days_d1_4,
  # apache_score = mean(ped$apache_score),
  # age = mean(ped$age),
  # bmi = mean(ped$bmi),
  # Categoricals
  year = as.factor(ref_year),
  # year = unique(ped$year),
  # primary_diagnosis = unique(ped$primary_diagnosis),
  primary_diagnosis = ref_primary_diagnosis,
  admission_type = unique(admission_type),
  sex = unique(sex)
)



TODO: Put this into a function
Check also: https://adibender.github.io/pammtools/articles/multi-state.html
TODO: Compare fit to AJ
## Plots
mdl <- readRDS(file = "consulting05-2025-mv/code/models/dumps/discrete_time_model.Rds")
mdl = baseline

# smooths = gratia::smooth_terms(mdl)
pred_re = gratia::smooth_estimates(mdl, select = "s(icu_id)") 
pre_re |> dplyr::filter(.estimate > 0)
pammtools::gg_smooth(
  ped, mdl,
  terms = c(
    # "completed_mv_duration",
    "age", "bmi"
    # "apache_score"
  )
)

pammtools::gg_tensor(mdl)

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
  dplyr::group_by(year, primary_diagnosis, admission_type, sex,  n_days_oral_nutrition_d1_4, n_days_low_protein_intake_d1_4, n_days_low_calorie_intake_d1_4, n_days_propofol_d1_4, completed_mv_duration, transition) |>
  dplyr::arrange(year, primary_diagnosis, admission_type, sex,  n_days_oral_nutrition_d1_4, n_days_low_protein_intake_d1_4, n_days_low_calorie_intake_d1_4, n_days_propofol_d1_4, completed_mv_duration, transition, tend) |>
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
  geom_ribbon(aes(ymax = ci_upper, ymin = ci_lower), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
  geom_line(aes(y = hazard)) +
  # facet_grid(sex~transition_label, labeller = labeller(transition_label= ~paste0(.x, " [", round(n_events$ratio, 2) ,"]")))
  facet_grid(admission_type ~ transition_label, labeller = global_labeller, scale = "free")
ggsave(
  filename = paste0(plot_dir, "haz.png"), 
  plot = haz,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 12,              # inches (make this larger for more panels)
  height   = 8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

# Cumu Hazard
cumhaz = plot_df |>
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
  geom_ribbon(aes(ymax = cumu_upper, ymin = cumu_lower), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
  geom_line(aes(y = cumu_hazard)) +
  facet_grid(admission_type ~ transition_label, labeller = global_labeller, scale = "free")
ggsave(
  filename = paste0(plot_dir, "cumhaz.png"), 
  plot = cumhaz,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 12,              # inches (make this larger for more panels)
  height   = 8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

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
ggsave(
  filename = paste0(plot_dir, "transprobs.png"), 
  plot = transprobs,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 12,              # inches (make this larger for more panels)
  height   = 8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

# (S06)
# pammtools::gg_re(mdl)
# Takes quite some time:
# GGally::ggpairs(patient |> dplyr::select(age, bmi, apache_score))

# TODO: Write Code to fit an array of different models over night. This takes ages... wtf
# And create ndf / plot df right away cause that takes ages as well and is pretty damn large, too
# Also, save some model diagnostics (schoenfeld?) or IC value somewhere
# --> Need to evaluate schoenfeld based on fitted model, too...

kc <- mgcv::k.check(model)    # returns the k-index results
write.csv(kc, "gam_kcheck.csv", row.names = FALSE)

png(paste0(plot_dir, "gam_check.png"), width = 1600, height = 1400, res = 200)
par(mfrow = c(2, 2))        # optional: ensure a 2x2 layout
mgcv::gam.check(fit)        # replace 'fit' with your model object
dev.off()


pdf(paste0(plot_dir, "gam_check.pdf"), width = 7, height = 6)
par(mfrow = c(2, 2))
mgcv::gam.check(fit)
dev.off()

# May cause issues if model is too large...: 
mgcv::concurvity(model)


