# nohup R CMD BATCH ./consulting05-2025-mv/code/models/pem_result_analysis.R &
# PID: 3005085
      #  transition     transition_label      events
      #  1->4           hospital->discharge     7945
      #  1->5           hospital->death          924
      #  2->1           mv:no->hospital        10902
      #  2->5              mv:no->death          636
      #  3->2             mv:yes->mv:no        11340
      #  3->5             mv:yes->death         2384
library(mboost)
library(survival)
library(ggplot2)
setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")

plot_dir = "consulting05-2025-mv/code/models/dumps/"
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

mdl = readRDS(model_mgcv_filename)

summary(mdl)

all_smooth_effects = gratia::smooth_estimates(mdl) 
print(unique(all_smooth_effects$.smooth))
gratia::draw(mdl, select = "s(tend)", partial_match = TRUE) |> ggsave(filename = paste0(plot_dir, "s_tend.png"))
gratia::draw(mdl, select = "s(completed_mv_duration)", partial_match = TRUE) |> ggsave(filename = paste0(plot_dir, "s_completed_mv_duration.png"))
gratia::draw(mdl, select = "ti(tend,completed_mv_duration)", partial_match = TRUE) |> ggsave(filename = paste0(plot_dir, "ti_tend_mv.png"))
gratia::draw(mdl, select = "s(apache_score)", partial_match = TRUE)|> ggsave(filename = paste0(plot_dir, "s_apache.png"))
gratia::draw(mdl, select = "ti(tend,apache_score)", partial_match = TRUE)|> ggsave(filename = paste0(plot_dir, "ti_tend_apache.png"))
gratia::draw(mdl, select = "s(age)", partial_match = TRUE)|> ggsave(filename = paste0(plot_dir, "s_age.png"))
gratia::draw(mdl, select = "s(bmi)", partial_match = TRUE)|> ggsave(filename = paste0(plot_dir, "s_bmi.png"))
# gratia::draw(mdl, select = "s(country_id)", partial_match = TRUE)|> ggsave(filename = paste0(plot_dir, "s_country.png"))
gratia::draw(mdl, select = "s(icu_id)", partial_match = TRUE)|> ggsave(filename = paste0(plot_dir, "s_icu.png"))


# print(mdl$contrast)
# print(mdl$sp)
# Plot using gratia -- NOTE: Gratia is on link level
ri_df = ped |> 
  dplyr::summarise(.by = c(country_id, icu_id, transition)) |> 
  dplyr::arrange(country_id) |> 
  dplyr::left_join(
    all_smooth_effects |> dplyr::filter(!is.na(country_id)) |> dplyr::rename(ri_country = .estimate) |> dplyr::select(country_id, ri_country, transition),
    by = c("country_id", "transition")
  ) |> 
  dplyr::left_join(
    all_smooth_effects |> dplyr::filter(!is.na(icu_id)) |> dplyr::rename(ri_icu = .estimate) |> dplyr::select(icu_id, ri_icu, transition), 
    by = c("icu_id", "transition")
  ) |> 
  dplyr::mutate(ri_total = ri_country + ri_icu)

extreme_ri = ri_df |> 
  dplyr::summarise(
    .by = c(transition), 
    min = min(ri_total),
    max = max(ri_total)
  )  
extreme_icu_id = ri_df |> 
  dplyr::group_by(transition) |> 
  dplyr::filter(
    ri_total %in% extreme_ri$min | ri_total %in% extreme_ri$max
  ) |> 
  dplyr::ungroup() |> 
  dplyr::arrange(transition, ri_total)

# To check result for average numerical and reference in every categorical, use a non-relevant RI country_id + icu_id --> i.e. smallest absolute diviation from the global mean
usual_icu_id = ri_df |> 
  dplyr::summarise(
    # Add country to know where the icu is - no other use
    .by = c(country_id, icu_id), 
    score = sum(abs(ri_total))
  ) |> 
  dplyr::arrange(score) |> 
  head(1) |> 
  dplyr::pull(icu_id) 
# All non-specified variables are default, i.e. average or reference
ndf_usual <- pammtools::make_newdata(
  ped,
  icu_id = as.factor(usual_icu_id),
  transition = unique(transition),
  tend = unique(tend)
) |> 
  # Following variables are actually wrong or disrupt the data
  dplyr::select(-transition_label, -has_completed_mv) |> 
  dplyr::mutate(
    trans_1_4 = as.numeric(transition == "1->4"),
    trans_1_5 = as.numeric(transition == "1->5"),
    trans_2_1 = as.numeric(transition == "2->1"),
    trans_2_5 = as.numeric(transition == "2->5")
  )

# For each transition, add the extreme values of RI 
average_ndf_for_extreme_icu_ids = extreme_icu_id |> 
  dplyr::select(transition, country_id, icu_id) |> 
  dplyr::left_join(
    ndf_usual |> 
      dplyr::group_by(transition) |> 
      # dplyr::filter(tstart == 0 | tend == 57) |> 
      dplyr::filter(tstart == 0) |> 
      dplyr::select(-icu_id, - country_id),
    by = "transition"
  )

ndf_usual = dplyr::bind_rows(
    ndf_usual,
    average_ndf_for_extreme_icu_ids
  )

# Plots based on averages and references
plot_usual_df <- ndf_usual |>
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
  dplyr::left_join(
    patient_transitions |> dplyr::select(transition, transition_label) |> unique(),
    by = "transition"
  )
saveRDS(plot_usual_df, paste0(plot_dir, "plot_usual_df.Rds"))
plot_usual_df = readRDS(paste0(plot_dir, "plot_usual_df.Rds"))
# Conservative calculation of FE, i.e. 
  # 1 + p + 2 within every transition
  # 1 for Intercept (not modelled for every transition, but conservative, so I just do)
  # 2 for the two (counrty and icu) variances estimated
  # Where p contains: 
    # Number of transition specific estimates; use EDFs for smooth terms
    # Number of global estimates in model (like year)   
  # --> Thus "conservative"

label_info <- ped |>
  dplyr::summarise(
    .by = c(transition_label, transition),
    n = dplyr::n(),
    ratio = 1
  ) 
  # dplyr::left_join(

  # )

    # events = sum(ped_status),
    # ratio = events / n,
    # edf_ratio = NA
  # Arrange by transition laben bc then order is as facet_grid applies it
  # dplyr::arrange(transition_label)

# https://ggplot2.tidyverse.org/reference/labellers.html
global_labeller <- labeller(
  transition_label = ~ paste0(.x, "[", round(label_info$ratio, 3), "]")
)

# Hazard
haz_usual = plot_usual_df |>
  dplyr::filter(icu_id == usual_icu_id) |> 
  ggplot(aes(x = tend)) +
  geom_ribbon(aes(ymax = ci_upper, ymin = ci_lower, fill = as.factor(completed_mv_duration)), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
  geom_line(aes(y = hazard, color = as.factor(completed_mv_duration))) +
  geom_boxplot(data = plot_usual_df |> dplyr::filter(icu_id != usual_icu_id), aes(y = hazard)) + 
  facet_wrap(~transition_label, labeller = global_labeller, scale = "free", ncol = 3)
ggsave(
  filename = paste0(plot_dir, "haz_usual.png"), 
  plot = haz_usual,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 12,              # inches (make this larger for more panels)
  height   = 8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

# Cumu Hazard
cumhaz_usual = plot_usual_df |>
  dplyr::filter(icu_id == usual_icu_id) |> 
  ggplot(aes(x = tend)) +
  geom_boxplot(data = plot_usual_df |> dplyr::filter(icu_id != usual_icu_id), aes(y = cumu_hazard)) + 
  geom_ribbon(aes(ymax = cumu_upper, ymin = cumu_lower), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
  geom_line(aes(y = cumu_hazard, color = as.factor(completed_mv_duration))) +
  facet_wrap(~transition_label, labeller = global_labeller, scale = "free", ncol = 3)
ggsave(
  filename = paste0(plot_dir, "cumhaz_usual.png"), 
  plot = cumhaz_usual,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 12,              # inches (make this larger for more panels)
  height   = 8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

# Transition Probabilities
plot_usual_df |>
  dplyr::filter(icu_id == usual_icu_id) |> 
  dplyr::filter(trans_upper < trans_prob) |>
  dplyr::summarise(.by = c(trans_lower, trans_prob, trans_upper))
## ---
transprobs_usual = plot_usual_df|>
  dplyr::filter(icu_id == usual_icu_id) |> 
  ggplot(aes(x = tend)) +
  # geom_ribbon(aes(ymax = trans_upper, ymin = trans_lower), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
  geom_line(aes(y = trans_prob,color = as.factor(completed_mv_duration))) +
  geom_boxplot(data = plot_usual_df |> dplyr::filter(icu_id != usual_icu_id), aes(y = trans_prob)) + 
  # facet_grid(admission_type ~ transition_label, labeller = global_labeller)
  # facet_wrap(~transition_label, labeller = global_labeller, scale = "free", ncol = 3)
  facet_wrap(~transition_label, labeller = global_labeller, ncol = 3)
ggsave(
  filename = paste0(plot_dir, "transprobs_usual.png"), 
  plot = transprobs_usual,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 12,              # inches (make this larger for more panels)
  height   = 8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)




# ----------------------
# Generate new data for plotting / prediction
# For first feeling, consider all numericals at their average and all categoricals at their reference for an average country and icu
# How many countries and ICU ids we have per transition
all_smooth_effects |> 
  dplyr::filter(grepl("_id", .smooth)) |> 
  dplyr::summarise(.by = .smooth, dplyr::n())
# Figure out which of these is an average country + icu combination for plotting
average_icu_id = all_smooth_effects |> 
  dplyr::filter(grepl("_id", .smooth)) |> 
  dplyr::summarise(
    .by = c(icu_id), RI = sum(abs(.estimate))
  ) |> 
  dplyr::arrange(RI) |> 
  dplyr::pull(icu_id) |> 
  head(1) 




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



# TODO: Put this into a function
# Check also: https://adibender.github.io/pammtools/articles/multi-state.html
# TODO: Compare fit to AJ
# ## Plots
# mdl <- readRDS(file = "consulting05-2025-mv/code/models/dumps/discrete_time_model.Rds")
# mdl = baseline

# smooths = gratia::smooth_terms(mdl)
gratia::smooth_estimates(mdl, select = "icu_id", partial_match = TRUE) 
gratia::smooth_estimates(mdl, select = "country_id", partial_match = TRUE) 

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
  facet_wrap(~transition_label, labeller = global_labeller, scale = "free", ncol = 3)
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
  # facet_grid(admission_type ~ transition_label, labeller = global_labeller, scale = "free")
  facet_wrap(~transition_label, labeller = global_labeller, scale = "free", ncol = 3)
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
  # geom_ribbon(aes(ymax = trans_upper, ymin = trans_lower), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
  geom_line(aes(y = trans_prob)) +
  # facet_grid(admission_type ~ transition_label, labeller = global_labeller)
  # facet_wrap(~transition_label, labeller = global_labeller, scale = "free", ncol = 3)
  facet_wrap(~transition_label, labeller = global_labeller, ncol = 3)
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

