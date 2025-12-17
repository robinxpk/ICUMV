# This script contains the code needed to reproduce the results in the report

# nohup R CMD BATCH ./consulting05-2025-mv/code/models/pem_result_analysis.R &
# PID: 
lubridate::now()
####################################################################
##### Set working dir, load libraries, data sets and the model #####
####################################################################
library(dplyr)
library(tidyr)
library(survival)
library(ggplot2)
setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")

# Load data
patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds") 
patient_transitions <- create_model_df(patient_long)
ped <- create_ped_data(patient_transitions) 

# Load fitted model
model_mgcv_filename <- "consulting05-2025-mv/code/models/dumps/model_mgcv.Rds"
mdl = readRDS(model_mgcv_filename)

# Load palliative extubation model
model_mgcv_pe2_filename = "consulting05-2025-mv/code/models/dumps/model_mgcv_palliative_bias_2d.Rds"
mdl_pe2 = readRDS(file = model_mgcv_pe2_filename)

# Specify plot-settings
plot_colors = c( "cornflowerblue", "darkgoldenrod",  "darkmagenta" )
save_width    = 12              # inches (make this larger for more panels)
save_height   = 8               # inches
save_units    = "in"
save_dpi      = 400              # 300–600 is typical for print
linesize = 0.8
transition_labels <- c(
  "1->4" = "Hospital → Hospital Discharge",
  "1->5" = "Hospital → Death",
  "2->1" = "ICU: no MV → Hospital",
  "2->5" = "ICU: no MV → Death",
  "3->2" = "ICU: MV → ICU: no MV",
  "3->5" = "ICU: MV → Death",
  # used in 3d plot:
  "ti(tend,completed_mv_duration):trans_1_4" = "Hospital → Hospital Discharge",
  "ti(tend,completed_mv_duration):trans_1_5" = "Hospital → Death",
  "ti(tend,completed_mv_duration):trans_2_1" = "ICU: no MV → Hospital",
  "ti(tend,completed_mv_duration):trans_2_5" = "ICU: no MV → Death"
)
plot_dir = "consulting05-2025-mv/images/model_fit/"
plot_settings = theme_bw() +
  theme(
    panel.grid.major = element_line(color = "grey85"),
    panel.grid.minor = element_line(color = "grey95"),
    strip.background = element_rect(fill = "white"),
    legend.position = "bottom"
  )

global_labeller <- labeller(transition = transition_labels)

# label_info <- ped |>
#   dplyr::summarise(
#     .by = c(transition_label, transition),
#     n = dplyr::n(),
#     ratio = 1
#   ) 
# # https://ggplot2.tidyverse.org/reference/labellers.html


##########################
##### Pre-processing #####
##########################
all_smooth_effects = gratia::smooth_estimates(mdl) 
smooths_string = unique(all_smooth_effects$.smooth)
smooths = sub(":.*$", "", smooths_string) |> unique()

# Plot all smooth terms - not all used in report results
lapply(smooths, function(smooth){
  try(gratia::draw(mdl, select = smooth, partial_match = TRUE) |> ggsave(filename = paste0(plot_dir, smooth, ".png"), dpi = 300, width = 7, height = 7), silent = TRUE)
})

# --- Identify the "most common" icu id in the data. That is, identify smallest predicted random intercept 
#  Append random intercept to data 
usual_icu = all_smooth_effects |> 
  # Select only icu id and the predicted RI 
  dplyr::filter(!is.na(icu_id)) |> 
  dplyr::rename(ri_icu = .estimate) |> 
  dplyr::select(icu_id, ri_icu) |> 
  # Determine smallest absolute value
  dplyr::mutate(abs_ri = abs(ri_icu)) |> 
  dplyr::arrange(abs_ri) |> 
  dplyr::slice(1)

# RI of icu with id 2323 almost 0:
print(usual_icu)
# For further code, define usual icu id as variable
usual_icu_id = usual_icu$icu_id


### Creating new data: 
# Here, we have to create two distinct data frames because setting a value for the completed MV duration 
# determines the duration a patient is being MV'd. This implies that the duration in the state of receiving 
# MV is deterministic. 
# Thus, define two new data frames: 
# 1) The first to consider the effect during inturbation. Here, completed MV duration is not fixed. 
#   Thereby, the hazard during inturbation is meaningful. 
# 2) The second predicts the hazards given a completed MV duration. Due to the deterministic duration spent in 
#   the state of inturbation, considering the hazards for the duration of receiving MV is not meaningful

# 1) Create data frame for state of inturbation
ndf_separate_mvyes = pammtools::make_newdata(
  ped, 
  icu_id = as.factor(usual_icu_id),
  transition = unique(transition),
  tend = unique(tend),
  # The code changes depending on the completed_mv_duration value. 
  # The value of -1 tells the code to not make any adjustments to the hazard.
  completed_mv_duration = c(-1)
) |> 
  # Have to adjust the following to ensure the identifier is correct as the make_newdata function would assign the reference categorie
  dplyr::select(-transition_label, -has_completed_mv) |> 
  dplyr::mutate(
    trans_1_4 = as.numeric(transition == "1->4"),
    trans_1_5 = as.numeric(transition == "1->5"),
    trans_2_1 = as.numeric(transition == "2->1"),
    trans_2_5 = as.numeric(transition == "2->5")
  )

# 2) Create data frame for after exturbation, i.e. given a certain duration of MV 
ndf_usual <- pammtools::make_newdata(
  ped,
  icu_id = as.factor(usual_icu_id),
  transition = unique(transition),
  tend = unique(tend),
  completed_mv_duration = c(5, 16, 30) 
) |> 
  # Following variables are actually wrong or disrupt the data
  dplyr::select(-transition_label, -has_completed_mv) |> 
  dplyr::mutate(
    trans_1_4 = as.numeric(transition == "1->4"),
    trans_1_5 = as.numeric(transition == "1->5"),
    trans_2_1 = as.numeric(transition == "2->1"),
    trans_2_5 = as.numeric(transition == "2->5")
  )

# Create data frame containing the empirical hazards to validate fit 
emp_haz = ped |> 
  dplyr::summarise(
    .by = c(transition, tend),
    n_risk_set = dplyr::n(), 
    n_events = sum(ped_status)
  ) |> 
  dplyr::mutate(emp_haz = n_events / n_risk_set)


# Given the new data frames, calculate the hazards
# 1) Hazards during inturbation
plot_separate_df = get_plot_df(
  ndf = ndf_separate_mvyes, 
  mdl = mdl, 
  transitions = unique(ped$transition), 
  ci_hazard = TRUE, 
  nsim = 1000, 
  # nsim = 10, 
  alpha = 0.05
)

hazards_mv_yes = plot_separate_df |> 
  # Reduce to states of inturbation
  dplyr::filter(grepl("3->", transition)) |> 

  ggplot(aes(x = tend)) + 

  # Add CIs 
  geom_rect(
    # Here, need to adjust data frame to not have the ribbon move beyond day 60. 
    # Reason for this behavior is the construction based on tend + 1. 
    data = plot_separate_df |> dplyr::filter(!tend == 60 - 3) |>dplyr::filter(grepl("3->", transition)), 
    aes(
      xmin = tend,
      xmax = tend + 1,
      ymin = hazard_lower,
      ymax = hazard_upper
    ),
    fill = plot_colors[1], 
    alpha = 0.15,
    colour = NA) +

  # Stepwise hazard
  geom_step(
    aes(y = hazard),   # 
    color = plot_colors[1], 
    linewidth= linesize
  ) +
  labs(
    x = "Days after ICU admission",
    y = "Transition-specific hazard"
  ) +

  ylim(c(0, NA)) +   

  plot_settings + 
  scale_x_continuous(
    # Note: We model tend with smallest value of 1 while tstart has smallest value of 0
    # Thus, day for after ICU admission is start + 4 bzw. tend + 3. Thus, we have +3 instead of 4.
    breaks = c(4, 20, 40, 60) - 3,
    labels = function(x) x + 3
  ) + 

  facet_wrap(~ transition, scales = "free_y", labeller = global_labeller)  

ggsave(
  filename = paste0(plot_dir, "hazards_mv_yes.png"), 
  plot = hazards_mv_yes,
  device   = ragg::agg_png,   
  width    = save_width,              
  height   = save_height,               
  units    = save_units,
  dpi      = save_dpi     
)

hazards_mv_yes_emp = plot_separate_df |> 
  # Reduce to states of inturbation
  dplyr::filter(grepl("3->", transition)) |> 

  ggplot(aes(x = tend)) + 

  # Add CIs 
  geom_rect(
    # Here, need to adjust data frame to not have the ribbon move beyond day 60. 
    # Reason for this behavior is the construction based on tend + 1. 
    data = plot_separate_df |> dplyr::filter(!tend == 60 - 3) |>dplyr::filter(grepl("3->", transition)), 
    aes(
      xmin = tend,
      xmax = tend + 1,
      ymin = hazard_lower,
      ymax = hazard_upper
    ),
    fill = plot_colors[1], 
    alpha = 0.15,
    colour = NA) +

  # Stepwise hazard
  geom_step(
    aes(y = hazard, lty = "Model Fit"),   # 
    color = plot_colors[1], 
    linewidth= linesize
  ) +
  geom_step(data = emp_haz |> dplyr::filter(grepl("3->", transition)), aes(x = tend, y = emp_haz, lty = "Empirical Hazard"), color = "black") +
  labs(
    x = "Days after ICU admission",
    y = "Transition-specific hazard"
  ) +

  ylim(c(0, NA)) +   
  scale_linetype_manual(
    values = c(
      "Model Fit" = 2,
      "Empirical Hazard" = 1
    ),
    name = "Line"
  ) +

  plot_settings + 
  scale_x_continuous(
    # Note: We model tend with smallest value of 1 while tstart has smallest value of 0
    # Thus, day for after ICU admission is start + 4 bzw. tend + 3. Thus, we have +3 instead of 4.
    breaks = c(4, 20, 40, 60) - 3,
    labels = function(x) x + 3
  ) + 

  facet_wrap(~ transition, scales = "free_y", labeller = global_labeller)  

ggsave(
  filename = paste0(plot_dir, "hazards_mv_yes_empirical.png"), 
  plot = hazards_mv_yes_emp,
  device   = ragg::agg_png,   
  width    = save_width,              
  height   = save_height,               
  units    = save_units,
  dpi      = save_dpi     
)

# 2) Hazards given fixed completed MV duration
plot_usual_df = get_plot_df(
  ndf = ndf_usual,
  mdl = mdl, 
  transitions = unique(ped$transition), 
  ci_hazard = TRUE, 
  ci_trans = TRUE, 
  nsim = 1000, 
  # nsim = 10, 
  alpha = 0.05
)

hazards_exturbation = plot_usual_df |>
  dplyr::mutate(
    transition= factor(
      transition,
      levels = c(
        "3->2",
        "3->5",
        "2->1",
        "2->5",
        "1->4",
        "1->5"
      )
    )
  )  |> 

  # dplyr::filter(!grepl("3->", transition)) |> 

  ggplot(aes(x = tend)) +
  geom_rect(
    data = plot_usual_df |> dplyr::filter(!tend == 60 - 3) |>dplyr::filter(!grepl("3->", transition)), 
    aes(
      xmin = tend,
      xmax = tend + 1,
      ymin = hazard_lower,
      ymax = hazard_upper,
      fill = as.factor(completed_mv_duration)),      # e.g. completed MV duration
    alpha = 0.15,
    colour = NA) + 

  # geom_step(
  #   aes(y = ghost_hazard, color = as.factor(completed_mv_duration), group = completed_mv_duration),
  #   linetype = 2, alpha = 0.7, size = linesize
  # ) +

  # Hazards for each realisation of completed_mv_duration
  geom_step(
    aes(y = hazard, color = as.factor(completed_mv_duration), group = completed_mv_duration),
    alpha = 0.7, linewidth = linesize
  ) +


  labs(
    x = "Days after ICU admission",
    y = "Hazard",
    color = "Completed MV Duration",
    fill = "Completed MV Duration"
  ) +

  scale_color_manual(
    values = setNames(plot_colors, c("5", "16", "30"))
  ) +
  scale_fill_manual(
    values = setNames(plot_colors, c("5", "16", "30"))
  ) +
  # scale_linetype_manual(
  #   values = c(
  #     "Model Fit" = 1,
  #     "Empirical Hazard" = 1
  #   )
  # ) +

  plot_settings + 

  scale_x_continuous(
    # Note: We model tend with smallest value of 1 while tstart has smallest value of 0
    # Thus, day for after ICU admission is start + 4 bzw. tend + 3. Thus, we have +3 instead of 4.
    breaks = c(4, 20, 40, 60) - 3,
    labels = function(x) x + 3
  ) + 
  facet_wrap(~transition, labeller = global_labeller, scale = "free", ncol = 2)

ggsave(
  filename = paste0(plot_dir, "hazards_exturbation.png"), 
  plot = hazards_exturbation,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = save_width,              
  height   = save_height,               
  units    = save_units,
  dpi      = save_dpi     
)




hazards_exturbation_emp = plot_usual_df |>
  dplyr::mutate(
    transition= factor(
      transition,
      levels = c(
        "3->2",
        "3->5",
        "2->1",
        "2->5",
        "1->4",
        "1->5"
      )
    )
  )  |> 
  dplyr::filter(!grepl("3->", transition), completed_mv_duration != 30) |> 

  # dplyr::filter(!grepl("3->", transition)) |> 

  ggplot(aes(x = tend)) +
  geom_rect(
    data = plot_usual_df |> dplyr::filter(!tend == 60 - 3, !grepl("3->", transition), completed_mv_duration != 30), 
    aes(
      xmin = tend,
      xmax = tend + 1,
      ymin = hazard_lower,
      ymax = hazard_upper,
      fill = as.factor(completed_mv_duration)),      # e.g. completed MV duration
    alpha = 0.15,
    colour = NA) + 

  # geom_step(
  #   aes(y = ghost_hazard, color = as.factor(completed_mv_duration), group = completed_mv_duration),
  #   linetype = 2, alpha = 0.7, size = linesize
  # ) +

  # Hazards for each realisation of completed_mv_duration
  geom_step(
    aes(y = hazard, color = as.factor(completed_mv_duration), group = completed_mv_duration, lty = "Model Fit"),
    alpha = 0.7, linewidth = linesize
  ) +

  geom_step(data = emp_haz |> dplyr::filter(!grepl("3->", transition)), aes(x = tend, y = emp_haz, lty = "Empirical Hazard"), color = "black") + 


  labs(
    x = "Days after ICU admission",
    y = "Hazard",
    color = "Completed MV Duration",
    fill = "Completed MV Duration"
  ) +

  scale_color_manual(
    values = setNames(plot_colors, c("5", "16", "30"))
  ) +
  scale_fill_manual(
    values = setNames(plot_colors, c("5", "16", "30"))
  ) + 
  scale_linetype_manual(
    values = c(
      "Model Fit" = 2,
      "Empirical Hazard" = 1
    ),
    name = "Line"
  ) +

  plot_settings + 

  scale_x_continuous(
    # Note: We model tend with smallest value of 1 while tstart has smallest value of 0
    # Thus, day for after ICU admission is start + 4 bzw. tend + 3. Thus, we have +3 instead of 4.
    breaks = c(4, 20, 40, 60) - 3,
    labels = function(x) x + 3
  ) + 
  facet_wrap(~transition, labeller = global_labeller, scale = "free", ncol = 2)

ggsave(
  filename = paste0(plot_dir, "hazards_exturbation_emp.png"), 
  plot = hazards_exturbation_emp,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = save_width,              
  height   = save_height,               
  units    = save_units,
  dpi      = save_dpi     
)

### cond probs plot
ndf_pplot <- pammtools::make_newdata(
  ped,
  # icu_id = as.factor(usual_icu_id),
  transition = unique(transition),
  tend = unique(tend),
  # completed_mv_duration = unique(completed_mv_duration)
  completed_mv_duration = 1:61
) |> 
  # Following variables are actually wrong or disrupt the data
  dplyr::select(-transition_label, -has_completed_mv) |> 
  dplyr::mutate(
    trans_1_4 = as.numeric(transition == "1->4"),
    trans_1_5 = as.numeric(transition == "1->5"),
    trans_2_1 = as.numeric(transition == "2->1"),
    trans_2_5 = as.numeric(transition == "2->5")
  )

distr = get_state_prob_at_t(t = 57, ndf = ndf_pplot, mdl = mdl, transitions = unique(ped$transition))
state_order = c("4", "2", "1", "5", "3")

state_occup <- distr |>
  pivot_longer(
    cols = -completed_mv_duration,
    names_to  = "state",
    values_to = "probability"
  ) |>
  # Merge state 2 and 1 into one state "no MV"
  dplyr::mutate(
    state = dplyr::case_when(
      state == "2" ~ "2",
      state == "1" ~ "2",
      TRUE ~ state
  ),
    state = factor(state,
                   levels = state_order) 
  )  |> 
  dplyr::summarise(
    .by = c(completed_mv_duration, state),
    probability = sum(probability)
  )
state_occup$state = droplevels(state_occup$state)

state_occ_color_blind = state_occup |> 
  ggplot(aes(x = completed_mv_duration, y = probability, fill = state)) +

  geom_col(width = .9, color = "black", linewidth = 0.2) +

  geom_vline(xintercept = 4, colour = "black", alpha = 1, linewidth = 1) +

  coord_cartesian(ylim = c(0, 1)) +          # no more “removed rows” warning

  scale_x_continuous("Completed MV Duration in Days") +
  scale_y_continuous("State Occupancy Probability") +

  scale_fill_manual(
    name   = NULL,                            
    breaks = c("3", "2", "4", "5"),
    labels = c(
      "ICU:MV",
      "No MV",
      "Discharge",
      "Death"
    ),
    values = c(
    "3" = "darkgreen",  # ICU: MV
    "2" = "cornflowerblue",  # ICU: No MV
    "4" = "darkgoldenrod",  # Discharge
    "5" = "darkmagenta"   # Death
    )
  ) +
  scale_x_continuous(
    breaks = c(1, 4, 20, 40, 60),
  ) + 
  plot_settings 

ggsave(
  filename = paste0(plot_dir, "state_occupancy.png"), 
  plot = state_occ_color_blind,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = save_width,              
  height   = save_height,               
  units    = save_units,
  dpi      = save_dpi     
)

# Transition probabilities plot for measures of uncertainty 





##### ---- Things to remove

# ##################################
# ##### Check Model Complexity #####
# ##################################
# # TODO: Remove if I do not use it in report

#       #  transition     transition_label      events
#       #  1->4           hospital->discharge     7945
#       #  1->5           hospital->death          924
#       #  2->1           mv:no->hospital        10902
#       #  2->5              mv:no->death          636
#       #  3->2             mv:yes->mv:no        11340
#       #  3->5             mv:yes->death         2384

# # Complexity by transition
# get_smooth_edf <- function(mod) {
#   smooths <- mod$smooth
#   edf_par <- mod$edf   # EDF per coefficient
  
#   dplyr::bind_rows(lapply(smooths, function(s) {
#     idx <- s$first.para:s$last.para
#     tibble::tibble(
#       term = s$label,
#       edf  = sum(edf_par[idx])
#     )
#   }))
# }

# fe = summary(mdl, re.test = F)$p.table

# edf_df <- get_smooth_edf(mdl) |> 
#   dplyr::mutate(transition_specific = grepl("trans", term)) |> 
#   tidyr::separate(term, into = c("smooth", "transition"), sep = ":", fill = "right") |> 
#   dplyr::mutate(transition = as.factor(dplyr::case_when(
#     is.na(transition) ~ "global",
#     transition == "trans_1_4" ~ "transition1->4",
#     transition == "trans_1_5" ~ "transition1->4",
#     transition == "trans_2_1" ~ "transition1->4",
#     transition == "trans_2_5" ~ "transition1->4",
#     TRUE ~ transition
#   ))) |> 
#   dplyr::mutate(
#     nums = stringr::str_extract_all(transition, "\\d+"),   # list-column of all integers
#     from = purrr::map_int(nums, ~ as.integer(.x[1])),   # 1st integer
#     to   = purrr::map_int(nums, ~ as.integer(.x[2]))    # 2nd integer
#   ) |> 
#   dplyr::select(-nums) 
# trans_specific_table = edf_df |> 
#   dplyr::filter(transition != "global") |> 
#   dplyr::summarise(.by = c(from, to), edfs = sum(edf)) |> 
#   dplyr::mutate(transition = paste0("transition", from, "->", to)) |> 
#   dplyr::left_join(
#     ped |> 
#       dplyr::summarise(.by = transition, events = sum(ped_status)) |> dplyr::mutate(transition = paste0("transition", transition)), 
#     by = "transition"
#   ) |> 
#   dplyr::mutate(EPV = events / edfs) |> 
#   dplyr::left_join(
#     edf_df |> dplyr::mutate(re = startsWith(smooth, "s(icu_id)")) |> dplyr::filter(re) |> dplyr::select(transition), 
#     by = "transition"
#   ) |> 
#   dplyr::select(transition, from, to, events, edfs, EPV) 
# global_smooth = edf_df |> dplyr::filter(transition == "global") |> dplyr::select(-from, -to)

# trans_specific_table 
# global_smooth
# length(fe)
# sum(length(fe), global_smooth$edf, trans_specific_table$edfs)
# ped |> dplyr::filter(ped_status == 1) |> nrow()

# # TODO: Remove: Transition Probabilities
# ## ---
# transprobs_usual = plot_usual_df|>
#   # dplyr::filter(icu_id == usual_icu_id) |> 
#   ggplot(aes(x = tend)) +
#   geom_ribbon(aes(ymax = trans_upper, ymin = trans_lower, fill = as.factor(completed_mv_duration)), xmin = 0, xmax = Inf, alpha = 0.2) +
#   geom_line(aes(y = trans_prob, color = as.factor(completed_mv_duration))) +
#   # geom_boxplot(data = plot_usual_df |> dplyr::filter(icu_id != usual_icu_id), aes(y = trans_prob)) + 
#   # facet_grid(admission_type ~ transition_label, labeller = global_labeller)
#   # facet_wrap(~transition_label, labeller = global_labeller, scale = "free", ncol = 3)
#   ylim(c(0, 1)) + 
#   facet_wrap(~transition, labeller = global_labeller, ncol = 3)
# transprobs_usual
# ggsave(
#   filename = paste0(plot_dir, "transprobs_usual.png"), 
#   plot = transprobs_usual,
#   device   = ragg::agg_png,   # high-quality rasterizer
#   width    = 12,              # inches (make this larger for more panels)
#   height   = 8,               # inches
#   units    = "in",
#   dpi      = 400              # 300–600 is typical for print
# )

# ####### Remove end 






##########################################################################
# Plot Tensor Effect of time and completed_mv_duration on linear predictor
##########################################################################

# The below was written with the help of ChatGPT 5, all code and outputs have been verified for correctness

# ---------------------------------------------------------
# 1. Identify the tensor smooth names
# ---------------------------------------------------------
tsm <- gratia::smooths(mdl)
tsm <- tsm[grepl("ti\\(tend,completed_mv_duration", tsm)]

# ---------------------------------------------------------
# 2. Extract smooth estimates for each transition
# ---------------------------------------------------------
smooth_dfs <- purrr::map(tsm, \(sm){
  gratia::smooth_estimates(mdl, smooth = sm, n = 200) |>
    mutate(transition = sm)
})

df_plot <- bind_rows(smooth_dfs) |>
  rename(
    tend = tend,
    completed_mv_duration = completed_mv_duration,
    effect = .estimate
  )

# ---------------------------------------------------------
# 3. Mask data outside feasible triangular regions
# ---------------------------------------------------------
df_plot <- df_plot %>%
  mutate(
    effect = case_when(
      transition %in% c("ti(tend,completed_mv_duration):trans_2_1", "ti(tend,completed_mv_duration):trans_2_5") & completed_mv_duration - 4 >= tend ~ NA_real_,
      transition %in% c("ti(tend,completed_mv_duration):trans_1_4", "ti(tend,completed_mv_duration):trans_1_5") & completed_mv_duration - 4 >= tend - 1 ~ NA_real_,
      TRUE ~ effect
    )
  )

# ---------------------------------------------------------
# 4. Plot: raster + contour lines + true blue-white-red
# ---------------------------------------------------------
plot_tensor = ggplot(df_plot, aes(x = tend,
                    y = completed_mv_duration,
                    fill = effect)) +

  # Continuous surface, masked areas appear empty
  geom_raster(interpolate = TRUE, na.rm = TRUE) +

  # Contour lines (only where effect is not NA)
  geom_contour(aes(z = effect),
               colour = "black",
               linewidth = 0.3,
               alpha = 0.7,
               na.rm = TRUE) +

  # True blue-white-red scale
  scale_fill_gradient2(
    low  = "#2166AC",   # blue (ColorBrewer Blues 7)
    mid  = "white",
    high = "#B2182B",   # red (ColorBrewer Reds 7)
    midpoint = 0,
    name = "Effect",
    na.value = "transparent"
  ) +

  labs(
    x = "Days after ICU admission",  # TODO: start x axis at 4
    y = "Completed MV Duration",
    title = "Smooth Tensor between Days after ICU admission and Completed MV Duration"
  ) +

  facet_wrap(~ transition, labeller = global_labeller) +

  theme_minimal(base_size = 14) +
  theme(
    panel.grid = element_blank(),#element_line(color = "grey90"),
    strip.background = element_rect(fill = "white", colour = NA),
    strip.text = element_text(face = "bold"),
    legend.position = "right"
  )

ggsave(
  filename = paste0(plot_dir, "linear_predictor_tensor.png"),  # used to be "pem_result_3d_plot.png"
  plot = plot_tensor,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = save_width,              
  height   = save_width,  # make square
  units    = save_units,
  dpi      = save_dpi     
)



#################################################################
# Palliative Extubation: Plot Hazard Ratio 2d (only from ICU: MV)
#################################################################

# The below was written with the help of ChatGPT 5, all code and outputs have been verified for correctness

### SAME AS MAIN RESULT ANALYSIS, GLOBAL MEAN / MEDIAN
ndf_hr_from_3 = ped |> pammtools::make_newdata(
  icu_id = c(usual_icu_id),
  completed_mv_duration = c(0),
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
) |>
dplyr::filter(grepl("3->", transition))

ndf_hr_from_3$haz = predict(mdl, newdata = ndf_hr_from_3, type = "response")
ndf_hr_from_3$haz_pe2 = predict(mdl_pe2, newdata = ndf_hr_from_3, type = "response")
ndf_hr_from_3$hr = ndf_hr_from_3$haz_pe2 / ndf_hr_from_3$haz

plot_hr_from_3_pe2 = ndf_hr_from_3 |> 
  ggplot(aes(x = tend)) +
  
  # Red reference line at HR = 1
  geom_hline(yintercept = 1, color = "red", size = 1) +
  geom_vline(xintercept = max(ndf_hr_from_3$completed_mv_duration - 3)) + 
  
  # Stepwise hazard ratio curve
  geom_step(aes(y = hr), color = "black", size = 1) +
  
  # Facet by transition if you want separate panels:
  facet_wrap(~ transition, scales = "free_x", labeller = global_labeller) +
  
  # Axes labels
  labs(
    x = "Days after ICU admission",  # TODO: start x axis at 4
    y = "Hazard Ratio",
    title = "Hazard Ratio Over Time",
    subtitle = "Bias-Corrected vs Original Multi-State Model"
  ) +
  
  # Theme adjustments for white background + light grey grid
  theme_bw() +
  theme(
    panel.grid.major = element_line(color = "grey85"),
    panel.grid.minor = element_line(color = "grey95"),
    strip.background = element_rect(fill = "white"),
    plot.title = element_text(size = 14, face = "bold")
  ) + 
  ylim(c(0, 2))

ggsave(
  filename = paste0(plot_dir, "hazard_ratio_from_3_pe2.png"), 
  plot = plot_hr_from_3_pe2,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = save_width,              
  height   = save_height,               
  units    = save_units,
  dpi      = save_dpi     
)





###########################################################################
# Palliative Extubation: Plot Hazard Ratio 3d (from all states but ICU: MV)
###########################################################################

# The below was written with the help of ChatGPT 5, all code and outputs have been verified for correctness

# ---------------------------------------------------------
# 1. Compute input data
# ---------------------------------------------------------
ndf_hr_from_1_and_2_3d = ped |> pammtools::make_newdata(
  icu_id = c(usual_icu_id),
  completed_mv_duration = seq(0, 60, 1),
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
) |>
dplyr::filter(transition %in% c('1->4', '1->5', '2->1', '2->5'))

# ---------------------------------------------------------
# 2. Compute hazard ratio
# ---------------------------------------------------------
ndf_hr_from_1_and_2_3d$haz = predict(mdl, newdata = ndf_hr_from_1_and_2_3d, type = "response")
ndf_hr_from_1_and_2_3d$haz_pe2 = predict(mdl_pe2, newdata = ndf_hr_from_1_and_2_3d, type = "response")
ndf_hr_from_1_and_2_3d$hr = ndf_hr_from_1_and_2_3d$haz_pe2 / ndf_hr_from_1_and_2_3d$haz

# ---------------------------------------------------------
# 3. Mask data outside feasible triangular regions
# ---------------------------------------------------------
plot_df_from_1_and_2_3d <- ndf_hr_from_1_and_2_3d |>
  dplyr::mutate(
    effect = dplyr::case_when(
      transition %in% c("2->1", "2->5") & completed_mv_duration - 4 >= tend ~ NA_real_,
      transition %in% c("1->4", "1->5") & completed_mv_duration - 4 >= tend - 1 ~ NA_real_,
      TRUE ~ hr
    )
  ) |>
  dplyr::select(tend, completed_mv_duration, effect, transition)

# ---------------------------------------------------------
# 4. Plot: raster + contour lines + true blue-white-red
# ---------------------------------------------------------
plot_hr_from_1_and_2_3d = ggplot(plot_df_from_1_and_2_3d, aes(x = tend,
                    y = completed_mv_duration,
                    fill = effect)) +

  # Continuous surface, masked areas appear empty
  geom_raster(interpolate = TRUE, na.rm = TRUE) +

  # Contour lines (only where effect is not NA)
  geom_contour(aes(z = effect),
               colour = "black",
               linewidth = 0.3,
               alpha = 0.7,
               na.rm = TRUE) +

  # True blue-white-red scale
  scale_fill_gradient2(
    low  = "#2166AC",   # blue (ColorBrewer Blues 7)
    mid  = "white",
    high = "#B2182B",   # red (ColorBrewer Reds 7)
    midpoint = 1,
    name = "Effect",
    na.value = "transparent"
  ) +

  labs(
    x = "Days after ICU admission",  # TODO: start x axis at 4
    y = "Completed MV Duration",
    title = "Hazard Ratio between Days after ICU admission and Completed MV Duration",
    subtitle = "Bias-Corrected vs Original Multi-State Model"
  ) +

  facet_wrap(~ transition, labeller = global_labeller) +

  theme_minimal(base_size = 14) +
  theme(
    panel.grid = element_blank(),#element_line(color = "grey90"),
    strip.background = element_rect(fill = "white", colour = NA),
    strip.text = element_text(face = "bold"),
    legend.position = "right"
  )

ggsave(
  filename = paste0(plot_dir, "hazard_ratio_3d_from_1_and_2_pe.png"), 
  plot = plot_hr_from_1_and_2_3d,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = save_width,    
  height   = save_width,  # make square           
  units    = save_units,
  dpi      = save_dpi     
)
