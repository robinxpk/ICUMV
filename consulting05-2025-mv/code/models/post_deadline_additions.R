# This file contains anything that was added after the deadline for the consulting project.
# These additions were not part of the original project scope and are provided for completeness.

# Structure ----

# 0. Load libraries and data
# 1. Figure 9 in Report
#   1.1 Same plot for sensitivity analysis
# (2. No need for code)
# 3. Figure 16, but with CIs
# 4. Figure 19, but with different plot height / width

# 0. Load libraries and data ----
# Libraries
library(ggplot2)
source("consulting05-2025-mv/code/models/function.R")

# Data
patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds")
patient_transitions <- create_model_df(patient_long)
ped <- create_ped_data(patient_transitions) 
usual_icu_id = "2323"

patient_long_pe2 <- readRDS("consulting05-2025-mv/data/patient_long_pall_ex_2d.Rds")
patient_transitions_pe2 <- create_model_df(patient_long_pe2)
ped_pe2 <- create_ped_data(patient_transitions_pe2) 

# Models
# On original data
model_mgcv_filename <- "consulting05-2025-mv/code/models/dumps/model_mgcv.Rds"
mdl = readRDS(model_mgcv_filename)

# On data corrected for palliative bias
model_mgcv_pe2_filename = "consulting05-2025-mv/code/models/dumps/model_mgcv_palliative_bias_2d.Rds"
mdl_pe2 = readRDS(file = model_mgcv_pe2_filename)

# Specify plot-settings
plot_colors = c( "cornflowerblue", "darkgoldenrod",  "darkmagenta" )
save_width    = 12              # inches (make this larger for more panels)
save_height   = 6               # inches
save_units    = "in"
save_dpi      = 400              # 300–600 is typical for print
linesize = 0.8
transition_labels <- c(
  "1->4" = "Hospital → Hospital Discharge",
  "1->5" = "Hospital → Death",
  "2->1" = "ICU: No MV → Hospital",
  "2->5" = "ICU: No MV → Death",
  "3->2" = "ICU: MV → ICU: No MV",
  "3->5" = "ICU: MV → Death",
  # used in 3d plot:
  "ti(tend,completed_mv_duration):trans_1_4" = "Hospital → Hospital Discharge",
  "ti(tend,completed_mv_duration):trans_1_5" = "Hospital → Death",
  "ti(tend,completed_mv_duration):trans_2_1" = "ICU: No MV → Hospital",
  "ti(tend,completed_mv_duration):trans_2_5" = "ICU: No MV → Death"
)
plot_dir = "consulting05-2025-mv/images/model_fit/"
plot_settings = theme_bw() + 
  theme(
    # facet strip labels 
    strip.text = element_text(size = 17),
    # facet_wrap options
    strip.text.x.top = element_text(size = 17),

    # tick labels 
    axis.text.x = element_text(size = 18),
    axis.text.y = element_text(size = 17),

    # axis titles
    axis.title.x = element_text(size = 18),
    axis.title.y = element_text(size = 18),

    # legend text
    legend.title = element_text(size = 16),
    legend.text  = element_text(size = 15),

    # panel.grid.major = element_line(color = "grey85"),
    # panel.grid.minor = element_line(color = "grey95"),
    strip.background = element_rect(fill = "white"),
    legend.position = "bottom"
  )

global_labeller <- labeller(transition = transition_labels)

# 1. Figure 9 in Report ----
## Following contains all code needed to answer questions regarding Figure 9 in the report.

# 1.1 Same plot for sensitivity analysis ----
# a) Create data frame for state of inturbation
ndf_separate_mvyes_pe2 = pammtools::make_newdata(
  ped_pe2, 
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

# b) Create data frame for after exturbation, i.e. given a certain duration of MV 
ndf_usual_pe2 <- pammtools::make_newdata(
  ped_pe2,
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
emp_haz_pe2 = ped_pe2 |> 
  dplyr::summarise(
    .by = c(transition, tend),
    n_risk_set = dplyr::n(), 
    n_events = sum(ped_status)
  ) |> 
  dplyr::mutate(emp_haz = n_events / n_risk_set)

# Given the new data frames, calculate the hazards
# 1) Hazards during inturbation
plot_separate_df_pe2 = get_plot_df(
  ndf = ndf_separate_mvyes_pe2, 
  mdl = mdl_pe2, 
  transitions = unique(ped_pe2$transition), 
  ci_hazard = TRUE, 
  nsim = 1000, 
  alpha = 0.05
)

hazards_mv_yes_pe2 = plot_separate_df_pe2 |> 
  # Reduce to states of inturbation
  dplyr::filter(grepl("3->", transition)) |> 

  ggplot(aes(x = tend)) + 

  # Add CIs 
  geom_rect(
    # Here, need to adjust data frame to not have the ribbon move beyond day 60. 
    # Reason for this behavior is the construction based on tend + 1. 
    data = plot_separate_df_pe2 |> dplyr::filter(!tend == 60 - 3) |>dplyr::filter(grepl("3->", transition)), 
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
  filename = paste0(plot_dir, "hazards_mv_yes_pe2.png"), 
  plot = hazards_mv_yes_pe2,
  device   = ragg::agg_png,   
  width    = save_width,              
  height   = save_height,               
  units    = save_units,
  dpi      = save_dpi     
)

hazards_mv_yes_emp_pe2 = plot_separate_df_pe2 |> 
  # Reduce to states of inturbation
  dplyr::filter(grepl("3->", transition)) |> 

  ggplot(aes(x = tend)) + 

  # Add CIs 
  geom_rect(
    # Here, need to adjust data frame to not have the ribbon move beyond day 60. 
    # Reason for this behavior is the construction based on tend + 1. 
    data = plot_separate_df_pe2 |> dplyr::filter(!tend == 60 - 3) |>dplyr::filter(grepl("3->", transition)), 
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
    aes(y = hazard, lty = "Model fit"),   # 
    color = plot_colors[1], 
    linewidth= linesize
  ) +
  geom_step(data = emp_haz |> dplyr::filter(grepl("3->", transition)), aes(x = tend, y = emp_haz, lty = "Empirical hazard"), color = "black") +
  labs(
    x = "Days after ICU admission",
    y = "Transition-specific hazard"
  ) +

  ylim(c(0, NA)) +   
  scale_linetype_manual(
    values = c(
      "Model fit" = 2,
      "Empirical hazard" = 1
    ),
    name = "Estimate"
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
  filename = paste0(plot_dir, "hazards_mv_yes_empirical_pe2.png"), 
  plot = hazards_mv_yes_emp_pe2,
  device   = ragg::agg_png,   
  width    = save_width,              
  height   = save_height,               
  units    = save_units,
  dpi      = save_dpi     
)

# 2) Hazards given fixed completed MV duration
plot_usual_df_pe2 = get_plot_df(
  ndf = ndf_usual_pe2,
  mdl = mdl_pe2, 
  transitions = unique(ped_pe2$transition), 
  ci_hazard = TRUE, 
  ci_trans = TRUE, 
  nsim = 1000, 
  alpha = 0.05
)

hazards_exturbation_pe2 = plot_usual_df_pe2 |>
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
    data = plot_usual_df_pe2 |> dplyr::filter(!tend == 60 - 3) |>dplyr::filter(!grepl("3->", transition)), 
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
    color = "Completed MV duration",
    fill = "Completed MV duration"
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
  filename = paste0(plot_dir, "hazards_exturbation_pe2.png"), 
  plot = hazards_exturbation_pe2,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = save_width,              
  height   = save_width,               
  units    = save_units,
  dpi      = save_dpi     
)


hazards_exturbation_emp_pe2 = plot_usual_df_pe2 |>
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
    data = plot_usual_df_pe2 |> dplyr::filter(!tend == 60 - 3, !grepl("3->", transition), completed_mv_duration != 30), 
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
    aes(y = hazard, color = as.factor(completed_mv_duration), group = completed_mv_duration, lty = "Model fit"),
    alpha = 0.7, linewidth = linesize
  ) +

  geom_step(data = emp_haz_pe2 |> dplyr::filter(!grepl("3->", transition)), aes(x = tend, y = emp_haz, lty = "Empirical hazard"), color = "black") + 


  labs(
    x = "Days after ICU admission",
    y = "Hazard",
    color = "Completed MV duration",
    fill = "Completed MV duration"
  ) +

  scale_color_manual(
    values = setNames(plot_colors, c("5", "16", "30"))
  ) +
  scale_fill_manual(
    values = setNames(plot_colors, c("5", "16", "30"))
  ) + 
  scale_linetype_manual(
    values = c(
      "Model fit" = 2,
      "Empirical hazard" = 1
    ),
    name = "Estimate"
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
  filename = paste0(plot_dir, "hazards_exturbation_emp_pe2.png"), 
  plot = hazards_exturbation_emp_pe2,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = save_width,              
  height   = save_width,               
  units    = save_units,
  dpi      = save_dpi     
)

# 3. Figure 16, but with CIs ----
ndf_hr_from_3 = ped |> 
    pammtools::make_newdata(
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


#If (bootstrap) CI is TRUE, then fit models in parallel
n_cores = 5
cluster <- parallel::makeCluster(n_cores, outfile = "cluster.log")
on.exit(parallel::stopCluster(cluster))

ndf_hr_from_3 = get_hazard_ratios(
    ndf = ndf_hr_from_3, 
    ref_ped = ped, 
    ref_model = mdl, 
    cmp_ped = ped_pe2, 
    cmp_model = mdl_pe2, 
    ci = TRUE, 
    B = 100, # Number of bootstrap iterations
    bootstrap_size = 10000, # Number of unique icu_id to sample in each bootstrap iteration
    alpha = 0.05
)

plot_hr_from_3_pe2 = ndf_hr_from_3 |> 
  ggplot(aes(x = tend)) +
  
  # Red reference line at HR = 1
  geom_hline(yintercept = 1, color = "red", size = 1) +
  
  
  # Add CIs 
  geom_rect(
    # Here, need to adjust data frame to not have the ribbon move beyond day 60. 
    # Reason for this behavior is the construction based on tend + 1. 
    data = ndf_hr_from_3 |> dplyr::filter(!tend == 60 - 3) |>dplyr::filter(grepl("3->", transition)), 
    aes(
      xmin = tend,
      xmax = tend + 1,
      ymin = hr_lower,
      ymax = hr_upper 
    ),
    fill = plot_colors[1], 
    alpha = 0.15,
    colour = NA) +



  # Stepwise hazard ratio curve
  geom_step(aes(y = hazard_ratio), color = "black", size = 1) +
  
  # Facet by transition if you want separate panels:
  facet_wrap(~ transition, scales = "free_x", labeller = global_labeller) +
  
  # Axes labels
  labs(
    x = "Days after ICU admission",  
    y = "Hazard ratio"
  ) +

  scale_x_continuous(
    breaks = c(4, 20, 40, 60) - 3,
    labels = function(x) x + 3
  ) + 
  
  # Theme adjustments for white background + light grey grid
  theme_bw() +
  plot_settings + 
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



# 4. Figure 19, but with different plot height / width ----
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

plot_usual_df = get_plot_df(
  ndf = ndf_usual,
  mdl = mdl, 
  transitions = unique(ped$transition), 
  ci_hazard = TRUE, 
  ci_trans = TRUE, 
  nsim = 1000, 
  alpha = 0.05
)

transprobs_usual = plot_usual_df|>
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
  # dplyr::filter(icu_id == usual_icu_id) |> 
  ggplot(aes(x = tend)) +
  # geom_ribbon(aes(ymax = trans_upper, ymin = trans_lower, fill = as.factor(completed_mv_duration)), xmin = 0, xmax = Inf, alpha = 0.2) +
  geom_rect(
      aes(
        xmin = tend,
        xmax = tend + 1,
        ymin = trans_lower,
        ymax = trans_upper,
        fill = as.factor(completed_mv_duration)),      # e.g. completed MV duration
      alpha = 0.15,
      colour = NA) + 

  geom_step(
    aes(y = trans_prob, color = as.factor(completed_mv_duration), group = completed_mv_duration, lty = "Model Fit"),
    alpha = 0.7, linewidth = linesize
  ) +
  labs(
    x = "Days after ICU admission",
    y = "Transition probability",
    color = "Completed MV duration",
    fill = "Completed MV duration"
  ) +

  scale_color_manual(
    values = setNames(plot_colors, c("5", "16", "30"))
  ) +
  scale_fill_manual(
    values = setNames(plot_colors, c("5", "16", "30"))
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
  filename = paste0(plot_dir, "transprobs_usual.png"), 
  plot = transprobs_usual,
  device   = ragg::agg_png,   
  units    = save_units,
  dpi      = save_dpi     
)
