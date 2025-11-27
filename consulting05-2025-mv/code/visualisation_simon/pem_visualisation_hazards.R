library(ggplot2)



setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")



plot_dir = 'consulting05-2025-mv/images/simon/'
selected_icu_id = as.factor(2323)



### MODEL
model_filename <- "consulting05-2025-mv/code/models/dumps/model_mgcv.Rds"
mdl = readRDS(model_filename)



### DATA
patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds") |>
  dplyr::mutate(
    n_days_low_calorie_intake_d1_4 = as.factor(n_days_low_calorie_intake_d1_4),
    n_days_propofol_d1_4 = as.factor(n_days_propofol_d1_4),
    n_days_low_protein_intake_d1_4 = as.factor(n_days_low_protein_intake_d1_4),
    n_days_oral_nutrition_d1_4 = as.factor(n_days_oral_nutrition_d1_4)
  )
patient_transitions = create_model_df(
    patient_long,
    rename_mapping = list(
        "study_id" = "id", 
        "state" = "from",
        "next_state" = "to"
    )
)
ped <- create_ped_data(patient_transitions)



### SAME AS MAIN RESULT ANALYSIS, GLOBAL MEAN / MEDIAN
ndf_from_mv_yes = ped |> pammtools::make_newdata(
  icu_id = selected_icu_id,  # "usual icu id"
  transition = unique(transition),
  tend = unique(tend),
  completed_mv_duration = c(-1)
) |> 
  # Following variables are actually wrong or disrupt the data
  dplyr::select(-transition_label, -has_completed_mv) |> 
  dplyr::mutate(
    trans_1_4 = as.numeric(transition == "1->4"),
    trans_1_5 = as.numeric(transition == "1->5"),
    trans_2_1 = as.numeric(transition == "2->1"),
    trans_2_5 = as.numeric(transition == "2->5")
  ) |>
  dplyr::filter(startsWith(as.character(transition), "3"))



ndf_different_completed_mv_duration = ped |> pammtools::make_newdata(
  icu_id = selected_icu_id,  # "usual icu id"
  transition = unique(transition),
  tend = unique(tend),
  completed_mv_duration = c(2, 30) 
) |> 
  # Following variables are actually wrong or disrupt the data
  dplyr::select(-transition_label, -has_completed_mv) |> 
  dplyr::mutate(
    trans_1_4 = as.numeric(transition == "1->4"),
    trans_1_5 = as.numeric(transition == "1->5"),
    trans_2_1 = as.numeric(transition == "2->1"),
    trans_2_5 = as.numeric(transition == "2->5")
  )



### PLOTTING
transition_labels <- c(
  "1->4" = "Hospital → Hospital Discharge",
  "1->5" = "Hospital → Death",
  "2->1" = "ICU: No MV → Hospital",
  "2->5" = "ICU: No MV → Death",
  "3->2" = "ICU: MV → ICU: No MV",
  "3->5" = "ICU: MV → Death"
)



# hazards from mv:yes
plot_df_from_mv_yes = get_plot_df(
  ndf = ndf_from_mv_yes,
  mdl = mdl, 
  transitions = unique(ped$transition), 
  ci_hazard = TRUE, 
  ci_trans = FALSE,
  nsim = 1000, 
  alpha = 0.05
)

plot_haz_from_3 = ggplot(plot_df_from_mv_yes, aes(x = tend)) +

  # CI ribbons

  geom_rect(aes(xmin = tstart,
                xmax = tend,
                ymin = hazard_lower,
                ymax = hazard_upper),
            fill = "blue", 
            alpha = 0.15,
            colour = NA) +

  
  # Stepwise hazard
  geom_step(
    aes(y = hazard),
    color = "blue",
    size = 1
  ) +
  
  # Facet by transition, one plot per transition
  facet_wrap(~ transition, scales = "free_x", labeller = labeller(transition = transition_labels)) +
  
  # Axes labels
  labs(
    x = "Time",
    y = "Hazard",
    title = "Transition-Specific Hazards",
    subtitle = "Transition from ICU: MV"
  ) +
  
  # White background & light grey grid
  theme_bw() +
  theme(
    panel.grid.major = element_line(color = "grey85"),
    panel.grid.minor = element_line(color = "grey95"),
    strip.background = element_rect(fill = "white"),
    plot.title = element_text(size = 14, face = "bold"),
    legend.position = "bottom"
  )
plot_haz_from_3

ggsave(
  filename = paste0(plot_dir, "hazards_from_3.png"), 
  plot = plot_haz_from_3,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 7.5,              # inches (make this larger for more panels)
  height   = 4.8,                # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)



# hazards given different values of completed_mv_duration
plot_df_different_completed_mv_duration = get_plot_df(
  ndf = ndf_different_completed_mv_duration,
  mdl = mdl, 
  transitions = unique(ped$transition), 
  ci_hazard = TRUE, 
  ci_trans = FALSE,
  nsim = 1000, 
  alpha = 0.05
) |> dplyr::mutate(completed_mv_duration = as.factor(completed_mv_duration))



plot_haz_from_all_but_3 =  plot_df_different_completed_mv_duration |> 
  dplyr::mutate(
    transition= factor(
      transition,
      levels = c(
        "3->2",
        "2->1",
        "1->4",
        "3->5",
        "2->5",
        "1->5"
      )
    )
  ) |> 
  ggplot(aes(x = tend)) +


  # Hazards for each realisation of completed_mv_duration
  geom_step(
    aes(y = hazard, color = completed_mv_duration, group = completed_mv_duration),
    size = 1
  ) +

  # CI ribbons
  geom_rect(
    data = plot_df_different_completed_mv_duration |> dplyr::filter(!grepl("3->", transition)), 
    aes(xmin = tstart,
                xmax = tend,
                ymin = hazard_lower,
                ymax = hazard_upper,
                fill = completed_mv_duration),      # e.g. completed MV duration
            alpha = 0.15,
            colour = NA) +
  geom_step(
    data = plot_df_different_completed_mv_duration |> dplyr::filter(completed_mv_duration == 2), 
    aes(y = hazard, color = completed_mv_duration, group = completed_mv_duration),
    linetype = 2, 
    size = 1
  ) +
  
  # Facet by transition
  facet_wrap(
    ~ transition,
    scales = "free_y",
    labeller = labeller(transition = transition_labels)
  ) +
  
  labs(
    x = "Time",
    y = "Hazard",
    title = "Hazard Functions for Fixed Values of completed MV duration",
    subtitle = "Mode fit", 
    color = "Completed MV Duration",
    fill = "Completed MV Duration"
  ) +

  scale_color_manual(values = c(
    "2" = "blue",
    "30" = "red"
  )) +
  scale_fill_manual(values = c(
    "2" = "blue",
    "30" = "red"
  )) +
  
  theme_bw() +
  theme(
    panel.grid.major = element_line(color = "grey85"),
    panel.grid.minor = element_line(color = "grey95"),
    strip.background = element_rect(fill = "white"),
    plot.title = element_text(size = 14, face = "bold"),
    legend.position = "bottom"
  )
plot_haz_from_all_but_3
ggsave(
  filename = paste0(plot_dir, "plot_df_different_completed_mv_duration.png"), 
  plot = plot_haz_from_all_but_3,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 10.5,              # inches (make this larger for more panels)
  height   = 4.8,                # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)



# Add empirical comparison to plot
emp_haz = ped |> 
  dplyr::summarise(
    .by = c(transition, tend),
    n_risk_set = dplyr::n(), 
    n_events = sum(ped_status)
  ) |> 
  dplyr::mutate(emp_haz = n_events / n_risk_set)



plot_haz_compare_empirical =  plot_df_different_completed_mv_duration |> 
  dplyr::filter(completed_mv_duration == "5") |> 
  dplyr::mutate(
    transition= factor(
      transition,
      levels = c(
        "3->2",
        "2->1",
        "1->4",
        "3->5",
        "2->5",
        "1->5"
      )
    )
  ) |> 
  ggplot(aes(x = tend)) +

  # CI ribbons
  geom_rect(aes(xmin = tstart,
                xmax = tend,
                ymin = hazard_lower,
                ymax = hazard_upper,
                fill = completed_mv_duration),      # e.g. completed MV duration
            alpha = 0.1,
            colour = NA) +


  # Hazards for each realisation of completed_mv_duration
  geom_step(
    aes(y = hazard, color = completed_mv_duration, group = completed_mv_duration),
    size = 1, 
    alpha = 0.8
  ) +
  # CI ribbons
  geom_rect(
    data = plot_df_different_completed_mv_duration |> dplyr::filter(!grepl("3->", transition)), 
    aes(xmin = tstart,
                xmax = tend,
                ymin = hazard_lower,
                ymax = hazard_upper,
                fill = completed_mv_duration),      # e.g. completed MV duration
            alpha = 0.15,
            colour = NA) +
  geom_step(
    data = plot_df_different_completed_mv_duration |> dplyr::filter(completed_mv_duration == 2), 
    aes(y = hazard, color = completed_mv_duration, group = completed_mv_duration),
    linetype = 2, 
    size = 1
  ) +

  geom_step(data = emp_haz |> dplyr::filter(!grepl("3->", transition)), aes(y = emp_haz, color = "Emp. Hazard"),  linewidth = 1) + 
  
  # Facet by transition
  facet_wrap(
    ~ transition,
    scales = "free_y",
    labeller = labeller(transition = transition_labels)
  ) +
  
  labs(
    x = "Time",
    y = "Hazard",
    title = "Hazard Functions for Fixed Values of completed MV duration",
    subtitle = "Model fit evaluation", 
    color = "Completed MV Duration",
    fill = "Completed MV Duration"
  ) +

  scale_color_manual(
    name = "Fit", 
    values = c(
    "5" = "blue",
    "30" = "red",
    "Emp. Hazard" = "black"
  )) +
  scale_fill_manual(values = c(
    "5" = "blue",
    "30" = "red"
  ),
  guide = "none") +
  
  theme_bw() +
  theme(
    panel.grid.major = element_line(color = "grey85"),
    panel.grid.minor = element_line(color = "grey95"),
    strip.background = element_rect(fill = "white"),
    plot.title = element_text(size = 14, face = "bold"),
    legend.position = "bottom"
  )
plot_haz_compare_empirical

ggsave(
  filename = paste0(plot_dir, "plot_df_fit_vs_empirical.png"), 
  plot = plot_haz_compare_empirical,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 10.5,              # inches (make this larger for more panels)
  height   = 4.8,                # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)



plot_haz_from_3_vs_empirical = ggplot(plot_df_from_mv_yes, aes(x = tend)) +

  # CI ribbons

  geom_rect(aes(xmin = tstart,
                xmax = tend,
                ymin = hazard_lower,
                ymax = hazard_upper),
            fill = "blue", 
            alpha = 0.15,
            colour = NA) +

  
  # Stepwise hazard
  geom_step(
    aes(y = hazard, color = "Model"),
    size = 1
  ) +

  geom_step(data = emp_haz |> dplyr::filter(grepl("3->", transition)), aes(y = emp_haz, color = "Emp. Hazard"),  linewidth = 1) + 
  
  # Facet by transition, one plot per transition
  facet_wrap(~ transition, scales = "free_x", labeller = labeller(transition = transition_labels)) +
  
  # Axes labels
  labs(
    x = "Time",
    y = "Hazard",
    title = "Transition-Specific Hazards",
    subtitle = "Model fit evaluation"
  ) +
  scale_color_manual(
    name = "Fit", 
    values = c(
    "Model" = "blue",
    "Emp. Hazard" = "black"
  )) +
  
  # White background & light grey grid
  theme_bw() +
  theme(
    panel.grid.major = element_line(color = "grey85"),
    panel.grid.minor = element_line(color = "grey95"),
    strip.background = element_rect(fill = "white"),
    plot.title = element_text(size = 14, face = "bold"),
    legend.position = "bottom"
  )
plot_haz_from_3_vs_empirical

plot_settings = theme(
    panel.grid.major = element_line(color = "grey85"),
    panel.grid.minor = element_line(color = "grey95"),
    strip.background = element_rect(fill = "white"),
    plot.title = element_text(size = 14, face = "bold"),
    legend.position = "bottom"
  )

ggsave(
  filename = paste0(plot_dir, "hazards_from_3_vs_empirical.png"), 
  plot = plot_haz_from_3_vs_empirical,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 7.5,              # inches (make this larger for more panels)
  height   = 4.8,                # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

