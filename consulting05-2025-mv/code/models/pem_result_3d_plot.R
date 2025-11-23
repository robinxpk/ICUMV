library(gratia)
library(ggplot2)
library(dplyr)
library(stringr)

setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")

model_filename <- "consulting05-2025-mv/code/models/dumps/model_mgcv.Rds"
mdl = readRDS(model_filename)

# ---------------------------------------------------------
# 1. Identify the tensor smooth names
# ---------------------------------------------------------
tsm <- smooths(mdl)
tsm <- tsm[grepl("ti\\(tend,completed_mv_duration", tsm)]

# ---------------------------------------------------------
# 2. Extract smooth estimates for each transition
# ---------------------------------------------------------
smooth_dfs <- purrr::map(tsm, \(sm){
  smooth_estimates(mdl, smooth = sm, n = 200) |>
    mutate(transition = sm)
})

df_plot <- bind_rows(smooth_dfs) |>
  rename(
    tend = tend,
    completed_mv_duration = completed_mv_duration,
    effect = .estimate
  )

# ---------------------------------------------------------
# 3. Plot: raster + contour lines + proper blue/white/red
# ---------------------------------------------------------
ggplot(df_plot, aes(x = tend,
                    y = completed_mv_duration,
                    fill = effect)) +

  # Continuous surface
  geom_raster(interpolate = TRUE) +

  # Contour lines (black or dark grey)
  geom_contour(aes(z = effect),
               colour = "black",
               linewidth = 0.3,
               alpha = 0.7) +

  # True blue → white → red scale
  scale_fill_gradient2(
    low  = "#2166AC",   # blue (ColorBrewer Blues 7)
    mid  = "white",
    high = "#B2182B",   # red (ColorBrewer Reds 7)
    midpoint = 0,
    name = "Effect"
  ) +

  labs(
    x = "Time End (tend)",
    y = "Completed MV Duration",
    title = "Tensor Smooth: ti(tend, completed_mv_duration)"
  ) +

  facet_wrap(~ transition) +

  theme_minimal(base_size = 14) +
  theme(
    panel.grid = element_line(color = "grey90"),
    strip.background = element_rect(fill = "white", colour = NA),
    strip.text = element_text(face = "bold"),
    legend.position = "right"
  )




