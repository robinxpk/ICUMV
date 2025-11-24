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
ggplot(df_plot, aes(x = tend,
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
    x = "Time End (tend)",
    y = "Completed MV Duration",
    title = "Tensor Smooth: ti(tend, completed_mv_duration)"
  ) +

  facet_wrap(~ transition) +

  theme_minimal(base_size = 14) +
  theme(
    panel.grid = element_blank(),#element_line(color = "grey90"),
    strip.background = element_rect(fill = "white", colour = NA),
    strip.text = element_text(face = "bold"),
    legend.position = "right"
  )
