# load required packages
library(tidyverse)
library(assertthat)
library(maps)
library(viridis)
library(tibble)
library(ggrepel)
library(pammtools)
library(mgcv)
library(patchwork)
library(gratia)
library(ragg)
library(broom)
library(forcats)
library(mboost)
library(survival)
library(scales)

# load functions
source("/home/icuanalyses/consulting05-2025-mv/code/plot_helper.R")

patient <- readRDS("consulting05-2025-mv/data/patient.Rds")
patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds") |>
  dplyr::mutate(
    n_days_low_calorie_intake_d1_4 = as.factor(n_days_low_calorie_intake_d1_4),
    n_days_propofol_d1_4 = as.factor(n_days_propofol_d1_4),
    n_days_low_protein_intake_d1_4 = as.factor(n_days_low_protein_intake_d1_4),
    n_days_oral_nutrition_d1_4 = as.factor(n_days_oral_nutrition_d1_4)
  )

# define directory to save plots there
plot_dir <- "consulting05-2025-mv/images/philipp/"

### general descriptive plots ###
# location
bar_location <- ggplot(patient, aes(x = sistersite)) + 
    geom_bar() + 
    labs(
        x = "Location",
        y = "Count", 
        title = "Number of Patients from each Region"
    ) + 
    theme_minimal(
        base_size = 16
    )

bar_location

ggsave(
  filename = paste0(plot_dir, "bar_location.png"), 
  plot = bar_location,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 11,              # inches (make this larger for more panels)
  height   = 9,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

ggplot(patient, aes(x = sistersite, fill = has_died)) + 
    geom_bar() + 
    labs(
        x = "Location",
        y = "Count",
        fill = "Has died"
    ) + 
    theme_minimal()

bar_death_pct_location <- ggplot(patient, aes(x = sistersite, fill = has_died)) + 
    geom_bar(position = "fill") + 
    scale_y_continuous(labels = scales::percent) +
    labs(
        x = "Location",
        y = "Percentage",
        fill = "Has died", 
        title = "Percentage of People who died in the hospital in each region"
    ) + 
    theme_minimal(
        base_size = 16
    )

bar_death_pct_location

ggsave(
  filename = paste0(plot_dir, "bar_death_pct_location.png"), 
  plot = bar_death_pct_location,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 12,              # inches (make this larger for more panels)
  height   = 9,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

# year
ggplot(patient, aes(x = year)) + 
    geom_bar() + 
    labs(
        x = "Year",
        y = "Count"
    ) + 
    theme_minimal()

ggplot(patient, aes(x = year, fill = has_died)) + 
    geom_bar() + 
    labs(
        x = "Year",
        y = "Count",
        fill = "Has died"
    ) + 
    theme_minimal()

ggplot(patient, aes(x = year, fill = has_died)) + 
    geom_bar(position = "fill") + 
    scale_y_continuous(labels = scales::percent) +
    labs(
        x = "Year",
        y = "Percentage",
        fill = "Has died"
    ) + 
    theme_minimal()

# sex 
ggplot(patient, aes(x = sex)) + 
    geom_bar() + 
    labs(
        x = "Sex",
        y = "Count"
    ) + 
    theme_minimal()

ggplot(patient, aes(x = sex, fill = has_died)) + 
    geom_bar() + 
    labs(
        x = "Sex",
        y = "Count",
        fill = "Has died"
    ) + 
    theme_minimal()

ggplot(patient, aes(x = sex, fill = has_died)) + 
    geom_bar(position = "fill") + 
    scale_y_continuous(labels = scales::percent) +
    labs(
        x = "Sex",
        y = "Percentage",
        fill = "Has died"
    ) + 
    theme_minimal()

# age 
ggplot(patient, aes(x = age)) + 
    geom_histogram(binwidth = 5) +
    labs(
        x = "Age",
        y = "Count"
    ) + 
    theme_minimal()

ggplot(patient, aes(x = age, fill = has_died)) + 
    geom_histogram(binwidth = 5) +
    labs(
        x = "Age",
        y = "Count",
        fill = "Has died"
    ) + 
    theme_minimal()

ggplot(patient, aes(x = age, fill = has_died)) + 
    geom_histogram(binwidth = 5, position = "fill") +
    scale_y_continuous(labels = scales::percent) +
    labs(
        x = "Age",
        y = "Percentage",
        fill = "Has died"
    ) + 
    theme_minimal()

# Apache II score
ggplot(patient, aes(x = apache_score)) + 
    geom_bar() +
    labs(
        x = "Apache II score",
        y = "Count"
    ) + 
    theme_minimal()

ggplot(patient, aes(x = apache_score, fill = has_died)) + 
    geom_bar() +
    labs(
        x = "Apache II score",
        y = "Count",
        fill = "Has died"
    ) + 
    theme_minimal()

ggplot(patient, aes(x = apache_score, fill = has_died)) + 
    geom_bar(position = "fill") +
    scale_y_continuous(labels = scales::percent) +
    labs(
        x = "Apache II score",
        y = "Percentage",
        fill = "Has died"
    ) + 
    theme_minimal()

ggplot(patient, aes(x = apache_score, fill = has_died)) + 
    geom_histogram(binwidth = 5, position = "fill") +
    scale_y_continuous(labels = scales::percent) +
    labs(
        x = "Apache II score",
        y = "Percentage",
        fill = "Has died"
    ) + 
    theme_minimal()

# BMI
ggplot(patient, aes(x = bmi)) + 
    geom_histogram(binwidth = 2) +
    labs(
        x = "BMI",
        y = "Count"
    ) + 
    theme_minimal()

ggplot(patient, aes(x = bmi, fill = has_died)) + 
    geom_histogram(binwidth = 2) +
    labs(
        x = "BMI",
        y = "Count",
        fill = "Has died"
    ) + 
    theme_minimal()

ggplot(patient, aes(x = bmi, fill = has_died)) + 
    geom_histogram(binwidth = 2, position = "fill") +
    scale_y_continuous(labels = scales::percent) +
    labs(
        x = "BMI",
        y = "Percentage",
        fill = "Has died"
    ) + 
    theme_minimal()

patient |> filter(bmi <= 13) |> nrow()
patient |> filter(bmi > 70) |> nrow()

# primary diagnosis
bar_primary <- ggplot(patient, aes(x = primary_diagnosis)) + 
  geom_bar(aes(y = after_stat(count/sum(count) * 100))) + 
  scale_y_continuous(labels = label_percent(scale = 1)) +
  scale_x_discrete(labels = c(
    "respiratory" = "Respiratory", 
    "sepsis" = "Sepsis", 
    "cardio-vascular" = "Cardiovascular", 
    "orthopedic/trauma" = "Orthopedic/Trauma", 
    "gastrointestinal" = "Gastrointestinal", 
    "neurologic" = "Neurologic", 
    "metabolic" = "Metabolic", 
    "renal" = "Renal"
  )) +
  labs(
    x = "Primary Diagnosis", 
    y = "Percentage"
  ) + 
  theme_bw(
    base_size = 14
  ) +
  theme(
    panel.grid.major = element_line(color = "grey85"),
    panel.grid.minor = element_line(color = "grey95"),
    strip.background = element_rect(fill = "white"),
    plot.title = element_text(size = 14, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

bar_primary

ggsave(
  filename = paste0(plot_dir, "bar_primary.png"), 
  plot = bar_primary,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 9,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

# admission type
bar_admission <- ggplot(patient, aes(x = admission_type)) + 
  geom_bar(aes(y = after_stat(count/sum(count) * 100))) + 
  scale_y_continuous(labels = label_percent(scale = 1)) +
    scale_x_discrete(labels = c(
   "surgical elective" = "Surgical Elective", 
   "medical" = "Medical", 
   "surgical emergency" = "Surgical Emergency"
  )) +
  labs(
    x = "Admission Type", 
    y = "Percentage"
  ) + 
  theme_bw(
    base_size = 14
  ) +
  theme(
    panel.grid.major = element_line(color = "grey85"),
    panel.grid.minor = element_line(color = "grey95"),
    strip.background = element_rect(fill = "white"),
    plot.title = element_text(size = 14, face = "bold")
    #axis.text.x = element_text(angle = 45, hjust = 1)
  )

bar_admission

ggsave(
  filename = paste0(plot_dir, "bar_admission.png"), 
  plot = bar_admission,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 9,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

# death
ggplot(patient, aes(x = has_died)) + 
    geom_bar() +
    labs(
        x = "Has died",
        y = "Count"
    ) + 
    theme_minimal()



# mv bafore icu
ggplot(patient, aes(x = has_mv_before_icu)) + 
    geom_bar() +
    labs(
        x = "Is mechanically ventilatd before transfer to ICU",
        y = "Count"
    ) + 
    theme_minimal()

ggplot(patient, aes(x = has_mv_before_icu, fill = has_died)) + 
    geom_bar() +
    labs(
        x = "Is mechanically ventilatd before transfer to ICU",
        y = "Count",
        fill = "Has died"
    ) + 
    theme_minimal()

ggplot(patient, aes(x = has_mv_before_icu, fill = has_died)) + 
    geom_bar(position = "fill") +
    scale_y_continuous(labels = scales::percent) +
    labs(
        x = "Is mechanically ventilatd before transfer to ICU",
        y = "Percentage",
        fill = "Has died"
    ) + 
    theme_minimal()

### time spent in icu ###
patient |> dplyr::pull(icu_days) |> mean()

ggplot(patient) + 
    geom_density(aes(x = icu_days)) + 
    geom_vline(aes(xintercept = mean(icu_days)),color = "red", linetype = "dashed", size=1) + 
    labs(
        x = "Days in the ICU",
        y = "Density"
    ) +  
    theme_minimal() 

ggplot(patient, aes(x = icu_days)) + 
    geom_bar() + 
    labs(
        x = "Days in the ICU",
        y = "Count"
    ) + 
    theme_minimal()

ggplot(patient, aes(x = icu_days, fill = has_died)) +
    geom_bar() +
    labs(
        x = "Days in the ICU",
        y = "Count",
        fill = "Has died"
    ) + 
    theme_minimal()

ggplot(patient, aes(x = icu_days, fill = has_died)) +
    geom_bar(position = "fill") +
    scale_y_continuous(labels = scales::percent) +
    labs(
        x = "Days in the ICU",
        y = "Percentage",
        fill = "Has died"
    ) +
    theme_minimal()

ggplot(patient, aes(x = has_died, y = icu_days))+
    geom_boxplot() +
    labs(
        x = "Has died",
        y = "Days in the ICU"
    ) +
    theme_minimal()


### time spent in hospital after icu admission
patient |> dplyr::pull(hospital_days) |> mean()

ggplot(patient) + 
    geom_density(aes(x = hospital_days)) + 
    geom_vline(aes(xintercept = mean(hospital_days)),color = "red", linetype = "dashed", size=1) + 
    labs(
        x = "Days in the hospital after ICU admission",
        y = "Density"
    ) +  
    theme_minimal()

# hospital_days_uncensored removed from dataset
#ggplot(patient) + 
#    geom_density(aes(x = hospital_days_uncensored)) + 
#    geom_vline(aes(xintercept = mean(hospital_days_uncensored)),color = "red", linetype = "dashed", size=1) + 
#    xlab("Days in the hospital after ICU andmission") + 
#    theme_minimal()

ggplot(patient |> filter(!censored), aes(x = hospital_days)) +
    geom_bar() +
    labs(
        x = "Days in the hospital after ICU admission",
        y = "Count"
    ) + 
    theme_minimal()

ggplot(patient, aes(x = hospital_days, fill = has_died)) +
    geom_bar() +
    labs(
        x = "Days in the hospital after ICU admission",
        y = "Count",
        fill = "Has died"
    ) + 
    theme_minimal()

ggplot(patient, aes(x = hospital_days, fill = has_died)) +
    geom_bar(position = "fill") +
    scale_y_continuous(labels = scales::percent) +
    labs(
        x = "Days in the hospital after ICU andmission",
        y = "Percentage",
        fill = "Has died"
    ) +
    theme_minimal()

ggplot(patient, aes(x = has_died, y = hospital_days))+
    geom_boxplot() +
    labs(
        x = "Has died",
        y = "Days in the hospital after ICU andmission"
    ) +
    theme_minimal()

### time being mechanically ventilated ###
patient |> dplyr::pull(mv_duration) |> mean()

ggplot(patient) + geom_density(aes(x = mv_duration)) + 
    geom_vline(aes(xintercept = mean(mv_duration)),color = "red", linetype = "dashed", size=1) + 
    labs(
        x = "Days mechanically ventilated",
        y = "Density"
    ) + 
    theme_minimal() 

bar_mv <- ggplot(patient, aes(x = mv_duration)) +
    geom_bar() + 
    labs(
        x = "Days mechanically ventilated",
        y = "Count", 
        title = "Number of patients who recieved MV for a certain number of days"
    ) + 
    theme_minimal(
        base_size = 16
    )

bar_mv

ggsave(
  filename = paste0(plot_dir, "bar_mv.png"), 
  plot = bar_mv,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 15,              # inches (make this larger for more panels)
  height   = 6,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

bar_mv_mean <- ggplot(patient, aes(x = mv_duration)) +
    geom_bar() + 
    geom_vline(aes(xintercept = mean(mv_duration)),color = "red", linetype = "dashed", size=1) +
    labs(
        x = "Days mechanically ventilated",
        y = "Count", 
        title = "Number of patients who recieved MV for a certain number of days"
    ) + 
    theme_minimal(
        base_size = 14
    ) + theme(
    panel.grid.major = element_line(color = "grey85"),
    panel.grid.minor = element_line(color = "grey95"),
    strip.background = element_rect(fill = "white"),
    plot.title = element_text(size = 14, face = "bold"),
    legend.position = "bottom"
  )

bar_mv_mean

ggsave(
  filename = paste0(plot_dir, "bar_mv_mean.png"), 
  plot = bar_mv_mean,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 10.5,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

ggplot(patient, aes(x = mv_duration, fill = has_died)) + 
    geom_bar() + 
    labs(
        x = "Days mechanically ventilated",
        y = "Count",
        fill = "Has died"
    ) + 
    theme_minimal()

bar_mv_death <- ggplot(patient, aes(x = mv_duration, fill = has_died)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = "Days mechanically ventilated",
    y = "Percentage",
    fill = "Has died", 
    title = "Death rate by MV duration"
  ) +
  theme_minimal(
    base_size = 16
  )

bar_mv_death

ggsave(
  filename = paste0(plot_dir, "bar_mv_death.png"), 
  plot = bar_mv_death,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 15,              # inches (make this larger for more panels)
  height   = 6,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

ggplot(patient, aes(x = mv_duration, fill = has_died)) +
  geom_histogram(binwidth = 3, position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = "Days mechanically ventilated",
    y = "Percentage",
    fill = "Has died"
  ) +
  theme_minimal()

ggplot(patient, aes(x = has_died, y = mv_duration))+
    geom_boxplot() +
    labs(
        x = "Has died",
        y = "Days mechanically ventilated"
    ) +
    theme_minimal()

cor(patient$mv_duration, patient$has_died)

#####################################################
### Variable descriptions from the study protocol ###
#####################################################

describe_var(df = patient, column = "age")
describe_var(patient, "apache_score")
describe_var(patient, "bmi")
describe_var(patient, "mv_duration")

describe_var(patient, "sex", type = 2)
describe_var(patient, "admission_type", type = 2)
describe_var(patient, "primary_diagnosis", type = 2)
describe_var(patient, "year", type = 2)

# n_days... variables only included in patient_long but not time varying
# -> reduce patient_long to one observation per patient to describe these variables
patient_long_reduced <- patient_long[!duplicated(patient_long$study_id), ]

describe_var(patient_long_reduced, "n_days_oral_nutrition_d1_4", type = 2) 
describe_var(patient_long_reduced, "n_days_low_protein_intake_d1_4", type = 2)
describe_var(patient_long_reduced, "n_days_low_calorie_intake_d1_4", type = 2)
describe_var(patient_long_reduced, "n_days_propofol_d1_4", type = 2)

###############################
### Geographic distribution ###
###############################

### patients per country ###
country_counts <- patient |> 
    group_by(country_id) |> 
    summarise(measure = n())

create_map(
    data = country_counts, 
    title = "Number of Patients per Country", 
    legend_title = "Patients"
)

map_smooth <- create_map(
    data = country_counts, 
    title = "Number of Patients per Country", 
    legend_title = "Patients"
)

map_smooth

ggsave(
  filename = paste0(plot_dir, "map_smooth.png"), 
  plot = map_smooth,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 9,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

map_patients <- create_map(
    data = country_counts, 
    title = "Number of Patients per Country", 
    legend_title = "Patients", 
    discrete = TRUE, 
    breaks = c(1, 50, 250, 1000, 2500, 4000, Inf)
)

map_patients

ggsave(
  filename = paste0(plot_dir, "map_patients.png"), 
  plot = map_patients,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 9,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

## one plot for each year
# 2007
country_counts_07 <- patient |> filter(year == "2007") |> 
    dplyr::group_by(country_id) |> 
    dplyr::summarise(measure = n())

create_map(
    data = country_counts_07, 
    title = "Number of Patients per Country in 2007", 
    legend_title = "Patients", 
    fill_limits = c(0, 1200)
)

create_map(
    data = country_counts_07, 
    title = "Number of Patients per Country in 2007", 
    legend_title = "Patients", 
    discrete = TRUE, 
    breaks = c(0, 25, 100, 200, 500, 800, Inf)
)

# 2008
country_counts_08 <- patient |> filter(year == "2008") |> 
    group_by(country_id) |> 
    summarise(measure = n())

create_map(
    data = country_counts_08, 
    title = "Number of Patients per Country in 2008", 
    legend_title = "Patients", 
    fill_limits = c(0, 1200)
)

create_map(
    data = country_counts_08, 
    title = "Number of Patients per Country in 2008", 
    legend_title = "Patients", 
    discrete = TRUE, 
    breaks = c(0, 25, 100, 200, 500, 800, Inf)
)

# 2009
country_counts_09 <- patient |> filter(year == "2009") |> 
    group_by(country_id) |> 
    summarise(measure = n())

create_map(
    data = country_counts_09, 
    title = "Number of Patients per Country in 2009", 
    legend_title = "Patients", 
    fill_limits = c(0, 1200)
)

create_map(
    data = country_counts_09, 
    title = "Number of Patients per Country in 2009", 
    legend_title = "Patients", 
    discrete = TRUE, 
    breaks = c(0, 25, 100, 200, 500, 800, Inf)
)

# 2011
country_counts_11 <- patient |> filter(year == "2011") |> 
    group_by(country_id) |> 
    summarise(measure = n())

create_map(
    data = country_counts_11, 
    title = "Number of Patients per Country in 2011", 
    legend_title = "Patients", 
    fill_limits = c(0, 1200)
)

create_map(
    data = country_counts_11, 
    title = "Number of Patients per Country in 2011", 
    legend_title = "Patients", 
    discrete = TRUE, 
    breaks = c(0, 25, 100, 200, 500, 800, Inf)
)

# 2013
country_counts_13 <- patient |> filter(year == "2013") |> 
    group_by(country_id) |> 
    summarise(measure = n())

create_map(
    data = country_counts_13, 
    title = "Number of Patients per Country in 2013", 
    legend_title = "Patients", 
    fill_limits = c(0, 1200)
)

create_map(
    data = country_counts_13, 
    title = "Number of Patients per Country in 2013", 
    legend_title = "Patients", 
    discrete = TRUE, 
    breaks = c(0, 25, 100, 200, 500, 800, Inf)
)

# 2014
country_counts_14 <- patient |> filter(year == "2014") |> 
    group_by(country_id) |> 
    summarise(measure = n())

create_map(
    data = country_counts_14, 
    title = "Number of Patients per Country in 2014", 
    legend_title = "Patients", 
    fill_limits = c(0, 1200)
)

create_map(
    data = country_counts_14, 
    title = "Number of Patients per Country in 2014", 
    legend_title = "Patients", 
    discrete = TRUE, 
    breaks = c(0, 25, 100, 200, 500, 800, Inf)
)

### mortality rate ###
country_mortality_rate <- patient |>
    group_by(country_id) |>
    summarise(measure = mean(has_died, na.rm = TRUE))

create_map(
  data = country_mortality_rate,
  title = "Mortality Rate per Country",
  legend_title = "Mortality Rate", 
  fill_limits = c(0,0.6)
)

## One plot for each year
# 2007
country_mortality_rate_07 <- patient |> filter(year == "2007") |>
    group_by(country_id) |>
    summarise(measure = mean(has_died, na.rm = TRUE))

create_map(
  data = country_mortality_rate_07,
  title = "Mortality Rate per Country in 2007",
  legend_title = "Mortality Rate", 
  fill_limits = c(0,0.6)
)

# 2008
country_mortality_rate_08 <- patient |> filter(year == "2008") |>
    group_by(country_id) |>
    summarise(measure = mean(has_died, na.rm = TRUE))

create_map(
  data = country_mortality_rate_08,
  title = "Mortality Rate per Country in 2008",
  legend_title = "Mortality Rate", 
  fill_limits = c(0,0.6)
)

# 2009
country_mortality_rate_09 <- patient |> filter(year == "2009") |>
    group_by(country_id) |>
    summarise(measure = mean(has_died, na.rm = TRUE))

create_map(
  data = country_mortality_rate_09,
  title = "Mortality Rate per Country in 2009",
  legend_title = "Mortality Rate", 
  fill_limits = c(0,0.6)
)

# 2011
country_mortality_rate_11 <- patient |> filter(year == "2011") |>
    group_by(country_id) |>
    summarise(measure = mean(has_died, na.rm = TRUE))

create_map(
  data = country_mortality_rate_11,
  title = "Mortality Rate per Country in 2011",
  legend_title = "Mortality Rate", 
  fill_limits = c(0,0.6)
)

# 2013
country_mortality_rate_13 <- patient |> filter(year == "2013") |>
    group_by(country_id) |>
    summarise(measure = mean(has_died, na.rm = TRUE))

create_map(
  data = country_mortality_rate_13,
  title = "Mortality Rate per Country in 2013",
  legend_title = "Mortality Rate", 
  fill_limits = c(0,0.6)
)

# 2014
country_mortality_rate_14 <- patient |> filter(year == "2014") |>
    group_by(country_id) |>
    summarise(measure = mean(has_died, na.rm = TRUE))

create_map(
  data = country_mortality_rate_14,
  title = "Mortality Rate per Country in 2014",
  legend_title = "Mortality Rate", 
  fill_limits = c(0,0.6)
)

## one plot per admission type ##
# surgical elective
country_mr_elective <- patient |> filter(admission_type == "surgical elective") |>
    group_by(country_id) |>
    summarise(measure = mean(has_died, na.rm = TRUE))

create_map(
  data = country_mr_elective,
  title = "Mortality Rate per Country for Patients with the 'surgical elective' admission type",
  legend_title = "Mortality Rate"
)

# medical
country_mr_medical <- patient |> filter(admission_type == "medical") |>
    group_by(country_id) |>
    summarise(measure = mean(has_died, na.rm = TRUE))

create_map(
  data = country_mr_medical,
  title = "Mortality Rate per Country for Patients with the 'medical' admission type",
  legend_title = "Mortality Rate"
)

# surgical emergency
country_mr_emergency <- patient |> filter(admission_type == "surgical emergency") |>
    group_by(country_id) |>
    summarise(measure = mean(has_died, na.rm = TRUE))

create_map(
  data = country_mr_emergency,
  title = "Mortality Rate per Country for Patients with the 'surgical emergency' admission type",
  legend_title = "Mortality Rate"
)

### mv duration ###
country_mv_duration <- patient |> 
    group_by(country_id) |> 
    summarise(measure = mean(mv_duration, na.rm = TRUE))

create_map(
  data = country_mv_duration,
  title = "Average MV Duration per Country in Days",
  legend_title = "MV Duration"
)

## One plot for each year
# 2007
country_mv_duration_07 <- patient |> filter(year == "2007") |>
    group_by(country_id) |> 
    summarise(measure = mean(mv_duration, na.rm = TRUE))

create_map(
  data = country_mv_duration_07,
  title = "Average MV Duration per Country in Days in 2007",
  legend_title = "MV Duration"
)

# 2008
country_mv_duration_08 <- patient |> filter(year == "2008") |>
    group_by(country_id) |> 
    summarise(measure = mean(mv_duration, na.rm = TRUE))

create_map(
  data = country_mv_duration_08,
  title = "Average MV Duration per Country in Days in 2008",
  legend_title = "MV Duration"
)

# 2009
country_mv_duration_09 <- patient |> filter(year == "2009") |>
    group_by(country_id) |> 
    summarise(measure = mean(mv_duration, na.rm = TRUE))

create_map(
  data = country_mv_duration_09,
  title = "Average MV Duration per Country in Days in 2009",
  legend_title = "MV Duration"
)

# 2011
country_mv_duration_11 <- patient |> filter(year == "2011") |>
    group_by(country_id) |> 
    summarise(measure = mean(mv_duration, na.rm = TRUE))

create_map(
  data = country_mv_duration_11,
  title = "Average MV Duration per Country in Days in 2011",
  legend_title = "MV Duration"
)

# 2013
country_mv_duration_13 <- patient |> filter(year == "2013") |>
    group_by(country_id) |> 
    summarise(measure = mean(mv_duration, na.rm = TRUE))

create_map(
  data = country_mv_duration_13,
  title = "Average MV Duration per Country in Days in 2013",
  legend_title = "MV Duration"
)

# 2014
country_mv_duration_14 <- patient |> filter(year == "2014") |>
    group_by(country_id) |> 
    summarise(measure = mean(mv_duration, na.rm = TRUE))

create_map(
  data = country_mv_duration_14,
  title = "Average MV Duration per Country in Days in 2014",
  legend_title = "MV Duration"
)

### Age ###
country_age <- patient |> 
    group_by(country_id) |> 
    summarise(measure = mean(age))

create_map(
  data = country_age,
  title = "Average Age of Patients per Country",
  legend_title = "Age"
)

### apache 2 ###
country_apache <- patient |> 
    group_by(country_id) |> 
    summarise(measure = mean(apache_score))

create_map(
  data = country_apache,
  title = "Average Apache II Score of Patients per Country",
  legend_title = "Apache II Score"
)

### BMI ###
country_bmi <- patient |> 
    group_by(country_id) |> 
    summarise(measure = mean(bmi))

create_map(
  data = country_bmi,
  title = "Average BMI of Patients per Country",
  legend_title = "BMI"
)

### get country distribution in original data before exclusions
patient_sas <- haven::read_sas("sasdata/patientinfo.sas7bdat", encoding = "latin1")
icu_sas <- haven::read_sas("sasdata/icuinfo.sas7bdat", encoding = "latin1")

patient_country <- patient_sas |>
  left_join(icu_sas |> select(icuid, countryid), 
            by = "icuid")

patient_country$countryid <- as.character(patient_country$countryid)

patient_country <- patient_country |> mutate(country_id = case_when(
    countryid == "1" ~ "Australia", 
    countryid == "2" ~ "New Zealand", 
    countryid == "3" ~ "Canada", 
    countryid == "4" ~ "USA", 
    countryid == "5" ~ "UK", 
    countryid == "6" ~ "Ireland", 
    countryid == "7" ~ "Portugal", 
    countryid == "8" ~ "Italy", 
    countryid == "9" ~ "South Africa", 
    countryid == "10" ~ "China", 
    countryid == "11" ~ "Taiwan", 
    countryid == "12" ~ "India", 
    countryid == "13" ~ "Brazil", 
    countryid == "14" ~ "Colombia", 
    countryid == "15" ~ "Mexico", 
    countryid == "16" ~ "Paraguay", 
    countryid == "17" ~ "Peru", 
    countryid == "18" ~ "Venezuela", 
    countryid == "19" ~ "Austria", 
    countryid == "20" ~ "Belgium", 
    countryid == "21" ~ "Czech Republic", 
    countryid == "22" ~ "Indonesia", 
    countryid == "23" ~ "Malaysia", 
    countryid == "24" ~ "Saudi Arabia", 
    countryid == "25" ~ "Slovenia", 
    countryid == "26" ~ "Spain", 
    countryid == "27" ~ "Swedwn", 
    countryid == "28" ~ "Thailand", 
    countryid == "29" ~ "United Arab Emirates", 
    countryid == "30" ~ "Uruguay", 
    countryid == "31" ~ "Netherlands", 
    countryid == "32" ~ "Norway", 
    countryid == "33" ~ "Japan", 
    countryid == "34" ~ "Switzerland", 
    countryid == "35" ~ "Singapore", 
    countryid == "36" ~ "Iran", 
    countryid == "37" ~ "France", 
    countryid == "38" ~ "Argentina", 
    countryid == "39" ~ "Chile", 
    countryid == "40" ~ "El Salvador", 
    countryid == "41" ~ "Philippines", 
    countryid == "42" ~ "Puerto Rico", 
    countryid == "43" ~ "Turkey"
))

country_counts_orig <- patient_country |> 
    group_by(country_id) |> 
    summarise(measure = n())

map_orig <- create_map(
    data = country_counts_orig, 
    title = "Number of Patients per Country in Original Dataset", 
    legend_title = "Patients"
)

map_orig

ggsave(
  filename = paste0(plot_dir, "map_orig.png"), 
  plot = map_orig,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 9,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

####################
### Scatterplots ###
####################

# mv duration, mortality rate
mvd_mr <- patient |>
summarise(
    .by = country_id, 
    mv_duration = mean(mv_duration), 
    mortality_rate = mean(has_died), 
    n = n()
)

create_scatterplot(
    data = mvd_mr, 
    x_label = "Average MV Duration", 
    y_label = "Mortality Rate", 
    size_label = "Patients"
)

# bmi, mortality rate
bmi_mr <- patient |> 
summarise(
    .by = country_id, 
    bmi = mean(bmi), 
    mortality_rate = mean(has_died), 
    n = n()
)

create_scatterplot(
    data = bmi_mr, 
    x_label = "Average BMI", 
    y_label = "Mortality Rate", 
    size_label = "Patients"
)

# apache, mortality rate
apa_mr <- patient |> 
summarise(
    .by = country_id, 
    apache = mean(apache_score), 
    mortality_rate = mean(has_died), 
    n = n()
)

create_scatterplot(
    data = apa_mr, 
    x_label = "Average Apache II Score", 
    y_label = "Mortality Rate", 
    size_label = "Patients"
)

# hospital beds, mortality rate
beds_mr <- patient |> 
summarise(
    .by = country_id, 
    beds = mean(hospital_beds), 
    mortality_rate = mean(has_died), 
    n = n()
)

create_scatterplot(
    data = beds_mr, 
    x_label = "Average Number of Beds in the ICU", 
    y_label = "Mortality Rate", 
    size_label = "Patients"
)

# age, mortality rate
age_mr <- patient |> 
summarise(
    .by = country_id, 
    age = mean(age), 
    mortality_rate = mean(has_died), 
    n = n()
)

create_scatterplot(
    data = age_mr, 
    x_label = "Average Age", 
    y_label = "Mortality Rate", 
    size_label = "Patients"
)

## include color
# mv duration, bmi, mr
mv_bmi_mr <- patient |> 
summarise(
    .by = country_id, 
    mv = mean(mv_duration), 
    mortality_rate = mean(has_died), 
    n = n(), 
    bmi = mean(bmi), 
)

create_scatterplot(
    data = mv_bmi_mr, 
    x_label = "Average MV Duration", 
    y_label = "Mortality Rate", 
    size_label = "Patients", 
    color_label = "BMI"
)




#############################
### events per transition ###
#############################

# Load functions

setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")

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

ped |> filter(ped_status == 1) |> pull(transition_label) |> table()
patient_transitions |> pull(transition) |> table()

ped_events <- ped |> filter(ped_status == 1)

bar_events <- ggplot(ped_events, aes(x = transition)) + 
    geom_bar() + 
    labs(
        x = "Transition",
        y = "Count", 
        title = "Number of Events in each Transition"
    ) + 
    theme_minimal(
        base_size = 16
    )

bar_events

######################
### random effects ###
######################

#plot_dir = "consulting05-2025-mv/code/models/dumps/"
#baseline_filename <- "consulting05-2025-mv/code/models/dumps/baseline_model.Rds"
#model_mgcv_filename <- "consulting05-2025-mv/code/models/dumps/model_mgcv.Rds"

#mdl_base <- readRDS(baseline_filename)
#mdl_mgcv <- readRDS(model_mgcv_filename)

#print(mdl_mgcv)

# Extract random effects using gratia
#re_country <- gratia::smooth_estimates(mdl_mgcv, select = "country_id", partial_match = TRUE)
#re_icu <- gratia::smooth_estimates(mdl_mgcv, select = "icu_id", partial_match = TRUE)

# Get transition names from the model
#transitions <- levels(ped$transition)

# Prepare data for plot 1: Separate random effects per transition
#plot1_data <- bind_rows(
  # Country random effects
#  re_country %>%
#    mutate(effect_type = "country_id") %>%
#    select(transition, country_id, est = .estimate, effect_type),
#  
  # ICU random effects  
#  re_icu %>%
#    mutate(effect_type = "icu_id") %>%
#    select(transition, icu_id, est = .estimate, effect_type)
#) %>%
#  filter(transition %in% transitions)
#
# Convert to hazards (inverse logit)
#plot1_data$prob <- plogis(plot1_data$est)

# Plot 1: Separate boxplots for country and ICU random effects per transition
#p1 <- ggplot(plot1_data, aes(x = effect_type, y = prob, fill = effect_type)) +
#  geom_boxplot(alpha = 0.7) +
#  facet_wrap(~ transition, scales = "free_y") +
#  labs(title = "Random Effects by Transition",
#       x = "Random Effect Type",
#       y = "Hazards") +
#  theme_minimal() +
#  theme(legend.position = "none")

#print(p1)

# Prepare data for plot 2: Combined random effects
# We need to match country and ICU effects and sum them

# Create mapping between ICU and country from original data
#icu_country_map <- ped %>%
#  select(icu_id, country_id) %>%
#  distinct()

# Create combined effects data
#combined_effects <- data.frame()

#for(trans in transitions) {
  # Get country effects for this transition
#  country_eff <- re_country %>%
#    filter(transition == trans) %>%
#    select(country_id, country_est = .estimate)
#  
  # Get ICU effects for this transition
#  icu_eff <- re_icu %>%
#    filter(transition == trans) %>%
#    select(icu_id, icu_est = .estimate)
#  
#  if(nrow(country_eff) > 0 & nrow(icu_eff) > 0) {
#    combined_trans <- icu_eff %>%
#      left_join(icu_country_map, by = "icu_id") %>%
#      left_join(country_eff, by = "country_id") %>%
#      mutate(combined_est = icu_est + country_est,
#             combined_prob = plogis(combined_est),
#             transition = trans)
#    
#    combined_effects <- bind_rows(combined_effects, combined_trans)
#  }
#}

# Remove any rows with NA values (where ICU-country mapping wasn't found)
#combined_effects <- combined_effects %>%
#  filter(!is.na(combined_est))

# Plot 2: Combined random effects per transition
#p2 <- ggplot(combined_effects, aes(x = transition, y = combined_prob, fill = transition)) +
#  geom_boxplot(alpha = 0.7) +
#  labs(title = "Combined Random Effects by Transition",
#       x = "Transition",
#       y = "Hazards") +
#  theme_minimal() +
#  theme(axis.text.x = element_text(angle = 45, hjust = 1),
#        legend.position = "none")

#print(p2)


############################
### patient journey plot ###
############################

# plot a patients journey through the different states over time. 
# optionally with a colored line to indicate the completed mv duration value

plot_patient_journey(patient, id = "2007_10001")
plot_patient_journey(patient, id = "2007_10003", color_mv = TRUE)
plot_patient_journey(patient, id = "2007_10106", color_mv = TRUE)

journey_color <- plot_patient_journey(patient, id = "2007_10003", color_mv = TRUE)

ggsave(
  filename = paste0(plot_dir, "journey_color.png"), 
  plot = journey_color,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 9,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)



#####################
### errorbar plot ###
#####################

# plot the fixed effects of all categorical confounders in our model

model_mgcv_filename <- "consulting05-2025-mv/code/models/dumps/model_mgcv.Rds"
mdl <- readRDS(model_mgcv_filename)

summary(mdl)

str(patient_long$sex)

# confounders of interest 
confounders <- c(
  "n_days_oral_nutrition_d1_4",
  "n_days_low_protein_intake_d1_4",
  "n_days_low_calorie_intake_d1_4",
  "n_days_propofol_d1_4",
  "year",
  "primary_diagnosis",
  "admission_type",
  "sex"
)

fe_plot <- error_bar_plot(mdl, confounders)
fe_plot

ggsave(
  filename = paste0(plot_dir, "fe_plot.png"), 
  plot = fe_plot,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 10.5,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)


#############################################
### pem visualization trans probabilities ###
#############################################

setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")

# first plot transition probavilities from the ICU: MV state

### MODEL
model_filename <- "consulting05-2025-mv/code/models/dumps/model_mgcv.Rds"
mdl <- readRDS(model_filename)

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
  icu_id = as.factor(1577),  # "usual icu id"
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
  icu_id = as.factor(1577),  # "usual icu id"
  transition = unique(transition),
  tend = unique(tend),
  completed_mv_duration = c(5, 30) 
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
  "3->2" = "ICU: MV → ICU: No MV",
  "2->1" = "ICU: No MV → Hospital",
  "1->4" = "Hospital → Hospital Discharge",
  "3->5" = "ICU: MV → Death", 
  "2->5" = "ICU: No MV → Death",
  "1->5" = "Hospital → Death"
)



# transition probabilities from mv:yes
plot_df_from_mv_yes_prob = get_plot_df(
  ndf = ndf_from_mv_yes,
  mdl = mdl, 
  transitions = unique(ped$transition), 
  ci_hazard = FALSE, 
  ci_trans = TRUE,
  # nsim = 1000, 
  nsim = 10, 
  alpha = 0.05
)

trans_prob_mv_yes <- ggplot(plot_df_from_mv_yes_prob, aes(x = tend, y = trans_prob)) +

  # Shaded confidence interval
  geom_ribbon(aes(ymin = trans_lower, ymax = trans_upper), fill = "blue", alpha = 0.1) +
  
  # Stepwise hazard
  geom_step(color = "blue", size = 1) +

  # Confidence interval (optional; will work once columns exist)
  #geom_step(aes(y = trans_lower), linetype = "dotted", color = "black") +
  #geom_step(aes(y = trans_upper), linetype = "dotted", color = "black") +
  
  # Facet by transition, one plot per transition
  facet_wrap(~ transition, scales = "free_x", labeller = labeller(transition = transition_labels)) +
  
  # Axes labels
  labs(
    x = "Time",
    y = "Transition Probability",
    title = "Transition Probabilities from ICU: MV"
  ) +
  
  # White background & light grey grid
  theme_bw(
    base_size = 14
  ) +
  theme(
    panel.grid.major = element_line(color = "grey85"),
    panel.grid.minor = element_line(color = "grey95"),
    strip.background = element_rect(fill = "white"),
    plot.title = element_text(size = 14, face = "bold"),
    legend.position = "bottom"
  )

trans_prob_mv_yes

ggsave(
  filename = paste0(plot_dir, "trans_prob_mv_yes.png"), 
  plot = trans_prob_mv_yes,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 10.5,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

# plot transition probabilitites for all transitions for completed mv duration of 5 and 30

# trans probs given different values of completed_mv_duration
plot_df_different_completed_mv_duration_prob = get_plot_df(
  ndf = ndf_different_completed_mv_duration,
  mdl = mdl, 
  transitions = unique(ped$transition), 
  ci_hazard = FALSE, 
  ci_trans = TRUE,
  # nsim = 1000, 
  nsim = 10, 
  alpha = 0.05
) |> dplyr::mutate(completed_mv_duration = as.factor(completed_mv_duration))

# Convert transition to factor with specific order
plot_df_different_completed_mv_duration_prob <- plot_df_different_completed_mv_duration_prob |> 
  dplyr::mutate(
    transition = factor(
      transition, 
      levels = names(transition_labels)  # This sets the order
    )
  )

trans_prob_line <- ggplot(plot_df_different_completed_mv_duration_prob, aes(x = tend)) +

  # Shaded confidence interval per group
  geom_ribbon(
    aes(ymin = trans_lower, ymax = trans_upper, fill = completed_mv_duration, group = completed_mv_duration),
    alpha = 0.1
  ) +
  
  # Hazards for each realisation of completed_mv_duration
  geom_step(
    aes(y = trans_prob, color = completed_mv_duration, group = completed_mv_duration),
    size = 1
  ) +
  
  # CI (uses same color, dotted line)
  #geom_step(
  #  aes(y = trans_lower, color = completed_mv_duration, group = completed_mv_duration),
  #  linetype = "dotted"
  #) +
  #geom_step(
  #  aes(y = trans_upper, color = completed_mv_duration, group = completed_mv_duration),
  #  linetype = "dotted"
  #) +
  
  # Facet by transition
  facet_wrap(
    ~ transition,
    scales = "free_y",
    labeller = labeller(transition = transition_labels)
  ) +
  
  labs(
    x = "Time",
    y = "Transition Probability",
    title = "Transition Probabilities for Fixed Values of completed_mv_duration",
    color = "completed_mv_duration", 
  ) +

  scale_color_manual(values = c(
    "5" = "blue",
    "30" = "red"
  ), name = "Completed MV Duration") +
  
  scale_fill_manual(values = c(
    "5" = "blue",
    "30" = "red"
  ), name = "Completed MV Duration") +

  theme_bw(
    base_size = 14
  ) +
  theme(
    panel.grid.major = element_line(color = "grey85"),
    panel.grid.minor = element_line(color = "grey95"),
    strip.background = element_rect(fill = "white"),
    plot.title = element_text(size = 14, face = "bold"),
    legend.position = "bottom"
  )

trans_prob_line

ggsave(
  filename = paste0(plot_dir, "trans_prob_line.png"), 
  plot = trans_prob_line,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 10.5,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)


###########################################
### patient journey sesitivity analysis ###
###########################################

# another patient journey plot highlighting the changes we made for the sensitivity analysis

plot_sens_ana_changes(patient, "2007_11703")

journey_sens <- plot_sens_ana_changes(patient, "2007_10014")

ggsave(
  filename = paste0(plot_dir, "journey_sens.png"), 
  plot = journey_sens,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 9,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)



#########################
### plot smooth terms ###
#########################

model_filename <- "consulting05-2025-mv/code/models/dumps/model_mgcv.Rds"
mdl <- readRDS(model_filename)

summary(mdl)



### plot only one term ###


# plots one smooth term

test_single <- plot_single_term(mdl, "ti(completed_mv_duration):trans_2_5")

ggsave(
  filename = paste0(plot_dir, "test_single.png"), 
  plot = test_single,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 10.5,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)


### plot all together ###
# plots all transition specific smooth terms of one covariate

plot_msm_smooth(mdl, variable = "age", type = "smooth")
plot_msm_smooth(mdl, variable = "completed_mv_duration", type = "ti")
plot_msm_smooth(mdl, variable = "tend", type = "ti")

smooth_mv_duration <- plot_msm_smooth(mdl, variable = "completed_mv_duration", label = "Completed MV Duration", type = "ti")

ggsave(
  filename = paste0(plot_dir, "smooth_mv_duration.png"), 
  plot = smooth_mv_duration,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 10.5,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

smooth_age <- plot_msm_smooth(mdl, variable = "age", label = "Age", type = "smooth")

ggsave(
  filename = paste0(plot_dir, "smooth_age.png"), 
  plot = smooth_age,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 10.5,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

smooth_apache <- plot_msm_smooth(mdl, variable = "apache_score", label = "Apache II Score", type = "smooth")

ggsave(
  filename = paste0(plot_dir, "smooth_apache.png"), 
  plot = smooth_apache,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 10.5,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

smooth_bmi <- plot_msm_smooth(mdl, variable = "bmi", label = "BMI", type = "smooth")

ggsave(
  filename = paste0(plot_dir, "smooth_bmi.png"), 
  plot = smooth_bmi,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 10.5,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

smooth_tend <- plot_msm_smooth(mdl, variable = "tend", label = "Time", type = "ti")

ggsave(
  filename = paste0(plot_dir, "smooth_tend.png"), 
  plot = smooth_tend,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 10.5,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)


#####################################
### tensor interaction slice plot ###
#####################################
model_mgcv_filename <- "consulting05-2025-mv/code/models/dumps/model_mgcv.Rds"
mdl <- readRDS(model_mgcv_filename)


tensor_slice_5 <- tensor_slice_plot(mdl, mv_duration_value = 5)
tensor_slice_5

ggsave(
  filename = paste0(plot_dir, "tensor_slice_5.png"), 
  plot = tensor_slice_5,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 9,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

tensor_slice_10 <- tensor_slice_plot(mdl, mv_duration_value = 10)
tensor_slice_10

ggsave(
  filename = paste0(plot_dir, "tensor_slice_10.png"), 
  plot = tensor_slice_10,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 9,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

tensor_slice_15 <- tensor_slice_plot(mdl, mv_duration_value = 15)
tensor_slice_15

ggsave(
  filename = paste0(plot_dir, "tensor_slice_15.png"), 
  plot = tensor_slice_15,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 9,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

tensor_slice_20 <- tensor_slice_plot(mdl, mv_duration_value = 20)
tensor_slice_20

ggsave(
  filename = paste0(plot_dir, "tensor_slice_20.png"), 
  plot = tensor_slice_20,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 9,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

tensor_slice_25 <- tensor_slice_plot(mdl, mv_duration_value = 25)
tensor_slice_25

ggsave(
  filename = paste0(plot_dir, "tensor_slice_25.png"), 
  plot = tensor_slice_25,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 9,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

tensor_slice_30 <- tensor_slice_plot(mdl, mv_duration_value = 30)
tensor_slice_30

ggsave(
  filename = paste0(plot_dir, "tensor_slice_30.png"), 
  plot = tensor_slice_30,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 9,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

tensor_slice_35 <- tensor_slice_plot(mdl, mv_duration_value = 35)
tensor_slice_35

ggsave(
  filename = paste0(plot_dir, "tensor_slice_35.png"), 
  plot = tensor_slice_35,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 9,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

tensor_slice_40 <- tensor_slice_plot(mdl, mv_duration_value = 40)
tensor_slice_40

ggsave(
  filename = paste0(plot_dir, "tensor_slice_40.png"), 
  plot = tensor_slice_40,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 9,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

tensor_slice_45 <- tensor_slice_plot(mdl, mv_duration_value = 45)
tensor_slice_45

ggsave(
  filename = paste0(plot_dir, "tensor_slice_45.png"), 
  plot = tensor_slice_45,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 9,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

tensor_slice_50 <- tensor_slice_plot(mdl, mv_duration_value = 50)
tensor_slice_50

ggsave(
  filename = paste0(plot_dir, "tensor_slice_50.png"), 
  plot = tensor_slice_50,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 9,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)

tensor_slice_55 <- tensor_slice_plot(mdl, mv_duration_value = 55)
tensor_slice_55

ggsave(
  filename = paste0(plot_dir, "tensor_slice_55.png"), 
  plot = tensor_slice_55,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 9,              # inches (make this larger for more panels)
  height   = 4.8,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)
