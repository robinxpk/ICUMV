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


patient <- readRDS("consulting05-2025-mv/data/patient.Rds")
patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds") |>
  dplyr::mutate(
    n_days_low_calorie_intake_d1_4 = as.factor(n_days_low_calorie_intake_d1_4),
    n_days_propofol_d1_4 = as.factor(n_days_propofol_d1_4),
    n_days_low_protein_intake_d1_4 = as.factor(n_days_low_protein_intake_d1_4),
    n_days_oral_nutrition_d1_4 = as.factor(n_days_oral_nutrition_d1_4)
  )

patient_uncens <- patient |> filter(censored == FALSE)

plot_dir <- "consulting05-2025-mv/results/plots/"

### general descriptives ###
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
        base_size = 16
    )

bar_mv_mean

ggsave(
  filename = paste0(plot_dir, "bar_mv_mean.png"), 
  plot = bar_mv_mean,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 15,              # inches (make this larger for more panels)
  height   = 6,               # inches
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

bar_mv_death_uncens <- ggplot(patient_uncens, aes(x = mv_duration, fill = has_died)) +
  geom_bar(position = "fill") +
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = "Days mechanically ventilated",
    y = "Percentage",
    fill = "Has died", 
    title = "Death rate by MV duration (only uncensored patients)"
  ) +
  theme_minimal(
    base_size = 16
  )

bar_mv_death_uncens

ggsave(
  filename = paste0(plot_dir, "bar_mv_death_uncens.png"), 
  plot = bar_mv_death_uncens,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 12,              # inches (make this larger for more panels)
  height   = 9,               # inches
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

describe_var <- function(
    df, # which dataframe to use e.g. patient
    column, # which column of the dataframe to describe , provided as character e.g. "age"
    type = 1 # either 1 for continuous variables (default) or 2 for categorical variables
) {
    # assertations 
    assert_that(
        type %in% c(1, 2),
        msg = "`type` must be either `1` for a continuous variable or `2` for a categorical variable"
    )

    col <- df |> pull(column)

    if(type == 1) { # code for continuous variables
        # create empty output dataframe
        output <- data.frame(matrix(ncol = 10, nrow = 0)) 
        metrics <- c("NA's", "Min", "1st Quartile", "Median", "Mean", "3rd Quartile", "Max", "95% CI lower bound", "95% CI upper bound", "Standard Deviation")
        colnames(output) <- metrics

        # calculte the metrics
        # NA's
        number_na <- sum(is.na(col))
        # min
        minimum <- summary(col)[1]
        # first quartile
        quart_1 <- summary(col)[2]
        # median
        med <- summary(col)[3]
        # mean
        mean_value <- summary(col)[4]
        # third quartile
        quart_3 <- summary(col)[5]
        # max
        maximum <- summary(col)[6]
        # 95% CI
        t_test <- t.test(col)
        lower_bound <- t_test$conf.int[1]
        upper_bound <- t_test$conf.int[2]
        # standard deviation
        stand_dev <- sd(col, na.rm = TRUE)

        # fill in the output dataset
        output[1, ] <- c(number_na, minimum, quart_1, med, mean_value, quart_3, maximum, lower_bound, upper_bound, stand_dev)

    } else if (type == 2) { # code for categorical variables
        # convert to factor if it isnt already
        col <- as.factor(col)

        # how many categories are there?
        len <- length(levels(col))
        
        # create output dataframe
        output <- data.frame(matrix(ncol = 1 + (len * 2), nrow = 0))
        # create vector with each level name double 
        double_names <- c()
        for(i in seq_len(len)) {
            double_names[(2*i)-1] <- levels(col)[i]
            double_names[(2*i)] <- levels(col)[i]
        }
        df_names <- c("NA's", double_names)
        colnames(output) <- df_names

        # calculate NA's and number / percentage of patients for each level
        # na
        number_na <- sum(is.na(col))
        # number and percentages
        num_pct <- c()
        tbl_levels <- table(col)
        for(i in seq_len(len)) {
            num_pct[(2*i)-1] <- tbl_levels[i]
            num_pct[(2*i)] <- tbl_levels[i] / (length(col) - number_na) # dont count NAs for percentages
        }
        values_vec <- c(number_na, num_pct)

        # fill in output df
        output[1, ] <- values_vec
    }
    output
}


describe_var(df = patient, column = "age")
describe_var(patient, "apache_score")
describe_var(patient, "bmi")

describe_var(patient, "sex", type = 2)
describe_var(patient, "admission_type", type = 2)
describe_var(patient, "primary_diagnosis", type = 2)
describe_var(patient, "year", type = 2)




###############################
### Geographic distribution ###
###############################

### function ###
create_map <- function( 
    data,               # dataframe with "country_id" and "measure"
    title,              # plot title
    legend_title,       # legend title
    fill_limits = NULL, # numeric vector (optional): c(min, max)
    discrete = FALSE,   # TRUE → use discrete bins
    bins = 5,           # number of bins if discrete and no breaks supplied
    breaks = NULL,      # optional vector of breakpoints (numeric)
    labels = NULL       # optional labels for the bins
) {

    # get map data 
    world_map <- map_data("world")

    # merge data with map data 
    data_joined <- world_map |>
      left_join(data, by = c("region" = "country_id"))


    ## continuous ##

    if (!discrete) {
        p <- ggplot(
          data_joined,
          aes(x = long, y = lat, group = group, fill = measure)
        ) +
          geom_polygon(color = "white", size = 0.2, na.rm = TRUE) +
          scale_fill_viridis_c(
            option = "turbo",
            na.value = "gray90",
            limits = fill_limits
          ) +
          theme_minimal(
            base_size = 16
          ) +
          labs(title = title, x = NULL, y = NULL, fill = legend_title) +
          theme(
            axis.text = element_blank(),
            axis.ticks = element_blank(),
            panel.grid = element_blank()
          ) +
          guides(fill = guide_colorbar(na.value = "0"))

        return(p)
    }

    ## discrete ##

    # define breaks
    if (is.null(breaks)) {
        rng <- range(data_joined$measure, na.rm = TRUE)
        # if min == max (degenerate), expand a tiny bit to avoid seq issues
        if (rng[1] == rng[2]) rng <- rng + c(-0.5, 0.5)
        breaks <- seq(rng[1], rng[2], length.out = bins + 1)
    }

    # define labels
    if (is.null(labels)) {
        low  <- head(breaks, -1)
        high <- tail(breaks, -1)

        # helper that checks if vector looks integer-like and ignores Inf/NA
        is_integer_like <- function(x) {
            x_finite <- x[is.finite(x)]
            if (length(x_finite) == 0) {
                return(FALSE)
            } else {
                all(abs(x_finite - round(x_finite)) < 1e-6, na.rm = TRUE)
            }
        }

        integer_like <- tryCatch(
            is_integer_like(c(low, high)),
            error = function(e) FALSE
        )

        if (isTRUE(integer_like)) {
            # avoid overlap
            low_disp <- low
            if (length(low_disp) > 1) {
                low_disp[-1] <- low_disp[-1] + 1
            }
            low_disp[1] <- head(breaks, 1)
            fmt <- function(x) as.character(as.integer(x))
        } else {
            fmt <- function(x) format(round(x, 2), nsmall = 0, trim = TRUE, scientific = FALSE)
            low_disp <- low
        }

        # labesl
        labels <- vapply(seq_along(low), function(i) {
            lo <- low_disp[i]
            hi <- high[i]
            if (!is.finite(lo)) lo <- NA
            if (!is.finite(hi)) {
                paste0(fmt(lo), "+")
            } else {
                paste0(fmt(lo), "–", fmt(hi))
            }
        }, FUN.VALUE = character(1))
    }

    # preserve levels
    data_joined <- data_joined |>
      mutate(measure_binned = cut(
        measure,
        breaks = breaks,
        labels = labels,
        include.lowest = TRUE,
        right = TRUE
      ))

    data_joined$measure_binned <- factor(data_joined$measure_binned, levels = labels)

    # create dummy rows for bins so that colors stay consistent
    missing_bins <- setdiff(labels, unique(na.omit(data_joined$measure_binned)))
    if (length(missing_bins) > 0) {
      dummy_rows <- tibble(
        long = NA_real_, lat = NA_real_, group = NA_real_,
        region = NA_character_, subregion = NA_character_,
        measure = NA_real_,
        measure_binned = factor(missing_bins, levels = labels)
      )
      data_joined <- bind_rows(data_joined, dummy_rows)
    }

    # plot (discrete mode)
    n_bins <- length(labels)
    bin_colors <- viridis(n_bins, option = "turbo")

    p <- ggplot(
      data_joined,
      aes(x = long, y = lat, group = group, fill = measure_binned)
    ) +
      geom_polygon(color = "white", size = 0.2, na.rm = TRUE) +
      scale_fill_manual(
        values = setNames(bin_colors, labels),
        na.value = "gray90",
        drop = FALSE
      ) +
      theme_minimal(
        base_size = 16
      ) +
      labs(title = title, x = NULL, y = NULL, fill = legend_title) +
      theme(
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        panel.grid = element_blank()
      ) +
      guides(fill = guide_legend(na.value = "0"))

    return(p)
}

### patients per country ###
country_counts <- patient |> 
    group_by(country_id) |> 
    summarise(measure = n())

create_map(
    data = country_counts, 
    title = "Number of Patients per Country", 
    legend_title = "Patients"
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
  width    = 11,              # inches (make this larger for more panels)
  height   = 9,               # inches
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



####################
### Scatterplots ###
####################

scatterplot_data <- left_join(country_age, country_mortality_rate, by = "country_id")
patient |>  
dplyr::summarise(.by = country_id, mortality_rate = mean(has_died), mv_duration = mean(mv_duration),
n = n(), bmi = mean(bmi)) |> 
ggplot(aes(x = mv_duration, y = mortality_rate, color = bmi, size = n, label = country_id)) + geom_point() + 
geom_text()

### function ###

create_scatterplot <- function(
  data,
  x_label = "X-axis",
  y_label = "Y-axis",
  size_label = "Size",
  color_label = "Color"
) {
  
  # Check column count
  if (ncol(data) < 4) {
    stop("Dataset must have at least 4 columns: country, x, y, size.")
  }
  
  # Assign variables
  country <- data[[1]]
  x_var   <- data[[2]]
  y_var   <- data[[3]]
  size_var <- data[[4]]
  
  # If a 5th column exists, use it for color
  has_color <- ncol(data) >= 5
  color_var <- if (has_color) data[[5]] else NULL
  
  # Build plot
  p <- ggplot(data, aes(x = x_var, y = y_var, size = size_var)) +
    geom_point(aes(color = if (has_color) color_var else NULL), alpha = 0.8) +
    ggrepel::geom_text_repel(aes(label = country), size = 3, max.overlaps = 20) +
    scale_size_continuous(name = size_label, guide = "legend") +
    labs(
      x = x_label,
      y = y_label,
      color = if (has_color) color_label else NULL
    ) +
    theme_minimal(base_size = 14) +
    theme(
      legend.position = "right",
      panel.grid.minor = element_blank()
    )
  
  print(p)
}


## experiment with differnt plots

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

# Load libraries and functions
library(mboost)
library(survival)
library(ggplot2)
library(tidyverse)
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

plot_dir = "consulting05-2025-mv/code/models/dumps/"
baseline_filename <- "consulting05-2025-mv/code/models/dumps/baseline_model.Rds"
model_mgcv_filename <- "consulting05-2025-mv/code/models/dumps/model_mgcv.Rds"

mdl_base <- readRDS(baseline_filename)
mdl_mgcv <- readRDS(model_mgcv_filename)

print(mdl_mgcv)

# Extract random effects using gratia
re_country <- gratia::smooth_estimates(mdl_mgcv, select = "country_id", partial_match = TRUE)
re_icu <- gratia::smooth_estimates(mdl_mgcv, select = "icu_id", partial_match = TRUE)

# Get transition names from the model
transitions <- levels(ped$transition)

# Prepare data for plot 1: Separate random effects per transition
plot1_data <- bind_rows(
  # Country random effects
  re_country %>%
    mutate(effect_type = "country_id") %>%
    select(transition, country_id, est = .estimate, effect_type),
  
  # ICU random effects  
  re_icu %>%
    mutate(effect_type = "icu_id") %>%
    select(transition, icu_id, est = .estimate, effect_type)
) %>%
  filter(transition %in% transitions)

# Convert to hazards (inverse logit)
plot1_data$prob <- plogis(plot1_data$est)

# Plot 1: Separate boxplots for country and ICU random effects per transition
p1 <- ggplot(plot1_data, aes(x = effect_type, y = prob, fill = effect_type)) +
  geom_boxplot(alpha = 0.7) +
  facet_wrap(~ transition, scales = "free_y") +
  labs(title = "Random Effects by Transition",
       x = "Random Effect Type",
       y = "Hazards") +
  theme_minimal() +
  theme(legend.position = "none")

print(p1)

# Prepare data for plot 2: Combined random effects
# We need to match country and ICU effects and sum them

# Create mapping between ICU and country from original data
icu_country_map <- ped %>%
  select(icu_id, country_id) %>%
  distinct()

# Create combined effects data
combined_effects <- data.frame()

for(trans in transitions) {
  # Get country effects for this transition
  country_eff <- re_country %>%
    filter(transition == trans) %>%
    select(country_id, country_est = .estimate)
  
  # Get ICU effects for this transition
  icu_eff <- re_icu %>%
    filter(transition == trans) %>%
    select(icu_id, icu_est = .estimate)
  
  if(nrow(country_eff) > 0 & nrow(icu_eff) > 0) {
    combined_trans <- icu_eff %>%
      left_join(icu_country_map, by = "icu_id") %>%
      left_join(country_eff, by = "country_id") %>%
      mutate(combined_est = icu_est + country_est,
             combined_prob = plogis(combined_est),
             transition = trans)
    
    combined_effects <- bind_rows(combined_effects, combined_trans)
  }
}

# Remove any rows with NA values (where ICU-country mapping wasn't found)
combined_effects <- combined_effects %>%
  filter(!is.na(combined_est))

# Plot 2: Combined random effects per transition
p2 <- ggplot(combined_effects, aes(x = transition, y = combined_prob, fill = transition)) +
  geom_boxplot(alpha = 0.7) +
  labs(title = "Combined Random Effects by Transition",
       x = "Transition",
       y = "Hazards") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        legend.position = "none")

print(p2)


############################
########## test ############
############################

 #First, let's check the structure of your ped data
str(ped$completed_mv_duration)
summary(ped$completed_mv_duration)

# Check if there are any issues with the variable
table(ped$completed_mv_duration, useNA = "always")

# Let's try a different approach - create the reference data step by step
# First, create a minimal dataset with just the varying variables
ref_data_minimal <- pammtools::make_newdata(
  ped,
  icu_id = unique(ped$icu_id),
  transition = unique(transition),
  tend = unique(tend)  # Use all time points instead of just median
)

# Now add the reference values for other variables manually
ref_data <- ref_data_minimal %>%
  dplyr::mutate(
    completed_mv_duration = 0,
    n_days_oral_nutrition_d1_4 = as.factor(1),
    n_days_low_protein_intake_d1_4 = as.factor(1),
    n_days_low_calorie_intake_d1_4 = as.factor(1),
    n_days_propofol_d1_4 = as.factor(1),
    apache_score = mean(ped$apache_score, na.rm = TRUE),  # Use mean instead of 0
    age = mean(ped$age, na.rm = TRUE),
    bmi = mean(ped$bmi, na.rm = TRUE),
    year = as.factor("2011"),
    primary_diagnosis = ref_primary_diagnosis,
    admission_type = levels(ped$admission_type)[1],
    sex = levels(ped$sex)[1],
    country_id = levels(ped$country_id)[1]  # Add country_id with reference value
  ) %>%
  # Recreate the transition indicator variables
  dplyr::mutate(
    trans_1_4 = as.numeric(transition == "1->4"),
    trans_1_5 = as.numeric(transition == "1->5"),
    trans_2_1 = as.numeric(transition == "2->1"),
    trans_2_5 = as.numeric(transition == "2->5")
  )


############################
### patient journey plot ###
############################

plot_patient_journey <- function(
    patient_data, 
    id, # give the study_id of the patient as string, e.g. "2007_10003"
    color_mv = FALSE # if TRUE, two line colors for explainng, completed_mv_duration, black if FALSE
) {
  
# ordered states
states <- c("Death", "ICU: MV", "ICU: No MV", "Hospital", "Hospital Discharge")  

  # get patient
  p <- patient_data |> filter(study_id == id)
  
  # Create timeline of potential transitions
  transitions <- data.frame(
    time = c(0,
             p$mv_discontinued_time,
             p$icu_discharge_time,
             p$hospital_discharge_time,
             p$death_time),
    state = c("ICU: MV",
              "ICU: No MV",
              "Hospital",
              "Hospital Discharge",
              "Death"),
    stringsAsFactors = FALSE
  ) |> 
    filter(!is.na(time)) |>
    arrange(time)
  
  # final time either in absorbing state or at 60 days
  absorbing_reached <- any(transitions$state %in% c("Death", "Hospital Discharge"))
  final_time <- if (absorbing_reached) max(transitions$time) else min(60, max(transitions$time, 1, na.rm = TRUE) + 1)
  
  # final anchor point
  transitions <- rbind(
    transitions,
    data.frame(time = final_time, state = tail(transitions$state, 1), stringsAsFactors = FALSE)
  )
  
  # ensure starting point exists
  if (transitions$time[1] != 0) {
    transitions <- rbind(
      data.frame(time = 0, state = "ICU: MV", stringsAsFactors = FALSE),
      transitions
    )
  }
  
  # get mv duration
  first_mv_end <- transitions$time[transitions$state != "ICU: MV"][1]
  if (is.na(first_mv_end)) first_mv_end <- final_time
  completed_mv_duration <- first_mv_end
  
  # create step data
  step_rows <- list()
  for (i in 1:(nrow(transitions) - 1)) {
    t1 <- transitions$time[i]
    t2 <- transitions$time[i + 1]
    s1 <- transitions$state[i]
    s2 <- transitions$state[i + 1]
    
    # horizontal segment (from t1 to t2 at state s1)
    step_rows[[length(step_rows) + 1]] <- data.frame(time = t1, state = s1)
    step_rows[[length(step_rows) + 1]] <- data.frame(time = t2, state = s1)
    
    # vertical part (when state changes)
    if (s1 != s2) {
      step_rows[[length(step_rows) + 1]] <- data.frame(time = t2, state = s2)
    }
  }
  step_data <- do.call(rbind, step_rows)
  
  step_data$state <- factor(step_data$state, levels = states)
  
  # add color if enabled
  if (color_mv) {
    step_data$mv_phase <- ifelse(step_data$time < first_mv_end, "0", as.character(completed_mv_duration))
    
    p <- ggplot(step_data, aes(x = time, y = state, color = mv_phase)) +
      geom_step(aes(group = 1), direction = "hv", size = 1) +
      scale_color_manual(
        name = "completed_mv_duration",
        values = setNames(c("red", "blue"), c("0", as.character(completed_mv_duration)))
      )
  } else {
    p <- ggplot(step_data, aes(x = time, y = state)) +
      geom_step(aes(group = 1), direction = "hv", size = 1, color = "black")
  }
  
  # final plot settings
  p +
    scale_y_discrete(drop = FALSE) +
    scale_x_continuous(limits = c(0, 60), breaks = seq(0, 60, 5)) +
    labs(
      title = paste("State Timeline for Patient", id),
      x = "Days",
      y = "State"
    ) +
    theme_minimal(base_size = 16) +
    theme(legend.position = if (color_mv) "bottom" else "none")
}

plot_patient_journey(patient, id = "2007_10001")
plot_patient_journey(patient, id = "2007_10003", color_mv = TRUE)
plot_patient_journey(patient, id = "2007_10106", color_mv = TRUE)

journey_color <- plot_patient_journey(patient, id = "2007_10003", color_mv = TRUE)

ggsave(
  filename = paste0(plot_dir, "journey_color.png"), 
  plot = journey_color,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 15,              # inches (make this larger for more panels)
  height   = 6,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)



#####################
### errorbar plot ###
#####################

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


error_bar_plot <- function(model, confounders) {
  # get coeffs
  coef_df <- broom::tidy(model, parametric = TRUE)

  # keep only relevant confounder terms
  cat_conf_df <- coef_df |>
    filter(term != "(Intercept)") |>
    filter(
      Reduce(`|`, lapply(confounders, function(x) grepl(x, term)))
    )

  # compute 95% confint
  cat_conf_df <- cat_conf_df %>%
    mutate(
      lower = estimate - 1.96 * std.error,
      upper = estimate + 1.96 * std.error
    )
  
  # plot
  ggplot(cat_conf_df, aes(x = estimate, y = term)) + 
    geom_point(size = 3) +
    geom_errorbarh(aes(xmin = lower, xmax = upper), height = 0.25) +
    geom_vline(xintercept = 0, linetype = "dashed", alpha = 0.5) +
    labs(
      title = "Fixed Effects of Categorical Confounders",
      x = "Estimate (log-odds)",
      y = "Confounder"
    ) +
    theme_minimal(base_size = 16)
}

fe_plot <- error_bar_plot(mdl, confounders)
fe_plot

ggsave(
  filename = paste0(plot_dir, "fe_plot.png"), 
  plot = fe_plot,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 9,              # inches (make this larger for more panels)
  height   = 6,               # inches
  units    = "in",
  dpi      = 400              # 300–600 is typical for print
)


#############################################
### pem visualization trans probabilities ###
#############################################

setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")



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
  "1->4" = "Hospital → Discharge",
  "1->5" = "Hospital → Death",
  "2->1" = "MV:no → Hospital",
  "2->5" = "MV:no → Death",
  "3->2" = "MV:yes → MV:no",
  "3->5" = "MV:yes → Death"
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

ggplot(plot_df_from_mv_yes_prob, aes(x = tend, y = trans_prob)) +
  
  # Stepwise hazard
  geom_step(color = "blue", size = 1) +

  # Confidence interval (optional; will work once columns exist)
  geom_step(aes(y = trans_lower), linetype = "dotted", color = "black") +
  geom_step(aes(y = trans_upper), linetype = "dotted", color = "black") +
  
  # Facet by transition, one plot per transition
  facet_wrap(~ transition, scales = "free_x", labeller = labeller(transition = transition_labels)) +
  
  # Axes labels
  labs(
    x = "Time",
    y = "Transition Probability",
    title = "Transition Probabilities from MV:yes"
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



ggplot(plot_df_different_completed_mv_duration_prob, aes(x = tend)) +
  
  # Hazards for each realisation of completed_mv_duration
  geom_step(
    aes(y = trans_prob, color = completed_mv_duration, group = completed_mv_duration),
    size = 1
  ) +
  
  # CI (uses same color, dotted line)
  geom_step(
    aes(y = trans_lower, color = completed_mv_duration, group = completed_mv_duration),
    linetype = "dotted"
  ) +
  geom_step(
    aes(y = trans_upper, color = completed_mv_duration, group = completed_mv_duration),
    linetype = "dotted"
  ) +
  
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
    color = "completed_mv_duration"
  ) +

  scale_color_manual(values = c(
    "5" = "blue",
    "30" = "red"
  )) +
  
  theme_bw() +
  theme(
    panel.grid.major = element_line(color = "grey85"),
    panel.grid.minor = element_line(color = "grey95"),
    strip.background = element_rect(fill = "white"),
    legend.position = "bottom"
  )
