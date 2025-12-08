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
            base_size = 14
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
        base_size = 14
      ) +
      labs(title = title, x = NULL, y = NULL, fill = legend_title) +
      theme(
        axis.text = element_blank(),
        axis.ticks = element_blank(),
        panel.grid = element_blank(), 
        plot.title = element_text(size = 14, face = "bold")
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

#### get country distribution in original data before exclusions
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

plot_patient_journey <- function(
    patient_data, 
    id, # give the study_id of the patient as string, e.g. "2007_10003"
    color_mv = FALSE # if TRUE, two line colors for explainng, completed_mv_duration, black if FALSE
) {
  
# ordered states
states <- c("Death", "ICU: MV", "ICU: No MV", "Hospital", "Hospital Discharge")  

  # get patient
  p <- patient_data |> filter(study_id == id)
  
  # create timeline of potential transitions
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
        name = "Completed MV Duration",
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
      x = "Days after ICU Admission",
      y = "State", 
      title = "Example Completed MV Duration"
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
      legend.position = if (color_mv) "bottom" else "none"
    )
}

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
    theme_minimal(base_size = 12)
}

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

#TODO: change path labels from adjusted/unadjusted to ???

plot_sens_ana_changes <- function(data, id) {
  
  # ordered states
  states <- c("Death", "ICU: MV", "ICU: No MV", "Hospital", "Hospital Discharge")  
  
  # get data
  p <- data |> filter(study_id == id)
  
  # error messages
  if (nrow(p) == 0) stop("study_id not found")
  if (is.na(p$mv_discontinued_time) || is.na(p$death_time)) {
    stop("This patient must have both mv_discontinued_time and death_time defined.")
  }
  if (! (p$death_time - p$mv_discontinued_time <= 2)) {
    stop("Condition not satisfied: patient must die within 2 days after leaving ICU: MV.")
  }
  
  # create timeline of potential transitions
  transitions_original <- data.frame(
    time = c(0,
             p$mv_discontinued_time,
             p$icu_discharge_time,
             p$hospital_discharge_time,
             p$death_time),
    state = c("ICU: MV",
              "ICU: No MV",
              "Hospital",
              "Hospital Discharge",
              "Death")
  ) |> filter(!is.na(time)) |> arrange(time)
  
  # create alternate transition
  transitions_alt <- data.frame(
    time = c(0, p$death_time),
    state = c("ICU: MV", "Death")
  )
  
  # build step data
  build_step_data <- function(transitions) {
    step_rows <- list()
    for (i in 1:(nrow(transitions) - 1)) {
      t1 <- transitions$time[i]
      t2 <- transitions$time[i + 1]
      s1 <- transitions$state[i]
      s2 <- transitions$state[i + 1]
      
      step_rows[[length(step_rows) + 1]] <- data.frame(time = t1, state = s1, type = "horizontal")
      step_rows[[length(step_rows) + 1]] <- data.frame(time = t2, state = s1, type = "horizontal")
      
      if (s1 != s2) {
        step_rows[[length(step_rows) + 1]] <- data.frame(time = t2, state = s2, type = "vertical")
      }
    }
    do.call(rbind, step_rows)
  }
  
  step_original <- build_step_data(transitions_original)
  step_alt <- build_step_data(transitions_alt)
  
  # name the two paths
  step_original$path <- "Unadjusted"
  step_alt$path <- "Adjusted"
  
  # combine
  step_combined <- rbind(step_original, step_alt)
  step_combined$state <- factor(step_combined$state, levels = states)

  # get overlapping horizontal segments 
  overlap_horizontal <- inner_join(
    step_original |> filter(type == "horizontal") |> select(time, state, type),
    step_alt |> filter(type == "horizontal") |> select(time, state, type),
    by = c("time", "state", "type")
  )
  
  # remove overlapping horizontal from original path but keep all vertical
  step_cleaned <- anti_join(step_combined, 
                            overlap_horizontal |> mutate(path = "Unadjusted"),
                            by = c("time", "state", "type", "path"))
  
  # plot
  ggplot(step_cleaned, aes(x = time, y = state, group = path, linetype = path, size = path)) +
    geom_step() +
    scale_linetype_manual(values = c("Unadjusted" = "dotted", "Adjusted" = "solid")) +
    scale_size_manual(values = c("Unadjusted" = 0.9, "Adjusted" = 1.1), name = "Path") + 
    scale_x_continuous(limits = c(0, ceiling(p$death_time / 5) * 5), breaks = seq(0, ceiling(p$death_time / 5) * 5, 5)) +
    scale_y_discrete(drop = FALSE) +
    labs(
      x = "Days after ICU Admission",
      y = "State",
      title = "Example",
      linetype = "Path"
    ) +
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
}

plot_sens_ana_changes(patient, "2007_11703")

journey_sens <- plot_sens_ana_changes(patient, "2007_10014")

ggsave(
  filename = paste0(plot_dir, "journey_sens.png"), 
  plot = journey_sens,
  device   = ragg::agg_png,   # high-quality rasterizer
  width    = 10.5,              # inches (make this larger for more panels)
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


######################
# plot only one term #
######################

plot_single_term <- function(model,
                             term_label,
                             n_points = 100,
                             fix_other_at = NULL,
                             n_contour = 10,
                             plot_type = c("contour", "heatmap", "perspective"),
                             rug = TRUE,
                             se = TRUE,
                             se_mult = 1.96) {
  
  plot_type <- match.arg(plot_type)
  
  # Get model data
  model_data <- model$model
  
  # Find the smooth term
  smooth_labels <- sapply(model$smooth, function(x) x$label)
  smooth_idx <- which(smooth_labels == term_label)
  
  if (length(smooth_idx) == 0) {
    stop(paste("Term not found:", term_label, "\nAvailable terms:", 
               paste(smooth_labels, collapse = ", ")))
  }
  
  smooth_obj <- model$smooth[[smooth_idx]]
  vars_in_term <- smooth_obj$term
  
  # Extract transition info from label
  trans_info <- gsub(".*:trans_", "", term_label)
  trans_info <- gsub(".*:transition", "", trans_info)
  
  # Determine if 1D or 2D
  is_2d <- length(vars_in_term) == 2
  
  if (!is_2d) {
    # 1D plot
    variable <- vars_in_term[1]
    var_range <- range(model_data[[variable]], na.rm = TRUE)
    pred_vals <- seq(var_range[1], var_range[2], length.out = n_points)
    
    newdata <- data.frame(x = pred_vals)
    names(newdata) <- variable
    
    # Add other required variables
    if ("transition" %in% names(model_data)) {
      trans_levels <- levels(model_data$transition)
      trans_label_full <- trans_levels[grep(gsub("_", "->", trans_info), trans_levels)]
      if (length(trans_label_full) == 0) {
        trans_label_full <- trans_levels[1]
      }
      newdata$transition <- factor(trans_label_full, levels = trans_levels)
    }
    
    # Add binary transition indicators
    trans_cols <- grep("^trans_", names(model_data), value = TRUE)
    for (tc in trans_cols) {
      newdata[[tc]] <- 0
    }
    if (paste0("trans_", trans_info) %in% trans_cols) {
      newdata[[paste0("trans_", trans_info)]] <- 1
    }
    
    # Add other variables at reference values
    other_vars <- setdiff(names(model_data), c(names(newdata), "ped_status"))
    for (var in other_vars) {
      if (is.numeric(model_data[[var]])) {
        newdata[[var]] <- median(model_data[[var]], na.rm = TRUE)
      } else if (is.factor(model_data[[var]])) {
        newdata[[var]] <- levels(model_data[[var]])[1]
      }
    }
    
    # Predict
    pred <- predict(model, newdata = newdata, type = "terms", se.fit = TRUE)
    
    # Extract the relevant term
    term_col <- grep(gsub(":", ".", term_label, fixed = TRUE), colnames(pred$fit))
    if (length(term_col) == 0) {
      term_col <- which.max(apply(pred$fit, 2, function(x) var(x, na.rm = TRUE)))
    }
    
    plot_data <- data.frame(
      x = pred_vals,
      fit = pred$fit[, term_col],
      se = pred$se.fit[, term_col]
    )
    
    plot_data$lower <- plot_data$fit - se_mult * plot_data$se
    plot_data$upper <- plot_data$fit + se_mult * plot_data$se
    
    # Create 1D plot
    p <- ggplot(plot_data, aes(x = x, y = fit)) +
      geom_line(linewidth = 1.2, color = "#2E86AB") +
      labs(
        x = variable,
        y = "Effect on log-odds",
        title = term_label,
        subtitle = paste("Transition:", gsub("_", " -> ", trans_info))
      ) +
      theme_bw(base_size = 12) +
      theme(panel.grid.minor = element_blank())
    
    if (se) {
      p <- p + geom_ribbon(aes(ymin = lower, ymax = upper), 
                          alpha = 0.2, fill = "#2E86AB")
    }
    
    if (rug) {
      p <- p + geom_rug(alpha = 0.3, sides = "b")
    }
    
    return(p)
    
  } else {
    # 2D plot
    var1 <- vars_in_term[1]
    var2 <- vars_in_term[2]
    
    var1_range <- range(model_data[[var1]], na.rm = TRUE)
    var2_range <- range(model_data[[var2]], na.rm = TRUE)
    
    pred_vals1 <- seq(var1_range[1], var1_range[2], length.out = n_points)
    pred_vals2 <- seq(var2_range[1], var2_range[2], length.out = n_points)
    
    newdata <- expand.grid(
      var1 = pred_vals1,
      var2 = pred_vals2
    )
    names(newdata) <- c(var1, var2)
    
    # Add other required variables
    if ("transition" %in% names(model_data)) {
      trans_levels <- levels(model_data$transition)
      trans_label_full <- trans_levels[grep(gsub("_", "->", trans_info), trans_levels)]
      if (length(trans_label_full) == 0) {
        trans_label_full <- trans_levels[1]
      }
      newdata$transition <- factor(trans_label_full, levels = trans_levels)
    }
    
    # Add binary transition indicators
    trans_cols <- grep("^trans_", names(model_data), value = TRUE)
    for (tc in trans_cols) {
      newdata[[tc]] <- 0
    }
    if (paste0("trans_", trans_info) %in% trans_cols) {
      newdata[[paste0("trans_", trans_info)]] <- 1
    }
    
    # Add other variables at reference values
    other_vars <- setdiff(names(model_data), c(names(newdata), "ped_status"))
    for (var in other_vars) {
      if (is.numeric(model_data[[var]])) {
        newdata[[var]] <- median(model_data[[var]], na.rm = TRUE)
      } else if (is.factor(model_data[[var]])) {
        newdata[[var]] <- levels(model_data[[var]])[1]
      }
    }
    
    # Predict
    pred <- predict(model, newdata = newdata, type = "terms", se.fit = FALSE)
    
    # Extract the relevant term
    term_col <- grep(gsub(":", ".", term_label, fixed = TRUE), colnames(pred))
    if (length(term_col) == 0) {
      term_col <- which.max(apply(pred, 2, function(x) var(x, na.rm = TRUE)))
    }
    
    plot_data <- newdata
    plot_data$fit <- pred[, term_col]
    
    # Create 2D plot
    if (plot_type == "contour") {
      p <- ggplot(plot_data, aes(x = .data[[var1]], y = .data[[var2]], z = fit)) +
        geom_contour_filled(bins = n_contour) +
        geom_contour(color = "white", alpha = 0.3, bins = n_contour) +
        scale_fill_viridis_d(option = "viridis", name = "Effect") +
        labs(
          x = var1,
          y = var2,
          title = term_label,
          subtitle = paste("Transition:", gsub("_", " -> ", trans_info))
        ) +
        theme_bw(base_size = 12) +
        theme(panel.grid.minor = element_blank())
      
    } else if (plot_type == "heatmap") {
      p <- ggplot(plot_data, aes(x = .data[[var1]], y = .data[[var2]], fill = fit)) +
        geom_tile() +
        scale_fill_viridis_c(option = "viridis", name = "Effect") +
        labs(
          x = var1,
          y = var2,
          title = term_label,
          subtitle = paste("Transition:", gsub("_", " -> ", trans_info))
        ) +
        theme_bw(base_size = 12) +
        theme(panel.grid.minor = element_blank())
      
    } else {
      # perspective plot requires different approach
      stop("Perspective plots require base R graphics. Use plot_type='contour' or 'heatmap' for ggplot.")
    }
    
    return(p)
  }
}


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


#####################
# plot all together #
#####################

plot_msm_smooth <- function(model, 
                           variable,
                           label,  
                           type = c("smooth", "ti"),
                           n_points = 100,
                           fix_other_at = NULL,
                           rug = TRUE,
                           se = TRUE,
                           se_mult = 1.96) {
  
  type <- match.arg(type)
  
  # Define state mapping
  state_mapping <- c(
    "1" = "Hospital",
    "2" = "ICU: No MV", 
    "3" = "ICU: MV",
    "4" = "Hospital Discharge",
    "5" = "Death"
  )
  
  # Get model data
  model_data <- model$model
  
  # Identify relevant smooth terms
  smooth_labels <- sapply(model$smooth, function(x) x$label)
  
  if (type == "smooth") {
    # Find s(variable):transition terms
    pattern <- paste0("^s\\(", variable, "\\):transition")
  } else {
    # Find ti(...) terms containing the variable
    pattern <- paste0("^ti\\(.*", variable, ".*\\):")
  }
  
  relevant_terms <- grep(pattern, smooth_labels, value = TRUE)
  
  if (length(relevant_terms) == 0) {
    stop(paste("No", type, "terms found for variable:", variable))
  }
  
  # Extract transition names from term labels
  transitions <- gsub(".*:transition", "", relevant_terms)
  transitions <- gsub(".*:trans_", "", transitions)
  
  # Convert transition labels to descriptive names
  convert_transition_label <- function(trans) {
    # Handle both "1->5" and "1_5" formats
    if (grepl("->", trans)) {
      parts <- strsplit(trans, "->")[[1]]
    } else if (grepl("_", trans)) {
      parts <- strsplit(trans, "_")[[1]]
    } else {
      return(trans) # return as-is if format not recognized
    }
    
    if (length(parts) == 2) {
      from_state <- state_mapping[parts[1]]
      to_state <- state_mapping[parts[2]]
      if (!is.na(from_state) && !is.na(to_state)) {
        return(paste(from_state, "->", to_state))
      }
    }
    return(trans) # return original if conversion fails
  }
  
  descriptive_transitions <- sapply(transitions, convert_transition_label)
  
  # Use plot_single_term for each term and extract the data
  pred_list <- list()
  
  for (i in seq_along(relevant_terms)) {
    term <- relevant_terms[i]
    trans <- descriptive_transitions[i]
    
    # Call plot_single_term to get predictions
    single_plot <- plot_single_term(
      model = model,
      term_label = term,
      n_points = n_points,
      fix_other_at = fix_other_at,
      rug = FALSE,
      se = se,
      se_mult = se_mult
    )
    
    # Extract the data from the plot
    plot_data_single <- single_plot$data
    plot_data_single$transition <- trans
    
    pred_list[[i]] <- plot_data_single
  }
  
  # Combine predictions
  plot_data <- bind_rows(pred_list)
  
  # Define desired order for facets
  desired_order <- c(
  "ICU: MV -> ICU: No MV",
  "ICU: No MV -> Hospital", 
  "Hospital -> Hospital Discharge",
  "ICU: MV -> Death",
  "ICU: No MV -> Death",
  "Hospital -> Death"
)
  
  # Only include transitions that actually exist in our data
  existing_transitions <- unique(plot_data$transition)
  desired_order <- desired_order[desired_order %in% existing_transitions]
  
  # Set factor levels to control facet order
  plot_data$transition <- factor(plot_data$transition, levels = desired_order)
  
  # Create plot
  p <- ggplot(plot_data, aes(x = x, y = fit)) +
    geom_line(linewidth = 1, color = "blue") +
    facet_wrap(~ transition, scales = "free_y", ncol = length(unique(descriptive_transitions))/2) +
    labs(
      x = label,
      y = "Effect on log-odds" ,
      title = paste(ifelse(type == "smooth", "Smooth", "Tensor Interaction"), 
                    "Effects of", label, "by Transition")
    ) +
    theme_bw(base_size = 12) +
    theme(
    panel.grid.major = element_line(color = "grey85"),
    panel.grid.minor = element_line(color = "grey95"),
    strip.background = element_rect(fill = "white"),
    plot.title = element_text(size = 14, face = "bold"),
    legend.position = "bottom"
  )
  
  # Add confidence bands
  if (se) {
    p <- p + geom_ribbon(aes(ymin = lower, ymax = upper), 
                        alpha = 0.2, fill = "blue")
  }
  
  # Add rug plot
  if (rug) {
    rug_data <- model_data %>%
      select(all_of(variable), transition) %>%
      mutate(
        transition = as.character(transition),
        # Convert both "->" and any other formats to descriptive names
        transition = sapply(transition, function(x) {
          if (grepl("->", x)) {
            convert_transition_label(x)
          } else {
            # Handle cases where transition might already be in different format
            convert_transition_label(gsub("(\\d)(\\d)", "\\1_\\2", x))
          }
        })
      ) %>%
      filter(transition %in% unique(plot_data$transition)) %>%
      # Apply the same factor ordering to rug data
      mutate(transition = factor(transition, levels = desired_order))
    
    p <- p + geom_rug(data = rug_data, 
                     aes(x = .data[[variable]]), 
                     alpha = 0.3, sides = "b", inherit.aes = FALSE)
  }
  
  return(p)
}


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
