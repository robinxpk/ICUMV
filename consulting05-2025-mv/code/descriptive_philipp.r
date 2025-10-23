library(tidyverse)
library(assertthat)
library(maps)
library(viridis)
library(tibble)
library(ggrepel)


patient <- readRDS("consulting05-2025-mv/data/patient.Rds")

### general descriptives ###
# location
ggplot(patient, aes(x = sistersite)) + 
    geom_bar() + 
    labs(
        x = "Location",
        y = "Count"
    ) + 
    theme_minimal()

ggplot(patient, aes(x = sistersite, fill = has_died)) + 
    geom_bar() + 
    labs(
        x = "Location",
        y = "Count",
        fill = "Has died"
    ) + 
    theme_minimal()

ggplot(patient, aes(x = sistersite, fill = has_died)) + 
    geom_bar(position = "fill") + 
    scale_y_continuous(labels = scales::percent) +
    labs(
        x = "Location",
        y = "Percentage",
        fill = "Has died"
    ) + 
    theme_minimal()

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

ggplot(patient, aes(x = mv_duration)) +
    geom_bar() + 
    labs(
        x = "Days mechanically ventilated",
        y = "Count"
    ) + 
    theme_minimal()

ggplot(patient, aes(x = mv_duration, fill = has_died)) + 
    geom_bar() + 
    labs(
        x = "Days mechanically ventilated",
        y = "Count",
        fill = "Has died"
    ) + 
    theme_minimal()

ggplot(patient, aes(x = mv_duration, fill = has_died)) +
  geom_bar(position = "fill") +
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

    # --- Get world map data ---
    world_map <- map_data("world")

    # --- Merge data with world map data ---
    data_joined <- world_map |>
      left_join(data, by = c("region" = "country_id"))

    # ==========================================================
    # --- CONTINUOUS MODE (discrete = FALSE)
    # ==========================================================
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
          theme_minimal() +
          labs(title = title, x = NULL, y = NULL, fill = legend_title) +
          theme(
            axis.text = element_blank(),
            axis.ticks = element_blank(),
            panel.grid = element_blank()
          ) +
          guides(fill = guide_colorbar(na.value = "0"))

        return(p)
    }

    # ==========================================================
    # --- DISCRETE MODE (discrete = TRUE)
    # ==========================================================

    # Define breaks if not provided (strictly create exactly `bins` intervals)
    if (is.null(breaks)) {
        rng <- range(data_joined$measure, na.rm = TRUE)
        # if min == max (degenerate), expand a tiny bit to avoid seq issues
        if (rng[1] == rng[2]) rng <- rng + c(-0.5, 0.5)
        breaks <- seq(rng[1], rng[2], length.out = bins + 1)
    }

    # Define labels if not provided (handle Inf properly)
    if (is.null(labels)) {
        low  <- head(breaks, -1)
        high <- tail(breaks, -1)

        # Robust helper: checks if vector looks integer-like, ignoring Inf/NA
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
            # increment lower bounds (except first) to avoid overlap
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

        # Build human-friendly labels, handle Inf upper bound cleanly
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

    # Cut into bins and preserve levels
    data_joined <- data_joined |>
      mutate(measure_binned = cut(
        measure,
        breaks = breaks,
        labels = labels,
        include.lowest = TRUE,
        right = TRUE
      ))

    data_joined$measure_binned <- factor(data_joined$measure_binned, levels = labels)

    # Inject dummy rows for bins with no data (so colors stay consistent)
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

    # Base plot for discrete mode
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
      theme_minimal() +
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

create_map(
    data = country_counts, 
    title = "Number of Patients per Country", 
    legend_title = "Patients", 
    discrete = TRUE, 
    breaks = c(1, 50, 250, 1000, 2500, 5000, Inf)
)

## one plot for each year
# 2007
country_counts_07 <- patient |> filter(year == "2007") |> 
    group_by(country_id) |> 
    summarise(measure = n())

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


###### test ##########


create_scatterplot_test <- function(
  data,
  country, 
  x, 
  y, 
  color = NULL,
  size = TRUE,
  x_label = "X-axis",
  y_label = "Y-axis",
  size_label = "Size",
  color_label = "Color"
) {

  # Transform dataset
  has_color <- !is.null(color)

  data_red <- data |> select(all_of(c(country, x, y, color)))
  colnames(data_red) <- ifelse(
    has_color, 
    c("country_var", "x_var", "y_var", "color_var"), 
    c("country_var", "x_var", "y_var")
  )

  if(has_color) {
    data_trans <- data_red |> summarise(
        .by = country_var, 
        x_var = mean(x_var), 
        y_var = mean(y_var), 
        size_var = ifelse(size, n(), NULL), 
        color_var = mean(color_var)
    )
  } else {
    data_trans <- data_red |> summarise(
        .by = country_var, 
        x_var = mean(x_var),
        y_var = mean(y_var), 
        size_var = ifelse(size, n(), NULL)
    )
  }
  
  # Build plot
  p <- ggplot(data_trans, aes(x = x_var, y = y_var, size = size_var)) +
    geom_point(aes(color = ifelse(has_color, color_var, NULL)), alpha = 0.7) 
    ggrepel::geom_text_repel(aes(label = country_var), size = 3, max.overlaps = 20) +
    scale_size_continuous(name = size_label, guide = "legend") +
    labs(
      x = x_label,
      y = y_label,
      color = ifelse(has_color, color_label, NULL)
    ) +
    theme_minimal(base_size = 14) +
    theme(
      legend.position = "right",
      panel.grid.minor = element_blank()
    )
  
  print(p)
}


create_scatterplot_test(patient, country = "country_id", x = "mv_duration", y = "has_died", color = "bmi"




test1 <- "mv_duration"
test2 <- "has_died"
test3 <- "country_id"
test4 <- NULL

patient |> summarise(
    .by = country_id, 
    x_var = mean(mv_duration), 
    y_var = mean(has_died), 
    size_var = NULL
)



test <- patient |> select(all_of(c(test3, test2, test1, test4)))

colnames(test) <- c("size", "x", "y")
