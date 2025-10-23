library(ggplot2)
patient = readRDS("consulting05-2025-mv/data/patient.Rds")
# patient = readRDS("consulting05-2025-mv/data/patient_full_dates.Rds")
patient_long = readRDS("consulting05-2025-mv/data/patient_long.Rds")

plot_patient_journey = function(
    ex_id,
    const_y_height = 1,
    event_shape_map = c(
        "hospital_admission" = 5,
        "icu_admission" = 18,
        "mv_start" = 3,
        "mv_discontinued" = 3,
        "icu_discharge" = 15,
        "death" = 15,
        "hospital_discharge" = 5
    )
){
    plt = patient_long |> 
        dplyr::filter(study_id == ex_id) |> 
        dplyr::select(event_type, time) |> 
        ggplot() +
        # Add vertical line at time = 0 (icu_admission_time)
        geom_vline(xintercept = 0, alpha = 0.5) + 
        # Add MV segment (if present)
        geom_rect(data = patient |> dplyr::filter(study_id == ex_id), aes(xmin = mv_start_time, xmax = mv_discontinued_time, ymin = -Inf, ymax = Inf, fill = "MV-duration"), alpha = 0.4) +
        # Add horizontal line for whole duration (dashed)
        geom_hline(yintercept = const_y_height, alpha = 0) + # Without this line, the plot does now work at all. Wtf. I set alpha to 0 as "work around".
        geom_segment(data = patient |> dplyr::filter(study_id == ex_id), aes(x = hospital_admission_time, xend = max(death_time, hospital_discharge_time, na.rm = T)), y = const_y_height, yend = const_y_height, linetype = "dashed") +
        # Add icu line (solid)
        geom_segment(data = patient |> dplyr::filter(study_id == ex_id), aes(x = icu_admission_time, xend = end_of_obs_time, linewidth = "icu duration"), y = const_y_height, yend = const_y_height, alpha = 0.5) +
        # Add event markers
        geom_point(aes(x = time, shape = event_type), y = const_y_height, size = 3) + 
        scale_shape_manual(values = event_shape_map) + 
        labs(y = "", x = "Time") + 
        theme_minimal() + 
        theme(
            axis.title.y = element_blank(),       # Remove y-axis title
            axis.text.y = element_blank(),        # Remove y-axis tick labels
            axis.ticks.y = element_blank(),       # Remove y-axis tick marks
            panel.grid.major.y = element_blank(), # Remove major grid lines
            panel.grid.minor.y = element_blank()  # Remove minor grid lines
        )

    return(plt)
}

ex_id = "2007_10001" # Survived
plot_patient_journey(ex_id = ex_id)
ex_id = "2007_10003" # Died after icu
plot_patient_journey(ex_id = ex_id)
ex_id = "2007_10010" # Died in icu, with MV 
plot_patient_journey(ex_id = ex_id)



## --------------------- 
# Analysis of patient with dates only (no time stamp) and instant transitions
# 1) Remove time stamps
date_cols = patient |> dplyr::select(contains("_date")) |> names()
# 1.1) Convert to Date class
patient[, date_cols] = patient |> 
    dplyr::select(date_cols) |> 
    dplyr::mutate(dplyr::across(
        .cols = dplyr::everything(),
        .fns = ~ as.Date(lubridate::date(.x))
    )) 
patient |> dplyr::select(contains("_date"))

# 2) Number of patients where hospital discharge is missing
patient |> 
    dplyr::filter(is.na(hospital_discharge_date)) |> 
    dplyr::select(!contains("orig_")) |> 
    nrow()

# 3) Number instant transitions 
irrelevant_events = c(
    "hospital_admission", # Not relevant at all if we start considering after ICU admission
    "icu_admission", # ICU Admission is when we start analysing so it is inherently time point 0 and redundant
    "assessment", "pn", "en", # These are not relevant for our model 

    "end_of_obs" # Auxiliary variable we created. Not relevant here
)
patient |> 
    tidyr::pivot_longer(
        cols = contains("_date"),
        names_to = "event",
        values_to = "date",
        names_pattern = "(.*)_date"
    ) |> 
    # Check for every study_id and event type if there are the same dates
    dplyr::filter(!is.na(date)) |> 
    dplyr::filter(!event %in% irrelevant_events) |> 
    dplyr::summarise(
        .by = c(study_id, date), 
        count = dplyr::n(),
        dates = toString(event)
    ) |> 
    dplyr::filter(count > 1) |> 
    dplyr::summarise(
        .by = dates,
        count = dplyr::n()
    ) |> 
    # Filter those dates where death collides because death dominates other events
    dplyr::filter(!grepl("death", dates)) |>
    # View()
    dplyr::summarise(total_number = sum(count))




patient |> 
    dplyr::summarise(
        .by = c(country_id, admission_type),
        mv_duration = mean(mv_duration),
        mortality_rate = mean(has_died),
        bmi = mean(bmi, na.rm = T),
        apache_score = mean(apache_score, na.rm = T),
        age = mean(age, na.rm = T),
        n = dplyr::n()
    ) |> 
    dplyr::mutate(
        bmi = cut(bmi, breaks = c(0, 18.5, 25, 30, 35, 40, Inf), labels = c("Underweight", "Normal weight", "Overweight", "Obesity I", "Obesity II", "Obesity III")),
        apache_score = cut(apache_score, breaks = c(0, 60, 80, 100, Inf), labels = c("Low", "Moderate", "High", "Very High")),
        age = cut(age, breaks = c(0, 40, 60, 80, Inf), labels = c("Young", "Middle-aged", "Senior", "Elderly"))
    ) |> 
    ggplot(aes(x = mv_duration, y = mortality_rate, size = n)) +
    geom_point(aes(color = age), alpha = 0.7) +
    # ggrepel::geom_text_repel(aes(label = country_id), size = 3, max.overlaps = 20) +
    facet_wrap(~admission_type) + 
    theme_minimal(base_size = 14)

# TODO: Look at some categoical variable by country and year
# Categorical variables in confounder-modell: 
    # nutrition_route (in long only), admission_type, primary_diagnosis, sex
patient |> 
    dplyr::summarise(
        .by = c(
            country_id, 
            year, 
            admission_type # Change this as interested
        ),
        n = dplyr::n()
    ) |> 
    dplyr::mutate(
        many_patient_countries = dplyr::case_when(
            country_id == "USA" ~ "USA",
            country_id == "Canada" ~ "Canada",
            country_id == "Australia" ~ "Australia",
            TRUE ~ "Other"
        )
    ) |> 
    ggplot(aes(x = year, y = n, color = many_patient_countries, group = country_id)) + 
    geom_line() + 
    facet_wrap(
        ~admission_type# Same here: Change as interested
    )


# 3 largest contributing countries make up 60! percent of the data
    # USA(~30), Canada(~15), Australia(~15)
    # After these countries, the next contribute ~5% and less
    # -> Building one model way have bias to North America + Australia
patient |> 
    dplyr::mutate(
        is_usa = dplyr::if_else(country_id == "USA", TRUE, FALSE) ,
        total_n = nrow(patient)
    ) |> 
    dplyr::summarise(
        .by = c(country_id),
        n = dplyr::n(),
        prop = n / unique(total_n)
    ) |> 
    dplyr::arrange(-n) |> 
    dplyr::mutate(
        cum_ratio = cumsum(prop)
    )

# Lorenzkurve
n_countries = length(unique(patient$country_id))
test = patient |> 
    dplyr::count(country_id, name = "count") |> 
    dplyr::mutate(
        n_total = sum(count),
        prop = count / n_total
    ) |> 
    dplyr::arrange(count) |> 
    dplyr::mutate(
        cum_prop = cumsum(prop),
        position = dplyr::row_number() / n_countries
    ) 
test |> 
    ggplot() + 
    geom_line(aes(x = position, y = cum_prop), color = "blue", size = 1.2) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed") +
    labs(x = "Countries", y = "Cumulative share of patients") +
    scale_x_continuous(
        breaks = test$position,
        labels = test$country_id,
        expand = c(0.01, 0.01)
    ) + 
    theme(axis.text.x = element_text(angle = 60, hjust = 1, vjust = 1)) 

patient |> 
    dplyr::count(country_id, name = "count") |> 
    ggplot(aes(x = reorder(country_id, count), y = count, fill = country_id)) +
    geom_col() + 
    coord_flip() +
    labs(x = NULL, y = "Count") +
    theme_minimal(base_size = 14) +
    theme(legend.position = "none")
