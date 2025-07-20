library(ggplot2)
patient = readRDS("consulting05-2025-mv/data/patient.Rds")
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
ex_id = "2007_10008" # Died in icu, no MV
plot_patient_journey(ex_id = ex_id)
ex_id = "2007_10010" # Died in icu, with MV 
plot_patient_journey(ex_id = ex_id)

