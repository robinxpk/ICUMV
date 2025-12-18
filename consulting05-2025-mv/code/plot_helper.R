############################################################################
##### helper functions used to create plots and descriptive statistics #####
############################################################################

# Disclaimer - use of AI tools:
# Some of the following functions were written with the assistance of ChatGPT-5. 
# All functions were thoroughly reviewed and adjusted before adoption, to ensure that they were fully understood and work as intended.

### load reqired packages ###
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

### variable descriptions ###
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


### map plots ###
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



### scatterplots ###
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



### example patient journey plots ###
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
  
  # plot settings
  p +
    scale_y_discrete(drop = FALSE) +
    scale_x_continuous(limits = c(0, 60), breaks = seq(0, 60, 5)) +
    labs(
      x = "Days after ICU Admission",
      y = "State", 
      title = "Example Completed MV Duration"
    ) +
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



### patient journey sensitivity analysis changes ###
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
  step_original$path <- "Original"
  step_alt$path <- "Bias Corrected"
  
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
                            overlap_horizontal |> mutate(path = "Original"),
                            by = c("time", "state", "type", "path"))
  
  # plot
  ggplot(step_cleaned, aes(x = time, y = state, group = path, linetype = path, size = path)) +
    geom_step() +
    scale_linetype_manual(values = c("Original" = "dotted", "Bias Corrected" = "solid")) +
    scale_size_manual(values = c("Original" = 0.9, "Bias Corrected" = 1.1), name = "Path") + 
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



### error bar plot ###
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



### plot single smooth term ###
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



### plot multiple smooths terms ###
# plots smooth terms for all transitions of a single covariate (calls on plot_single_term)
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
        return(paste(from_state, "→", to_state))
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
  "ICU: MV → ICU: No MV",
  "ICU: No MV → Hospital", 
  "Hospital → Hospital Discharge",
  "ICU: MV → Death",
  "ICU: No MV → Death",
  "Hospital → Death"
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
          if (grepl("→", x)) {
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
  
  # move x axis to include first 4 days when plotting time
  if(variable == "tend") {
    p <- p + scale_x_continuous(
      limits = c(-3, NA), 
      breaks = c(-3, 17, 37, 57), 
      labels = function(x) x + 3
    )
  }

  return(p)
}



### tensor interaction slice plot

tensor_slice_plot <- function(model, 
                                     mv_duration_value,
                                     tend_range = NULL,
                                     n_points = 100) {
  
  # define the four transitions with tensor interactions
  transitions <- c("1->4", "1->5", "2->1", "2->5")
  
  # if tend_range not specified, use reasonable defaults
  if (is.null(tend_range)) {
    tend_range <- range(model$model$tend, na.rm = TRUE)
  }
  
  # create sequence of tend values
  tend_seq <- seq(tend_range[1], tend_range[2], length.out = n_points)
  
  # get a template row from the original data with median/mode values
  template <- model$model[1, , drop = FALSE]
  
  # initialize list to store predictions for each transition
  pred_list <- list()
  
  for (trans in transitions) {
    
    # create newdata by expanding template
    newdata <- template[rep(1, n_points), ]
    
    # set the values we want to vary/fix
    newdata$tend <- tend_seq
    newdata$completed_mv_duration <- mv_duration_value
    newdata$transition <- factor(trans, levels = levels(model$model$transition))
    
    # set transition indicators
    newdata$trans_1_4 <- as.numeric(trans == "1->4")
    newdata$trans_1_5 <- as.numeric(trans == "1->5")
    newdata$trans_2_1 <- as.numeric(trans == "2->1")
    newdata$trans_2_5 <- as.numeric(trans == "2->5")
    
    # predict
    pred <- predict(model, 
                   newdata = newdata, 
                   type = "terms",
                   se.fit = TRUE)
    
    # extract the relevant tensor interaction term
    tensor_term <- paste0("ti(tend,completed_mv_duration):trans_", 
                         gsub("->", "_", trans))
    
    if (tensor_term %in% colnames(pred$fit)) {
      effect <- pred$fit[, tensor_term]
      se <- pred$se.fit[, tensor_term]
      
      pred_list[[trans]] <- data.frame(
        tend = tend_seq,
        effect = effect,
        se = se,
        lower = effect - 1.96 * se,
        upper = effect + 1.96 * se,
        transition = trans
      )
    } else {
      warning(paste("Tensor term", tensor_term, "not found in model"))
    }
  }
  
  # combine all predictions
  plot_data <- bind_rows(pred_list)
  
  # rename transitions for plotting
  transition_names <- c(
    "1->4" = "Hospital → Hospital Discharge",
    "1->5" = "Hospital → Death",
    "2->1" = "ICU: No MV → Hospital",
    "2->5" = "ICU: No MV → Death"
  )
  
  plot_data$transition <- factor(
    plot_data$transition,
    levels = names(transition_names),
    labels = transition_names
  )
  
  # filter data to only show where tend > (completed_mv_duration - 4)
  plot_data_filtered <- plot_data %>%
    filter(tend > (mv_duration_value - 4))
  
  # plot
  p <- ggplot(plot_data_filtered, aes(x = tend + 3, y = effect)) + # move plot to the right 
    #geom_ribbon(aes(ymin = lower, ymax = upper), alpha = 0.2, fill = "blue") +
    geom_line(color = "blue", size = 1) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
    facet_wrap(~ transition, ncol = 2) +
    scale_x_continuous(limits = c(0, NA)) +
    labs(
      title = "Tensor Interaction between Time (tend) and Completed MV Duration",
      subtitle = paste0("Completed MV Duration = ", mv_duration_value),
      x = "Time (tend)",
      y = "Partial Effect (log-odds)"
    ) +
    theme_bw(base_size = 12) +
    theme(
      panel.grid.major = element_line(color = "grey85"),
      panel.grid.minor = element_line(color = "grey95"),
      strip.background = element_rect(fill = "white"),
      plot.title = element_text(size = 14, face = "bold"),
      legend.position = "bottom"
  )
  
  return(p)
}

