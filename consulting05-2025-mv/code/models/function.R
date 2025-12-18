library(doParallel)
library(doRNG)

augment_data <- function(patient_transitions, absorbing_states = c("death", "discharge"), debug = FALSE) {
    # Use pammtools to add counterfactual transitions for every id
    #
    if (debug) browser()
    patient_transitions <- patient_transitions |>
        pammtools::add_counterfactual_transitions(
            from_col = "from",
            to_col = "to",
            transition_col = "transition"
        ) |>
        dplyr::filter(!to == "censored")

    # TODO: ISSUE --- pammtools related ---
    # Internally, the package uses numbers for transitions, not the factor levels
    ### That is, internally something like as.numeric(transition) is used. This will produce error when applied to a factor with non-numeric levels
    # Thus, map factors to integers
    # ! Ensure that absorbing states are at the end of this!
    states <- rev(unique(c(absorbing_states, patient_transitions$from, patient_transitions$to)))
    state_id <- setNames(seq_along(states), states)
    state_id_inv <- setNames(names(state_id), state_id)

    return(
        patient_transitions |>
            tidyr::separate(transition, into = c("from_lab", "to_lab"), sep = "->", remove = FALSE) |>
            dplyr::mutate(
                transition_label = transition,
                from = state_id[from_lab],
                to = state_id[to_lab],
                transition = paste(from, to, sep = "->")
            )
    )
}



create_start_stop_format <- function(
    patient_long, # Patient data in long format i.e. each event time one row
    state_mapping,
    day_observation_starts = 4,
    rename_mapping = list(
        "study_id" = "id",
        "state" = "from",
        "next_state" = "to"
    ),
    debug = FALSE) {
    assert_no_events_at_death <- function(patient_long) {
        ## Check that no events happen at the same time as death
        # This is dealt with when loading the data. Else, something went wrong
        n_events_at_death <- patient_long |>
            dplyr::mutate(time_of_death = dplyr::if_else(event_type == "death", time, NA_real_), .after = time) |>
            dplyr::group_by(study_id) |>
            # Note: Use mean here because there is only one death time and mean()-function deals well with all NAs in case patient did not die
            dplyr::mutate(time_of_death = mean(time_of_death, na.rm = TRUE)) |>
            dplyr::ungroup() |>
            dplyr::filter(time == time_of_death & event_type != "death") |>
            nrow()
        assertthat::assert_that(n_events_at_death == 0, msg = "ERROR: Some patients seem to have events at the same time as they die. This should not be possible!")
    }

    assert_no_events_at_censoring <- function(patient_long) {
        ## Check that no events happen at the same time as censoring
        # This is dealt with when loading the data
        n_events_at_censoring <- patient_long |>
            dplyr::group_by(study_id) |>
            dplyr::mutate(
                # Set mv_discontinued_time to a value larger than censoring_horizon if mv was never discontinued. This ensures that min() always returns a value
                censored_time = dplyr::if_else(event_type == "censored", time, NA),
                censored_time = mean(censored_time, na.rm = TRUE)
            ) |>
            dplyr::filter(
                time == censored_time & event_type != "censored"
            ) |>
            dplyr::ungroup() |>
            nrow()
        assertthat::assert_that(n_events_at_censoring == 0, msg = "ERROR: Some patients seem to have events at the same time as they are censored. This should not be possible!")
    }

    assert_no_transitions_from_censored <- function(patient_transitions) {
        # Check that no transition from censored state to another
        # For debugging, view: patient_transitions |> dplyr::filter(state == "censored")
        transition_from_cens <- patient_transitions |>
            dplyr::filter(grepl("censored", transition)) |>
            dplyr::summarise(.by = transition, n = dplyr::n()) |>
            dplyr::mutate(transition_from_cens = grepl("^censored", transition)) |>
            dplyr::summarise(error = any(transition_from_cens))

        assertthat::assert_that(!transition_from_cens$error, msg = "ERROR: There are transitions from censored state. This should not happen.")
    }

    assert_no_instant_transitions <- function(patient_transitions) {
        # Check that the data does not contain any instant transitions
        # This should not be the case as death date and censored case have already been dealt with
        n_instant_transitions <- patient_transitions |>
            dplyr::filter(
                tstart == tstop
            ) |>
            nrow()

        assertthat::assert_that(n_instant_transitions == 0, msg = "ERROR: There remain instant transitions in the data frame. Please handle them before proceeding.")
    }

    assert_only_allowed_transitions_observed <- function(patient_transitions,
                                                         allowed_transitions = c(
                                                             "mv:no->mv:yes",
                                                             "mv:no->death",
                                                             "mv:no->hospital",
                                                             "mv:no->censored",
                                                             "mv:yes->mv:no",
                                                             "mv:yes->death",
                                                             "mv:yes->censored",
                                                             "hospital->death",
                                                             "hospital->discharge",
                                                             "hospital->censored"
                                                         )) {
        observed_transitions <- patient_transitions |>
            dplyr::summarise(.by = transition) |>
            dplyr::pull(transition)

        assertthat::assert_that(all(observed_transitions %in% allowed_transitions), msg = paste0("ERROR: Unallowed transitions observed: ", observed_transitions[observed_transitions %in% allowed_transitions]))
    }

    add_start_stop <- function(patient_long, state_mapping) {
        # ! Here, censored is an acutal state !
        # That means, subject can go e.g. from hospital -> censored
        # This allows for easier handling
        # Also, add status variable:
        # status = 1 if transition is observed, 0 if censored
        # NOTE: If a patient is censored, only their last transition is censored, all previous transitions are observed
        start_stop_df <- patient_long |>
            dplyr::group_by(study_id) |>
            dplyr::mutate(
                tstart = time,
                tstop = dplyr::lead(time),
                state = get_state(event_type, state_mapping = state_mapping),
                next_state = dplyr::lead(state),
                transition = paste0(state, "->", next_state),
                .keep = "unused"
            ) |>
            dplyr::filter(
                # Using lead() produced two NAs. We can drop this row containing because there is no more transition after
                !is.na(tstop), # Removing NAs due to lead()
                # That is, for each study_id, one observation is dropped:
                # nrow(patient_long) - patient_long |> dplyr::summarise(.by = study_id) |> nrow() == nrow(patient_transitions)
            ) |>
            dplyr::select(study_id, tstart, tstop, state, next_state, transition, contains("censored"), everything()) |>
            dplyr::ungroup() |>
            dplyr::mutate(transition = as.factor(transition)) |>
            dplyr::mutate(
                status = dplyr::if_else(next_state == "censored", 0, 1)
            )

        return(start_stop_df)
    }

    re_code_start_time <- function(patient_transitions, day_observation_starts) {
        # Subtract day_observation_starts MINUS ONE from tstart and tstop, because time starts at 0 which corresponds to day 1. Thus, e.g. day 4 is time == 3 (= 4 - 1 --> time 3 bzw. day 4 then becomes time 0 bzw. day 1)
        re_coded_starttimes <- patient_transitions |>
            dplyr::mutate(
                tstart = tstart - (day_observation_starts - 1),
                tstop = tstop - (day_observation_starts - 1)
            ) |>
            # Consider state at new t = 0 and all following transitions
            # NOTE: tstop > 0 ensures that the data consists of transitions taking place AFTER the day when the observation starts
            dplyr::filter(tstop > 0) |>
            # If for any of these transitions tstart < 0 (i.e. started before day4 but ended after day4), set tstart = 0
            dplyr::mutate(tstart = dplyr::if_else(tstart < 0, 0, tstart))

        return(re_coded_starttimes)
    }

    if (debug) browser()
    # --- 0) Check that data contains expected structure:
    assert_no_events_at_death(patient_long)
    assert_no_events_at_censoring(patient_long)

    # --- 1) Create start and stop format, state and transition column
    # ! Here, censored is an acutal state !
    # That means, subject can go e.g. from hospital -> censored
    patient_transitions <- add_start_stop(patient_long, state_mapping)

    # --- 2) Re-code time to not start at day 1 bzw. time 0
    # i.e. subtract day_observation_starts MINUS ONE from tstart and tstop, because time starts at 0 which corresponds to day 1. Thus, e.g. day 4 is time == 3 (= 4 - 1 --> time 3 bzw. day 4 then becomes time 0 bzw. day 1)
    # NOTE: Decreases number of observations as events before the day_observation_starts are dropped
    patient_transitions <- re_code_start_time(patient_transitions, day_observation_starts)

    assert_no_instant_transitions(patient_transitions)
    assert_no_transitions_from_censored(patient_transitions)
    assert_only_allowed_transitions_observed(patient_transitions)

    # Finally: Return df with renamed columns. Rename at last to ensure that all previous steps work with the original column names
    if (length(rename_mapping)) {
        patient_transitions <- patient_transitions |>
            dplyr::rename_with(.fn = ~ rename_mapping |>
                unlist() |>
                unname(), .cols = names(rename_mapping))
    }

    return(patient_transitions)
}


create_model_df <- function(
    patient_long,
    # Mapping from event_type to state names
    # E.g. "mv_start" and "mv_discontinued" both map to "mv:yes" and "mv:no", respectively
    # NOTE: All states that are not mentioned in the mapping remain the same
    # NOTE: Ensure that the states are named such that they are valid R names (e.g. no spaces)
    # NOTE: Ensure that the states are named such that they can be ordered properly (e.g. "mv:no" < "mv:yes" < "hospital" < "discharge" < "death")
    #       This is relevant for pammtools::add_counterfactual_transitions() which orders the states alphabetically
    #       (i.e. use prefixes like "01_", "02_", ... or "mv:no", "mv:yes", ...)
    #       The order is relevant for the visualization of the transition matrix and the interpretation of the model results
    #       (i.e. which states are considered "better" or "worse")
    state_mapping = list(
        "icu_admission" = "mv:no",
        "mv_start" = "mv:yes",
        "mv_discontinued" = "mv:no",
        "icu_discharge" = "hospital",
        "hospital_discharge" = "discharge",
        "death" = "death",
        "censored" = "censored"
    ),
    # Specify some columns to be renamed. Rest remains the same
    # Format: list("old_name" = "new_name", ...)
    rename_mapping = list(
        "study_id" = "id",
        "state" = "from",
        "next_state" = "to"
    ),
    absorbing_states = c("death", "discharge"),
    day_observation_starts = 4,
    debug = FALSE    
) {
    "
        Based on the patient_long data frame (i.e. patient in long format), create a df containing the transitions
    "
    start_stop = patient_long |>
            create_start_stop_format(
                state_mapping = list(
                    "icu_admission" = "mv:no",
                    "mv_start" = "mv:yes",
                    "mv_discontinued" = "mv:no",
                    "icu_discharge" = "hospital",
                    "hospital_discharge" = "discharge",
                    "death" = "death",
                    "censored" = "censored"
                ),
                debug = debug,
                day_observation_starts = day_observation_starts
            ) 
    return(
        start_stop |>
            augment_data(debug = debug)
    )
    # patient_transitions = patient_long |> create_start_stop_format(state_mapping)
    # augmented_data = augment_data(patient_transitions)
    # return(augmented_data)
}

get_state <- function(event_type,
                      state_mapping) {
    return(state_mapping[event_type] |> unlist() |> unname())
}


# TODO: ensure "cens" transitions / to-states are handled properly, currently if they were to occur as a state (not as extra variable 'censored'), they would create a new model
create_per_transition_single_state_task <- function(task_multi_state, .transition, .transition_num) {
    TaskSurv$new(
        paste("icu", .transition_num, .transition),
        backend = task_multi_state$clone()$data() |> dplyr::filter(transition_num == .transition_num) |> dplyr::mutate(
            status = dplyr::case_when(
                censored ~ 0,
                TRUE ~ 1
            )
        ),
        time = "tstop",
        event = "status"
    )
}

create_ped_data <- function(patient_transitions, timescale = "calendar") {
    ped <- pammtools::as_ped(
        data = patient_transitions,
        ### Confounder Model:
        # -	n_days_oral_nutrition_d1_4: number of days with oral or parenteral nutrition between days 0-4 post admission
        # -	n_days_low_protein_intake_d1_4: number of days with protein intake < 0.8 g/kg day
        # -	n_days_low_calorie_intake_d1_4: numer of days with a calorie intake > 70% of target between days 0-4 post admission
        # -	n_days_propofol_d1_4: number of days with propofol therapy between days 0-4 post admission
        # -	year: year of therapy
        # -	apache_score: Apache II score at admission
        # -	primary_diagnosis: admission diagnosis
        # -	admission_type: admission category (surgical elective/emergency, medical)
        # -	age: age
        # -	sex: sex
        # -	bmi: BMI
        # -	icu_id: a random ICU effect
        formula = Surv(tstart, tstop, status) ~ n_days_oral_nutrition_d1_4 + n_days_low_protein_intake_d1_4 + n_days_low_calorie_intake_d1_4 + n_days_propofol_d1_4 +
            year + apache_score + primary_diagnosis + admission_type + age + sex + bmi + icu_id +
            completed_mv_duration + country_id,
        transition = "transition", 
        # Use Calendar time! (default is gap time)
        # Gap time: Start at tstart = 0 whenever transition to new state and tstop = calender_stop_time - calender_start_time
        # But calender time considers that 
        # e.g. a patient being discharged from ICU (i.e. longer stay in ICU) has a different hazard to be discharged from hospital than a patient only briefly on ICU
        # NOTE: Duration in mv:yes is considered by completed_mv_duration
        timescale = timescale,
        id = "id",
        cut = seq(from = 0, to = max(patient_transitions$tstop), by = 1)
    )

    ped <- ped |>
        dplyr::left_join(
            by = "transition",
            patient_transitions |> dplyr::select(transition, transition_label) |> unique()
        )
    ped$transition <- factor(ped$transition, levels = unique(ped$transition))
    ped <- ped |> 
        dplyr::mutate(
            from_mvno = as.factor(startsWith(as.character(transition_label), "mv:no")), 
            has_completed_mv = as.factor(completed_mv_duration > 0)
        ) |> 
        dplyr::mutate(
            trans_1_4 = as.numeric(transition == "1->4"),
            trans_1_5 = as.numeric(transition == "1->5"),
            trans_2_1 = as.numeric(transition == "2->1"),
            trans_2_5 = as.numeric(transition == "2->5"),
            trans_3_2 = as.numeric(transition == "3->2"),
            trans_3_5 = as.numeric(transition == "3->5")
        )

    return(ped |> dplyr::arrange(id, tstart))
}


select_strata <- function(
    ped,
    save_mdl = TRUE,
    mdl_path = "consulting05-2025-mv/results/",
    mdl_name = "DEFAULT",
    save_plots = TRUE,
    plt_path = "consulting05-2025-mv/results/",
    debug = TRUE) {
    # Use PEM to identify the necessary strata, i.e. the variables for which PH assumption is violated
    # baseline: Assumes all PH. Use Schoenfeld residuals to identify variables violating PH
    # Fit model with selected strata
    # Initial model: I use no strata I guess...
    # -> Can I use something like forward selection to identify relevant strata?
    # Maybe as "backup" for the Schoenfeld residuals approach

    # NOTE: To manually calculate the Schoenfeld residuals, adjust the data to be dummy encoded for all categorical variables
    #       This is because the residuals are calculated per variable, so for categorical variables, we need to have them as separate variables
    #       Alternatively, use model.matrix() to get the design matrix and calculate the residuals based on that
    ped <- ped |>
        # Categorical:
        dplyr::mutate(
            n_days_low_protein_after_day4 = after_day4_indicator * n_days_low_protein_tv,
            n_days_low_calories_after_day4 = after_day4_indicator * n_days_low_calories_tv,
            n_days_propofol_after_day4 = after_day4_indicator * n_days_propofol_tv,
            # Nutrition route: oral, parenteral(reference)
            nutrition_route_oral = dplyr::if_else(nutrition_route == "oral", 1, 0),
            # Year: 2007 2008 2009 2011 2013 2014
            year_2008 = dplyr::if_else(year == 2008, 1, 0),
            year_2009 = dplyr::if_else(year == 2009, 1, 0),
            year_2011 = dplyr::if_else(year == 2011, 1, 0),
            year_2013 = dplyr::if_else(year == 2013, 1, 0),
            year_2014 = dplyr::if_else(year == 2014, 1, 0),
            # Primary diagnosis: respiratory(reference), sepsis, cardio-vascular, neurologic, metabolic, gastrointestinal, missing, orthopedic/trauma, renal
            primary_diagnosis_sepsis = dplyr::if_else(primary_diagnosis == "sepsis", 1, 0),
            primary_diagnosis_cardio_vascular = dplyr::if_else(primary_diagnosis == "cardio-vascular", 1, 0),
            primary_diagnosis_neurologic = dplyr::if_else(primary_diagnosis == "neurologic", 1, 0),
            primary_diagnosis_metabolic = dplyr::if_else(primary_diagnosis == "metabolic", 1, 0),
            primary_diagnosis_gastrointestinal = dplyr::if_else(primary_diagnosis == "gastrointestinal", 1, 0),
            primary_diagnosis_missing = dplyr::if_else(primary_diagnosis == "missing", 1, 0),
            primary_diagnosis_orthopedic_trauma = dplyr::if_else(primary_diagnosis == "orthopedic/trauma", 1, 0),
            primary_diagnosis_renal = dplyr::if_else(primary_diagnosis == "renal", 1, 0),
            # Admission type: surgical elective, medical, surgical emergency (reference)
            admission_type_medical = dplyr::if_else(admission_type == "medical", 1, 0),
            admission_type_elective = dplyr::if_else(admission_type == "surgical elective", 1, 0),
            # Sex: male (reference), female
            sex_female = dplyr::if_else(sex == "female", 1, 0),
            transition_starts_from_mv_no = dplyr::if_else(grepl("5->", transition), 1, 0) # Transition numbers are based on the order of the levels of the transition factor
        )

    baseline <- mgcv::bam(
        formula = ped_status ~ transition +
            # s(tend, by = transition, bs = "cr") + # bs = "tp" vs. bs = "cr"? Seems to be data set size related. See: Wood - GAMs p. 219
            # Time varying variables
            # For now: time varying until day 4, then const. for baseline.
            # TODO: Come back after model comparison among the 3 alternatives and adjust the model. Then, re-run strata selection again. If other strata model is identified, re-run the model comparison with the new strata model
            # n_days_low_protein_before_day4 + n_days_low_calories_before_day4 + n_days_propofol_before_day4 +    # Numerical
            n_days_low_protein_after_day4 + n_days_low_calories_after_day4 + n_days_propofol_after_day4 + # Numerical
            # completed_mv_duration +
            # # Add time varying coefficient
            # s(tend, by = completed_mv_duration) +
            ti(tend, completed_mv_duration, by = transition) +
            # Time constant variables
            ### Factor / Categorical
            # nutrition_route +
            nutrition_route_oral +
            # year +
            year_2008 + year_2009 + year_2011 + year_2013 + year_2014 +
            # primary_diagnosis +
            primary_diagnosis_sepsis + primary_diagnosis_cardio_vascular + primary_diagnosis_neurologic + primary_diagnosis_metabolic + primary_diagnosis_gastrointestinal + primary_diagnosis_missing + primary_diagnosis_orthopedic_trauma + primary_diagnosis_renal +
            # admission_type +
            admission_type_medical + admission_type_elective +
            # sex +
            sex_female +
            ### Numerical
            s(apache_score, by = transition) + s(age, by = transition) + s(bmi, by = transition) + # Numerical
            # Random ICU Effect (frailty)
            s(icu_id, bs = "re"),
        discrete = TRUE,
        family = binomial(),
        # Gompertz:
        # family = binomial(link = "cloglog"),
        data = ped,
        method = "fREML"
    )
    if (save_mdl) saveRDS(baseline, file = paste0(mdl_path, mdl_name, ".Rds"))

    # Calculate multistate-Schoenfeld residuals
    schoenfeld_residuals <- calculate_multistate_schoenfeld(baseline, ped, variables = names(baseline$model)[!names(baseline$model) %in% c("ped_status", "transition", "tstart", "tstop", "tend", "icu_id")])
    # test = calculate_multistate_schoenfeld(baseline, ped, variables = c("apache_score"))
    schoenfeld_residuals <- schoenfeld_residuals |> dplyr::mutate(transition_lab = attr(ped, "transition_mapping")[transition])

    # Residuals for numerical variables
    for (var in c(
        # "n_days_low_protein_before_day4",
        # "n_days_low_calories_before_day4",
        # "n_days_propofol_before_day4",
        "n_days_low_protein_after_day4",
        "n_days_low_calories_after_day4",
        "n_days_propofol_after_day4",
        "completed_mv_duration", "apache_score", "age", "bmi"
    )) {
        plt <- schoenfeld_residuals |>
            dplyr::filter(variable == var) |>
            ggplot(aes(x = event_time, y = schoenfeld_residual)) +
            geom_point() +
            geom_smooth(method = "loess") +
            facet_wrap(~transition_lab) +
            labs(
                title = paste("Schoenfeld residuals for", var),
                x = "Event time",
                y = "Schoenfeld residual (unscaled)"
            )
        print(plt)
        if (save_plots) ggsave(filename = paste0(plt_path, "schoenfeld_", var, ".png"), plot = plt, width = 10, height = 6)
    }

    # Residuals for categorical variables
    for (category in c("sex", "nutrition_route", "year", "primary_diagnosis", "admission_type")) {
        plt <- schoenfeld_residuals |>
            dplyr::filter(grepl(category, variable)) |>
            ggplot(aes(x = event_time, y = schoenfeld_residual, color = variable)) +
            geom_point() +
            geom_smooth(method = "loess") +
            facet_wrap(~transition_lab) +
            labs(
                title = paste("Schoenfeld residuals for", category),
                x = "Event time",
                y = "Schoenfeld residual (unscaled)"
            )
        print(plt)
        if (save_plots) ggsave(filename = paste0(plt_path, "schoenfeld_", category, ".png"), plot = plt, width = 10, height = 6)
    }
    if (debug) browser()
}

calculate_multistate_schoenfeld <- function(mdl, data, variables) {
    # Save Schoenfeld residuals for each transition and variable in a dataframe
    schoenfeld_residuals <- data.frame(
        transition = character(),
        variable = character(),
        event_time = numeric(),
        schoenfeld_residual = numeric()
    )

    # Group data by transition and calculate Schoenfeld residuals per transition (lapply?)
    # Check for each variable if PH holds

    # Approach:
    # Schoenfeld residuals are defined for each covariate at each event time --> iterate through all covariates and their event time
    # Additionally, due to multi-state setting, do this per transition
    for (transition in unique(data$transition)) {
        message(paste("Calculating Schoenfeld residual for transition:", transition))
        transition_data <- data |> dplyr::filter(transition == !!transition)
        # Use only covariable names, i.e. remove ped_status and tstart, tstop bzw. tend
        for (variable in variables) {
            message(paste("- Variable:", variable))
            for (event_time in transition_data |>
                dplyr::filter(ped_status == 1) |>
                dplyr::summarise(.by = tend) |>
                dplyr::pull()) {
                # Calculate Schoenfeld residual for this transition, variable and event time
                schoenfeld <- calculate_schoenfeld_residuals(mdl = mdl, data = transition_data, transition = transition, variable = variable, event_time = event_time)

                # Append to dataframe
                schoenfeld_residuals <- rbind(
                    schoenfeld_residuals,
                    data.frame(
                        transition = transition,
                        variable = variable,
                        event_time = event_time,
                        schoenfeld_residual = schoenfeld
                    )
                )
            }
        }
    }

    return(schoenfeld_residuals)
}

calculate_schoenfeld_residuals <- function(
    mdl, data, transition, variable, event_time) {
    risk_set <- data |>
        dplyr::filter(tstart < event_time & tend >= event_time)

    risk_set <- risk_set |>
        # Set-up all variables from sa_le_w05-06 p. 26:
        # 1) linear predictor in exp(.)
        # 2) weights are exp(linear predictor) / sum(exp(linear predictor))
        # These weights are then multiplied by x_{jq} to get (weighted) expected value of variable in risk set at time t
        dplyr::mutate(
            linear_predictor = predict(mdl, newdata = risk_set, type = "link"),
            exp_lp = exp(linear_predictor),
            weight = exp_lp / sum(exp_lp)
        )
    # 3) Calculate the right part from the minus sign
    expected_variable_value <- crossprod(risk_set[[variable]], risk_set$weight)

    return(
        # Schoenfeld residual = mean(observed - expected)
        # i.e. s_{(k), q} from slides
        mean(risk_set[[variable]] - rep(expected_variable_value, nrow(risk_set)))
    )
}



run_parallel_model_selection <- function(
    base_model,
    data,
    n_cores,
    addons,
    direction,
    all_variables,
    selection_criterion = "aic",
    lower_model = NULL,
    epsilon = 1e-3,
    verbose = TRUE,
    model_selection_dir = "consulting05-2025-mv/code/models/model_selection/",
    ...) {
    start_time <- Sys.time()
    direction <- match.arg(direction, choices = c("forward", "backward", "both"))
    remaining_addons <- as.character(addons)

    # --- Initial checks ---
    if (!inherits(base_model, "gam") && !inherits(base_model, "bam")) {
        stop("base_model must be a fitted mgcv::gam or mgcv::bam object")
    }
    if (!is.null(lower_model) &&
        (!inherits(lower_model, "gam") && !inherits(lower_model, "bam"))) {
        stop("lower_model must be a fitted mgcv::gam or mgcv::bam object")
    }

    current_model <- base_model
    current_formula <- formula(current_model)
    current_selection_criterion_value <- get_model_selection_criteria(current_model)

    improved <- TRUE
    step_no <- 0

    while (improved) {
        step_start_time <- Sys.time()
        step_no <- step_no + 1
        candidates <- list()
        cand_aics <- numeric()
        actions <- character()
        terms <- character()


        formulas <- get_model_formulas(current_formula, remaining_addons, direction, lower_model = lower_model, all_variables = all_variables)
        message(paste0("=== Step #", step_no, " ==="))
        message(paste("== Current model formula:\n", deparse1(current_formula, width.cutoff = 500L)))
        message(paste0("== Current criterion value [", selection_criterion, "]:", current_selection_criterion_value))


        models <- fit_models(
            formulas = formulas,
            data = data,
            n_cores = n_cores,
            step_no = step_no
        )
        candidates <- models |> dplyr::filter(!is.na(selection_criterion))

        # --- Evaluate candidates ---
        if (nrow(candidates) == 0) {
            if (verbose) cat("No candidate terms could be fitted. Stopping.\n")
            break
        }

        best_candidate <- candidates |>
            dplyr::filter(selection_criterion == min(selection_criterion)) |>
            # In case two models have the same AIC, we just select the first one with the smallest value
            head(1) |>
            dplyr::mutate(delta_criterion = current_selection_criterion_value - selection_criterion)

        # --- Apply step if meaningful improvement ---
        if (best_candidate$delta_criterion > epsilon) {
            lookup_filepath <- "consulting05-2025-mv/code/models/model_selection/model_lookup_file.txt"
            create_lookup_df(lookup_filepath, return_formula_as_string = TRUE) |>
                dplyr::select(-key) |>
                dplyr::mutate(
                    best = dplyr::if_else(formula == best_candidate$formula, TRUE, best),
                    # NOTE: fwrite cannot handle saving formulas bzw. language objects
                    # formula = deparse1(formula, width.cutoff = 500L)
                ) |>
                data.table::fwrite(lookup_filepath, sep = ";")

            current_formula <- as.formula(best_candidate$formula)
            current_selection_criterion_value <- best_candidate$selection_criterion

            if (best_candidate$addon != "none") {
                # If a term was added on, remove it from remaining.
                remaining_addons <- setdiff(remaining_addons, best_candidate$addon)
                message(paste0("== Added: "), best_candidate$addon)
            } else {
                # If a term was simplified (again), add the removed part to the remaining addons
                message(paste0("== Removed: "), best_candidate$reduced)
            }

            if (length(remaining_addons == 0) & direction == "forward") improved <- FALSE
        } else {
            improved <- FALSE
        }
        message(paste0("== Step Duration: ", difftime(Sys.time(), step_start_time, units = "mins"), "\n"))
    }

    message("== Identified best model according to selection. Fitting final time to return model...")
    return(try(mgcv::bam(formula = as.formula(best_candidate$formula), data = data, discrete = TRUE, family = binomial(), method = "fREML", gamma = 1.4), silent = TRUE))
    message(paste0("== Total Runtime: ", difftime(Sys.time(), start_time, units = "mins")))
}

get_model_selection_criteria <- function(
    current_model,
    selection_criteria = "aic") {
    if (selection_criteria == "aic") {
        return(AIC(current_model))
    }
}

get_terms_in_formula <- function(formula) {
    return(attr(terms(formula), "term.labels"))
}

identify_variable_of_term <- function(term, all_variables) {
    # Takes ONE term and find the corresponding variable for it
    var_position <- lapply(
        all_variables,
        function(variable) {
            return(grepl(pattern = sprintf("\\b%s\\b", variable), term))
        }
    ) |> unlist()

    # In case the variable is not part of all variables - like transition - return NA
    if (any(var_position)) {
        return(all_variables[var_position])
    }
    return("_")
}

identify_variable_of_term_set <- function(terms, all_variables) {
    var_group <- lapply(
        terms,
        function(term) {
            identify_variable_of_term(term, all_variables)
        }
    ) |> unlist()

    return(split(terms, var_group))
}

append_addon_to_formula <- function(formula, addon, all_variables) {
    # Figure out which variable the addon refers to
    var_of_addon <- identify_variable_of_term(addon, all_variables)
    # Remove all current appearances of this variable and add addon
    term_set <- get_terms_in_formula(formula)
    named_term_set <- identify_variable_of_term_set(term_set, all_variables)
    new_term_set <- c(
        # current term set without all occurances of the variable
        named_term_set[!names(named_term_set) == var_of_addon] |>
            unname() |>
            unlist(),
        # include addon to new formula
        addon
    )

    new_formula <- as.formula(paste0("ped_status ~ ", paste0(new_term_set, collapse = " + ")))
    return(new_formula)
}

get_model_formulas <- function(current_formula, remaining_addons, direction, all_variables, lower_model = NULL, verbose = FALSE) {
    # Returns list of all formulas based on the the direction
    formulas <- c()

    # --- FORWARD STEP ---
    if (direction %in% c("forward", "both") && length(remaining_addons) > 0) {
        for (i in seq_along(remaining_addons)) {
            addon <- remaining_addons[i]
            new_formula <- try(append_addon_to_formula(current_formula, addon, all_variables), silent = TRUE)
            attr(new_formula, "addon") <- addon
            attr(new_formula, "reduced") <- "none"

            if (inherits(new_formula, "try-error")) {
                if (verbose) print("Formula update failed, skip")
                next
            }
            formulas <- c(new_formula, formulas)
        }
    }

    # --- BACKWARD STEP ---
    if (direction %in% c("backward", "both")) {
        # If backward step, then remove whole variable and add as linear? Else, we might run into the issue of adding two terms, removing only 1 and then we have weird model again..
        current_terms <- attr(terms.formula(current_formula), "term.labels")
        # If lower_model given, get lower terms (never remove below that):
        # Every variable of the lower_term model should be included. Thus, a variable may only be replaced by its counter part in the lower_model
        if (!is.null(lower_model)) {
            lower_terms <- attr(terms.formula(formula(lower_model)), "term.labels")
            # For each variable in lower_term model, check if current formula has same complexity:
            named_lower_terms <- identify_variable_of_term_set(lower_terms, all_variables)
            named_current_terms <- identify_variable_of_term_set(attr(terms.formula(current_formula), "term.labels"), all_variables)
            reducable <- c()
            for (name in names(named_lower_terms)) {
                # When variable are not supposed to be exchanged, their name is "_"
                if (name == "_") next
                diff <- named_lower_terms[[name]] != paste(named_current_terms[[name]], collapse = " + ")
                if (!diff) next
                reducable <- c(name, reducable)
            }
        }
        if (length(reducable) > 0) {
            for (name in reducable) {
                named_current_terms[[name]] <- named_lower_terms[[name]]
                new_formula <- try(as.formula(paste0("ped_status ~ ", paste0(named_current_terms |> unlist() |> unname(), collapse = " + "))), silent = TRUE)
                if (inherits(new_formula, "try-error")) {
                    if (verbose) print("Formula update failed, skip")
                    next
                }

                attr(new_formula, "addon") <- "none"
                attr(new_formula, "reduced") <- name
                formulas <- c(new_formula, formulas)
            }
        }
    }

    return(formulas)
}

fit_models <- function(formulas, data, n_cores, step_no, model_selection_dir = "consulting05-2025-mv/code/models/model_selection/", model_lookup_filename = "model_lookup_file.txt") {
    lookup_df <- create_lookup_df(paste0(model_selection_dir, model_lookup_filename))

    result_list <- foreach(
        idx = seq_along(formulas),
        .combine = "c",
        .inorder = FALSE, # allow out-of-order completion
        .errorhandling = "remove", # drop failed iterations automatically; ! Comment out for debuggin!
        .packages = c("mgcv"), # packages needed on workers
        .export = c("get_model_selection_criteria", "fit_model", "load_model_fit", "save_model_fit") # objects/functions used
    ) %dorng% {
        list(fit_model(formulas[[idx]], data, step_no, lookup_df)) # Wrap another list around it due to how results are combined (NOTE: list combine went crazy tho so choose c-combine)
    }

    return(data.table::rbindlist(result_list, use.names = TRUE, fill = TRUE))
}


fit_model <- function(formula, data, step_no, lookup_df, verbose = FALSE, model_selection_dir = "consulting05-2025-mv/code/models/model_selection/", model_lookup_filename = "model_lookup_file.txt") {
    addon <- attr(formula, "addon")
    reduced <- attr(formula, "reduced")
    result <- list(formula = deparse1(formula, width.cutoff = 500L), error = "none", selection_criterion = Inf, step_no = step_no, addon = addon, reduced = reduced)

    loaded_fit <- load_model_fit(formula, lookup_df)
    model_already_fitted <- nrow(loaded_fit) != 0

    if (model_already_fitted) {
        # If the model has already been fitted in previous runs, read the results without fitting the model again
        message("= Was able to recycle fitted model")
        # Save as string to ensure no messup
        loaded_fit$formula <- deparse1(loaded_fit$formula[[1]], width.cutoff = 500L)

        result <- as.list(loaded_fit)
    } else {
        # The model has not been fitted yet, so we fit it and save the model as well as the results
        fit <- try(mgcv::bam(formula = formula, data = data, discrete = TRUE, family = binomial(), method = "fREML", gamma = log(nrow(data))/2, select = TRUE), silent = TRUE)
        if (inherits(fit, "try-error")) {
            if (verbose) print("Could not fit")
            result$error <- attr(fit, "condition")$message
        } else {
            result$selection_criterion <- get_model_selection_criteria(fit)
        }

        # To not have clashing IDs - which are supposed to identify the model - use random numbers
        # Sounds weird, but the ID simply needs to be unique. So the one thing that would mess up my saving process is if two worker access the file at the same time
        # Because then, the last ID is the same. If the new ID is deterministic based on the previous ID, the two workers fit a different model with the same id...
        # result$id = sample.int(1e10, 1)
        # Flag to denote the best model of the run
        result$best <- FALSE

        save_model_fit(result, paste0(model_selection_dir, model_lookup_filename))
    }

    return(result)
}


save_model_fit <- function(result, model_lookup_filepath) {
    # After fitting a model, add an info row to the model_lookup_file

    # Save the results of the model fit
    data.table::fwrite(result |> data.table::as.data.table(), model_lookup_filepath, append = TRUE, sep = ";")

    # Save fitted model - delete later on to not clutter the directory
    # But if not saved, I'd have to fit the model of choice again after selection by criterion
    # if (is.na(result$error)) {
    #     saveRDS(fit, file = paste0(model_selection_dir, "model_", result$id, ".Rds"))
    # }
}


create_lookup_df <- function(model_lookup_filepath, return_formula_as_string = FALSE) {
    lookup_df <- data.table::fread(model_lookup_filepath, sep = ";", showProgress = FALSE, fill = TRUE) |>
        dplyr::mutate(
            # Ensure that formatting doesnt go crazy:
            formula = gsub('"+', '"', formula),
            addon = gsub('"+', '"', addon),
            key = dplyr::row_number()
        )

    if (!return_formula_as_string) {
        lookup_df$formula <- lapply(
            lookup_df$formula,
            as.formula
        )                   
    }

    return(lookup_df)
}

load_model_fit <- function(formula, lookup_df) {
    # Use the model_lookup file to load the model results, if it already exists.
    # If no model could be found, return NULL for the model to be fitted later on
    lookup_key <- -1 # Use an impossible key (bzw. row index) to return no rows in case no model with that formula has yet been fitted
    for (key in lookup_df$key) {
        lookup_formula <- lookup_df |>
            dplyr::filter(key == !!key) |>
            dplyr::pull(formula)
        lookup_formula <- lookup_formula[[1]]

        diff <- setdiff(attr(terms(formula), "term.label"), attr(terms(lookup_formula), "term.label"))

        if (length(diff) == 0) {
            lookup_key <- key
            break
        }
    }

    return(
        lookup_df |>
            dplyr::filter(key == lookup_key) |>
            # There should never be multiple model fits, but use head to ensure running w/o failure
            head(1)
    )
}




create_ped_from_sim = function(
  sim_data, 
  event_by_state = list(
    "2" = "mv_discontinued",
    "4" = "hospital_discharge", 
    "1" = "icu_discharge",
    "5" = "death"
  )
){
    # Function to put simulated data into patient_long format, i.e. 
  # To copy patient_long structure correctly, an initial "event" at time = 0 is necessary:
  zero_row_for_insertion = sim_data |> 
    dplyr::group_by(id) |> 
    dplyr::filter(tstart == 0) |> 
    dplyr::ungroup() |> 
    dplyr::mutate(event_type = "mv_start", .after = tend) |> 
    dplyr::select(study_id = id, icu_id, country_id, time = tstart, transition, dplyr::everything(), - c(transition, tend)) 

  # Split transition column in from and to column
  # NOTE: Assume that time when transition takes place is at tend
  working_df = sim_data |> 
    dplyr::select(study_id = id, icu_id, country_id, time = tend, transition, dplyr::everything()) |> 
    tidyr::separate(transition, sep = "->", into = c("from", "to")) 

  # Grab event names based on state patient transitions to
  working_df = working_df |> 
    dplyr::filter(from != to) |> 
    # NOTE: At this point, completed_mv_duration is 0, so we grab max value as completed_mv_duration is constant if non-zero
    dplyr::mutate(.by = study_id, completed_mv_duration = max(completed_mv_duration)) |> 
    dplyr::mutate(.after = to, event_type = as.factor(unlist(event_by_state[as.character(to)], use.names = FALSE))) |> 
    dplyr::select(-c(from, to, tstart))

  sim_long = dplyr::bind_rows(working_df, zero_row_for_insertion) |> 
      dplyr::arrange(study_id, time) |> 
      dplyr::select(-ped_status)

  sim_transitions = create_model_df(sim_long)

  ped_sim <- create_ped_data(sim_transitions) 

  return(ped_sim)
}


calc_martingale_resid = function(
  model, 
  ped_data,
  # If model was not fitted to the given data, refit the model to determine the residuals
  # Then use the model$formula to refit
  refit_model = FALSE
){
  if (refit_model){
    message("Refitting model...")
    model = mgcv::bam(
      formula = model$formula,
      family   = binomial(),          
      discrete = TRUE,
      method   = "fREML",
      data     = ped_data
    )
    message("Model fitted. Proceeding...")
  }

  # Following p. 82 of Tutz DT survival: 
  # Martingales for i = 1, ..., n use the differences between the transition indicators and the estimated probabilities of failure
  ped_data$pred = predict(model, type = "response", newdata = ped_data)
  martingales = ped_data |> 
    dplyr::mutate(
      diff = ped_status - pred
    ) |> 
    dplyr::summarise(
      .by = c(transition, id),
      resid = sum(diff),
      t_i = length(diff)
    )

  return(martingales) 
}

plot_martingale_resid = function(ped_data, model, variable, refit_model = FALSE){

  martingales = calc_martingale_resid(model = model, ped_data = ped_data, refit_model = refit_model)
  message(paste0("Plotting martingale residuals for ", variable))

  plot_df = martingales |> 
    dplyr::arrange(id, transition) |> 
    dplyr::left_join(
      ped_data |> dplyr::select(id, transition, dplyr::all_of(c(variable))) |> unique(),
      by = c("id", "transition")
    ) 
   
  p = plot_df |> 
    ggplot(aes_string(y = "resid", x = variable)) + 
    geom_point() + 
    # geom_smooth() + 
    facet_wrap(~transition)
  
  ggsave(plot = p, filename = paste0(plot_dir, "martingales.png"))
}


fit_mgcv = function(ped, fit_model = TRUE){
  ### Aparently, mgcv allows shrinkage towards 0 using bs = "ts" and with shrinkage = TRUE keyword (equates to double shrinkage)
  # See: https://cran.r-project.org/web/packages/mgcv/mgcv.pdf
  # > "ts" penalizes 0 space (p. 290) --> This does not seem to work at all... So I go back to cr splines since there I can display EDFs in summary
  # > select can shrink to 0 (p. 59)
  ### For categorical interactions, cannot use this spline = "ts" approach. 
  # Instead, use Ridge-like penalty using paraPen
  # > Ridge like pen (p. 85)
  # SEE Exmaple at: https://stat.ethz.ch/R-manual/R-devel/RHOME/library/mgcv/html/gam.models.html
  # (Also: https://stats.stackexchange.com/questions/340387/gam-selection-when-both-smooth-and-parametric-terms-are-present)
  # NOTE: "The paraPen argument should be a list with elements having names corresponding to the terms being penalized" --> use model.matrix! 

  # Fit model:
  model_mgcv <- mgcv::bam(
    ped_status ~ 
      #  transition     transition_label      events
      #  1->4           hospital->discharge     7945
      #  1->5           hospital->death          924
      #  2->1           mv:no->hospital        10902
      #  2->5              mv:no->death          636
      #  3->2             mv:yes->mv:no        11340
      #  3->5             mv:yes->death         2384
      transition +          # parametric main effect
      # --- Time main effect (per transition)
      ti(tend, by = transition, bs = "ts", k = 5) +

      # --- completed MV duration main effect (per transition)
      ti(completed_mv_duration, by = trans_1_4, bs = "ts", k = 5) +
      ti(completed_mv_duration, by = trans_1_5, bs = "ts", k = 5) +
      ti(completed_mv_duration, by = trans_2_1, bs = "ts", k = 5) +
      ti(completed_mv_duration, by = trans_2_5, bs = "ts", k = 5) +

    #   ti(tend, year,     by = trans_3_2, bs = c("ts", "fs"), k = c(5, 5)) +
    #   ti(tend, year,     by = trans_3_5, bs = c("ts", "fs"), k = c(5, 5)) +
    #   ti(tend, year,     by = trans_2_1, bs = c("ts", "fs"), k = c(5, 5)) +

      ti(tend, completed_mv_duration, by = trans_1_4, bs = c("ts","ts"), k = c(5,5)) +
      ti(tend, completed_mv_duration, by = trans_1_5, bs = c("ts","ts"), k = c(5,5)) +
      ti(tend, completed_mv_duration, by = trans_2_1, bs = c("ts","ts"), k = c(5,5)) +
      ti(tend, completed_mv_duration, by = trans_2_5, bs = c("ts","ts"), k = c(5,5)) +

      # --- Time-varying effects for baseline covariates:
      # main effects of confounders: 

      # s(apache_score, by = transition, bs = "ts", k = 10) 
      s(apache_score, by = transition, bs = "ts", k = 5) + 
      s(age,          by = transition, bs = "ts", k = 5) +
      s(bmi,          by = transition, bs = "ts", k = 5) +

      # --- Early nutrition summary (numeric, parametric to start)
      n_days_oral_nutrition_d1_4      +  
      n_days_low_protein_intake_d1_4  +  
      n_days_low_calorie_intake_d1_4  +  
      n_days_propofol_d1_4            +  

      # --- Categorical covariates
      year                  +  
      primary_diagnosis     +  
      admission_type        +  
      sex                   +

      # --- Random ICU effect 
      # Country random effect: transition:(country > icu_id)
      # NOTE: Because icu ids are unique per country already, adding hierarchy in mgcv is simply adding 
      # s(country_id, bs = "re", by = transition) + 
      # Random ICU Effect (frailty)
    #   s(icu_id, bs = "re", by = transition),
      s(icu_id, bs = "re"),
    # family   = binomial(link = "cloglog"),          
    family   = binomial(),          
    discrete = TRUE,
    select   = TRUE,               # double-penalty enables near-dropping of smooths
    method   = "fREML",
    fit      = fit_model,
    data     = ped 
  )
}


enforce_deterministic_mvyes_hazards = function(ndf, obs_start_day, mvyes_state_idx = "3"){
    grab_relevant_hazards = function(data){
        data |> dplyr::filter(from != mvyes_state_idx, completed_mv_duration <= tend) |> dplyr::pull(hazard) 
    }
    # If completed_mv_duration is used as covariate in the model, the inital patient jounrey ins acutally deterministic
    # i.e. we enforce everyone with a given mv_duration to stay exactly that duration in mv:yes
    # Thus: 
        # - set hazards to 0 while patient has to remain in mv:yes
        # - set hazards to 1 while patient left mv:yes 
        # - use conditional cause specific hazards [conditioned on "any cause"] when tend == completed_mv_duration 
            # --> i.e. divide cause specific hazards by all cause hazard at t

    data_grouping = dplyr::group_vars(ndf)
    ndf = ndf |> dplyr::ungroup()

    init_ndf = ndf
    # Save the currently calculated hazards to plot them as sanity display
    ndf$ghost_hazard = ndf$hazard
    # Hazard to 0 where patient must still remain in mv:yes bc completed_mv_duration is larger than time spent in state
    # ndf[ndf$completed_mv_duration > ndf$tend + (obs_start_day - 1) & ndf$from == mvyes_state_idx, "hazard"] = 0
    ndf[ndf$completed_mv_duration > ndf$tend + (obs_start_day - 1), "hazard"] = 0
    # Hazard to 1 as survival in state must be set to 0
    ndf[(ndf$completed_mv_duration < ndf$tend + (obs_start_day - 1) & ndf$from == mvyes_state_idx), "hazard"] = 0
    # # Use conditional cause specific hazard to identify the transitions
    ndf[
        (ndf$completed_mv_duration == ndf$tend + (obs_start_day - 1) & ndf$from == mvyes_state_idx), 
        "hazard"
    ] = ndf |> 
        dplyr::filter(completed_mv_duration == tend + (obs_start_day - 1), from == mvyes_state_idx) |> 
        dplyr::select(transition, from, completed_mv_duration, hazard) |> 
        dplyr::mutate(.by = c(from, completed_mv_duration), all_cause_hazard = sum(hazard)) |> 
        dplyr::mutate(cond_hazard = hazard / all_cause_hazard) |> 
        dplyr::pull(cond_hazard)

    # Check that I only adjusted the hazards leaving mv:yes
    other_hazards_init_value = init_ndf |> grab_relevant_hazards()
    other_hazards_post_value = ndf |> grab_relevant_hazards()
    other_hazards_unchanged = other_hazards_init_value == other_hazards_post_value

    if (!all(other_hazards_unchanged)){
        browser()
        # Affected hazards
        before = init_ndf |> dplyr::filter(from != mvyes_state_idx)
        after = ndf |> dplyr::filter(from != mvyes_state_idx) 
        before[!other_hazards_unchanged, ] |> dplyr::select(transition, tend, completed_mv_duration)
    }
    ndf = ndf |> dplyr::mutate(ghost_hazard = dplyr::if_else(from == mvyes_state_idx, hazard, ghost_hazard))
    return(ndf |> dplyr::group_by(dplyr::across(dplyr::all_of(data_grouping))))
}

# Add hazard, cumu hazard and trans probs
get_plot_df = function(ndf, mdl, transitions, ci_hazard = FALSE, ci_trans = FALSE, nsim = 100, alpha = 0.05, obs_start_day = 4){
  # Allow a Flag to not adjust the hazard, i.e. an unconditional view on completed_mv_duration
  # This is done using the flag -1 in completed_mv_duration: 
  ignore_completed_mv_duration = all(unique(ndf$completed_mv_duration) == -1)
  # Get Identity matrix with column / row names corresponding to all observed transitions
  diag_transition_matrix = get_named_transition_matrix(transitions)

  ndf$hazard = predict(mdl, type="response", newdata = ndf)
  ndf = ndf |> dplyr::mutate(from = sub("->(.*)", "", transition), to = sub("(.*)->", "", transition)) 
  if (!ignore_completed_mv_duration) {
    ndf = enforce_deterministic_mvyes_hazards(ndf, obs_start_day = obs_start_day)
  }

  ndf = ndf |> 
    dplyr::group_by(
        age, apache_score, bmi, year, primary_diagnosis, admission_type, sex,  
        n_days_oral_nutrition_d1_4, n_days_low_protein_intake_d1_4, n_days_low_calorie_intake_d1_4, n_days_propofol_d1_4, 
        completed_mv_duration, transition
    ) |>
    dplyr::arrange(
        age, apache_score, bmi, year, year, primary_diagnosis, admission_type, sex,  
        n_days_oral_nutrition_d1_4, n_days_low_protein_intake_d1_4, n_days_low_calorie_intake_d1_4, n_days_propofol_d1_4, 
        completed_mv_duration, transition, tend
    ) 
  ndf = ndf |>
    # Dont need it
    # dplyr::mutate(
    #   cumu_hazard = cumsum(hazard)
    # ) |> 
    add_trans_prob(diag_transition_matrix)

  if (ci_hazard){
    ndf = ndf |> 
        add_hazard_ci(object = mdl, nsim = nsim, alpha = alpha)
  }
  if (ci_trans) {
    ndf = ndf |> 
        add_trans_ci(diag_transition_matrix = diag_transition_matrix, object = mdl, nsim = nsim, alpha = alpha)
  }

  return(ndf |> dplyr::ungroup())
}

add_hazard_ci = function(newdata, object, nsim, alpha, obs_start_day = 4){
  ignore_completed_mv_duration = all(unique(newdata$completed_mv_duration) == -1)

  X     <- mgcv::predict.gam(object, newdata = newdata, type = "lpmatrix")
  coefs <- coef(object)
  V     <- object$Vp

  # define groups: 1. all grouping variables -> cumu hazards, 2. all but transition -> trans_prob
  groups_array <- dplyr::group_indices(newdata)
  groups_trans <- newdata |> dplyr::ungroup(transition) |> dplyr::group_indices()

  # Use object to identify used family which contains the link / respose function
  fam = object$family
  sim_coef_mat <- mvtnorm::rmvnorm(nsim, mean = coefs, sigma = V)
  sim_fit_mat <- apply(sim_coef_mat, 1, function(z) fam$linkinv(X %*% z))

  # create list with replicated newdata
  nlst <- as.list(replicate(nsim, newdata[,c("tend", "transition", "completed_mv_duration", "from")], simplify=F))

  # add cumu-hazard in each element and calculate trans_prob with perturbed hazards
  nlst <- lapply(1:nsim, function(i) {
    nlst[[i]] <- cbind(nlst[[i]], hazard = sim_fit_mat[, i]) # add hazard
    # Set the hazards where completed_mv_duration > tend to 0! 
        # bzw. we start observations LATER than day 1 --> on time 0, the mv duration may be alrger than 0

    if (!ignore_completed_mv_duration) {
        nlst[[i]] = enforce_deterministic_mvyes_hazards(nlst[[i]], obs_start_day = obs_start_day)
    }
    # nlst[[i]][nlst[[i]]$completed_mv_duration > nlst[[i]]$tend + (obs_start_day - 1), "hazard"] = 0
    nlst[[i]] = nlst[[i]] |> dplyr::mutate(from = sub("->(.*)", "", transition), to = sub("(.*)->", "", transition)) 

    nlst[[i]]
  })

  sim_haz <- do.call(cbind, lapply(nlst, function(df) df$hazard))
  newdata$hazard_lower <- apply(sim_haz, 1, quantile, probs = alpha / 2)
  newdata$hazard_upper <- apply(sim_haz, 1, quantile, probs = 1 - alpha / 2)

  newdata

}


  add_trans_prob = function(data, diag_transition_matrix){
    data = data |> dplyr::ungroup(transition) |> dplyr::mutate(trans_prob = NA)
    # List of hazards matrices at each time for each grouping factor
    hazard_matrix_list =  data |> 
      dplyr::group_map(.f = ~ get_transition_matrices(data = .x, diag_transition_matrix = diag_transition_matrix, tend_min = min(data$tend), tend_max = max(data$tend)))

    for (group_idx in unique(dplyr::group_indices(data))) {
      hazard_matrices = hazard_matrix_list[[group_idx]]
      trans_probs = Reduce("%*%", hazard_matrices, accumulate = TRUE)
      data[data |> dplyr::group_indices() == group_idx, ] = data[data |> dplyr::group_indices() == group_idx, ] |> 
        dplyr::rowwise() |> 
        dplyr::mutate(
          trans_prob = trans_probs[[tend]][from, to]
        ) 
    }

    return(data)
  }

  get_transition_matrices = function(data, diag_transition_matrix, tend_min, tend_max, grp = NA){
    lapply(
      tend_min:tend_max, 
      function(t) get_transition_matrix(t = t, data = data, diag_transition_matrix = diag_transition_matrix, grp = grp)
    )
  }

  get_transition_matrix = function(t, data, diag_transition_matrix, grp){
    hazards_df = data |> 
      dplyr::filter(tend == t) |> 
      dplyr::select(from, to, hazard) |> 
      unique()
    
    # Create matrix of 0s to plug the hazards into. "Inherit" from transition matrix
    hazard_matrix = diag_transition_matrix - diag_transition_matrix 

    for (row_idx in 1:nrow(hazards_df)){
      from = hazards_df[row_idx, "from"] |> unlist(use.names = FALSE)
      to = hazards_df[row_idx, "to"] |> unlist(use.names = FALSE)
      hazard = hazards_df[row_idx, "hazard"] |> unlist(use.names = FALSE)

      hazard_matrix[from, to] = hazard
    }

    hazards_t = diag(1 - rowSums(hazard_matrix)) + hazard_matrix
    return(hazards_t)
  }

  get_named_transition_matrix = function(transitions){
    transitions_from = sub("->(.*)", "", transitions) |> unique()
    transitions_to = sub("(.*)->", "", transitions) |> unique()
    observed_states = c(transitions_from, transitions_to) |> unique() |> sort()
    transition_matrix = diag(1, nrow = length(observed_states))
    colnames(transition_matrix) = rownames(transition_matrix) = observed_states

    return(transition_matrix)
  }



### Add CIs for transition probabilitiy
# Based on pammtools: https://github.com/adibender/pammtools/blob/master/R/add-functions.R
add_trans_ci <- function(newdata, object, diag_transition_matrix, nsim, alpha, obs_start_day = 4){
  ignore_completed_mv_duration = all(unique(newdata$completed_mv_duration) == -1)

  newdata = newdata |> 
    dplyr::mutate(from = sub("->(.*)", "", transition), to = sub("(.*)->", "", transition)) 
    # dplyr::group_by(year, primary_diagnosis, admission_type, sex,  n_days_oral_nutrition_d1_4, n_days_low_protein_intake_d1_4, n_days_low_calorie_intake_d1_4, n_days_propofol_d1_4, completed_mv_duration, transition) |>
    # dplyr::arrange(year, primary_diagnosis, admission_type, sex,  n_days_oral_nutrition_d1_4, n_days_low_protein_intake_d1_4, n_days_low_calorie_intake_d1_4, n_days_propofol_d1_4, completed_mv_duration, transition, tend) 

  X     <- mgcv::predict.gam(object, newdata = newdata, type = "lpmatrix")
  coefs <- coef(object)
  V     <- object$Vp

  # define groups: 1. all grouping variables -> cumu hazards, 2. all but transition -> trans_prob
  groups_array <- dplyr::group_indices(newdata)
  groups_trans <- newdata |> dplyr::ungroup(transition) |> dplyr::group_indices()

  # Use object to identify used family which contains the link / respose function
  fam = object$family
  sim_coef_mat <- mvtnorm::rmvnorm(nsim, mean = coefs, sigma = V)
  sim_fit_mat <- apply(sim_coef_mat, 1, function(z) fam$linkinv(X %*% z))

  # create list with replicated newdata
  nlst <- as.list(replicate(nsim, newdata[,c("tend", "transition", "completed_mv_duration", "from")], simplify=F))

  # add cumu-hazard in each element and calculate trans_prob with perturbed hazards
  nlst <- lapply(1:nsim, function(i) {
    nlst[[i]] <- cbind(nlst[[i]], hazard = sim_fit_mat[, i]) # add hazard
    # Set the hazards where completed_mv_duration > tend to 0! 
        # bzw. we start observations LATER than day 1 --> on time 0, the mv duration may be alrger than 0

    if (!ignore_completed_mv_duration) {
        nlst[[i]] = enforce_deterministic_mvyes_hazards(nlst[[i]], obs_start_day = obs_start_day)
    }
    # nlst[[i]][nlst[[i]]$completed_mv_duration > nlst[[i]]$tend + (obs_start_day - 1), "hazard"] = 0
    nlst[[i]] = nlst[[i]] |> dplyr::mutate(from = sub("->(.*)", "", transition), to = sub("(.*)->", "", transition)) 

    # Get transition probabilities based on hazards
    nlst[[i]] <- split(nlst[[i]], groups_trans) |> purrr::map_dfr(add_trans_prob, diag_transition_matrix = diag_transition_matrix)

    nlst[[i]]
  })

  sim_trans_probs <- do.call(cbind, lapply(nlst, function(df) df$trans_prob))
  newdata$trans_lower <- apply(sim_trans_probs, 1, quantile, probs = alpha / 2)
  newdata$trans_upper <- apply(sim_trans_probs, 1, quantile, probs = 1 - alpha / 2)

  newdata
}


get_hazard_ratios = function(ndf, ref_model, cmp_model, ci = FALSE, nsim = 100, alpha = 0.05, pal_bias_days = 2, obs_start_day = 4){
  get_hazard_ci = function(newdata, ref_model, cmp_model, nsim, alpha){
      get_sim_fit_mat = function(newdata, object, nsim){
        X     <- mgcv::predict.gam(object, newdata = newdata, type = "lpmatrix")
        coefs <- coef(object)
        V     <- object$Vp

        # Use object to identify used family which contains the link / respose function
        fam = object$family
        sim_coef_mat <- mvtnorm::rmvnorm(nsim, mean = coefs, sigma = V)
        sim_fit_mat <- apply(sim_coef_mat, 1, function(z) fam$linkinv(X %*% z))

        return(sim_fit_mat)
      }
      ref_sim_fit_mat = get_sim_fit_mat(newdata, ref_model, nsim)
      cmp_sim_fit_mat = get_sim_fit_mat(newdata, cmp_model, nsim)

      # create list with replicated newdata
      nlst <- as.list(replicate(nsim, newdata[,c("tend", "transition", "completed_mv_duration", "from", "to")], simplify=F))

      # add cumu-hazard in each element and calculate trans_prob with perturbed hazards
      nlst <- lapply(1:nsim, function(i) {
        ref_sim_ndf = cbind(nlst[[i]], hazard = ref_sim_fit_mat[, i]) 
        cmp_sim_ndf = cbind(nlst[[i]], hazard = cmp_sim_fit_mat[, i]) 

        ref_sim_ndf  = enforce_deterministic_mvyes_hazards(ref_sim_ndf, obs_start_day = obs_start_day)
        cmp_sim_ndf  = enforce_deterministic_mvyes_hazards(cmp_sim_ndf, obs_start_day = obs_start_day)
        # For the palliative bias model, additionally enforce hazard of 0 the first two days someone is discharged from mv:yes
        cmp_sim_ndf[cmp_sim_ndf$from == "2" & cmp_sim_ndf$to == "5" & 2 + cmp_sim_ndf$completed_mv_duration >= cmp_sim_ndf$tend + (obs_start_day - 1), "hazard"] = 0
        cmp_sim_ndf[cmp_sim_ndf$from == "1" & cmp_sim_ndf$to == "5" & 1 + cmp_sim_ndf$completed_mv_duration >= cmp_sim_ndf$tend + (obs_start_day - 1), "hazard"] = 0

        nlst[[i]] <- cbind(nlst[[i]], hazard_ratio = cmp_sim_ndf$hazard / ref_sim_ndf$hazard) # add hazard
        nlst[[i]]
      })

      sim_haz <- do.call(cbind, lapply(nlst, function(df) df$hazard_ratio))
      # NAs may occur in ratio if both hazards were 0
      newdata$hr_lower <- apply(sim_haz, 1, quantile, probs = alpha / 2, na.rm = T)
      newdata$hr_upper <- apply(sim_haz, 1, quantile, probs = 1 - alpha / 2, na.rm = T)

      newdata
      }
  ndf = ndf |> dplyr::mutate(from = sub("->(.*)", "", transition), to = sub("(.*)->", "", transition)) 
  ref_ndf = cmp_ndf = ndf
  ref_ndf$hazard = predict(ref_model, newdata = ndf, type = "response") 
  cmp_ndf$hazard = predict(cmp_model, newdata = ndf, type = "response") 

  ref_ndf = enforce_deterministic_mvyes_hazards(ref_ndf, obs_start_day = obs_start_day)
  cmp_ndf = enforce_deterministic_mvyes_hazards(cmp_ndf, obs_start_day = obs_start_day)
  # For the palliative bias model, additionally enforce hazard of 0 the first two days someone is discharged from mv:yes
  cmp_ndf[cmp_ndf$from == "2" & cmp_ndf$to == "5" & 2 + cmp_ndf$completed_mv_duration >= cmp_ndf$tend + (obs_start_day - 1), "hazard"] = 0
  cmp_ndf[cmp_ndf$from == "1" & cmp_ndf$to == "5" & 1 + cmp_ndf$completed_mv_duration >= cmp_ndf$tend + (obs_start_day - 1), "hazard"] = 0

  ndf = ndf |> 
    dplyr::left_join(ref_ndf |> dplyr::select(transition, tend, hazard), by = c("transition", "tend")) |> 
    dplyr::left_join(cmp_ndf |> dplyr::select(transition, tend, hazard), by = c("transition", "tend"), suffix = c("", "_cmp")) |> 
    dplyr::mutate(hazard_ratio = hazard_cmp / hazard)

  if (ci){
    ndf = get_hazard_ci(ndf, ref_model, cmp_model, nsim, alpha)
  }
  return(ndf)
}







##### Plot

get_state_prob_at_t = function(t, ndf, mdl, transitions, obs_start_day = 4, mv_yes_state_idx = 3, mv_no_state_idx = 2, initial_state_dist = c(0, 0, 0, 0, 0)){
  initial_state_dist[mv_yes_state_idx] = 1
  diag_transition_matrix = get_named_transition_matrix(transitions)

# Supply a 
  ndf$hazard = predict(mdl, type="response", newdata = ndf)

  ndf = ndf |> dplyr::mutate(from = sub("->(.*)", "", transition), to = sub("(.*)->", "", transition)) 
  ndf = enforce_deterministic_mvyes_hazards(ndf, obs_start_day = obs_start_day)

  ndf = ndf |> 
    dplyr::group_by(
        age, apache_score, bmi, year, primary_diagnosis, admission_type, sex,  
        n_days_oral_nutrition_d1_4, n_days_low_protein_intake_d1_4, n_days_low_calorie_intake_d1_4, n_days_propofol_d1_4, 
        completed_mv_duration, transition
    ) |>
    dplyr::arrange(
        age, apache_score, bmi, year, year, primary_diagnosis, admission_type, sex,  
        n_days_oral_nutrition_d1_4, n_days_low_protein_intake_d1_4, n_days_low_calorie_intake_d1_4, n_days_propofol_d1_4, 
        completed_mv_duration, transition, tend
    ) 
  
    ndf = ndf |> dplyr::ungroup(transition) |> dplyr::mutate(trans_prob = NA)
    # List of hazards matrices at each time for each grouping factor
    hazard_matrix_list =  ndf |> 
      dplyr::group_map(.f = ~ get_transition_matrices(data = .x, diag_transition_matrix = diag_transition_matrix, tend_min = min(ndf$tend), tend_max = max(ndf$tend), grp = .y))

    trans_probs_at_fixed_t = list()
    state_dist_at_t = list()
    for (group_idx in unique(dplyr::group_indices(ndf))) {
      hazard_matrices = hazard_matrix_list[[group_idx]]
      trans_probs = Reduce("%*%", hazard_matrices, accumulate = TRUE)

      # NOTE! Hier ist der group_idx die completed_mv_duration, NICHT time
      trans_probs_at_fixed_t[[as.character(group_idx)]] = trans_probs[[t]] 
      
      # If completed_mv_duration is shorter than the day we start our analysis, 
      # a patient ist no longer in state mv:yes, i.e. in this case, the inital state distribution is c(0, 1, 0, 0, 0)
      init_state = initial_state_dist
      if (group_idx <= (obs_start_day - 1)) {
        init_state[mv_yes_state_idx] = 0
        init_state[mv_no_state_idx] = 1
      }
      state_dist_at_t[[as.character(group_idx)]] = init_state %*% trans_probs[[t]]
    }

    return(do.call(rbind, state_dist_at_t) |> as.data.frame() |> dplyr::mutate(completed_mv_duration = dplyr::row_number()))
}
