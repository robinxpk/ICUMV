# Load libraries and functions
library(ggplot2)

setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")

refit_model = TRUE 
model_filename = "consulting05-2025-mv/code/models/dumps/discrete_time_model_simon.Rds"

# Script to fit a piecewise exponential model (PEM) using the pammtools package
patient_long = readRDS("consulting05-2025-mv/data/patient_long.Rds") 
patient_transitions = create_model_df(
    patient_long,
        rename_mapping = list(
            "study_id" = "id", 
            "state" = "from",
            "next_state" = "to"
        )
    ) 

#ped_formula = n_days_oral_nutrition_d1_4 + n_days_low_protein_intake_d1_4 + n_days_low_calorie_intake_d1_4 + n_days_propofol_d1_4 + 
#              year + apache_score + primary_diagnosis + admission_type + age + sex + bmi + icu_id +  
#              completed_mv_duration + country_id
#ped = create_ped_data(patient_transitions, ped_formula)
ped = readRDS(file = "consulting05-2025-mv/data/temp_ped.Rds")

model1 = mgcv::bam(
    formula = ped_status ~  transition + s(tend, by = transition, bs = "cr") + 
                            # Time varying variables
                            completed_mv_duration + 
                            # Time constant variables
                            ## -- Summary of first 4 days info (all numerical - discrete)
                            n_days_oral_nutrition_d1_4 + n_days_low_protein_intake_d1_4 + n_days_low_calorie_intake_d1_4 + n_days_propofol_d1_4 +   
                            ## -- Variables at admission
                            apache_score + age + bmi +                          # Numerical
                            year + primary_diagnosis + admission_type + sex +   # Factor / Categorical
                            # Random ICU Effect (frailty)
                            s(icu_id, bs = "re"),  
    discrete = TRUE,
    family = binomial(),
    # Gompertz: 
    # family = binomial(link = "cloglog"),
    data = ped,
    method = "fREML" 
)
summary(model1)

model2 = mgcv::bam(
    formula = ped_status ~  transition + s(tend, by = transition, bs = "cr") + 
                            # Random ICU Effect (frailty)
                            s(icu_id, bs = "re"),  
    discrete = TRUE,
    family = binomial(),
    # Gompertz: 
    # family = binomial(link = "cloglog"),
    data = ped,
    method = "fREML" 
)
summary(model2)

AIC(model1)
AIC(model2)








# TODO: also implement backward step
stepwise_bam <- function(base_model, addons, data,
                         epsilon = 1e-3,
                         verbose = TRUE,
                         ...) {
    # initial checks
    if (!inherits(base_model, "gam") && !inherits(base_model, "bam")) {
        stop("base_model must be a fitted mgcv::gam or mgcv::bam object")
    }

    current_model <- base_model
    current_formula <- formula(current_model)
    current_aic <- AIC(current_model)
    if (verbose) cat("Initial AIC:", current_aic, "\n")

    remaining_addons <- as.character(addons)
    history <- data.frame(step = 0, addon = NA_character_, AIC = current_aic,
        stringsAsFactors = FALSE)

    improved <- TRUE
    step_no <- 0

    while (improved && length(remaining_addons) > 0) {
        candidates <- list()
        cand_aics <- numeric(length(remaining_addons))

        for (i in seq_along(remaining_addons)) {
            addon <- remaining_addons[i]
            # build new formula safely using update()
            new_formula <- try(update(current_formula, paste(". ~ . +", addon)),
                silent = TRUE)
            if (verbose) cat("New formula", deparse(new_formula), "\n")
            if (inherits(new_formula, "try-error")) {
                # if update fails for some reason, skip
                if (verbose) print("Formula update failed, skip")
                cand_aics[i] <- NA
                candidates[[i]] <- NULL
                next
            }

            # try fitting
            fit <- try(mgcv::bam(formula = new_formula, data = data, ...), silent = TRUE)
            if (inherits(fit, "try-error")) {
                cand_aics[i] <- NA
                candidates[[i]] <- NULL
                if (verbose) print("Could not fit")
            } else {
                cand_aics[i] <- AIC(fit)
                candidates[[i]] <- list(addon = addon, fit = fit, formula = new_formula)
                if (verbose) cat("Addon", addon, " achieved AIC of", AIC(fit), "with formula", deparse(new_formula), "\n")
            }
        }

        # filter out failed fits (NA AIC)
        valid_idx <- which(!is.na(cand_aics))
        if (length(valid_idx) == 0) {
            if (verbose) cat("No candidate terms could be fitted. Stopping.\n")
            break
        }

        # choose best candidate
        best_idx_rel <- which.min(cand_aics[valid_idx])
        best_idx <- valid_idx[best_idx_rel]
        best_candidate <- candidates[[best_idx]]
        best_addon <- best_candidate$addon
        best_aic <- cand_aics[best_idx]

        delta_aic <- current_aic - best_aic
        if (verbose) {
            cat(sprintf("Step %d: best addon = %s, AIC = %.6f, ΔAIC = %.6f\n",
            step_no + 1, best_addon, best_aic, delta_aic))
        }

        if (delta_aic > epsilon) {
            # accept
            step_no <- step_no + 1
            current_model <- best_candidate$fit
            current_formula <- formula(current_model)
            current_aic <- best_aic
            remaining_addons <- setdiff(remaining_addons, best_addon)
            history <- rbind(history,
            data.frame(step = step_no,
            addon = best_addon,
            AIC = current_aic,
            stringsAsFactors = FALSE))
            if (verbose) cat("  -> Added:", best_addon, "| New AIC:", current_aic, "\n")
        } else {
            if (verbose) cat("No meaningful AIC improvement (<= epsilon). Stopping.\n")
            improved <- FALSE
        }
    }

    attr(current_model, "stepwise_history") <- history
    return(current_model)
}

if (refit_model) {
    model_step = stepwise_bam(
        base_model = model2,
        addons = c(
            'completed_mv_duration',
            'n_days_oral_nutrition_d1_4',
            'n_days_low_protein_intake_d1_4',
            'n_days_low_calorie_intake_d1_4',
            'n_days_propofol_d1_4',
            'apache_score',
            's(apache_score, bs = "cr")',
            'age',
            's(age, bs = "cr")',
            'bmi',
            's(bmi, bs = "cr")',
            'year',
            'primary_diagnosis',
            'admission_type',
            'sex'
        ),
        data = ped
    )
    saveRDS(model_step, file = model_filename)
}
model_step = readRDS(file = model_filename)
AIC(model_step)
summary(model_step)















# Visualization of hazard / trans_probs
# Generate new data for plotting / prediction
mdl = model_step
ci_alpha = 0.025

ref_primary_diagnosis = ped$primary_diagnosis[[1]]
ref_admission_type = ped$admission_type[[1]]
ref_sex = "male"
ref_year = "2011"

ndf = pammtools::make_newdata(
        ped, 
        transition = unique(ped$transition),
        tend = unique(ped$tend), 
        completed_mv_duration = mean(completed_mv_duration), 
        n_days_oral_nutrition_d1_4 = quantile(ped$n_days_oral_nutrition_d1_4, prob = 0.5, na.rm = T),
        n_days_low_protein_intake_d1_4 = quantile(ped$n_days_low_protein_intake_d1_4, prob = 0.5, na.rm = T),
        n_days_low_calorie_intake_d1_4 = quantile(ped$n_days_low_calorie_intake_d1_4, prob = 0.5, na.rm = T), 
        n_days_propofol_d1_4 = quantile(ped$n_days_propofol_d1_4, prob = 0.5, na.rm = T),
        apache_score = mean(apache_score, na.rm = T),
        age = mean(ped$age),
        bmi = mean(ped$bmi),
        # Categoricals
        # year = unique(ped$year),
        year = ref_year,
        # primary_diagnosis = unique(ped$primary_diagnosis),
        primary_diagnosis = ref_primary_diagnosis,
        # admission_type = unique(ped$admission_type),
        admission_type = ref_admission_type, 
        # sex = unique(ped$sex) 
        sex = ref_sex
    ) |> 
    # Group ndf by all categorical data
    dplyr::group_by(transition, year, primary_diagnosis, admission_type, sex) |> 
    # Add values of interest
    # pammtools::add_hazard(mdl, ci = TRUE) |> 
    pammtools::add_cumu_hazard(mdl, ci = TRUE) |> 
    pammtools::add_trans_prob(mdl, ci = TRUE) |> 
    # NOTE: using add_hazard BEFORE add_cumu_hazard and add_trans_prob just breaks calculation. What??
    pammtools::add_hazard(mdl, ci = TRUE) |> 
    dplyr::ungroup() |> 
    dplyr::mutate(transition_label = attr(ped, "transition_mapping")[transition])


### Plots
# Hazard
ndf |> 
    ggplot(aes(x = tend)) + 
    geom_line(aes(y = hazard)) + 
    geom_ribbon(aes(ymax = ci_upper, ymin = ci_lower), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
    facet_wrap(~transition_label, ncol = 3) 
  
# Cumu Hazard
ndf |> 
    ggplot(aes(x = tend)) + 
    geom_line(aes(y = cumu_hazard)) + 
    geom_ribbon(aes(ymax = cumu_upper, ymin = cumu_lower), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
    facet_wrap(~transition_label, ncol = 3) 

# Transition Probabilities
# WHAT is going on??? 
ndf |> dplyr::filter(trans_upper < trans_prob) |> dplyr::summarise(.by = c(trans_lower, trans_prob, trans_upper))
## ---
ndf |> 
    ggplot(aes(x = tend)) + 
    geom_ribbon(aes(ymax = trans_upper, ymin = trans_lower), xmin = 0, xmax = Inf, alpha = 0.1, fill = "blue") +
    geom_line(aes(y = trans_prob)) +
    facet_wrap(~transition_label, ncol = 3) 
