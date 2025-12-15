# Load libraries and functions
library(ggplot2)

setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/load_data.R")
source("consulting05-2025-mv/code/models/function.R")

refit_model = TRUE 
model_filename = "consulting05-2025-mv/code/models/dumps/discrete_time_model_simon.Rds"

# Script to fit a piecewise exponential model (PEM) using the pammtools package

load_data(bias_correction_threshold = 2)
# adjusted patients by threshold
#   2: 2020
#   1: 1877

patient_long = readRDS("consulting05-2025-mv/data/patient_long_pall_ex_2d.Rds")
patient_transitions = create_model_df(
    patient_long,
        rename_mapping = list(
            "study_id" = "id", 
            "state" = "from",
            "next_state" = "to"
        )
    ) 

ped = create_ped_data(patient_transitions)
# ped = readRDS(file = "consulting05-2025-mv/data/temp_ped.Rds")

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








stepwise_bam_forward <- function(base_model, addons, data,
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
            fit <- try(mgcv::bam(formula = new_formula, data = data, discrete = TRUE, family = binomial(), method = "fREML"), silent = TRUE)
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

stepwise_bam_both <- function(base_model,
                              addons,
                              data,
                              direction = c("forward", "backward", "both"),
                              lower_model = NULL,
                              epsilon = 1e-3,
                              verbose = TRUE,
                              ...) {
    direction <- match.arg(direction)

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
    current_aic <- AIC(current_model)
    if (verbose) cat("Initial AIC:", current_aic, "\n")

    remaining_addons <- as.character(addons)
    history <- data.frame(step = 0, action = NA_character_,
        term = NA_character_, AIC = current_aic,
        stringsAsFactors = FALSE)

    improved <- TRUE
    step_no <- 0

    while (improved) {
        step_no <- step_no + 1
        candidates <- list()
        cand_aics <- numeric()
        actions <- character()
        terms <- character()

        # --- FORWARD STEP ---
        if (direction %in% c("forward", "both") && length(remaining_addons) > 0) {
            if (verbose) cat("\n=== Forward step ===\n")
            for (i in seq_along(remaining_addons)) {
                addon <- remaining_addons[i]
                new_formula <- try(update(current_formula, paste(". ~ . +", addon)),
                    silent = TRUE)
                if (verbose) cat("New formula", deparse(new_formula), "\n")
                if (inherits(new_formula, "try-error")) {
                    if (verbose) print("Formula update failed, skip")
                    next
                }

                fit <- try(mgcv::bam(formula = new_formula, data = data, discrete = TRUE, family = binomial(), method = "fREML"), silent = TRUE)
                if (inherits(fit, "try-error")) {
                    if (verbose) print("Could not fit")
                    next
                } else {
                    this_aic <- AIC(fit)
                    if (verbose) cat("Addon", addon, " achieved AIC of", this_aic,
                        "with formula", deparse(new_formula), "\n")
                    candidates <- c(candidates, list(fit))
                    cand_aics <- c(cand_aics, this_aic)
                    actions <- c(actions, "add")
                    terms <- c(terms, addon)
                }
            }
        }

        # --- BACKWARD STEP ---
        if (direction %in% c("backward", "both")) {
            current_terms <- attr(terms.formula(current_formula), "term.labels")
            if (verbose) cat("\n=== Backward step ===\n")
            # If lower_model given, get lower terms (never remove below that)
            lower_terms <- if (!is.null(lower_model))
                attr(terms.formula(formula(lower_model)), "term.labels") else character(0)
            removable <- setdiff(current_terms, lower_terms)

            if (length(removable) > 0) {
                for (term in removable) {
                    new_formula <- try(update(current_formula, paste(". ~ . -", term)),
                        silent = TRUE)
                    if (verbose) cat("Try removing", term, "->", deparse(new_formula), "\n")
                    if (inherits(new_formula, "try-error")) {
                        if (verbose) print("Formula update failed, skip")
                        next
                    }

                    fit <- try(mgcv::bam(formula = new_formula, data = data, discrete = TRUE, family = binomial(), method = "fREML"), silent = TRUE)
                    if (inherits(fit, "try-error")) {
                        if (verbose) print("Could not fit")
                        next
                    } else {
                        this_aic <- AIC(fit)
                        if (verbose) cat("Removal of", term, " achieved AIC of", this_aic, "\n")
                        candidates <- c(candidates, list(fit))
                        cand_aics <- c(cand_aics, this_aic)
                        actions <- c(actions, "remove")
                        terms <- c(terms, term)
                    }
                }
            } else {
                if (verbose) cat("No removable terms (lower bound reached).\n")
            }
        }

        # --- Evaluate candidates ---
        if (length(cand_aics) == 0) {
            if (verbose) cat("No candidate terms could be fitted. Stopping.\n")
            break
        }

        best_idx <- which.min(cand_aics)
        best_action <- actions[best_idx]
        best_term <- terms[best_idx]
        best_model <- candidates[[best_idx]]
        best_aic <- cand_aics[best_idx]
        delta_aic <- current_aic - best_aic

        if (verbose) {
            cat(sprintf("\nBest move (step %d): %s %s | AIC = %.6f | ΔAIC = %.6f\n",
            step_no, best_action, best_term, best_aic, delta_aic))
        }

        # --- Apply step if meaningful improvement ---
        if (delta_aic > epsilon) {
            current_model <- best_model
            current_formula <- formula(current_model)
            current_aic <- best_aic

            if (best_action == "add") {
                remaining_addons <- setdiff(remaining_addons, best_term)
            } else if (best_action == "remove") {
                remaining_addons <- union(remaining_addons, best_term)
            }

            history <- rbind(history, data.frame(
                step = step_no,
                action = best_action,
                term = best_term,
                AIC = current_aic,
                stringsAsFactors = FALSE
            ))

            if (verbose) cat("  ->", toupper(best_action), best_term, "| New AIC:", current_aic, "\n")
        } else {
            if (verbose) cat("No meaningful AIC improvement (<= epsilon). Stopping.\n")
            improved <- FALSE
        }
    }

    attr(current_model, "stepwise_history") <- history
    return(current_model)
}

stepwise_bam_both_groups_blocks <- function(base_model,
                                            addons,
                                            data,
                                            direction = c("forward", "backward", "both"),
                                            lower_model = NULL,
                                            groups = NULL,
                                            epsilon = 1e-3,
                                            max_step = 1000,
                                            verbose = TRUE,
                                            ...) {

  direction <- match.arg(direction)

  if (!inherits(base_model, "gam") && !inherits(base_model, "bam"))
    stop("base_model must be a fitted gam/bam")
  if (!is.null(lower_model) &&
      (!inherits(lower_model, "gam") && !inherits(lower_model, "bam")))
    stop("lower_model must be a fitted gam/bam")

  normalize <- function(x) gsub("\\s+", "", x)

  ## extract initial blocks
  extract_atomic <- function(fmla) {
    labs <- attr(terms.formula(fmla), "term.labels")
    if (is.null(labs)) character(0) else labs
  }

  ## formula <- outcome + paste(blocks)
  build_formula <- function(blocks) {
    lhs <- all.vars(formula(base_model))[1]
    if (length(blocks) == 0) as.formula(paste(lhs, "~ 1"))
    else as.formula(paste(lhs, "~", paste(blocks, collapse = " + ")))
  }

  ## find overlaps inside a group
  group_overlap <- function(candidate, current_terms, groups) {
    if (is.null(groups)) return(character(0))
    candidate_group <- NULL
    for (grp in groups) {
      if (candidate %in% grp) {
        candidate_group <- grp
        break
      }
    }
    if (is.null(candidate_group)) return(character(0))

    atomic_members <- unlist(lapply(candidate_group, function(x)
      unlist(strsplit(x, "\\+"))))
    atomic_members <- trimws(atomic_members)
    norm_atomic <- normalize(atomic_members)

    norm_current <- normalize(current_terms)
    hit <- which(norm_current %in% norm_atomic)
    if (!length(hit)) return(character(0))
    unique(current_terms[hit])
  }

  ## INITIAL STATE --------------------------------------------------
  current_formula <- formula(base_model)
  current_aic <- AIC(base_model)
  if (verbose) cat("Initial AIC:", current_aic, "\n")

  current_blocks <- extract_atomic(current_formula)

  remaining_addons <- as.character(addons)

  history <- data.frame(
    step = 0,
    action = NA_character_,
    term = NA_character_,
    AIC = current_aic,
    added_terms = I(list(character(0))),
    removed_terms = I(list(character(0))),
    stringsAsFactors = FALSE
  )

  ## to avoid refitting same configuration
  seen <- list()
  seen[[paste(sort(current_blocks), collapse = ";")]] <- TRUE

  improved <- TRUE
  step_no <- 0

  ## main loop ------------------------------------------------------
  while (improved && step_no < max_step) {
    step_no <- step_no + 1

    candidates <- list()
    cand_aics <- numeric()
    actions <- character()
    terms <- character()
    addlists <- list()
    removelists <- list()

    current_terms_atomic <- current_blocks
    norm_current_terms <- normalize(current_terms_atomic)

    ## FORWARD ------------------------------------------------------
    if (direction %in% c("forward", "both") && length(remaining_addons) > 0) {
      if (verbose) cat("\n=== Forward step ===\n")

      for (addon in remaining_addons) {
        addon_in_model <- normalize(addon) %in% norm_current_terms
        to_remove <- group_overlap(addon, current_terms_atomic, groups)

        ## skip if no change
        if (addon_in_model && length(to_remove) == 0) {
          if (verbose) cat("Skipping", addon, " - already present and no group swap possible\n")
          next
        }

        candidate_blocks <- current_blocks
        removal_terms <- character(0)

        if (length(to_remove) > 0) {
          if (verbose)
            cat("Forward swap:", addon, "removing", paste(to_remove, collapse = ", "), "\n")
          removal_terms <- to_remove
          candidate_blocks <- setdiff(candidate_blocks, to_remove)
        }

        ## always add addon
        candidate_blocks <- union(candidate_blocks, addon)

        key <- paste(sort(candidate_blocks), collapse = ";")
        if (!is.null(seen[[key]])) {
          if (verbose) cat("Skipping (already fitted):", key, "\n")
          next
        }

        candidate_formula <- build_formula(candidate_blocks)
        if (verbose) cat("New formula", deparse(candidate_formula), "\n")

        fit <- try(mgcv::bam(
          formula = candidate_formula, data = data,
          discrete = TRUE, family = binomial(), method = "fREML"), silent = TRUE)

        if (inherits(fit, "try-error")) {
          if (verbose) print("Could not fit")
          next
        }

        this_aic <- AIC(fit)
        if (verbose)
          cat("Addon", addon, "achieved AIC", this_aic, "\n")

        seen[[key]] <- TRUE
        candidates   <- c(candidates,   list(fit))
        cand_aics    <- c(cand_aics,    this_aic)
        actions      <- c(actions,      "add")
        terms        <- c(terms,        addon)
        addlists     <- c(addlists,     list(addon))
        removelists  <- c(removelists,  list(removal_terms))
      }
    }

    ## BACKWARD -----------------------------------------------------
    if (direction %in% c("backward", "both")) {
      if (verbose) cat("\n=== Backward step ===\n")

      lower_terms <- if (!is.null(lower_model))
        attr(terms.formula(formula(lower_model)), "term.labels")
      else character(0)

      removable <- setdiff(current_blocks, lower_terms)

      if (length(removable) > 0) {
        for (term in removable) {

          candidate_blocks <- setdiff(current_blocks, term)
          key <- paste(sort(candidate_blocks), collapse = ";")
          if (!is.null(seen[[key]])) {
            if (verbose) cat("Skipping (already fitted):", key, "\n")
            next
          }

          candidate_formula <- build_formula(candidate_blocks)
          if (verbose)
            cat("Try removing", term, "->", deparse(candidate_formula), "\n")

          fit <- try(mgcv::bam(
            formula = candidate_formula, data = data,
            discrete = TRUE, family = binomial(), method = "fREML"), silent = TRUE)

          if (inherits(fit, "try-error")) {
            if (verbose) print("Could not fit")
            next
          }

          this_aic <- AIC(fit)
          if (verbose)
            cat("Removal of", term, "achieved AIC", this_aic, "\n")

          seen[[key]] <- TRUE
          candidates   <- c(candidates,   list(fit))
          cand_aics    <- c(cand_aics,    this_aic)
          actions      <- c(actions,      "remove")
          terms        <- c(terms,        term)
          addlists     <- c(addlists,     list(character(0)))
          removelists  <- c(removelists,  list(term))
        }
      } else {
        if (verbose) cat("No removable terms (lower bound reached).\n")
      }
    }

    ## SELECT BEST --------------------------------------------------
    if (length(cand_aics) == 0) {
      if (verbose) cat("No candidate terms could be fitted. Stopping.\n")
      break
    }

    best_idx   <- which.min(cand_aics)
    best_model <- candidates[[best_idx]]
    best_action <- actions[best_idx]
    best_term <- terms[best_idx]
    best_aic <- cand_aics[best_idx]
    added_terms <- addlists[[best_idx]]
    removed_terms <- removelists[[best_idx]]

    delta_aic <- current_aic - best_aic

    if (verbose)
      cat(sprintf("\nBest move (step %d): %s %s | AIC = %.6f | ΔAIC = %.6f\n",
                  step_no, best_action, best_term, best_aic, delta_aic))

    ## APPLY IF IMPROVED -------------------------------------------
    if (delta_aic > epsilon) {

      ## update blocks
      current_blocks <- current_blocks
      if (best_action == "add") {
        current_blocks <- union(current_blocks, added_terms)
        current_blocks <- setdiff(current_blocks, removed_terms)
        remaining_addons <- setdiff(remaining_addons, best_term)
      } else {
        current_blocks <- setdiff(current_blocks, removed_terms)
        remaining_addons <- union(remaining_addons, best_term)
      }

      current_model <- best_model
      current_formula <- build_formula(current_blocks)
      current_aic <- best_aic

      history <- rbind(history, data.frame(
        step = step_no,
        action = best_action,
        term = best_term,
        AIC = current_aic,
        added_terms = I(list(added_terms)),
        removed_terms = I(list(removed_terms)),
        stringsAsFactors = FALSE
      ))

      if (verbose)
        cat("  ->", toupper(best_action), best_term, "| New AIC:", current_aic, "\n")

    } else {
      if (verbose) cat("No improvement. Stopping.\n")
      improved <- FALSE
    }
  }

  attr(current_model, "stepwise_history") <- history
  return(current_model)
}

stepwise_bam_both_groups <- function(base_model,
                              addons,
                              data,
                              direction = c("forward", "backward", "both"),
                              lower_model = NULL,
                              groups = NULL,
                              epsilon = 1e-3,
                              verbose = TRUE,
                              ...) {

    direction <- match.arg(direction)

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
    current_aic <- AIC(current_model)
    if (verbose) cat("Initial AIC:", current_aic, "\n")

    remaining_addons <- as.character(addons)

    history <- data.frame(
        step = 0,
        action = NA_character_,
        term = NA_character_,
        AIC = current_aic,
        added_terms = I(list(character(0))),
        removed_terms = I(list(character(0))),
        stringsAsFactors = FALSE
    )

    improved <- TRUE
    step_no <- 0

    normalize <- function(x) gsub("\\s+", "", x)

    ## ---------------- GROUP OVERLAP ----------------
    group_overlap <- function(candidate, current_terms, groups) {
        if (is.null(groups)) return(character(0))

        # Find which group the candidate belongs to
        candidate_group <- NULL
        for (grp in groups) {
            if (candidate %in% grp) {
                candidate_group <- grp
                break
            }
        }
        if (is.null(candidate_group)) return(character(0))

        atomic_members <- unlist(lapply(candidate_group, function(x) unlist(strsplit(x, "\\+"))))
        atomic_members <- trimws(atomic_members)
        norm_atomic <- normalize(atomic_members)

        norm_current <- normalize(current_terms)
        hit <- which(norm_current %in% norm_atomic)
        if (!length(hit)) return(character(0))

        unique(current_terms[hit])
    }

    while (improved) {
        step_no <- step_no + 1
        candidates <- list()
        cand_aics <- numeric()
        actions <- character()
        terms <- character()
        addlists <- list()
        removelists <- list()

        current_terms_atomic <- attr(terms.formula(current_formula), "term.labels")
        norm_current_terms <- normalize(current_terms_atomic)

        ## ---------------- FORWARD ----------------
        if (direction %in% c("forward", "both") && length(remaining_addons) > 0) {
            if (verbose) cat("\n=== Forward step ===\n")

            for (addon in remaining_addons) {
                addon_in_model <- normalize(addon) %in% norm_current_terms
                to_remove <- group_overlap(addon, current_terms_atomic, groups)

                ## If addon is present AND no group swap is possible → skip
                if (addon_in_model && length(to_remove) == 0) {
                    if (verbose) cat("Skipping", addon, " - already present and no group swap possible\n")
                    next
                }

                ## If to_remove > 0 → composite swap → FORCE assignment of both +addon and -to_remove
                if (length(to_remove) > 0) {
                    removal_part <- paste("-", to_remove, collapse = " ")
                    formula_str <- paste(". ~ . +", addon, removal_part)
                    if (verbose) {
                        cat("Forward swap:", addon, "removing", paste(to_remove, collapse = ", "), "\n")
                    }
                } else {
                    ## Normal forward addition
                    formula_str <- paste(". ~ . +", addon)
                }

                new_formula <- try(update(current_formula, formula_str), silent = TRUE)
                if (verbose) cat("New formula", deparse(new_formula), "\n")
                if (inherits(new_formula, "try-error")) {
                    if (verbose) print("Formula update failed, skip")
                    next
                }

                fit <- try(mgcv::bam(formula = new_formula, data = data,
                                     discrete = TRUE, family = binomial(),
                                     method = "fREML"), silent = TRUE)
                if (inherits(fit, "try-error")) {
                    if (verbose) print("Could not fit")
                    next
                } else {
                    this_aic <- AIC(fit)
                    if (verbose) cat("Addon", addon, "achieved AIC", this_aic, "with formula", deparse(new_formula), "\n")
                    candidates   <- c(candidates,   list(fit))
                    cand_aics    <- c(cand_aics,    this_aic)
                    actions      <- c(actions,      "add")
                    terms        <- c(terms,        addon)
                    addlists     <- c(addlists,     list(addon))
                    removelists  <- c(removelists,  list(to_remove))
                }
            }
        }

        ## ---------------- BACKWARD ----------------
        if (direction %in% c("backward", "both")) {
            if (verbose) cat("\n=== Backward step ===\n")

            lower_terms <- if (!is.null(lower_model))
                attr(terms.formula(formula(lower_model)), "term.labels") else character(0)

            removable <- setdiff(current_terms_atomic, lower_terms)

            if (length(removable) > 0) {
                for (term in removable) {

                    new_formula <- try(update(current_formula, paste(". ~ . -", term)), silent = TRUE)
                    if (verbose) cat("Try removing", term, "->", deparse(new_formula), "\n")
                    if (inherits(new_formula, "try-error")) {
                        if (verbose) print("Formula update failed, skip")
                        next
                    }

                    fit <- try(mgcv::bam(formula = new_formula, data = data,
                                         discrete = TRUE, family = binomial(),
                                         method = "fREML"), silent = TRUE)
                    if (inherits(fit, "try-error")) {
                        if (verbose) print("Could not fit")
                        next
                    } else {
                        this_aic <- AIC(fit)
                        if (verbose) cat("Removal of", term, "achieved AIC", this_aic, "\n")
                        candidates <- c(candidates, list(fit))
                        cand_aics <- c(cand_aics, this_aic)
                        actions <- c(actions, "remove")
                        terms <- c(terms, term)
                        addlists <- c(addlists, list(character(0)))
                        removelists <- c(removelists, list(term))
                    }
                }
            } else {
                if (verbose) cat("No removable terms (lower bound reached).\n")
            }
        }

        ## ---------------- SELECT BEST ----------------
        if (length(cand_aics) == 0) {
            if (verbose) cat("No candidate terms could be fitted. Stopping.\n")
            break
        }

        best_idx <- which.min(cand_aics)
        best_model <- candidates[[best_idx]]
        best_action <- actions[best_idx]
        best_term <- terms[best_idx]
        best_aic <- cand_aics[best_idx]

        added_terms <- addlists[[best_idx]]
        removed_terms <- removelists[[best_idx]]

        delta_aic <- current_aic - best_aic

        if (verbose) cat(sprintf("\nBest move (step %d): %s %s | AIC = %.6f | ΔAIC = %.6f\n", step_no, best_action, best_term, best_aic, delta_aic))

        ## ---------------- APPLY IF IMPROVED ----------------
        if (delta_aic > epsilon) {
            current_model <- best_model
            current_formula <- formula(current_model)
            current_aic <- best_aic

            if (best_action == "add")
                remaining_addons <- setdiff(remaining_addons, best_term)
            if (best_action == "remove")
                remaining_addons <- union(remaining_addons, best_term)

            history <- rbind(history, data.frame(
                step = step_no,
                action = best_action,
                term = best_term,
                AIC = current_aic,
                added_terms = I(list(added_terms)),
                removed_terms = I(list(removed_terms)),
                stringsAsFactors = FALSE
            ))

            if (verbose) cat("  ->", toupper(best_action), best_term, "| New AIC:", current_aic, "\n")
        } else {
            if (verbose) cat("No improvement. Stopping.\n")
            improved <- FALSE
        }
    }

    attr(current_model, "stepwise_history") <- history
    return(current_model)
}

if (refit_model) {
    model_step = stepwise_bam_both(
        base_model = model2,
        addons = c(
            'completed_mv_duration',
            's(completed_mv_duration, bs="cr")',
            's(completed_mv_duration, by=transition, bs="cr")',
            's(completed_mv_duration, by=tend, bs="cr")',
            'ti(tend, completed_mv_duration, by=transition)',

            'n_days_oral_nutrition_d1_4',
            's(n_days_oral_nutrition_d1_4, bs="cr")',
            's(n_days_oral_nutrition_d1_4, by=transition, bs="cr")',
            's(n_days_oral_nutrition_d1_4, by=tend, bs="cr")',
            'ti(tend, n_days_oral_nutrition_d1_4, by=transition)',

            'n_days_low_protein_intake_d1_4',
            's(n_days_low_protein_intake_d1_4, bs="cr")',
            's(n_days_low_protein_intake_d1_4, by=transition, bs="cr")',
            's(n_days_low_protein_intake_d1_4, by=tend, bs="cr")',
            'ti(tend, n_days_low_protein_intake_d1_4, by=transition)',

            'n_days_low_calorie_intake_d1_4',
            's(n_days_low_calorie_intake_d1_4, bs="cr")',
            's(n_days_low_calorie_intake_d1_4, by=transition, bs="cr")',
            's(n_days_low_calorie_intake_d1_4, by=tend, bs="cr")',
            'ti(tend, n_days_low_calorie_intake_d1_4, by=transition)',

            'n_days_propofol_d1_4',
            's(n_days_propofol_d1_4, bs="cr")',
            's(n_days_propofol_d1_4, by=transition, bs="cr")',
            's(n_days_propofol_d1_4, by=tend, bs="cr")',
            'ti(tend, n_days_propofol_d1_4, by=transition)',

            'apache_score',
            's(apache_score, bs="cr")',
            's(apache_score, by=transition, bs="cr")',
            's(apache_score, by=tend, bs="cr")',
            'ti(tend, apache_score, by=transition)',

            'age',
            's(age, bs="cr")',
            's(age, by=transition, bs="cr")',
            's(age, by=tend, bs="cr")',
            'ti(tend, age, by=transition)',

            'bmi',
            's(bmi, bs="cr")',
            's(bmi, by=transition, bs="cr")',
            's(bmi, by=tend, bs="cr")',
            'ti(tend, bmi, by=transition)',

            'year',
            'year:transition',
            'primary_diagnosis',
            'primary_diagnosis:transition',
            'admission_type',
            'admission_type:transition',

            'sex',
            'sex:transition'
        ),
        data = ped,
        direction = "both",
        lower_model = model2,
        epsilon = 1e-3,
        verbose = TRUE
    )
    saveRDS(model_step, file = model_filename)
}
model_step = readRDS(file = model_filename)
AIC(model_step)
summary(model_step)

pammtools::gg_smooth(ped, model_step, terms=c("completed_mv_duration"))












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
