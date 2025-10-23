# Load libraries and functions
library(survival)
library(ggplot2)
source("consulting05-2025-mv/code/models/function.R")

# Variables
refit_baseline = FALSE
baseline_filename = "consulting05-2025-mv/code/models/dumps/baseline_model.Rds"
refit_model = TRUE 
model_filename = "consulting05-2025-mv/code/models/dumps/discrete_time_model.Rds"

# Script to fit a piecewise exponential model (PEM) using the pammtools package
patient_long = readRDS("consulting05-2025-mv/data/patient_long.Rds") 
ped = create_ped_data(patient_long)

# Trying to figuring out what strata are necessary
# The following functions creates the Schoenfeld residuals to check the PH assumption for each variable
# Check the plots in the results folder for Analysis
# select_strata(
#     ped = ped,
#     save_mdl = TRUE,
#     mdl_path = "consulting05-2025-mv/results/",
#     mdl_name = "DEFAULT",
#     save_plots = TRUE,
#     plt_path = "consulting05-2025-mv/results/"
# )
# Take aways so far: 
    # 1) 
    # Assuming PH for every variable is totally implausible and looks awful. But assuming PH for all variables kind of shows that mainly transitions from mv:no seem to violate the PH assumption
    # Thus, maybe I can stratify only for transitions from mv:no
    # 2) Based on pretty much all residuals, completed_mv_duration has a time varying effect. Thus, should include a spline for that variable over time
    

if (refit_baseline) {
    baseline = mgcv::bam(
        formula = ped_status ~  transition + 
                                s(tend, by = transition, bs = "cr") + 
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
        discrete = TRUE, # ADDED: Not in fitted model
        family = binomial(),
        # Gompertz: 
        # family = binomial(link = "cloglog"),
        data = ped,
        method = "fREML" 
    )

    saveRDS(baseline, file = baseline_filename)
}
baseline = readRDS(file = baseline_filename)
summary(baseline)

# Visualization of hazard / trans_probs
# Generate new data for plotting / prediction
mdl = baseline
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
    dplyr::group_by(transition, year, primary_diagnosis, admission_type, sex)



get_trans_prob <- function(
    newdata,
    # object,
    time_var        = NULL,
    interval_length = "intlen",
    transition      = "transition",
    tend            = "tend",
    cumu_hazard     = "cumu_hazard",
    ...) {


  # interval_length
  assertions::assert_character(interval_length)
  assertions::assert_subset(interval_length, colnames(newdata))
  # transition
  assertions::assert_character(transition)
  assertions::assert_subset(transition, colnames(newdata))
  # time
  assertions::assert_character(tend)
  assertions::assert_subset(tend, colnames(newdata))
  # cumu_hazard
  assertions::assert_character(cumu_hazard)
  assertions::assert_subset(cumu_hazard, colnames(newdata))
#   admiraldev::assert_data_frame(newdata, all.missing = FALSE)

  interval_length <- sym(interval_length)
  transition <- sym(transition)
  # FIXME: create time_var variable (="tend"), if time_var == NULL
  # use time_var rather then "tend" below

  # include from and to, to obtain transition probability in multidim array
  newdata <- newdata |> 
    dplyr::mutate(
      from = as.numeric(gsub("->.*", "", !!transition)),
      to = as.numeric(gsub(".*->", "", !!transition))
    )

  # get unique transitions to build transition matrix
  unique_transition <- newdata |> 
    dplyr::select(!!transition, "from", "to") |> 
    unique() |> 
    data.frame()
  # get unique time points
  unique_tend <- newdata |> 
    dplyr::ungroup(!!transition) |> 
    dplyr::select(!!tend) |> 
    unique() |> 
    data.frame()


  # FIXME could think about writing a separate function that performs the below
  # calculations (or use a function e.g. from etm that does that)
  # transition matrix
  m <- max(newdata$from, newdata$to)  # transition starts at 0, integer of matrix at 1
  M <- array(0, dim=c(m, m, nrow(unique_transition)))

  # create transition matrices to be used at every time point,
  # multiply matrices with "scalar" alpha_ij_k which is the delta cumu hazard at time t_k for transition i->j

  for (iter in seq_len(nrow(unique_transition))) {
    M[unique_transition$from[iter] , unique_transition$to[iter] ,iter] <- 1
    M[unique_transition$from[iter] , unique_transition$from[iter] ,iter] <- -1
  }

  # add cumu hazards to dataset
  newdata <- newdata |> 
    dplyr::group_by(!!transition) |> 
    dplyr::mutate(delta_cumu_hazard = cumu_hazard - dplyr::if_else(is.na(dplyr::lag(cumu_hazard)), 0, dplyr::lag(cumu_hazard))) 

  # create dA array, to calculate transition probabilities
  alpha <- array(
    rep(0, nrow(unique_tend)*nrow(unique_transition)),
    dim=c(nrow(unique_tend), nrow(unique_transition)))
  I     <- array(
    rep(diag(max(m)), nrow(unique_tend)),
    dim=c( max(m), max(m), nrow(unique_tend)))
  A     <- array(0, dim=c(max(m), max(m), nrow(unique_tend)))
  cum_A <- array(0, dim=c(max(m), max(m), nrow(unique_tend)))

  # calculate differences in hazards
  alpha <- sapply(seq_len(nrow(unique_transition)),
    function(iter) {
      val <- newdata |> 
        dplyr::ungroup() |> 
        dplyr::filter(transition == unique_transition[iter,1]) |> 
        dplyr::arrange(tend)
      val$delta_cumu_hazard
  })

  for (t in seq_len(nrow(unique_tend))) {
    for (trans in seq_len(nrow(unique_transition))) {
      A[,,t] <- A[,,t] + M[,,trans] * alpha[t, trans]
    }
  }

  # # for debugging
  # print(A[,,nrow(unique_tend)])

  # prepare transition probabilities
  A <- I + A

  for (iter in seq_len(nrow(unique_tend))) {
    if (iter == 1) {
      cum_A[,,iter] = A[,,iter]
    } else {
      cum_A[,,iter] = cum_A[,,iter-1] %*% A[,,iter] #use matrix multiplikation
    }
  }

  # transform array so that transition probability can be joined via tend and transition
  tmp <- cbind(
    unique_tend,
    sapply(
      seq_len(nrow(unique_transition)),
      function(row) {
                # HERE
                cum_A[unique_transition$from[row] , unique_transition$to[row] , ]
              }
    )
  )
  # FIXME: replace "tend" with time_var
  colnames(tmp) <- c("tend", as.character(unique_transition$transition))
  trans_prob_df <- tmp |> 
    tidyr::pivot_longer(
      cols      = c(as.character(unique_transition$transition)),
      names_to  = "transition",
      values_to = "trans_prob") |> 
    dplyr::mutate(trans_prob = pmin(pmax(.data$trans_prob, 0), 1))

  # join probabilities and return matrix
  newdata <- newdata |> 
    dplyr::left_join(trans_prob_df, by=c("tend", "transition")) |> 
    dplyr::select(-one_of(c("delta_cumu_hazard", "from", "to")))

  return(newdata)

}



add_trans_prob <- function(
    newdata
    , object
    , overwrite       = FALSE
    , ci              = FALSE
    , alpha           = 0.05
    , nsim            = 100L
    , time_var        = NULL
    , interval_length = "intlen",
    ...
) {


  if (!overwrite) {
    if ("trans_prob" %in% names(newdata)) {
      stop("Data set already contains 'trans_prob' column.
        Set `overwrite=TRUE` to overwrite")
    }
  } else {
    rm.vars <- intersect(
      c("trans_prob"
        , "trans_lower"
        , "trans_upper"
      ),
      names(newdata))
    newdata <- newdata |> dplyr::select(-one_of(rm.vars))
  }

  # add confidence intervals if wanted
  has_cumu = "cumu_hazard" %in% colnames(newdata)
  if (!has_cumu) {
    newdata <- newdata |>
    pammtools::add_cumu_hazard(object, ci = FALSE)
  }
  if (ci) {
    newdata <- newdata |>
      pammtools::add_trans_ci(object)
  }

  old_groups <- poorman::group_vars(newdata)
  out_df <- newdata |>
    dplyr::ungroup("transition") |>
    dplyr::group_split() |>
    purrr::map(.f = ~ dplyr::group_by(.x, transition)) |>
    purrr::map(.f = ~ get_trans_prob(.x)) |>
    dplyr::bind_rows() |>
    dplyr::group_by(across(all_of(old_groups)))

  if (!has_cumu) {
    out_df[["cumu_hazard"]] <- NULL
  }

  out_df

}

# ndf = ndf |> 
#     # Add plot relevant values (transitions_probs and hazard) and tidy the data frame
#     # NOTE: If error due to "new factor", check pam$xlevels as model most likely did not use information of the data
#     dplyr::group_by(transition) |> 
#     dplyr::arrange(transition, tend) |>
#     pammtools::add_hazard(
#         mdl,
#         ci = TRUE
#     ) |> 
#     dplyr::ungroup() 

ndf = ndf |>
    pammtools::add_cumu_hazard(mdl) 

ndf = ndf |> 
    add_trans_prob(mdl)


# test = ndf |>
#     dplyr::ungroup("transition") |> 
#     dplyr::group_split() |>
#     purrr::map(.f = ~ dplyr::group_by(.x, transition)) 

# test[[1]] |> 
#     get_trans_prob()














    
ndf |> 
    dplyr::group_by(transition, year, primary_diagnosis, admission_type, sex) |> 
    pammtools::add_trans_prob(
        # !! data set needs to be grouped for each categorical variable --> Why our probabilities do not work properly
        mdl = NULL
        # ci = TRUE
    )  
    # dplyr::ungroup()
    # tidyr::separate(transition, into = c("from", "to"), sep = "->", remove = FALSE) |>
    # dplyr::mutate(
    #     from_lab = state_id_inv[from],
    #     to_lab   = state_id_inv[to],
    #     transition_lab = paste(from_lab, "->", to_lab)
    # ) 



#     if (!has_cumu) {
#         newdata <- add_cumu_hazard(newdata, object, ci = FALSE)
#     }
#     if (ci) {
#         newdata <- add_trans_ci(newdata, object)
#     }
# old_groups <- group_vars(newdata)

### Plots
# Hazard
ndf |> 
    # Add super large identifier for category to get a feeling for how different the results are over all the categorical variables
    dplyr::mutate(categories = as.factor(paste0(year, sex, primary_diagnosis, admission_type))) |> 
    ggplot(aes(x = tend)) + 
    geom_line(aes(y = hazard, color = categories)) + 
    geom_ribbon(aes(ymax = ci_upper, ymin = ci_lower), xmin = 0, xmax = 61, alpha = 0.1, fill = "blue") +
    facet_wrap(~transition, ncol = 3) +
    theme(legend.position = "none")

# Transition Probabilities
# TODO: Why do these not differ?
ndf |> 
    # Add super large identifier for category to get a feeling for how different the results are over all the categorical variables
    # dplyr::mutate(categories = as.factor(paste0(year, sex, primary_diagnosis, admission_type, nutrition_route))) |> 
    ggplot(aes(x = tend)) + 
    geom_line(aes(y = trans_prob, color = year)) +
    facet_wrap(~transition, ncol = 3) 
    # theme(legend.position = "none")

# Display of model results? 


### Diagnostics
# gam.check takes super long! 
# mgcv::gam.check(mdl)
# mgcv::qq.gam(mdl)


# (S06)
pammtools::gg_re(mdl)
pammtools::gg_smooth(ped, mdl, "age")
pammtools::gg_smooth(ped, mdl, "bmi")
pammtools::gg_smooth(ped, mdl, "apache_score")

# Takes quite some time:
# GGally::ggpairs(patient |> dplyr::select(age, bmi, apache_score))


# s(tend, by = transition, bs = "cr") + # bs = "tp" vs. bs = "cr"? Seems to be data set size related. See: Wood - GAMs p. 219
# transition +  
# # Time varying variables
# n_days_low_protein_tv + n_days_low_calories_tv + n_days_propofol_tv + completed_mv_duration +   # Numerical
# # Time constant variables
# nutrition_route + year + primary_diagnosis + admission_type + sex +                             # Factor / Categorical
# apache_score + age + bmi +                                                                      # Numerical
# # Random ICU Effect (frailty)
# s(icu_id, bs = "re")


# TODO: compare model results like S06 towards the end? 