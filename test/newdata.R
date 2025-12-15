# transtions from propofol:yes
propofol_transitions <- c("2->1", "4->1", "4->2", "4->3", "2->6", "4->6")
propofol_transitions_pal <- c("2->1", "4->1", "4->2", "4->3", "2->6", "4->6", "2->7")
not_propofol <- c("1->2", "3->1", "3->2", "3->4", "1->6", "3->6", "1->5")

# transitions from mv:yes
mv_transitions <- c("3->1", "3->2", "3->4", "4->1", "4->2", "4->3", "3->6", "4->6")
mv_transitions_pal <- c("3->1", "3->2", "3->4", "4->1", "4->2", "4->3", "3->6", "4->6", "3->7")

# transitions with enough observations to estimate a separate confounder effect
confounder_transitions <- c("1->2", "2->1", "3->1", "3->4", "4->1", "4->3", "1->5", "1->6", "3->6")
confounder_transitions_pal <- confounder_transitions

q_n_days <- c(0, 2, 6, 11)
q_daily <- c(0, 0.76, 2.8, 7.3)
q_cumulated <- c(0, 1.4, 8, 30.5)


allowed_transitions_int <- c(
  "1->2", "2->1", "3->1", "3->2", "3->4", "4->1", "4->2", "4->3", "1->6", "2->6", "3->6", "4->6", "1->5"
)
ordered_transitions_int <- c(
  "1->2", "1->5", "1->6", "2->1", "2->6", "3->1", "3->2", "3->4", "3->6", "4->1", "4->2", "4->3", "4->6"
)

create_new_data <- function(
  ped, pam = NULL, exposure = NULL, palliative,
  hazard = FALSE, cum_haz = FALSE, trans_prob = FALSE
) {
  if (hazard | cum_haz | trans_prob) assert_true(!is.null(pam))

  # this uses 0 and the 0.1, 0.5 and 0.9 quantiles of the exposure variable
  q_exposure <- switch(
    exposure,
    "n_days_propofol" = q_n_days,
    "daily_paei" = q_daily,
    "cumulated_paei" = q_cumulated,
    stop("exposure must be one of 'n_days_propofol', 'daily_paei', 'cumulated_paei'")
  )

  ndf <- ped |> pammtools::make_newdata(
    transition = unique(transition),
    tend = unique(tend),
    !!sym(exposure) := q_exposure,

    # confounder: set to mean / median / mode
    # n_days_oral_nutrition = refs$n_days_oral_nutrition,
    # n_days_pn_nutrition = refs$n_days_pn_nutrition,
    # n_days_high_protein_intake = refs$n_days_high_protein_intake,
    # n_days_mv = refs$n_days_mv,
    # year = refs$year,
    # apache_score = refs$apache_score,
    # primary_diagnosis = refs$primary_diagnosis,
    # admission_type = refs$admission_type,
    # age = refs$age,
    # bmi = refs$bmi,
    # sex = refs$sex,
    # icu_id = refs$icu_id
  )

  if (palliative) {
    ndf <- ndf |> mutate(
      propofol_transition = ordered(
        ifelse(transition %in% propofol_transitions_pal, as.character(transition), "no-propofol"),
        levels = c("no-propofol", propofol_transitions_pal)
      ),
      mv_transition = ordered(
        ifelse(transition %in% mv_transitions_pal, as.character(transition), "no-mv"),
        levels = c("no-mv", mv_transitions_pal)
      ),
      confounder_transition = ordered(
        ifelse(transition %in% confounder_transitions, as.character(transition), "other"),
        levels = c("global", confounder_transitions)
      ),
      transition = factor(transition, levels = ordered_transitions_int_pal)
    ) 
  } else {
    ndf <- ndf |> mutate(
      propofol_transition = ordered(
        ifelse(transition %in% propofol_transitions, as.character(transition), "no-propofol"),
        levels = c("no-propofol", propofol_transitions)
      ),
      mv_transition = ordered(
        ifelse(transition %in% mv_transitions, as.character(transition), "no-mv"),
        levels = c("no-mv", mv_transitions)
      ),
      confounder_transition = ordered(
        ifelse(transition %in% confounder_transitions, as.character(transition), "global"),
        levels = c("global", confounder_transitions)
      ),
      transition = factor(transition, levels = ordered_transitions_int)
    )
  }

  # time and n_days propofol are correlated ... set hazard to 0 because if we just filter it out the transition probs are wrong ...
  # additionally: n_days_propofol and daily_paei can't be 0 in states with propofol
  if (exposure != "cumulated_paei") {
    ndf <- ndf |>
      group_by(
        !!sym(exposure),
        transition
      ) |>
      arrange(!!sym(exposure), transition, tend) |>
      pammtools::add_hazard(pam, ci = FALSE, se_mult = 1.96, type = "response", overwrite = FALSE, time_var = "tend")  # multiply standard error by 1.96 to get 95% ci
    
    if (exposure == "n_days_propofol") {
      ndf <- ndf |>
        mutate(hazard = ifelse(propofol_transition != "no-propofol" & (n_days_propofol == 0 | ((n_days_propofol - tstart) > 3)), 0, hazard))
        
    } else if (exposure == "daily_paei") {
      ndf <- ndf |>
        mutate(daily_paei = ifelse(propofol_transition != "no-propofol" & daily_paei == 0, 0, daily_paei))
    }

    # cum_haz <- TRUE 
  }

  if (cum_haz) {
    # browser()
    ndf <- ndf |>
      group_by(
        !!sym(exposure),
        transition
      ) |>
      own_add_cumu_hazard(pam, ci = FALSE, se_mult = 1.96, overwrite = FALSE, time_var = "tend")  # multiply standard error by 1.96 to get 95% ci
  }

  # BUG: delete hazard because add_trans_prob does not work if hazards have been previously calculated
  # if (exposure != "cumulated_paei") {
  #   ndf <- ndf |> select(-hazard, -ci_lower, -ci_upper)
  # }

  if (trans_prob) {
    ndf <- ndf |>
      group_by(
        !!sym(exposure),
        transition
      ) |>
      arrange(
        !!sym(exposure),
        transition, tend) |>
      add_trans_prob(pam, overwrite = FALSE, ci = TRUE, alpha = 0.05, nsim = 100L, time_var = "tend") # we want 95% ci
      # transitions von klein zu groß
      # alles gruppieren, JEDE Variable die sich ändert
      # zum schluss immer tend, davor transition
  }
  if (hazard) {
    ndf <- ndf |>
      group_by(
        !!sym(exposure),
        transition
      ) |>
      arrange(!!sym(exposure),
        transition, tend) |>
      add_hazard(pam, ci = FALSE, se_mult = 1.96, type = "response", overwrite = FALSE, time_var = "tend")  # multiply standard error by 1.96 to get 95% ci

    if (exposure == "n_days_propofol") {
      ndf <- ndf |>
        mutate(hazard = ifelse(propofol_transition != "no-propofol" & (n_days_propofol == 0 | ((n_days_propofol - tstart) > 3)), 0, hazard))
    }
  }

  # filter out impossible vals AFTER transition probabilities are calculates
  if (exposure != "cumulated_paei") {
    ndf <- ndf |>
      filter( !(propofol_transition == "no-propofol"  & (!!sym(exposure)) != 0)) |>  # exposure needs to be 0 in no-propofol transitions
      filter( !(propofol_transition != "no-propofol" & (!!sym(exposure) == 0)))  # exposure can't be 0 in propofol transitions

  } 

  ndf <- ndf |> 
    mutate(n_days_mv = ifelse(mv_transition == "no-mv", 0, n_days_mv)) |>
    select(- transition_lab, - from_lab, - to_lab) |> 
    dplyr::left_join(
      ped|> dplyr::select(transition, transition_lab, from_lab, to_lab) |> unique(),
      by = "transition"
  )
  # reverse numerical order of transitions to logical order
  if (palliative) {
    ndf <- ndf |> mutate(
      transition = factor(transition, levels = allowed_transitions_int_pal)
    ) 
  } else {
    ndf <- ndf |> mutate(
      transition = factor(transition, levels = allowed_transitions_int)
    )
  }
  
  ndf
}
