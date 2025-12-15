library(ggplot2)
library(tidyr)
library(purrr)
library(dplyr)
# library(pammtools)
library(assertions)
library(checkmate)
ordered_transitions_int <- c(
  "1->2", "1->5", "1->6", "2->1", "2->6", "3->1", "3->2", "3->4", "3->6", "4->1", "4->2", "4->3", "4->6"
)
confounder_transitions <- c("1->2", "2->1", "3->1", "3->4", "4->1", "4->3", "1->5", "1->6", "3->6")
mv_transitions <- c("3->1", "3->2", "3->4", "4->1", "4->2", "4->3", "3->6", "4->6")
propofol_transitions <- c("2->1", "4->1", "4->2", "4->3", "2->6", "4->6")
not_propofol <- c("1->2", "3->1", "3->2", "3->4", "1->6", "3->6", "1->5")
mdl = readRDS("test/input_model.Rds")
ped = readRDS("test/input_data_ped.Rds") 
ped = ped |> dplyr::mutate(not_propofol_transition = ordered(if_else(
  transition %in% not_propofol, transition, "propofol"
    ),
  levels = c("propofol", not_propofol)
)
)

test <- mgcv::bam(
  formula   = ped_status ~ 
    s(tend, by = not_propofol_transition, k = 10) + 
    transition + 
    propofol_transition + 
    s(n_days_propofol, bs = "ps", k = 5) + 
    s(n_days_propofol, bs = "ps", k = 5, by = propofol_transition) + 
    ti(n_days_propofol, tend, bs = "ts", k = 5, by = propofol_transition) + 
    n_days_oral_nutrition + n_days_pn_nutrition + n_days_high_protein_intake + 
    primary_diagnosis + admission_type + sex + year + apache_score + 
    apache_score:tend + bmi + bmi:tend + s(age, by = tend, bs = "ps", 
    k = 5) + s(n_days_mv, by = tend, bs = "ps", k = 5) + s(icu_id, 
    bs = "re")  
  ,
  family    = poisson(link = "log"),
  discrete  = TRUE,
  method    = "fREML",
  data      = ped,
  select = FALSE
)
# saveRDS(test, file = "test.Rds")
test = readRDS(file = "test.Rds")

ndf <- ped |> pammtools::make_newdata(
    icu_id = c(1577),
    transition = unique(transition),
    tend = unique(tend),
    n_days_propofol = c(1, 6, 10)
  ) |> 
  mutate(
    not_propofol_transition = ordered(
      if_else(transition %in% not_propofol, transition, "propofol"),
      levels = c("propofol", not_propofol)
    ),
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

ndf$hazard = predict(mdl, newdata = ndf, type = "response")

ndf <- ndf |>
  mutate(
    not_possible = (propofol_transition != "no-propofol") & (n_days_propofol == 0 | ((n_days_propofol - tstart) > 3)),
    hazard = if_else(
      not_possible,
      0, 
      hazard
    )
  ) |>  
  dplyr::arrange(id, n_days_propofol, transition, tend) |> 
  dplyr::group_by(n_days_propofol, transition) |> 
  own_add_cumu_hazard() |>  # multiply standard error by 1.96 to get 95% ci
  own_add_trans_prob(exp_name = "n_days_propofol", mdl, overwrite = FALSE, ci = TRUE, nsim = 5L, time_var = "tend") # we want 95% ci


ndf |> 
  ggplot(aes(x = tend)) + 
  geom_line(aes(y = hazard, color = as.factor(n_days_propofol))) + 
  geom_line(
    data = ped |> 
      dplyr::summarise(
        .by = c(transition, tend), 
        risk_set = n(), 
        events = sum(ped_status), 
        emp_haz = events / risk_set
      ) |> 
      arrange(transition, tend), 
      aes(y = emp_haz)
  ) + 
  facet_wrap(~transition, scale = "free")

ndf |> 
  ggplot(aes(x = tend)) + 
  geom_line(aes(y = cumu_hazard, color = as.factor(n_days_propofol))) + 
  facet_wrap(~transition, scale = "free")

ndf |> 
  ggplot(aes(x = tend)) + 
  geom_ribbon(aes(ymin = trans_lower, ymax = trans_upper, fill = as.factor(n_days_propofol)), alpha = 0.2) + 
  geom_line(aes(y = trans_prob, color = as.factor(n_days_propofol))) + 
  facet_wrap(~transition, scale = "free")




















# exposure = "n_days_propofol"
ndf = create_new_data(
  ped, pam = mdl, exposure = "n_days_propofol", palliative = FALSE,
  hazard = FALSE, cum_haz = FALSE, trans_prob = TRUE  
) 

own_add_cumu_hazard = function(newdata, pam = "", ci = FALSE, se_mult = NULL, overwrite = FALSE, time_var = "tend"){ 
  newdata |> 
    dplyr::mutate(
      cumu_hazard = cumsum(hazard)
    )
}

ndf |> 
  ggplot(aes(x = tend, y = trans_prob)) + 
  geom_line(aes(color = as.factor(n_days_propofol))) + 
  geom_ribbon(aes(ymin = trans_lower, ymax = trans_upper, fill = as.factor(n_days_propofol)), alpha = 0.2) +

  # Empirical hazards
  geom_line(
    data = ped |> 
      dplyr::summarise(
        .by = c(transition, tend), 
        risk_set = n(), 
        events = sum(ped_status), 
        emp_haz = events / risk_set
      ) |> 
      arrange(transition, tend), 
      aes(y = emp_haz)
  ) + 

  facet_wrap(~transition, scales = "free")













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
    newdata <- newdata %>% select(-one_of(rm.vars))
  }

  # add confidence intervals if wanted
  has_cumu = "cumu_hazard" %in% colnames(newdata)
  if (!has_cumu) {
    newdata <- newdata |>
    # pammtools::add_cumu_hazard(object, ci = FALSE)
    own_add_cumu_hazard(object)
  }
  if (ci) {
    newdata <- newdata |>
      add_trans_ci(object)
  }

  old_groups <- group_vars(newdata)
  out_df <- newdata |>
    ungroup("transition") |>
    group_split() |>
      map(.f = ~ group_by(.x, transition)) |>
      map(.f = ~ get_trans_prob(.x)) |>
      bind_rows() |>
      group_by(across(all_of(old_groups)))

  if (!has_cumu) {
    out_df[["cumu_hazard"]] <- NULL
  }

  out_df

}


get_trans_prob <- function(
    newdata,
    # object,
    time_var        = NULL,
    interval_length = "intlen",
    transition      = "transition",
    tend            = "tend",
    cumu_hazard     = "cumu_hazard",
    ...) {

  # if(any(newdata$n_days_propofol == 6)) browser()
  # interval_length
  assert_character(interval_length)
  assert_subset(interval_length, colnames(newdata))
  # transition
  assert_character(transition)
  assert_subset(transition, colnames(newdata))
  # time
  assert_character(tend)
  assert_subset(tend, colnames(newdata))
  # cumu_hazard
  assert_character(cumu_hazard)
  assert_subset(cumu_hazard, colnames(newdata))
  assert_data_frame(newdata, all.missing = FALSE)

  interval_length <- sym(interval_length)
  transition <- sym(transition)
  # FIXME: create time_var variable (="tend"), if time_var == NULL
  # use time_var rather then "tend" below

  # include from and to, to obtain transition probability in multidim array
  newdata <- newdata %>%
    mutate(
      from = as.numeric(gsub("->.*", "", !!transition)),
      to = as.numeric(gsub(".*->", "", !!transition))
    )

  # get unique transitions to build transition matrix
  unique_transition <- newdata %>%
    select(!!transition, "from", "to") %>%
    unique() %>%
    data.frame()
  # get unique time points
  unique_tend <- newdata %>%
    ungroup(!!transition) %>%
    select(!!tend) %>%
    unique() %>%
    data.frame()


  # FIXME could think about writing a separate function that performs the below
  # calculations (or use a function e.g. from etm that does that)
  # transition matrix
  m <- max(newdata$to) + 1 #transition starts at 0, integer of matrix at 1
  M <- array(0, dim=c(max(m), max(m), nrow(unique_transition)))

  # create transition matrices to be used at every time point,
  # multiply matrices with "scalar" alpha_ij_k which is the delta cumu hazard at time t_k for transition i->j

  for (iter in seq_len(nrow(unique_transition))) {
    M[unique_transition$from[iter] + 1, unique_transition$to[iter] + 1,iter] <- 1
    M[unique_transition$from[iter] + 1, unique_transition$from[iter] + 1,iter] <- -1
  }

  # add cumu hazards to dataset
  newdata <- newdata %>%
    group_by(!!transition) %>%
    mutate(delta_cumu_hazard = cumu_hazard - ifelse(is.na(lag(cumu_hazard)), 0, lag(cumu_hazard)))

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
      val <- newdata %>%
        ungroup() %>%
        filter(transition == unique_transition[iter,1]) %>%
        arrange(tend)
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
                cum_A[unique_transition$from[row] + 1, unique_transition$to[row] + 1, ]
              }
    )
  )
  # FIXME: replace "tend" with time_var
  colnames(tmp) <- c("tend", as.character(unique_transition$transition))
  trans_prob_df <- tmp %>%
    pivot_longer(
      cols      = c(as.character(unique_transition$transition)),
      names_to  = "transition",
      values_to = "trans_prob") %>%
    mutate(trans_prob = pmin(pmax(.data$trans_prob, 0), 1))

  # join probabilities and return matrix
  newdata <- newdata %>%
    left_join(trans_prob_df, by=c("tend", "transition")) %>%
    select(-one_of(c("delta_cumu_hazard", "from", "to")))

  return(newdata)

}


add_trans_ci <- function(newdata, object, nsim=100L, alpha=0.05, ...) {

  newdata = newdata |> mutate(row_idx = row_number(), .before = 1)
  X     <- predict(object, newdata = newdata, type = "lpmatrix")
  coefs <- coef(object)
  V     <- object$Vp

  # define groups: 1. all grouping variables -> cumu hazards, 2. all but transition -> trans_prob
  groups_array <- group_indices(newdata)
  groups_trans <- newdata %>% ungroup("transition") %>% group_indices()

  sim_coef_mat <- mvtnorm::rmvnorm(nsim, mean = coefs, sigma = V)
  sim_fit_mat <- apply(sim_coef_mat, 1, function(z)
    exp(X %*% z))

  # create list with replicated newdata
  nlst <- as.list(replicate(nsim, newdata[,c("row_idx", "tstart", "tend", "transition", "intlen", "propofol_transition", "n_days_propofol")], simplify=F))

  # add cumu-hazard in each element and calculate trans_prob with perturbed hazards
  nlst <- lapply(1:nsim, function(i) {
    nlst[[i]] <- cbind(nlst[[i]], hazard = sim_fit_mat[, i]) |> # add hazard
        mutate(
          not_possible = n_days_propofol - tstart > 3 & propofol_transition != "no-propofol",
          hazard = if_else(
            not_possible,
            0, 
            hazard
          )
        )   
      nlst[[i]]$row_idx = 1:nrow(nlst[[i]])

    # split by group and calculate cumu hazard
    # nlst[[i]] <- split(nlst[[i]], groups_array) %>% map_dfr(own_add_cumu_hazard) 
    # nlst[[i]] = nlst[[i]] |> dplyr::arrange(row_idx, n_days_propofol)
    # nlst[[i]] <- split(nlst[[i]] |> dplyr::ungroup(n_days_propofol), groups_trans) %>% map_dfr(get_trans_prob)
    # nlst[[i]] <- split(nlst[[i]], groups_trans) %>% map_dfr(get_trans_prob)

  # browser()
  nlst[[i]] = nlst[[i]] |> 
    dplyr::ungroup() |> 
    dplyr::arrange(n_days_propofol, transition, tend) |> 
    dplyr::group_by(n_days_propofol, transition) |> 
    own_add_cumu_hazard(pam = "", ci = FALSE, se_mult = 1.96, overwrite = FALSE, time_var = "tend") |>  # multiply standard error by 1.96 to get 95% ci
    add_trans_prob(test, overwrite = FALSE, ci = FALSE, nsim = 5L, time_var = "tend") # we want 95% ci

    nlst[[i]]
  })

  sim_trans_probs <- do.call(cbind, lapply(nlst, function(df) df$trans_prob))
  newdata$trans_lower <- apply(sim_trans_probs, 1, quantile, probs = alpha / 2)
  newdata$trans_upper <- apply(sim_trans_probs, 1, quantile, probs = 1 - alpha / 2)

  newdata
}

