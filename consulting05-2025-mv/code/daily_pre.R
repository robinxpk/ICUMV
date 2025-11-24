# nohup R CMD BATCH ./consulting05-2025-mv/code/daily_pre.R &
# PID: 2966572
lubridate::now()

library(msm)
library(ggplot2)
adv_events <- readRDS("consulting05-2025-mv/data/adv_events.Rds") |> 
  dplyr::mutate(
    event_type = as.factor(event_type),
    std_total_calories_kcal = (total_calories_kcal - mean(total_calories_kcal, na.rm = TRUE)) / sd(total_calories_kcal, na.rm = TRUE),
    y = dplyr::case_when(
      event_type == "mv_discontinued" ~ -2,
      event_type == "death" ~ -1,
      TRUE ~ std_total_calories_kcal
    )
  ) |> 
  dplyr::filter(event_type != "icu_admission") 
  
remove_ids = adv_events |> dplyr::filter(is.na(y)) |> dplyr::pull(study_id) |> unique()
adv_events = adv_events |> dplyr::filter(!(study_id %in% remove_ids))
# if(min(adv_events$y) == 0) adv_events$y 
# ggplot(adv_events, aes(x = y)) + geom_histogram()

# Some do not start at time 0 with mv. For those, move them to time 0
non_zero_start_ids = adv_events |> dplyr::summarise(.by = study_id, t = min(time)) |> dplyr::filter(t > 0) |> dplyr::pull(study_id)
adv_events[adv_events$study_id %in% non_zero_start_ids, "time"] = - 1 + adv_events[adv_events$study_id %in% non_zero_start_ids, "time"]  
length(non_zero_start_ids)
# Once is not enough. Good code. Copy pasta.
non_zero_start_ids = adv_events |> dplyr::summarise(.by = study_id, t = min(time)) |> dplyr::filter(t > 0) |> dplyr::pull(study_id)
adv_events[adv_events$study_id %in% non_zero_start_ids, "time"] = (- 1) + adv_events[adv_events$study_id %in% non_zero_start_ids, "time"]  
length(non_zero_start_ids)
non_zero_start_ids = adv_events |> dplyr::summarise(.by = study_id, t = min(time)) |> dplyr::filter(t > 0) |> dplyr::pull(study_id)
adv_events[adv_events$study_id %in% non_zero_start_ids, "time"] = (- 1) + adv_events[adv_events$study_id %in% non_zero_start_ids, "time"]  
length(non_zero_start_ids)

lambda1 = as.numeric(quantile(adv_events$y, 0.3))
lambda2 = as.numeric(quantile(adv_events$y, 0.8))
sd0 = sd(adv_events$y[adv_events$y > 0])
any(is.na(adv_events$y))
fit_norm = msm(
    y ~ time, 
    subject = study_id, 
    data = adv_events, 
    qmatrix = rbind(
        c(0,    0.5,    0,      0.5),
        c(0,    0,      0.5,    0.5),
        c(0,    0,      0,      0  ),
        c(0,    0,      0,      0  )
    ), 
    hmodel = list(
        hmmNorm(lambda1, 3* sd0), 
        hmmNorm(lambda2, 3* sd0),
        hmmIdent(-2),
        hmmIdent(-1)
    ),
    initprobs = c(0.5, 0.5, 0, 0),
    est.initprobs = TRUE,
    control = list(maxit = 1000, trace = 1, reltol = 1e-6, fnscale = 5e5),
    method = "BFGS"
)
saveRDS(fit_norm, "consulting05-2025-mv/code/models/daily_pre_norm_msm.Rds")



#### Trying pois
adv_events <- readRDS("consulting05-2025-mv/data/adv_events.Rds") |> 
  dplyr::mutate(
    event_type = as.factor(event_type),
    y = dplyr::case_when(
      event_type == "mv_discontinued" ~ -2,
      event_type == "death" ~ -1,
      TRUE ~ total_calories_kcal + 1e-6
    )
  ) |> 
  dplyr::filter(event_type != "icu_admission") 
  
remove_ids = adv_events |> dplyr::filter(is.na(y)) |> dplyr::pull(study_id) |> unique()
adv_events = adv_events |> dplyr::filter(!(study_id %in% remove_ids))
# if(min(adv_events$y) == 0) adv_events$y 
# ggplot(adv_events, aes(x = y)) + geom_histogram()

# Some do not start at time 0 with mv. For those, move them to time 0
non_zero_start_ids = adv_events |> dplyr::summarise(.by = study_id, t = min(time)) |> dplyr::filter(t > 0) |> dplyr::pull(study_id)
adv_events[adv_events$study_id %in% non_zero_start_ids, "time"] = - 1 + adv_events[adv_events$study_id %in% non_zero_start_ids, "time"]  
length(non_zero_start_ids)
# Once is not enough. Good code. Copy pasta.
non_zero_start_ids = adv_events |> dplyr::summarise(.by = study_id, t = min(time)) |> dplyr::filter(t > 0) |> dplyr::pull(study_id)
adv_events[adv_events$study_id %in% non_zero_start_ids, "time"] = (- 1) + adv_events[adv_events$study_id %in% non_zero_start_ids, "time"]  
length(non_zero_start_ids)
non_zero_start_ids = adv_events |> dplyr::summarise(.by = study_id, t = min(time)) |> dplyr::filter(t > 0) |> dplyr::pull(study_id)
adv_events[adv_events$study_id %in% non_zero_start_ids, "time"] = (- 1) + adv_events[adv_events$study_id %in% non_zero_start_ids, "time"]  
length(non_zero_start_ids)

pos <- adv_events$y[adv_events$y > 0]

# rough means for low vs high states
mu1 <- as.numeric(quantile(pos, 0.3, na.rm = TRUE))
mu2 <- as.numeric(quantile(pos, 0.8, na.rm = TRUE))

# overall mean/var to get a sensible shape/scale baseline
m  <- mean(pos, na.rm = TRUE)
v  <- var(pos,  na.rm = TRUE)

shape0 <- m^2 / v
scale0 <- v   / m

shape1 <- shape0
shape2 <- shape0
scale1 <- mu1 / shape1
scale2 <- mu2 / shape2

any(is.na(adv_events$y))
fit_poi = msm(
    y ~ time, 
    subject = study_id, 
    data = adv_events, 
    qmatrix = rbind(
        c(0,    0.25,   0,      0.25),
        c(0,    0,      0.25,   0.25),
        c(0,    0,      0,      0  ),
        c(0,    0,      0,      0  )
    ), 
    hmodel = list(
        hmmGamma(shape = shape1, rate = 1 / scale1),  # low intake
        hmmGamma(shape = shape2, rate = 1 / scale2),  # high intake
        hmmIdent(-2), ## mv discontinued
        hmmIdent(-1)  ## death
    ),
    initprobs = c(0.5, 0.5, 0, 0),
    est.initprobs = TRUE,
    control = list(maxit = 1000, trace = 1, reltol = 1e-6, fnscale = 5e5),
    method = "BFGS"
)
saveRDS(fit_poi, "consulting05-2025-mv/code/models/daily_pre_poi_msm.Rds")

fit_norm = readRDS("consulting05-2025-mv/code/models/daily_pre_norm_msm.Rds")
fit_poi = readRDS("consulting05-2025-mv/code/models/daily_pre_poi_msm.Rds")

# Transition probabilities
# NOTE: Even non-specified transitions have non-zero probabilities due to potential interim states
# e.g. 1->3 is forbidden, but 1->2->3 is possible. Then, from t = 0 to t = 10, the probability matrix may contain these transitions

fitted = viterbi.msm(fit_poi) |> 
  dplyr::mutate(fitted = as.factor(fitted)) 

fitted |> 
  dplyr::filter(fitted %in% c("1", "2")) |> 
  ggplot(aes(x = observed, fill = as.factor(fitted))) + 
  geom_histogram(alpha = 0.3) + 
  facet_wrap(~as.factor(fitted))

max_time = fitted$time |> max()
est_df = expand.grid(
  time = 0:11,
  from = 1:2, 
  to = 1:4
)
est_df$upper = est_df$lower = est_df$estimate = NA

# for (row in 1:nrow(est_df)){
#     est_df[row, "prob"] 
#     time = est_df[row, "time"]
#     est = est_df[row, "estimate"]
#     from = est_df[row, "from"]
#     to = est_df[row, "to"]
#     prob_mat = msm::pmatrix.msm(fit_poi, t = time, ci = "normal")
#     est_df[row, "prob"] = prob_mat[[est]][from, to]
# }



times <- sort(unique(est_df$time))

# precompute pmatrices for each unique time
pm_list <- lapply(times, function(tt) msm::pmatrix.msm(fit_poi, t = tt, ci = "normal"))
names(pm_list) <- as.character(paste0("t_", times))

for (time in seq(from = 0, to = max(est_df$time))) {
  mat = pm_list[[paste0("t_", as.character(time))]] 
  for (from in 1:2){
    for (to in 1:4){
      # Shit Code :) 
      est_df[
        c(
          est_df$from == from & 
          est_df$to == to & 
          est_df$time == time
        ),
        c("estimate", "lower", "upper")
      ] = mat[from, to]
    }
  } 

}

est_df |> 
  dplyr::mutate(transition = paste0(from, "->", to)) |> 
  dplyr::filter(!from %in% c(3, 4)) |> 
  ggplot(aes(x = time, y = estimate)) + 
  geom_ribbon(aes(ymin = lower, ymax = upper, fill = "red")) + 
  geom_line() + 
  facet_wrap(~transition, ncol = 4)










msm::sojourn.msm(fit_poi)
msm::pnext.msm(fit_poi)
summary(fit_poi)


