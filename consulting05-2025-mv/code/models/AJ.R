library(tidyverse)
library(etm)
library(lattice)
library(assertthat)

setwd("/home/icuanalyses")
source("consulting05-2025-mv/code/models/function.R")

patient_long <- readRDS("consulting05-2025-mv/data/patient_long.Rds")
patient_transitions <- create_model_df(patient_long)
patient_transitions_etm <- patient_transitions |> dplyr::mutate(
    from = as.character(state),
    to = ifelse(censored == TRUE, "cens", as.character(next_state)), 
    status = ifelse(censored == TRUE, 0, 1), 
    id = study_id, 
    entry = tstart, 
    exit = tstop
) |> dplyr::select(id, entry, exit, from, to, status)


# check if entry = exit exists
patient_transitions_etm |> filter(entry == exit) |> nrow()
# 933 -> remove for now, might get fixed
remove_id <- patient_transitions_etm |> filter(entry == exit) |> pull(id) |> unique()
patient_transitions_etm <- patient_transitions_etm |> filter(!(id %in% remove_id))
# TODO: see if this is still a problem after robin updates the dataset

### create transition matrix ###
state_names <- c("mv:no", "mv:yes", "death", "hospital", "discharge")

trans_mat <- matrix(FALSE, nrow = 5, ncol = 5,
                    dimnames = list(state_names, state_names))

# allow transitions
trans_mat["mv:no", "mv:yes"] <- TRUE
trans_mat["mv:no", "death"] <- TRUE
trans_mat["mv:no", "hospital"] <- TRUE
trans_mat["mv:yes", "mv:no"] <- TRUE
trans_mat["mv:yes", "death"] <- TRUE
trans_mat["hospital", "death"] <- TRUE
trans_mat["hospital", "discharge"] <- TRUE
trans_mat

# check for transitions that should not be allowed
patient_transitions_etm |> dplyr::filter(from == "mv:yes" & to == "hospital") |> nrow() 
patient_transitions_etm |> dplyr::filter(from == "mv:yes" & to == "discharge") |> nrow() 
patient_transitions_etm |> dplyr::filter(from == "mv:no" & to == "discharge") |> nrow() 
patient_transitions_etm |> dplyr::filter(from == "death") |> nrow() # 2312
patient_transitions_etm |> dplyr::filter(from == "discharge") |> nrow() 
patient_transitions_etm |> dplyr::filter(from == "hospital" & to == "mv:yes") |> nrow() 
patient_transitions_etm |> dplyr::filter(from == "hospital" & to == "mv:no") |> nrow() 
patient_transitions_etm |> dplyr::filter(from == to) |> nrow() 

# check if any patients who transition from death have any other transitions later
find_transitions_after_death <- function(df) {
  df |>
    arrange(id, entry) |>
    group_by(id) |>
    mutate(
      from_death = from == "death",
      after_death = cumsum(from_death) > 0,
      transition_after_death = after_death & !from_death
    ) |>
    filter(any(from_death) & any(transition_after_death)) |>
    ungroup()
}
problematic_patients <- find_transitions_after_death(patient_transitions_etm)
nrow(problematic_patients) # 0

# remove all transitions from death
patient_transitions_etm <- patient_transitions_etm |> filter(from != "death")

aj <- etm(patient_transitions_etm, state_names, trans_mat, "cens", s = 0)
xyplot(aj)
