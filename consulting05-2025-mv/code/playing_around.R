library(ggplot2)

data_path <- "data/"

dfs <- list()
for (file in list.files(data_path, pattern = "*.Rds")) {
  dfs[[file]] <- tibble::as_tibble(readRDS(paste0(data_path, file)))
}
names(dfs)

# ICU ----
# Probably: Informations on the ICU itself, without any patient info
icu <- dfs$ICU.Rds

# Daily all ----
daily_all <- dfs$daily_all.Rds
daily_all |> dplyr::summarise(.by = c(CombinedID), n = dplyr::n()) |> dplyr::summarise(.by = n) |> dplyr::arrange()

# Daily --- 
daily = dfs$daily.Rds
daily |> dplyr::summarise(.by = c(CombinedID), n = dplyr::n()) |> dplyr::summarise(.by = n) |> dplyr::arrange()

# Excluded_ids ---
excl_ids = dfs$excluded_Ids.Rds

# merged and cleaned data ---
mac_data = dfs$mergedAndCleanedData.Rds
mac_data |> dplyr::summarise(.by = c(CombinedID), n = dplyr::n()) |> dplyr::summarise(.by = n) |> dplyr::arrange()

# Patient --- 
# -> Long format
patient = dfs$patient.Rds
# Every patient contained once
patient |> dplyr::summarise(.by = c(CombinedID), n = dplyr::n()) |> dplyr::summarise(.by = n) |> dplyr::arrange()



####


patient <- readRDS("consulting05-2025-mv/data/patient.Rds")

nrow(patient)
length(unique(patient$combined_id))

# 16772 ohne mv start date, wenn mv schon vor der icu angefangen hat
sum(is.na(patient$mv_start_date))
nrow(patient[patient$has_mv_before_icu == TRUE, ])
nrow(patient[patient$has_mv_before_icu == TRUE & is.na(patient$mv_start_date), ])

# 17264 mit mv duration = 0. Wahrscheinlicher Grund: NA in mv_start_date oder mv_discontinued_date
sum(is.na(patient$mv_duration))
sum(patient$mv_duration==0)
sum(is.na(patient$mv_start_date) | is.na(patient$mv_discontinued_date))

# 18577 NAs in icu_days
sum(is.na(patient$icu_days))

# komische Werte in icu_days
unique(patient$icu_days)

# 19740 NAs in died_in_icu
sum(is.na(patient$icu_admission_date))
table(patient$died_in_icu)
sum(is.na(patient$died_in_icu))

# 6263 patients with mv discontinued later than icu discharge
nrow(patient[patient$mv_discontinued_date > patient$icu_discharge_date, ])
