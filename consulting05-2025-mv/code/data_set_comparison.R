# Comparison between the patient data set we use and the old patient data set used

source("consulting05-2025-mv/code/load_data_config.R")
source("consulting05-2025-mv/code/load_data_functions.R")

# Read in all data sets
initial = haven::read_sas("sasdata/patientinfo.sas7bdat", encoding = "latin1") |> 
    # Fix colnames
    rename_cols(rename_list = patient_rename_list) |> 
    # Fix data encoding
    encode_cols(encoding_triplets = patient_encoding_triplets)
patient = readRDS("consulting05-2025-mv/data/patient.Rds") |> tibble::as_tibble()
old = readRDS("data/patient.Rds") |> tibble::as_tibble()

### Compare rows in patient with old patient 
nrow(initial)
nrow(patient)
nrow(old)
### Number of filtered subjects
nrow(initial) - nrow(patient)
nrow(initial) - nrow(old)

nrow(patient) - nrow(old)
# -> We actually filter out more observations than they previously did. lel. Probably due to filtering out everyone who has NA in has_mv_before_icu

### Number of IDs contained BOTH data sets
patient |> dplyr::filter(combined_id %in% old$CombinedID) |> nrow() 
old |> dplyr::filter(CombinedID %in% patient$combined_id) |> nrow() 
# Example id that is only contained in patient
example_id = patient |> dplyr::filter(!combined_id %in% old$CombinedID) |> dplyr::select(combined_id) |> head(1)

### Reproducing steps from inital to old to see where datasets differ
removed_initial = data.frame(combined_id = character(), cause = character(), commit = character(), filter_correct = logical())

# Removing where mv is discontinued before it started (line 161 old preproc code)
removed_initial = initial |> dplyr::filter(mv_start_date >= mv_discontinued_date) |> 
    add_to_be_removed(
        df_base = removed_initial,
        cause = "inconsistent",
        comment = "mv discontinuation before or equal to mv start",
        filter_correct = TRUE
    )

# Remove en start before icu admission (line 174 old preproc code)
# # en.before.adm stems from old code. Used this to check if units are seconds:
# -test$diff == en.before.adm[en.before.adm < 0 & !is.na(en.before.adm)]
initial |> dplyr::mutate(diff = en_date - icu_admission_date) |> dplyr::filter(en_date < icu_admission_date) |> nrow()

initial |> dplyr::mutate(diff = en_date - icu_admission_date) |> dplyr::filter(en_date < icu_admission_date) |> 
    dplyr::mutate(difftime = difftime(icu_admission_date, en_date, units = "secs"), diff = as.numeric(difftime)) |> 
    dplyr::select(combined_icu_id, difftime, diff)  |> 
    # Old code uses the following condition, to filter observations. Aparently, they thought 48 * 360 gives seconds in 2 days
        # That is wrong. 48 * 3600 gives seconds in 2 days...
        # If I use this filter, I get the same subjects tho
    dplyr::filter(diff > 48 * 360)
# This is much easier and correct. lol.
    # "issue": Nobody has a diff larger than 48. So we keep them all... 
initial |> dplyr::mutate(diff = en_date - icu_admission_date) |> dplyr::filter(en_date < icu_admission_date) |> 
    dplyr::mutate(difftime = difftime(icu_admission_date, en_date, units = "hours"), diff = as.numeric(difftime)) |> 
    dplyr::select(combined_icu_id, difftime, diff) |> 
    summary()
# For comparison: 
    # Add these to filter ID but flag them with being wrong
removed_initial = initial |> dplyr::mutate(diff = en_date - icu_admission_date) |> dplyr::filter(en_date < icu_admission_date) |> 
    dplyr::mutate(difftime = difftime(icu_admission_date, en_date, units = "secs"), diff = as.numeric(difftime)) |> 
    dplyr::select(combined_id, difftime, diff)  |> 
    # Old code uses the following condition, to filter observations. Aparently, they thought 48 * 360 gives seconds in 2 days
        # That is wrong. 48 * 3600 gives seconds in 2 days...
        # If I use this filter, I get the same subjects tho
    dplyr::filter(diff > 48 * 360) |> 
    add_to_be_removed(
        df_base = removed_initial,
        cause = "wrong filter",
        comment = "old code filtered more than 48, but they had the calculus wrong. Keep these cases!",
        filter_correct = FALSE 
    )

# Remove pn start before icu admission (line 194 old preproc code)



