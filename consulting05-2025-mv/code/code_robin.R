patient = readRDS("consulting05-2025-mv/data/patient.Rds")

### Deskriptives
dim(patient)

### Baseline Model
# (As in lecture)
# Assumptions: 
## 
patient |> 
    dplyr::mutate(
        mv_start_days = as.numeric(difftime(mv_start_date, icu_admission_date, units = "days")),
        mv_discontinued_days = as.numeric(difftime(mv_discontinued_date, icu_admission_date,units = "days")),
        
        # 0 -> 1: non-mv to mv
        start_01 = mv_start_days,
        end_01 = mv_discontinued_days,
        trans_01 = "0 -> 1",

        # 1 -> 0: mv to non-mv 
        start_10 = mv_discontinued_date,
        end_10 = dplyr::if_else(has_died_in_icu == F, icu_calender_days, NA),
        trans_10 = "1 -> 0",

        # 1 -> 3: mv to death
        start_13 = mv_discontinued_date,
        end_10 = dplyr::if_else(has_died_in_icu == T, icu_calender_days, NA),
        trans_10 = "1 -> 3",

        # 0 -> 2: non-mv to icu discharge

        # 0 -> 3: non-mv to death
        
    ) |> 
    
    dplyr::select(mv_start_days, mv_discontinued_days)


# Extensions:
## Testing simplest model
test = survival::coxph(
    survival::Surv(time = icu_calender_days, event = event) ~ strata(has_died_in_icu),
    data = patient |> dplyr::mutate(event = 1)
)
plot(survival::survfit(test))



