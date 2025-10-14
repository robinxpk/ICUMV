# Parameters ---
sas_data_path = "sasdata/"
sas_encoding = "latin1"
out_data_path = "consulting05-2025-mv/data/"
sistersite_codes = list(
    "1" = "Canada",
    "2" = "Austrialia and New Zealand",
    "3" = "USA",
    "4" = "Europe",
    "5" = "Latin America",
    "6" = "Asia"
)
primary_diagnosis_codes = c(
  setNames(rep("cardio-vascular",  length(c(1:9, 50:54, 52.1, 52.2))), as.character(c(1:9, 50:54, 52.1, 52.2))),
  setNames(rep("respiratory",      length(c(10:19, 57:58))),            as.character(c(10:19, 57:58))),
  setNames(rep("gastrointestinal", length(c(21:27, 61:68))),            as.character(c(21:27, 61:68))),
  setNames(rep("neurologic",       length(c(29:35, 70:74))),            as.character(c(29:35, 70:74))),
  setNames(rep("sepsis",           length(c(37, 38, 82:85))),           as.character(c(37, 38, 82:85))),
  setNames(rep("orthopedic/trauma",length(c(39, 40, 76, 77, 81))),      as.character(c(39, 40, 76, 77, 81))),
  setNames(rep("metabolic",        length(c(41:43))),                   as.character(c(41:43))),
  setNames(rep("renal",            length(c(47, 78))),                  as.character(c(47, 78)))
)

# List to rename columns. 
# Format: oldname = newname
patient_rename_list = list(
    "icuid" = "icu_id",
    "combinedicuid" = "combined_icu_id", 
    "CombinedID" = "combined_id", 
    "hospadmindt" = "hospital_admission_date", 
    "icuadmindt" = "icu_admission_date",
    "mv_start_yn" = "has_mv_before_icu", 
    "mvdiscontinuedt" = "mv_discontinued_date",
    "mvstartdt" = "mv_start_date", 
    "DiagID" = "primary_diagnosis", 
    "comorbidities_yn" = "has_comorbidity",
    "CharlesonCombIndex" = "charleson_comb_index", 
    "FunctionCombIndex" = "function_comb_index",
    "blood_sugar_yn" = "has_blood_sugar",
    "sofa_vasopressors_yn" = "has_sofa_vasopressors",
    "energy_req_yn" = "has_complete_nutrition",
    "sofa_gcs_yn" = "has_sofa_gcs",
    "assess_dt" = "assessment_date",
    "assess_tm" = "assessment_time",
    "energyreqid07" = "energy_req_id___07",
    "energyreqid08" = "energy_req_id___08",
    "energyreqid09" = "energy_req_id___09", 
    "calsperkg" = "cals_per_kg",
    "protperkg" = "protein_per_kg",
    "lost_weight_yn" = "has_lost_weight", 
    "food_decline_yn" = "has_food_decline",
    "endt" = "en_date", 
    "daystoEN" = "days_to_en",
    "pndt" = "pn_date",
    "daystoPN" = "days_to_pn", 
    "icu_day_60_yn" = "has_60_icu_days", 
    "mv_discontinue_loc" = "has_mv_during_transfer",
    "mv_discontinued_hosp_death_yn" = "has_mv_discontinued_prior_hospital_death",
    "mv_discontinued_hosp_yn" = "has_mv_discontinued_in_hospital", 
    "mv_discontinued_icu_death_yn" = "has_mv_discontinued_prior_icu_death",
    "mv_discontinued_icu_yn" = "has_mv_discontinued_in_icu", 
    "deathdt" = "death_date",
    "pt_die_icu_yn" = "has_died_in_icu", 
    "VENTDAYS" = "mv_duration",
    "VENTEvent" = "mv_discontinued_60_days", 
    "ventfreedays" = "mv_free_days_in_first_28_days",
    "ventSinceAdmision" = "mv_since_admission", 
    "DischargedAlive60" = "has_survived_60_days",
    "ICUDAYS" = "icu_days", 
    "icudischargedt" = "icu_discharge_date",
    "ICUEvent" = "has_icu_discharge_in_60_days", 
    "HOSPDAYS" = "hospital_days",
    "hospdischargedt" = "hospital_discharge_date", 
    "HOSPEvent" = "has_hospital_discharge_in_60_days",
    "patientdied" = "has_died", 
    "DaysToHospDischargeAlive" = "time_to_hospital_discharge_alive"
)


excluded_cols_for_orig_prefix = c(
    # Add all date columns in code using contains("date"); These are dates we will use as is such that the orig_ prefix is not useful on these
    # NOTE: There are some other columns which we will use during our analysis. For now, this still applies the orig_ prefix. Change when neccessary
    "icu_id", "combined_icu_id", "study_id", "combined_id", "sistersite", 
    # Variales neccessary for confounder of interests defined in Wolfgang's Worddoc:
        # NOTE: Variable definitions refer to the first 4 days after ICU admission
    "TODO", # route of nutrition (number of days with oral or parenteral nutrition between days 0-4 post admission)
    "protein_grams", # number of days with protein intake < 0.8 g/kg day 
    "totalcalories", # numer of days with a calorie intake > 70% of target between days 0-4 post admission
    "propofol", # number of days with propofol therapy between days 0-4 post admission: ISSUE: No info on WHEN this amount was given
    "propofol_units",
    "year", # year of therapy
    "apache_score", # Apache II score at admission
    "primary_diagnosis", # admission diagnosis
    "admission_type", # admission category (surgical elective/emergency, medical)
    "age", # age
    "sex", # sex
    "bmi" # BMI 
)

# Correct types ---
# lookup_list = NULL --> Leave variable itself unchanged, but change type
# Format:
# list( 
#     col = string: "Name of variable" REQUIRED, 
#     type = string: "Target variable encoding" REQUIRED, 
#     lookup_list = NULL | list: list of mapping current variable values to target variable values REQUIRED,
#     default = value "Default value of variable if the variable is NA. Default value is string for string or factor, else the corresponding target encoding" REQUIRED 
# )
# NOTE: started only started only containing 3 values, which we choose "triplet" as name. Now everything runs on the name triplet even tho more than 3 references are contained. lol.
patient_encoding_triplets = list(
    list(col = "icu_id", type = "factor", lookup_list = NULL, default = NULL),
    list(col = "combined_icu_id", type = "factor", lookup_list = NULL, default = NULL),
    list(col = "study_id", type = "factor", lookup_list = NULL, default = NULL),
    list(col = "combined_id", type = "factor", lookup_list = NULL, default = NULL),
    list(col = "sistersite", type = "factor", lookup_list = sistersite_codes, default = NULL),
    list(col = "sex", type = "factor", lookup_list = list("1" = "male", "2" = "female"), default = NULL),
    list(col = "year", type = "factor", lookup_list = NULL, default = NULL),
    list(col = "primary_diagnosis", type = "factor", lookup_list = primary_diagnosis_codes, default = "missing"), 
    list(col = "admission_type", type = "factor", lookup_list = list("1" = "medical", "2" = "surgical elective", "3" = "surgical emergency"), default = NULL), 
    list(col = "orig_has_mv_before_icu", type = "factor", lookup_list = list("1" = TRUE, "0" = FALSE), default = NULL),
    list(col = "orig_has_comorbidity", type = "logical", lookup_list = list("1" = TRUE, "0" = FALSE), default = NULL), # Comorbidities = simultaneous presence of two or more medical conditions or disorders in the same individual
    list(col = "orig_has_blood_sugar", type = "logical", lookup_list = list("1" = TRUE, "0" = FALSE), default = NULL), 
    list(col = "orig_has_sofa_vasopressors", type = "logical", lookup_list = list("1" = TRUE, "0" = FALSE), default = NULL), 
    list(col = "orig_has_sofa_gcs", type = "logical", lookup_list = list("1" = TRUE, "0" = FALSE), default = NULL), 
    list(col = "orig_has_complete_nutrition", type = "logical", lookup_list = list("1" = TRUE, "0" = FALSE), default = NULL),
    list(col = "orig_has_died", type = "logical", lookup_list = list("1" = TRUE, "0" = FALSE), default = NULL)
)


################################################################################################################################
###################################################### DAILY ###################################################################
################################################################################################################################
daily_rename_list = list(
    "study_day" = "time",
    "weight" = "weight_kg",
    "oral_nutrition_yn" = "has_oral_nutrition",
    "totalprotein" = "total_protein_g",
    "totalcalories" = "total_calories_kcal",
    "daily_kcal_presc" = "goal_calories_kcal"
)
relevant_variables_daily = c(
    "study_id", 
    "time", 
    "has_oral_nutrition",
    "total_protein_g",
    "total_calories_kcal",
    "goal_calories_kcal",
    "propofol",
    "weight_kg"
)
daily_encoding_triplets = list(
    list(col = "study_id", type = "factor", lookup_list = NULL),
    list(col = "has_oral_nutrition", type = "logical", lookup_list = list("1" = TRUE, "0" = FALSE))
)




################################################################################################################################
###################################################### ICU ###################################################################
################################################################################################################################
country_mapping = list(
    "1" = "Australia", 
    "2" = "New Zealand", 
    "3" = "Canada", 
    "4" = "USA", 
    "5" = "UK", 
    "6" = "Ireland", 
    "7" = "Portugal", 
    "8" = "Italy", 
    "9" = "South Africa", 
    "10" = "China", 
    "11" = "Taiwan", 
    "12" = "India", 
    "13" = "Brazil", 
    "14" = "Colombia", 
    "15" = "Mexico", 
    "16" = "Paraguay", 
    "17" = "Peru", 
    "18" = "Venezuela", 
    "19" = "Austria", 
    "20" = "Belgium", 
    "21" = "Czech Republic", 
    "22" = "Indonesia", 
    "23" = "Malaysia", 
    "24" = "Saudi Arabia", 
    "25" = "Slovenia", 
    "26" = "Spain", 
    "27" = "Swedwn", 
    "28" = "Thailand", 
    "29" = "United Arab Emirates", 
    "30" = "Uruguay", 
    "31" = "Netherlands", 
    "32" = "Norway", 
    "33" = "Japan", 
    "34" = "Switzerland", 
    "35" = "Singapore", 
    "36" = "Iran", 
    "37" = "France", 
    "38" = "Argentina", 
    "39" = "Chile", 
    "40" = "El Salvador", 
    "41" = "Philippines", 
    "42" = "Puerto Rico", 
    "43" = "Turkey"
)


icu_rename_list = list(
    "icuid" = "icu_id", 
    "hosp_name" = "hospital_name",
    "hosp_beds" = "hospital_beds",
    "countryid" = "country_id"
)

        ## Append to patient: 
        # Irgendwo noch Codebook für ICU?
        # icu_id, hospital_id, country_id


icu_encoding_triplets = list(
    list(col = "icu_id", type = "factor", lookup_list = NULL),
    list(col = "sistersite", type = "factor", lookup_list = sistersite_codes),
    list(col = "hospital_name", type = "factor", lookup_list = NULL),
    list(col = "city", type = "factor", lookup_list = NULL),
    list(col = "year", type = "factor", lookup_list = NULL),
    list(col = "country_id", type = "factor", lookup_list = country_mapping, default = NULL)
)