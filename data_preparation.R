library(tidyverse)
library(lubridate)
library(knitr)
library(readxl)

cat("\n========== LOADING DATA ==========\n\n")
# Read CHR 2019
chr_raw <- read_csv("data/analytic_data2019.csv", show_col_types = FALSE)
# Load hospital information
hospital_info <- read_csv("data/Hospital_General_Information.csv", show_col_types = FALSE)
# Load readmissions
readmissions <- read_csv("data/FY_2025_Hospital_Readmissions_Reduction_Program_Hospital.csv", 
                         show_col_types = FALSE)
# Load FY 2022 for improvement analysis
fy2022 <- read_csv("data/FY_2022_HRRP.csv", show_col_types = FALSE)


cat("========== CLEANING DATA ==========\n\n")
# Clean data
chr_2019 <- chr_raw |>
  slice(-1) |>
  filter(!grepl("000$", `5-digit FIPS Code`)) |>
  rename(
    fipscode = `5-digit FIPS Code`,
    state = `State Abbreviation`,
    county = `Name`
  ) |>
  mutate(
    year = 2019,
    fipscode = as.character(fipscode)
  ) |>
  mutate(across(where(is.character) & !c(fipscode, state, county), 
                ~as.numeric(na_if(., ""))))

chr_clean <- chr_2019|>
  mutate(
    county_clean = str_to_upper(county),
    county_clean = str_remove(county_clean, 
                              " (COUNTY|PARISH|BOROUGH|CENSUS AREA|MUNICIPALITY|CITY AND BOROUGH)$"),
    county_clean = str_trim(county_clean),
    state_clean = str_to_upper(state)
  )

hospital_clean <- hospital_info|>
  rename_with(~str_replace_all(., " ", "_")) |>
  rename_with(~str_replace_all(., "/", "_"))|>
  mutate(
    County_Clean = str_to_upper(County_Parish),
    County_Clean = str_remove(County_Clean, " (COUNTY|PARISH)$"),
    County_Clean = str_trim(County_Clean),
    State_Clean = str_to_upper(State)
  ) |>
  filter(!is.na(County_Clean))

readmissions_clean <- readmissions |>
  rename_with(~str_replace_all(., " ", "_")) |>
  rename_with(~str_replace_all(., "/", "_"))|>
  mutate(
    State_Clean = str_to_upper(State),
    Excess_Readmission_Ratio_Numeric = as.numeric(Excess_Readmission_Ratio)
  )

cat("\n========== RESHAPING READMISSIONS TO HOSPITAL LEVEL ==========\n\n")
readmissions_hospital <- readmissions_clean|>
  group_by(Facility_ID, State_Clean) |>
  summarise(
    Excess_Readmission_Ratio_Numeric = mean(Excess_Readmission_Ratio_Numeric, na.rm = TRUE),
    Start_Date = first(Start_Date),
    End_Date = first(End_Date),
    n_conditions = sum(!is.na(Excess_Readmission_Ratio_Numeric)),
    ERR_AMI = Excess_Readmission_Ratio_Numeric[Measure_Name == "READM-30-AMI-HRRP"][1],
    ERR_CABG = Excess_Readmission_Ratio_Numeric[Measure_Name == "READM-30-CABG-HRRP"][1],
    ERR_HF = Excess_Readmission_Ratio_Numeric[Measure_Name == "READM-30-HF-HRRP"][1],
    ERR_HIP_KNEE = Excess_Readmission_Ratio_Numeric[Measure_Name == "READM-30-HIP-KNEE-HRRP"][1],
    ERR_PN = Excess_Readmission_Ratio_Numeric[Measure_Name == "READM-30-PN-HRRP"][1],
    ERR_COPD = Excess_Readmission_Ratio_Numeric[Measure_Name == "READM-30-COPD-HRRP"][1],
    .groups = "drop"
  )

cat("\n========== CLEANING FY 2022 HISTORICAL DATA ==========\n\n")

fy2022_clean <- fy2022 |>
  rename_with(~str_replace_all(., " ", "_")) |>
  mutate(
    Facility_ID = as.character(Hospital_CCN),
    Payment_Adj_Factor_2022 = as.numeric(Payment_adjustment_factor),
    is_penalized_2022 = if_else(
      !is.na(Payment_Adj_Factor_2022) & Payment_Adj_Factor_2022 < 1.0, 
      1, 0
    ),
    ERR_AMI_2022 = as.numeric(ERR_for_AMI),
    ERR_COPD_2022 = as.numeric(ERR_for_COPD),
    ERR_HF_2022 = as.numeric(ERR_for_HF),
    ERR_Pneumonia_2022 = as.numeric(ERR_for_pneumonia),
    ERR_CABG_2022 = as.numeric(ERR_for_CABG),
    ERR_THA_TKA_2022 = as.numeric(`ERR_for_THA/TKA`),
    N_AMI_2022 = as.numeric(Number_of_eligible_discharges_for_AMI),
    N_COPD_2022 = as.numeric(Number_of_eligible_discharges_for_COPD),
    N_HF_2022 = as.numeric(Number_of_eligible_discharges_for_HF),
    N_Pneumonia_2022 = as.numeric(Number_of_eligible_discharges_for_pneumonia),
    N_CABG_2022 = as.numeric(Number_of_eligible_discharges_for_CABG),
    N_THA_TKA_2022 = as.numeric(`Number_of_eligible_discharges_for_THA/TKA`)
  ) |>
  rowwise() |>
  mutate(
    total_discharges_2022 = sum(c_across(starts_with("N_")), na.rm = TRUE),
    weighted_ERR_2022 = if_else(
      total_discharges_2022 > 0,
      sum(
        c(
          ERR_AMI_2022 * N_AMI_2022,
          ERR_COPD_2022 * N_COPD_2022,
          ERR_HF_2022 * N_HF_2022,
          ERR_Pneumonia_2022 * N_Pneumonia_2022,
          ERR_CABG_2022 * N_CABG_2022,
          ERR_THA_TKA_2022 * N_THA_TKA_2022
        ),
        na.rm = TRUE
      ) / total_discharges_2022,
      NA_real_
    )
  ) |>
  ungroup()|>
  select(Facility_ID, is_penalized_2022, weighted_ERR_2022, 
         total_discharges_2022, Payment_Adj_Factor_2022)


cat("\n========== MERGING DATASETS ==========\n\n")

master <- hospital_clean |>
  left_join(readmissions_hospital,
            by = c("Facility_ID", "State_Clean" = "State_Clean"),
            suffix = c("_hosp", "_read"))

cat("✓ Step 1: Hospitals + Readmissions FY 2025 =", nrow(master), "rows\n")

master_with_chr <- master |>
  left_join(chr_clean,
            by = c("State_Clean" = "state_clean", "County_Clean" = "county_clean"))

n_merged_chr <- sum(!is.na(master_with_chr$fipscode))
pct_merged_chr <- round(n_merged_chr / nrow(master_with_chr) * 100, 1)

cat(sprintf("  CHR merge success: %s / %s (%.1f%%)\n",
            format(n_merged_chr, big.mark = ","),
            format(nrow(master_with_chr), big.mark = ","),
            pct_merged_chr))

master_final <- master_with_chr |>
  left_join(fy2022_clean, by = "Facility_ID")


cat("\n========== CREATING OUTCOME & DERIVED VARIABLES ==========\n\n")

master_final <- master_final |>
  mutate(
    # ========== PRIMARY OUTCOME ==========
    is_penalized = case_when(
      is.na(Excess_Readmission_Ratio_Numeric) ~ NA_real_,
      Excess_Readmission_Ratio_Numeric > 1.0 ~ 1,
      TRUE ~ 0
    ),
    
    penalty_risk_score = Excess_Readmission_Ratio_Numeric - 1.0,
    has_readmission_data = !is.na(Excess_Readmission_Ratio_Numeric),
    
    # ========== IMPROVEMENT INDICATORS ==========
    improvement_ERR = weighted_ERR_2022 - Excess_Readmission_Ratio_Numeric,
    is_improving = improvement_ERR > 0,
    pct_improvement = if_else(
      !is.na(weighted_ERR_2022) & weighted_ERR_2022 != 0,
      (improvement_ERR / weighted_ERR_2022) * 100,
      NA_real_
    ),
    
    penalty_status_change = case_when(
      is.na(is_penalized_2022) | is.na(is_penalized) ~ "Unknown",
      is_penalized_2022 == 1 & is_penalized == 0 ~ "Improved (No Longer Penalized)",
      is_penalized_2022 == 0 & is_penalized == 1 ~ "Worsened (Now Penalized)",
      is_penalized_2022 == 1 & is_penalized == 1 ~ "Still Penalized",
      TRUE ~ "Still Not Penalized"
    ),
    
    risk_level_2022 = case_when(
      is.na(weighted_ERR_2022) ~ "Unknown",
      weighted_ERR_2022 > 1.1 ~ "High Risk (>1.1)",
      weighted_ERR_2022 > 1.0 ~ "Medium Risk (1.0-1.1)",
      TRUE ~ "Low Risk (≤1.0)"
    ),
    
    # ========== COMMUNITY VARIABLES ==========
    poverty_rate = `Children in poverty raw value`,
    uninsured_rate = `Uninsured raw value`,
    median_income = `Median household income raw value`,
    primary_care_ratio = `Primary care physicians raw value`,
    premature_death = `Premature death raw value`,
    adult_smoking = `Adult smoking raw value`,
    adult_obesity = `Adult obesity raw value`,
    physical_inactivity = `Physical inactivity raw value`,
    food_insecurity = `Food insecurity raw value`,
    preventable_hosp_stays = `Preventable hospital stays raw value`,
    unemployment = `Unemployment raw value`,
    income_inequality = `Income inequality raw value`,
    violent_crime = `Violent crime raw value`,
    rural_pct = `% Rural raw value`,
    
    # ========== DISADVANTAGE SCORE ==========
    disadvantage_score = (
      (poverty_rate > median(poverty_rate, na.rm=T)) +
        (uninsured_rate > median(uninsured_rate, na.rm=T)) +
        (median_income < median(median_income, na.rm=T)) +
        (primary_care_ratio < median(primary_care_ratio, na.rm=T)) +
        (premature_death > median(premature_death, na.rm=T))
    ) / 5,
    
    community_disadvantage = case_when(
      is.na(disadvantage_score) ~ NA_character_,
      disadvantage_score >= 0.6 ~ "High Disadvantage",
      disadvantage_score >= 0.4 ~ "Medium Disadvantage",
      TRUE ~ "Low Disadvantage"
    ),
    
    is_disadvantaged = disadvantage_score >= 0.5
  )

cat("\n========== SAVING DATASETS ==========\n\n")

# Create analysis dataset
analysis_data <- master_final |>
  filter(!is.na(is_penalized))

# Count CHR variables
chr_vars <- names(analysis_data)[names(analysis_data) %in% names(chr_2019)]
chr_vars <- chr_vars[!chr_vars %in% c("state", "county", "year", "fipscode")]

# Save full master dataset
write_csv(master_final, "master_dataset_CHR2019.csv")
cat("✓ Saved: master_dataset_CHR2019.csv\n")
cat("  (All", format(nrow(master_final), big.mark = ","), "hospitals)\n")

# Save analysis-ready dataset
write_csv(analysis_data, "analysis_ready_CHR2019.csv")
cat("\n✓ Saved: analysis_ready_CHR2019.csv\n")
cat("  (", format(nrow(analysis_data), big.mark = ","), 
    "hospitals with complete outcome data)\n")

# Save variable classifications
hospital_controllable <- c(
  "Emergency_Services", "Hospital_Type", "Hospital_Ownership",
  "Meets_criteria_for_promoting_interoperability_of_EHRs"
)

hospital_fixed <- c(
  "Hospital_overall_rating", "Facility_Name_hosp", "Address_hosp", 
  "City_hosp", "ZIP_Code_hosp", "County_Clean", "State_Clean"
)

improvement_vars <- c(
  "weighted_ERR_2022", "is_penalized_2022", "improvement_ERR",
  "is_improving", "pct_improvement", "penalty_status_change", 
  "risk_level_2022", "Payment_Adj_Factor_2022", "total_discharges_2022"
)

disadvantage_vars <- c(
  "poverty_rate", "uninsured_rate", "median_income", 
  "primary_care_ratio", "premature_death",
  "adult_smoking", "adult_obesity", "physical_inactivity",
  "food_insecurity", "preventable_hosp_stays", "unemployment",
  "income_inequality", "violent_crime", "rural_pct",
  "disadvantage_score", "community_disadvantage", "is_disadvantaged"
)

variable_groups <- list(
  outcome = "is_penalized",
  continuous_outcome = "penalty_risk_score",
  hospital_controllable = hospital_controllable,
  hospital_fixed = hospital_fixed,
  improvement_vars = improvement_vars,     
  disadvantage_vars = disadvantage_vars,    
  community_factors = chr_vars
)

saveRDS(variable_groups, "variable_groups.rds")

