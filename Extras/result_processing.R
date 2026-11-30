# CohortSymmetry method study post processing

library(here)
library(omopgenerics)
library(visOmopResults)
library(ggplot2)
library(dplyr)
library(tidyr)
library(readxl)
library(forcats)
library(gt)
library(CohortSymmetry)
library(openxlsx)
library(dplyr)
library(tidyr)
library(stringr)


###### PRIMARY ANALYSIS 365 combination window ###
# get files we need
#primary
primary_files <- list.files(
  "results",
  pattern = "\\.csv$",
  recursive = TRUE,
  full.names = TRUE
) |>
  grep(
    pattern = "primary",
    x = _,
    value = TRUE,
    ignore.case = TRUE
  )

# read in summarised results for primary and sensitivity
# primary
primary_results <- primary_files |>
  lapply(omopgenerics::importSummarisedResult) |>
  (\(x) do.call(omopgenerics::bind, x))()


# tidy up results before tabulating
# primary
primary_results <- primary_results |>
  dplyr::mutate(
    group_level = group_level |>
      stringr::str_replace_all("_", " ") |>
      stringr::str_replace_all(
        "(^|&&&\\s*)[a-z]",
        \(x) stringr::str_to_upper(x)
      ) |>
      stringr::str_replace_all(
        "Antiinflammatory and antirheumatic products non steroids",
        "NSAIDs"
      ) |>
      stringr::str_replace_all(
        "\\bGord\\b",
        "GORD"
      ) |>
      stringr::str_replace_all(
        "\\bVte\\b",
        "VTE"
      ) |>
      stringr::str_replace_all(
        "Ace inhibitors plain",
        "ACE Inhibitors"
      ) |>
      stringr::str_replace_all(
        "Cough suppressants excl combinations with expectorants",
        "Cough suppressants"
      ) 
    
  )


# tabulate the results
# primary
table_primary_results <- primary_results |>
  CohortSymmetry::tableSequenceRatios(
    header = "cdm_name",
    groupColumn = NULL,
    type = "tibble"
  )

# more tidying up
supp_table_primary_results <- table_primary_results 

# tidy up cdm names
supp_table_primary_results <- supp_table_primary_results |>
  dplyr::rename_with(
    ~ .x |>
      stringr::str_replace_all("_", " ") |>
      stringr::str_replace_all("belgium", "Belgium") |>
      stringr::str_replace_all("italy", "Italy") |>
      stringr::str_replace_all("romania", "Romania") |>
      stringr::str_replace_all("spain", "Spain") |>
      stringr::str_replace_all("\\buk\\b", "UK"),
    .cols = dplyr::starts_with(c("THIN_", "CPRD_"))
  )

# # get results ready for sens/spec calculations and main paper ie only including ASRs and removing columns not needed etc
main_table_primary_results <- table_primary_results %>%
  filter(`Variable name` == "adjusted")


colnames(main_table_primary_results) <- colnames(main_table_primary_results) |>
  gsub(
    "\\[header_name\\]Data source\n\\[header_level\\]",
    "",
    x = _
  )

# suppress ASR for THIN belgium Amiodarone > Methimazole (either index or marker < 10 cases)
main_table_primary_results <- main_table_primary_results |>
  dplyr::mutate(
    THIN_belgium = dplyr::if_else(
      `Index cohort name` == "Amiodarone" &
        `Marker cohort name` == "Methimazole",
      "–",
      as.character(THIN_belgium)
    )
  )

# suppress ASR for THIN italy Amiodarone > Levothyroxine (either index or marker < 10 cases)
main_table_primary_results <- main_table_primary_results |>
  dplyr::mutate(
    THIN_romania = dplyr::if_else(
      `Index cohort name` == "Amiodarone" &
        `Marker cohort name` == "Levothyroxine",
      "–",
      as.character(THIN_romania)
    )
  )


# tidy up cdm names
main_table_primary_results <- main_table_primary_results |>
  dplyr::rename_with(
    ~ .x |>
      stringr::str_replace_all("_", " ") |>
      stringr::str_replace_all("belgium", "Belgium") |>
      stringr::str_replace_all("italy", "Italy") |>
      stringr::str_replace_all("romania", "Romania") |>
      stringr::str_replace_all("spain", "Spain") |>
      stringr::str_replace_all("\\buk\\b", "UK"),
    .cols = dplyr::starts_with(c("THIN_", "CPRD_"))
  )


# create new column
main_table_primary_results <- main_table_primary_results |>
  mutate("Index-Marker" = paste(`Index cohort name`, "→", `Marker cohort name`)) |>
  dplyr::relocate(`Index-Marker`, .before = 1)

# remove redundant columns
main_table_primary_results <- main_table_primary_results |>
  dplyr::select(
    -c(`Variable name`, `Estimate name`, `Index cohort name`, `Marker cohort name` )
  )

## need to make sure sorted by postive and negative controls
main_table_primary_results <- main_table_primary_results |>
  dplyr::mutate(
    Signal = dplyr::case_when(
      `Index-Marker` == "Opioids → Drugs for constipation" ~ "Positive",
      `Index-Marker` == "Bisphosphonates → GORD" ~ "Positive",
      `Index-Marker` == "NSAIDs → Gastrointestinal hemorrhage"  ~ "Positive",
      `Index-Marker` == "NSAIDs → Acute myocardial infarction" ~ "Positive",
      `Index-Marker` == "NSAIDs → Stroke" ~ "Positive",                           
      `Index-Marker` == "Glucocorticoids → Hyperglycaemia"  ~ "Positive",
      `Index-Marker` == "ACE Inhibitors → Cough" ~ "Positive",                             
      `Index-Marker` == "Opioids → Constipation" ~ "Positive",   
      `Index-Marker` == "Aromatase inhibitors → Fracture" ~ "Positive",                    
      `Index-Marker` == "Benzodiazepine derivatives → Fall" ~ "Positive",  
      `Index-Marker` == "Glucocorticoids → Fracture" ~ "Positive",        
      `Index-Marker` == "Insulins and analogues → Hypoglycaemia"~ "Positive",  
      `Index-Marker` == "Bisphosphonates → Proton pump inhibitors" ~ "Positive",            
      `Index-Marker` == "NSAIDs → Proton pump inhibitors" ~ "Positive",  
      `Index-Marker` == "Opioids → Drugs for constipation" ~ "Positive",                   
      `Index-Marker` == "Amiodarone → Levothyroxine" ~ "Positive",  
      `Index-Marker` == "Dihydropyridine derivatives → High ceiling diuretics" ~ "Positive",
      `Index-Marker` == "ACE Inhibitors → Cough suppressants" ~ "Positive",
      `Index-Marker` == "Phenytoin → Levothyroxine" ~ "Positive",                           
      `Index-Marker` == "Valproate → Levothyroxine" ~ "Positive",      
      `Index-Marker` == "Amiodarone → Methimazole" ~ "Positive",                            
      `Index-Marker` == "Phenobarbital → Levothyroxine" ~ "Positive",  
      `Index-Marker` == "Amiodarone → Allopurinol" ~ "Negative",                            
      `Index-Marker` == "Rosuvastatin → Levothyroxine"  ~ "Negative",
      `Index-Marker` == "Glipizide → Atrial fibrillation"  ~ "Negative" ,                  
      `Index-Marker` == "Simvastatin → Epilepsy" ~ "Negative"  ,   
      `Index-Marker` == "Diazepam → Hypercholesterolaemia" ~ "Negative"   ,                
      `Index-Marker` == "Zopiclone → Hyperglycaemia" ~ "Negative",  
      `Index-Marker` == "Sulfasalazine → VTE"  ~ "Negative"  ,                             
      `Index-Marker` == "Rosuvastatin → Methimazole" ~ "Negative",
      TRUE ~ NA_character_
    )
  )

main_table_primary_results <- main_table_primary_results |>
  dplyr::arrange(
    factor(Signal, levels = c("Positive", "Negative")),
    `Index-Marker`
  ) |>
  dplyr::select(
    `Index-Marker`,
    dplyr::all_of(sort(setdiff(
      names(main_table_primary_results),
      c("Index-Marker", "Signal")
    ))),
    Signal
  )


# calculate specificity and specificity
# Convert table to long format
diagnostic_results <- main_table_primary_results |>
  pivot_longer(
    cols = c(
      `CPRD GOLD`,
      `THIN Belgium`,
      `THIN Italy`,
      `THIN UK`,
      `THIN Romania`,
      `THIN Spain`
    ),
    names_to = "Database",
    values_to = "ASR"
  ) |>
  mutate(
    # Extract lower 95% CI from "1.38 [1.37 - 1.40]"
    lower_CI = as.numeric(
      str_match(
        ASR,
        "\\[\\s*([0-9.]+)\\s*-"
      )[, 2]
    ),
    
    # Positive signal only if lower CI > 1
    detected = case_when(
      is.na(lower_CI) ~ NA,
      lower_CI > 1 ~ TRUE,
      TRUE ~ FALSE
    ),
    
    # Classify each evaluable pair
    classification = case_when(
      Signal == "Positive" & detected == TRUE ~ "TP",
      Signal == "Positive" & detected == FALSE ~ "FN",
      Signal == "Negative" & detected == FALSE ~ "TN",
      Signal == "Negative" & detected == TRUE ~ "FP",
      TRUE ~ NA_character_
    )
  )

# Calculate sensitivity and specificity
sensitivity_specificity <- diagnostic_results |>
  group_by(Database) |>
  summarise(
    TP = sum(classification == "TP", na.rm = TRUE),
    FN = sum(classification == "FN", na.rm = TRUE),
    TN = sum(classification == "TN", na.rm = TRUE),
    FP = sum(classification == "FP", na.rm = TRUE),
    
    # Total number of control pairs
    Total_positive = sum(Signal == "Positive", na.rm = TRUE),
    Total_negative = sum(Signal == "Negative", na.rm = TRUE),
    
    # Number included in each calculation
    N_sensitivity = TP + FN,
    N_specificity = TN + FP,
    
    # Number excluded (missing or suppressed)
    Excluded_sensitivity = Total_positive - N_sensitivity,
    Excluded_specificity = Total_negative - N_specificity,
    
    # Calculate percentages
    Sensitivity = if_else(
      N_sensitivity > 0,
      round(100 * TP / N_sensitivity, 1),
      NA_real_
    ),
    
    Specificity = if_else(
      N_specificity > 0,
      round(100 * TN / N_specificity, 1),
      NA_real_
    ),
    
    .groups = "drop"
  ) |>
  mutate(
    Sensitivity_report = if_else(
      N_sensitivity > 0,
      paste0(Sensitivity, "% (", TP, "/", N_sensitivity, ")"),
      NA_character_
    ),
    Specificity_report = if_else(
      N_specificity > 0,
      paste0(Specificity, "% (", TN, "/", N_specificity, ")"),
      NA_character_
    )
  )


sensitivity_specificity_table <- sensitivity_specificity |>
  dplyr::select(
    Database,
    TP,
    FN,
    TN,
    FP,
    N_sensitivity,
    N_specificity,
    `Positive pairs excluded` = Excluded_sensitivity,
    `Negative pairs excluded` = Excluded_specificity,
    Sensitivity = Sensitivity_report,
    Specificity = Specificity_report
    
  ) |>
  dplyr::arrange(Database)

# Export to Excel full primary results for supplement
openxlsx::write.xlsx(
  supp_table_primary_results,
  file = "results/primary_sequence_ratios_supplement.xlsx",
  overwrite = TRUE
)


# Export to Excel cleaned primary results for main paper
openxlsx::write.xlsx(
  main_table_primary_results,
  file = "results/primary_sequence_ratios_main.xlsx",
  overwrite = TRUE
)


# Export sensitivity and specificity analysis results
openxlsx::write.xlsx(
  sensitivity_specificity_table,
  file = "results/primary_sensitivity_specificity.xlsx",
  overwrite = TRUE
)











### SENSITIVITY ANALYSIS 720 day combination window results
# get files we need

# sensitivity
sensitivity_files <- list.files(
  "results",
  pattern = "\\.csv$",
  recursive = TRUE,
  full.names = TRUE
) |>
  grep(
    pattern = "sensitivity",
    x = _,
    value = TRUE,
    ignore.case = TRUE
  )


# read in summarised results for primary and sensitivity
# primary
sensitivity_results <- sensitivity_files |>
  lapply(omopgenerics::importSummarisedResult) |>
  (\(x) do.call(omopgenerics::bind, x))()


# tidy up results before tabulating
# primary
sensitivity_results <- sensitivity_results |>
  dplyr::mutate(
    group_level = group_level |>
      stringr::str_replace_all("_", " ") |>
      stringr::str_replace_all(
        "(^|&&&\\s*)[a-z]",
        \(x) stringr::str_to_upper(x)
      ) |>
      stringr::str_replace_all(
        "Antiinflammatory and antirheumatic products non steroids",
        "NSAIDs"
      ) |>
      stringr::str_replace_all(
        "\\bGord\\b",
        "GORD"
      ) |>
      stringr::str_replace_all(
        "\\bVte\\b",
        "VTE"
      ) |>
      stringr::str_replace_all(
        "Ace inhibitors plain",
        "ACE Inhibitors"
      ) |>
      stringr::str_replace_all(
        "Cough suppressants excl combinations with expectorants",
        "Cough suppressants"
      ) 
    
  )


# tabulate the results
table_sensitivity_results <- sensitivity_results |>
  CohortSymmetry::tableSequenceRatios(
    header = "cdm_name",
    groupColumn = NULL,
    type = "tibble"
  )

# more tidying up
supp_table_sensitivity_results <- table_sensitivity_results 

# tidy up cdm names
supp_table_sensitivity_results <- supp_table_sensitivity_results |>
  dplyr::rename_with(
    ~ .x |>
      stringr::str_replace_all("_", " ") |>
      stringr::str_replace_all("belgium", "Belgium") |>
      stringr::str_replace_all("italy", "Italy") |>
      stringr::str_replace_all("romania", "Romania") |>
      stringr::str_replace_all("spain", "Spain") |>
      stringr::str_replace_all("\\buk\\b", "UK"),
    .cols = dplyr::starts_with(c("THIN_", "CPRD_"))
  )

# # get results ready for sens/spec calculations and main paper ie only including ASRs and removing columns not needed etc
main_table_sensitivity_results <- table_sensitivity_results %>%
  filter(`Variable name` == "adjusted")


colnames(main_table_sensitivity_results) <- colnames(main_table_sensitivity_results) |>
  gsub(
    "\\[header_name\\]Data source\n\\[header_level\\]",
    "",
    x = _
  )


# tidy up cdm names
main_table_sensitivity_results <- main_table_sensitivity_results |>
  dplyr::rename_with(
    ~ .x |>
      stringr::str_replace_all("_", " ") |>
      stringr::str_replace_all("belgium", "Belgium") |>
      stringr::str_replace_all("italy", "Italy") |>
      stringr::str_replace_all("romania", "Romania") |>
      stringr::str_replace_all("spain", "Spain") |>
      stringr::str_replace_all("\\buk\\b", "UK"),
    .cols = dplyr::starts_with(c("THIN_", "CPRD_"))
  )


# create new column
main_table_sensitivity_results <- main_table_sensitivity_results |>
  mutate("Index-Marker" = paste(`Index cohort name`, "→", `Marker cohort name`)) |>
  dplyr::relocate(`Index-Marker`, .before = 1)

# remove redundant columns
main_table_sensitivity_results <- main_table_sensitivity_results |>
  dplyr::select(
    -c(`Variable name`, `Estimate name`, `Index cohort name`, `Marker cohort name` )
  )

## need to make sure sorted by postive and negative controls
main_table_sensitivity_results <- main_table_sensitivity_results |>
  dplyr::mutate(
    Signal = dplyr::case_when(
      `Index-Marker` == "Opioids → Drugs for constipation" ~ "Positive",
      `Index-Marker` == "Bisphosphonates → GORD" ~ "Positive",
      `Index-Marker` == "NSAIDs → Gastrointestinal hemorrhage"  ~ "Positive",
      `Index-Marker` == "NSAIDs → Acute myocardial infarction" ~ "Positive",
      `Index-Marker` == "NSAIDs → Stroke" ~ "Positive",                           
      `Index-Marker` == "Glucocorticoids → Hyperglycaemia"  ~ "Positive",
      `Index-Marker` == "ACE Inhibitors → Cough" ~ "Positive",                             
      `Index-Marker` == "Opioids → Constipation" ~ "Positive",   
      `Index-Marker` == "Aromatase inhibitors → Fracture" ~ "Positive",                    
      `Index-Marker` == "Benzodiazepine derivatives → Fall" ~ "Positive",  
      `Index-Marker` == "Glucocorticoids → Fracture" ~ "Positive",        
      `Index-Marker` == "Insulins and analogues → Hypoglycaemia"~ "Positive",  
      `Index-Marker` == "Bisphosphonates → Proton pump inhibitors" ~ "Positive",            
      `Index-Marker` == "NSAIDs → Proton pump inhibitors" ~ "Positive",  
      `Index-Marker` == "Opioids → Drugs for constipation" ~ "Positive",                   
      `Index-Marker` == "Amiodarone → Levothyroxine" ~ "Positive",  
      `Index-Marker` == "Dihydropyridine derivatives → High ceiling diuretics" ~ "Positive",
      `Index-Marker` == "ACE Inhibitors → Cough suppressants" ~ "Positive",
      `Index-Marker` == "Phenytoin → Levothyroxine" ~ "Positive",                           
      `Index-Marker` == "Valproate → Levothyroxine" ~ "Positive",      
      `Index-Marker` == "Amiodarone → Methimazole" ~ "Positive",                            
      `Index-Marker` == "Phenobarbital → Levothyroxine" ~ "Positive",  
      `Index-Marker` == "Amiodarone → Allopurinol" ~ "Negative",                            
      `Index-Marker` == "Rosuvastatin → Levothyroxine"  ~ "Negative",
      `Index-Marker` == "Glipizide → Atrial fibrillation"  ~ "Negative" ,                  
      `Index-Marker` == "Simvastatin → Epilepsy" ~ "Negative"  ,   
      `Index-Marker` == "Diazepam → Hypercholesterolaemia" ~ "Negative"   ,                
      `Index-Marker` == "Zopiclone → Hyperglycaemia" ~ "Negative",  
      `Index-Marker` == "Sulfasalazine → VTE"  ~ "Negative"  ,                             
      `Index-Marker` == "Rosuvastatin → Methimazole" ~ "Negative",
      TRUE ~ NA_character_
    )
  )

main_table_sensitivity_results <- main_table_sensitivity_results |>
  dplyr::arrange(
    factor(Signal, levels = c("Positive", "Negative")),
    `Index-Marker`
  ) |>
  dplyr::select(
    `Index-Marker`,
    dplyr::all_of(sort(setdiff(
      names(main_table_sensitivity_results),
      c("Index-Marker", "Signal")
    ))),
    Signal
  )


# calculate specificity and specificity
# Convert table to long format
diagnostic_results_sens <- main_table_sensitivity_results |>
  pivot_longer(
    cols = c(
      `CPRD GOLD`,
      `THIN Belgium`,
      `THIN Italy`,
      `THIN UK`,
      `THIN Romania`,
      `THIN Spain`
    ),
    names_to = "Database",
    values_to = "ASR"
  ) |>
  mutate(
    # Extract lower 95% CI from "1.38 [1.37 - 1.40]"
    lower_CI = as.numeric(
      str_match(
        ASR,
        "\\[\\s*([0-9.]+)\\s*-"
      )[, 2]
    ),
    
    # Positive signal only if lower CI > 1
    detected = case_when(
      is.na(lower_CI) ~ NA,
      lower_CI > 1 ~ TRUE,
      TRUE ~ FALSE
    ),
    
    # Classify each evaluable pair
    classification = case_when(
      Signal == "Positive" & detected == TRUE ~ "TP",
      Signal == "Positive" & detected == FALSE ~ "FN",
      Signal == "Negative" & detected == FALSE ~ "TN",
      Signal == "Negative" & detected == TRUE ~ "FP",
      TRUE ~ NA_character_
    )
  )

# Calculate sensitivity and specificity
sensitivity_specificity_sens <- diagnostic_results_sens |>
  group_by(Database) |>
  summarise(
    TP = sum(classification == "TP", na.rm = TRUE),
    FN = sum(classification == "FN", na.rm = TRUE),
    TN = sum(classification == "TN", na.rm = TRUE),
    FP = sum(classification == "FP", na.rm = TRUE),
    
    # Total number of control pairs
    Total_positive = sum(Signal == "Positive", na.rm = TRUE),
    Total_negative = sum(Signal == "Negative", na.rm = TRUE),
    
    # Number included in each calculation
    N_sensitivity = TP + FN,
    N_specificity = TN + FP,
    
    # Number excluded (missing or suppressed)
    Excluded_sensitivity = Total_positive - N_sensitivity,
    Excluded_specificity = Total_negative - N_specificity,
    
    # Calculate percentages
    Sensitivity = if_else(
      N_sensitivity > 0,
      round(100 * TP / N_sensitivity, 1),
      NA_real_
    ),
    
    Specificity = if_else(
      N_specificity > 0,
      round(100 * TN / N_specificity, 1),
      NA_real_
    ),
    
    .groups = "drop"
  ) |>
  mutate(
    Sensitivity_report = if_else(
      N_sensitivity > 0,
      paste0(Sensitivity, "% (", TP, "/", N_sensitivity, ")"),
      NA_character_
    ),
    Specificity_report = if_else(
      N_specificity > 0,
      paste0(Specificity, "% (", TN, "/", N_specificity, ")"),
      NA_character_
    )
  )


sensitivity_specificity_table_sens <- sensitivity_specificity_sens |>
  dplyr::select(
    Database,
    TP,
    FN,
    TN,
    FP,
    N_sensitivity,
    N_specificity,
    `Positive pairs excluded` = Excluded_sensitivity,
    `Negative pairs excluded` = Excluded_specificity,
    Sensitivity = Sensitivity_report,
    Specificity = Specificity_report
    
  ) |>
  dplyr::arrange(Database)


# Export to Excel cleaned sensitvity results for main paper
openxlsx::write.xlsx(
  main_table_sensitivity_results,
  file = "results/sensitivity_sequence_ratios_main.xlsx",
  overwrite = TRUE
)


# Export sensitivity and specificity analysis results
openxlsx::write.xlsx(
  sensitivity_specificity_table_sens,
  file = "results/sensitivity_analysis_sensitivity_specificity.xlsx",
  overwrite = TRUE
)


# Export to Excel full primary results for supplement
openxlsx::write.xlsx(
  supp_table_sensitivity_results,
  file = "results/sensitivity_sequence_ratios_supplement.xlsx",
  overwrite = TRUE
)
