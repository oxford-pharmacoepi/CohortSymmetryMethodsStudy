# Instantiating index and marker cohorts

# This code instantiates cohorts for all index and markers from either:
# 1) pre specified codelists for conditions OR
# 2) generates ingredient and ATC codelists using CodelistGenerator

log("- Getting cohort definitions conditions")

# read in condition codelists
bm_conditions_csv <- read_csv(
  here::here("1_InstantiateCohorts", "conditions_ade.csv"),
  show_col_types = F
)

# pull out condition codelists name
bm_conditions <- bm_conditions_csv |>
  dplyr::select("name") |>
  dplyr::distinct() |>
  dplyr::pull("name")

# create codelists for each condition and create cohort requiring conditions to be within the study period
condition_codelists <- list()

for (i in 1:length(bm_conditions)){
  
  codes_pre <- bm_conditions_csv |> 
    dplyr::filter(name == bm_conditions[[i]]) |> 
    dplyr::pull("concepts")
  
  
  condition_codelists[[i]] <- newCodelist(
    setNames(list(codes_pre), bm_conditions[[i]])
  )
  
  
  # create the cohorts
  cdm[[bm_conditions[[i]]]] <- conceptCohort(cdm, 
                                                 conceptSet = condition_codelists[[i]],
                                                 exit = "event_end_date",
                                                 name = bm_conditions[i]) |>
    requireInDateRange(dateRange = as.Date(c(starting_date, ending_date)))
  
  success_message <- paste("- Cohort generated for CohortSymmetry for",  bm_conditions[i])
  
  # Print the success message
  cli::cli_alert_success(success_message)
  
}

rm(bm_conditions_csv)

cli::cli_alert_success("- Got cohort definitions conditions")
log("- Got cohort definitions conditions")

# get drug list for benchmarkers
log("- Getting drug definitions")

# get positive and negative index/markers
oxfordRef <- read_excel(here::here("1_InstantiateCohorts", "oxford_reference.xlsx")) |>
  dplyr::mutate(
    index = tolower(index),
    marker = tolower(marker)
  )

oxfordRefIndex <- oxfordRef |>
  dplyr::select(starts_with("index")) |>
  dplyr::rename("event" = "index",
                "event_level" = "index_level",
                "event_level_atc" = "index_level_atc")

oxfordRefMarker <- oxfordRef |>
  dplyr::select(starts_with("marker")) |>
  dplyr::rename("event" = "marker",
                "event_level" = "marker_level",
                "event_level_atc" = "marker_level_atc")

oxfordEvents <- rbind(oxfordRefIndex, oxfordRefMarker)

condition_events <- oxfordEvents |>
  dplyr::filter(is.na(event_level) & is.na(event_level_atc)) |>
  dplyr::pull("event") |>
  unique()

ingredient_events <- oxfordEvents |>
  dplyr::filter(event_level == "ingredient") |>
  dplyr::pull("event") |>
  unique()

# get codelist
ingredient_codelist <- list()

for (i in 1:length(ingredient_events)) {
  
  ingredient_codelist[[i]] <- getDrugIngredientCodes(cdm = cdm,
                                                     name = ingredient_events[i],
                                                     ingredientRange = c(1, 1),
                                                     nameStyle = "{concept_name}")  
  
  success_message <- paste("- Ingredient Codelists generated for CohortSymmetry for", ingredient_events[i])
  
  # Print the success message
  cli::cli_alert_success(success_message)
  
}


# get cohort
for (i in 1:length(ingredient_events)) {
  
  Sys.sleep(10/100)
  
  # create the cohorts
  cdm[[ingredient_events[[i]]]] <- conceptCohort(cdm, 
                                                 conceptSet = ingredient_codelist[[i]],
                                                 exit = "event_end_date",
                                                 name = ingredient_events[i]) %>% 
    CohortConstructor::collapseCohorts(gap = 30)
  
  success_message <- paste("- Ingredient Cohorts generated for CohortSymmetry for", ingredient_events[i])
  
  # Print the success message
  cli::cli_alert_success(success_message)
}

# for (cohort in ingredient_events){
#   if (settings(cdm[[cohort]]) |> 
#       dplyr::summarise(n = n_distinct(cohort_definition_id)) |>
#       dplyr::pull("n") <= 1) next
#   cdm[[cohort]] <- cdm[[cohort]] |> CohortConstructor::unionCohorts()
# }

atc_events <- oxfordEvents |>
  dplyr::filter(
    event_level == "ATC" | event_level == "multiple ATC") |>
  dplyr::pull(event) |>
  unique()

atc_events_order <- c()

for (i in (1:length(atc_events))){
  atc_events_order[i] <- oxfordEvents |>
    dplyr::filter(
      event_level %in% c("ATC", "multiple ATC") &
        event == atc_events[i]
    ) |>
    dplyr::pull(event_level_atc) |>
    unique()
}

# changing names to snake case
atc_event_name <- atc_events
atc_event_name[atc_event_name == "antiinflammatory and antirheumatic products, non-steroids"] <- "nsaids"
atc_event_name[atc_event_name == "ace inhibitors, plain"] <- "ace_inhibitors"
atc_event_name[atc_event_name == "aromatase inhibitors"] <- "aromatase_inhibitors"
atc_event_name[atc_event_name == "benzodiazepine derivatives"] <- "benzodiazepine_derivatives"
atc_event_name[atc_event_name == "corticosteroids for systemic use"] <- "steroids"
atc_event_name[atc_event_name == "insulins and analogues"] <- "insulins"
atc_event_name[atc_event_name == "proton pump inhibitors"] <- "proton_pump_inhibitors"
atc_event_name[atc_event_name == "drugs for constipation"] <- "laxatives"
atc_event_name[atc_event_name == "cough suppressants, excl. combinations with expectorants"] <- "antitussive_agents"
atc_event_name[atc_event_name == "dihydropyridine derivatives"] <- "dihydropyridine_ccbs"
atc_event_name[atc_event_name == "high-ceiling diuretics"] <- "diuretics"
atc_event_name[atc_event_name == "hmg coa reductase inhibitors"] <- "statins"
atc_event_name[atc_event_name == "thyroid hormones"] <- "thyroid_hormones"


atc_codelist <- list()

for (i in 1:length(atc_events)) {
  
  # here we use CodelistGenerator to generate our codelists then use cohortConstructor to create the cohorts

  Sys.sleep(10/100)
  
  if (isFALSE(atc_events[[i]] == "benzodiazepine derivatives")) {
    
  atc_codelist[[i]] <- getATCCodes(cdm = cdm,
                                   level = atc_events_order[[i]],
                                   name = atc_events[[i]],
                                   nameStyle = "{concept_name}")  
  } else {
    
  atc_codelist_bd <- getATCCodes(cdm = cdm,
                                     level = atc_events_order[[i]],
                                     name = atc_events[[i]],
                                     nameStyle = "{concept_code}_{concept_name}")  
  
  # this is to only include these two ATC classes (exclusion of NO3AE in line with literature)
  atc_codelist[[i]]  <- unionCodelists(
    x = atc_codelist_bd,
    newCodelistName = "benzodiazepine_derivatives",
    keepOriginal = FALSE,
    codelistsToJoin = c("N05BA_benzodiazepine_derivatives", "N05CD_benzodiazepine_derivatives" )
  )
  
  } 
  
  success_message <- paste("- ATC Codelist generated for CohortSymmetry for", atc_events[i])
  # Print the success message
  cli::cli_alert_success(success_message)
  
  # create the cohorts
  cdm[[atc_event_name[[i]]]] <- conceptCohort(cdm, 
                                              conceptSet = atc_codelist[[i]],
                                              exit = "event_end_date",
                                              name = atc_event_name[[i]]) %>% 
    CohortConstructor::collapseCohorts(gap = 30)
  
  success_message <- paste("- ATC Cohort generated for CohortSymmetry for", atc_event_name[i])
  
  # Print the success message
  cli::cli_alert_success(success_message)

  }

  # for (cohort in atc_event_name){
  #   if (settings(cdm[[cohort]]) |>
  #       dplyr::summarise(n = n_distinct(cohort_definition_id)) |>
  #       dplyr::pull("n") <= 1) next
  #   cdm[[cohort]] <- cdm[[cohort]] |>
  #     CohortConstructor::unionCohorts(cohortName = cohort)
  # }

cli::cli_alert_success("- Got drug definitions")
log("- Got drug definitions")

rm(oxfordRefIndex, oxfordRefMarker)
