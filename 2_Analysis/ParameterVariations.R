###
log("- Setting up parameters")
cohortDateRange <- list(as.Date(c(starting_date, ending_date)))

# different settings for combination windows
combinationWindow <- list(
  c(0, 730)
)

log("- Starting positive control on varying parameters")

# only taking pairs which results were obtained in primary analysis
positive_results_varying_parameter <- omopgenerics::emptySummarisedResult()

positive_controls <- results$result |>
  omopgenerics::filterSettings(ground_truth == "1") |>
  visOmopResults::tidy() |>
  dplyr::select("index_cohort_name", "marker_cohort_name") |>
  dplyr::distinct() |>
  dplyr::mutate(
    index_cohort_name = stringr::str_replace(index_cohort_name, "^(?:[A-Za-z][0-9]|[0-9])[^_]*_", ""),
    marker_cohort_name = stringr::str_replace(marker_cohort_name, "^(?:[A-Za-z][0-9]|[0-9])[^_]*_", "")
  ) |>
  dplyr::mutate(
    index_cohort_name = 
      case_when(index_cohort_name == "antiinflammatory_and_antirheumatic_products_non_steroids" ~ "nsaids",
                T ~ index_cohort_name),
    marker_cohort_name = 
      case_when(marker_cohort_name == "antiinflammatory_and_antirheumatic_products_non_steroids" ~ "nsaids",
                T ~ marker_cohort_name)
  ) |>
  dplyr::mutate(
    index_cohort_name = 
      case_when(index_cohort_name == "ace_inhibitors_plain" ~ "ace_inhibitors",
                T ~ index_cohort_name),
    marker_cohort_name = 
      case_when(marker_cohort_name == "ace_inhibitors_plain" ~ "ace_inhibitors",
                T ~ marker_cohort_name)
  ) |>
  dplyr::mutate(
    index_cohort_name = 
      case_when(index_cohort_name == "insulins_and_analogues" ~ "insulins",
                T ~ index_cohort_name),
    marker_cohort_name = 
      case_when(marker_cohort_name == "insulins_and_analogues" ~ "insulins",
                T ~ marker_cohort_name)
  ) |>
  dplyr::mutate(
    index_cohort_name = 
      case_when(index_cohort_name == "cough_suppressants_excl_combinations_with_expectorants" ~ "antitussive_agents",
                T ~ index_cohort_name),
    marker_cohort_name = 
      case_when(marker_cohort_name == "cough_suppressants_excl_combinations_with_expectorants" ~ "antitussive_agents",
                T ~ marker_cohort_name)
  ) |>
  dplyr::mutate(
    index_cohort_name = 
      case_when(index_cohort_name == "dihydropyridine_derivatives" ~ "dihydropyridine_ccbs",
                T ~ index_cohort_name),
    marker_cohort_name = 
      case_when(marker_cohort_name == "dihydropyridine_derivatives" ~ "dihydropyridine_ccbs",
                T ~ marker_cohort_name)
  ) |>
  
  dplyr::mutate(
    index_cohort_name = 
      case_when(index_cohort_name == "high_ceiling_diuretics" ~ "diuretics",
                T ~ index_cohort_name),
    marker_cohort_name = 
      case_when(marker_cohort_name == "high_ceiling_diuretics" ~ "diuretics",
                T ~ marker_cohort_name)
  ) |>
  dplyr::mutate(
    index_cohort_name = 
      case_when(index_cohort_name == "drugs_for_constipation" ~ "laxatives",
                T ~ index_cohort_name),
    marker_cohort_name = 
      case_when(marker_cohort_name == "drugs_for_constipation" ~ "laxatives",
                T ~ marker_cohort_name)
  ) 

index_names_positive <- positive_controls |>
  dplyr::pull("index_cohort_name")

marker_names_positive <- positive_controls |>
  dplyr::pull("marker_cohort_name")

for (i in (1:length(index_names_positive))){
  tictoc::tic()
  for (a in cohortDateRange){
    if (
      cohortDateRangeCheck(cdm = cdm,
                           cdm[[index_names_positive[[i]]]],
                           cohortDateRange = a)
    )
      next
    
    if (
      cohortDateRangeCheck(cdm = cdm,
                           cdm[[marker_names_positive[[i]]]],
                           cohortDateRange = a)
    )
      next
          for (e in combinationWindow){
              tictoc::tic()
              cdm[[paste0(substring(index_names_positive[[i]],1,5), "_", substring(marker_names_positive[[i]],1,5))]] <- CohortSymmetry::sequenceCohort(cdm = cdm,
                                                               name = paste0(substring(index_names_positive[[i]],1,5), "_", substring(marker_names_positive[[i]],1,5)),
                                                               cohortDateRange = a,
                                                               indexCohortTable = index_names_positive[[i]],
                                                               markerCohortTable = marker_names_positive[[i]],
                                                               sequencePriorObservation = 365,
                                                               indexMarkerWashout = 365,
                                                               indexMarkerGap = Inf, 
                                                               combinationWindow = e)
              
              if (
                cdm[[paste0(substring(index_names_positive[[i]],1,5), "_", substring(marker_names_positive[[i]],1,5))]] |>
                dplyr::summarise(n = n_distinct(cohort_definition_id)) |>
                dplyr::pull("n") == 0 
              ) next
              
              # Exclude index-marker combinations with fewer than 50 records
              if (
                cdm[[paste0(substring(index_names_positive[[i]],1,5), "_",
                            substring(marker_names_positive[[i]],1,5))]] |>
                omopgenerics::cohortCount() |>
                dplyr::pull("number_records") < 50
              ) next
              
              res <- CohortSymmetry::summariseSequenceRatios(cdm[[paste0(substring(index_names_positive[[i]],1,5), "_", substring(marker_names_positive[[i]],1,5))]])
              
              positive_results_varying_parameter <- positive_results_varying_parameter |>
                omopgenerics::bind(res)
              getCohortSeqtime <- tictoc::toc()$callback_msg 
          }
      }
    }


setting <- omopgenerics::settings(positive_results_varying_parameter) |>
  dplyr::mutate(ground_truth = 1)

positive_results_varying_parameter <- positive_results_varying_parameter |>
  omopgenerics::newSummarisedResult(
    settings = setting
  )

# positive_results_varying_parameter <- positive_results_varying_parameter |>
#   omopgenerics::suppress(minCellCount = minCellCount)

### 
log("- Starting negative control on varying parameters")
negative_results_varying_parameter <- omopgenerics::emptySummarisedResult()

negative_controls <- results$result |>
  omopgenerics::filterSettings(ground_truth == "0") |>
  visOmopResults::tidy() |>
  dplyr::select("index_cohort_name", "marker_cohort_name") |>
  dplyr::distinct() |>
  dplyr::mutate(
    index_cohort_name = stringr::str_replace(index_cohort_name, "^(?:[A-Za-z][0-9]|[0-9])[^_]*_", ""),
    marker_cohort_name = stringr::str_replace(marker_cohort_name, "^(?:[A-Za-z][0-9]|[0-9])[^_]*_", "")
  ) |>
  dplyr::mutate(
    index_cohort_name = 
      case_when(index_cohort_name == "antiinflammatory_and_antirheumatic_products_non_steroids" ~ "nsaids",
                T ~ index_cohort_name),
    marker_cohort_name = 
      case_when(marker_cohort_name == "antiinflammatory_and_antirheumatic_products_non_steroids" ~ "nsaids",
                T ~ marker_cohort_name)
  ) |>
  
  dplyr::mutate(
    index_cohort_name = 
      case_when(index_cohort_name == "dihydropyridine_derivatives" ~ "dihydropyridine_ccbs",
                T ~ index_cohort_name),
    marker_cohort_name = 
      case_when(marker_cohort_name == "dihydropyridine_derivatives" ~ "dihydropyridine_ccbs",
                T ~ marker_cohort_name)
  ) |>
  
  dplyr::mutate(
    index_cohort_name = 
      case_when(index_cohort_name == "ace_inhibitors_plain" ~ "ace_inhibitors",
                T ~ index_cohort_name),
    marker_cohort_name = 
      case_when(marker_cohort_name == "ace_inhibitors_plain" ~ "ace_inhibitors",
                T ~ marker_cohort_name)
  ) |>
  dplyr::mutate(
    index_cohort_name = 
      case_when(index_cohort_name == "insulins_and_analogues" ~ "insulins",
                T ~ index_cohort_name),
    marker_cohort_name = 
      case_when(marker_cohort_name == "insulins_and_analogues" ~ "insulins",
                T ~ marker_cohort_name)
  ) |>
  dplyr::mutate(
    index_cohort_name = 
      case_when(index_cohort_name == "cough_suppressants_excl_combinations_with_expectorants" ~ "antitussive_agents",
                T ~ index_cohort_name),
    marker_cohort_name = 
      case_when(marker_cohort_name == "cough_suppressants_excl_combinations_with_expectorants" ~ "antitussive_agents",
                T ~ marker_cohort_name)
  ) |>
  dplyr::mutate(
    index_cohort_name = 
      case_when(index_cohort_name == "drugs_for_constipation" ~ "laxatives",
                T ~ index_cohort_name),
    marker_cohort_name = 
      case_when(marker_cohort_name == "drugs_for_constipation" ~ "laxatives",
                T ~ marker_cohort_name)
  ) 

index_names_negative <- negative_controls |>
  dplyr::pull("index_cohort_name")

marker_names_negative <- negative_controls |>
  dplyr::pull("marker_cohort_name")

for (i in (1:length(index_names_negative))){
  tictoc::tic()
  for (a in cohortDateRange){
    if (
      cohortDateRangeCheck(cdm = cdm,
                           cdm[[index_names_negative[[i]]]],
                           cohortDateRange = a)
    )
      next
    
    if (
      cohortDateRangeCheck(cdm = cdm,
                           cdm[[marker_names_negative[[i]]]],
                           cohortDateRange = a)
    )
      next
          for (e in combinationWindow){
              tictoc::tic()
              cdm[[paste0(substring(index_names_negative[[i]],1,5), "_", substring(marker_names_negative[[i]],1,5))]] <- CohortSymmetry::sequenceCohort(cdm = cdm,
                                                               name = paste0(substring(index_names_negative[[i]],1,5), "_", substring(marker_names_negative[[i]],1,5)),
                                                               cohortDateRange = a,
                                                               indexCohortTable = index_names_negative[[i]],
                                                               markerCohortTable = marker_names_negative[[i]],
                                                               sequencePriorObservation = 365,
                                                               indexMarkerWashout = 365,
                                                               indexMarkerGap = Inf, 
                                                               combinationWindow = e)
              
              if (
                cdm[[paste0(substring(index_names_negative[[i]],1,5), "_", substring(marker_names_negative[[i]],1,5))]] |>
                dplyr::summarise(n = n_distinct(cohort_definition_id)) |>
                dplyr::pull("n") == 0 
              ) next
              
              # Exclude index-marker combinations with fewer than 50 records
              if (
                cdm[[paste0(substring(index_names_negative[[i]],1,5), "_",
                            substring(marker_names_negative[[i]],1,5))]] |>
                omopgenerics::cohortCount() |>
                dplyr::pull("number_records") < 50
              ) next
              
              res <- CohortSymmetry::summariseSequenceRatios(cdm[[paste0(substring(index_names_negative[[i]],1,5), "_", substring(marker_names_negative[[i]],1,5))]])
              
              negative_results_varying_parameter <- negative_results_varying_parameter |>
                omopgenerics::bind(res)
              getCohortSeqtime <- tictoc::toc()$callback_msg 
            }
          }
        }


setting <- omopgenerics::settings(negative_results_varying_parameter) |>
  dplyr::mutate(ground_truth = 0)

negative_results_varying_parameter <- negative_results_varying_parameter |>
  omopgenerics::newSummarisedResult(
    settings = setting
  )

# negative_results_varying_parameter <- negative_results_varying_parameter |>
#   omopgenerics::suppress(minCellCount = minCellCount)

omopgenerics::bind(positive_results_varying_parameter,
                   negative_results_varying_parameter) |>
  exportSummarisedResult(
    minCellCount = minCellCount,
    fileName = here::here(output_folder, "sensitivity_analysis_{cdm_name}_{date}.csv")
    )

results[["results_by_parameter"]] <- omopgenerics::bind(positive_results_varying_parameter,
                                                        negative_results_varying_parameter)
