# Perform CohortSymmetry for positive and negative controls (default settings)

# sequenceCohort(
#   cdm,
#   indexCohortTable,
#   markerCohortTable,
#   name,
#   indexCohortId = NULL,
#   markerCohortId = NULL,
#   sequencePriorObservation = 365,
#   indexMarkerWashout = 365,
#   indexMarkerGap = Inf,
#   combinationWindow = c(0, 365)
# )


# preprocess positive and negative summary sheet in prepartion for analysis
atc_conversion <- tibble(
  name = atc_events,
  cohort_name = atc_event_name
)

oxfordRef <- oxfordRef |>
  dplyr::left_join(atc_conversion, by = c("index" = "name")) |>
  dplyr::mutate(
    index = case_when(is.na(cohort_name) ~ index,
                      T ~ cohort_name)
  ) |>
  dplyr::select(-"cohort_name") |>
  dplyr::left_join(atc_conversion, by = c("marker" = "name")) |>
  dplyr::mutate(
    marker = case_when(is.na(cohort_name) ~ marker,
                      T ~ cohort_name)
  ) |>
  dplyr::select(-"cohort_name")

# positive controls ----------------------------------------------
log("- Starting positive controls")

# get positive controls (ground truth = 1)
oxfordRefPositive <- oxfordRef |>
  dplyr::filter(ground_truth == 1)

# create list to store results
positive_controls_results <- list()

# pull out index events
index_events <- oxfordRefPositive |>
  dplyr::pull("index")

# pull out marker events
marker_events <- oxfordRefPositive |>
  dplyr::pull("marker")

# make sure events in cohorts are in study period
tryCatch({
  
for (i in (1:length(index_events))){
  
  tictoc::tic()
  if (
    cohortDateRangeCheck(cdm = cdm,
                         cdm[[index_events[[i]]]],
                         cohortDateRange = c(starting_date, ending_date))
  )
    next

  if (
    cohortDateRangeCheck(cdm = cdm,
                         cdm[[marker_events[[i]]]],
                         cohortDateRange = c(starting_date, ending_date))
  )
   next
  cdm[[paste0(substring(index_events[[i]],1,5), "_", substring(marker_events[[i]],1,5))]] <- CohortSymmetry::sequenceCohort(cdm = cdm,
                                                   name = paste0(substring(index_events[[i]],1,5), "_", substring(marker_events[[i]],1,5)),
                                                   cohortDateRange = c(starting_date, ending_date),
                                                   sequencePriorObservation = 365,
                                                   indexMarkerWashout = 365,
                                                   indexCohortTable = index_events[[i]],
                                                   markerCohortTable = marker_events[[i]])
  
 
  if (
    cdm[[paste0(substring(index_events[[i]],1,5), "_", substring(marker_events[[i]],1,5))]] |>
    omopgenerics::settings() |>
    nrow() == 0
  ) next
  
  if (
    cdm[[paste0(substring(index_events[[i]],1,5), "_", substring(marker_events[[i]],1,5))]] |>
    omopgenerics::cohortCount() |>
    dplyr::pull("number_records") < 50 
  ) next
  
  # put results into list
  positive_controls_results[[paste0(index_events[[i]], "_", marker_events[[i]])]] <- 
  CohortSymmetry::summariseSequenceRatios(cdm[[paste0(substring(index_events[[i]],1,5), "_", substring(marker_events[[i]],1,5))]])
 
  getCohortSeqtime <- tictoc::toc()$callback_msg 
   
 }
}, error = function(e) {
  writeLines(as.character(e),
             here(output_folder, paste0("/", db_name, "_positive_control_error.txt"
             )))
})

# combine results for all positive controls
positive_control_res <- bind_rows(positive_controls_results) |>
  omopgenerics::newSummarisedResult()

# get settings for positive control results
settings <- omopgenerics::settings(positive_control_res) |>
  dplyr::mutate(ground_truth = 1)

# get summarised result for positive controls
positive_control_res <- positive_control_res |>
  omopgenerics::newSummarisedResult(
    settings = settings
  )

# positive_control_res <- positive_control_res |>
#   omopgenerics::suppress(minCellCount = minCellCount)


# negative controls --------------------------
log("- Getting cohort sequence negative controls")

# filter to extract negative controls
oxfordRefNegative <- oxfordRef |>
  dplyr::filter(ground_truth == 0)

#list for results
negative_controls_results <- list()

# pull out index and markers
index_events <- oxfordRefNegative |>
  dplyr::pull("index")
marker_events <- oxfordRefNegative |>
  dplyr::pull("marker")

# rename index/markers
index_events <- dplyr::recode(
  index_events,
  "hmg coa reductase inhibitors" = "statins",
  "thyroid hormones" = "thyroid_hormones",
  "antiinflammatory and antirheumatic products, non-steroids" = "nsaids",
  "ace inhibitors, plain" = "ace_inhibitors",
  "aromatase inhibitors" = "aromatase_inhibitors",
  "benzodiazepine derivatives" = "benzodiazepine_derivatives",
  "insulins and analogues" = "insulins",
  "proton pump inhibitors" = "proton_pump_inhibitors",
  "drugs for constipation" = "laxatives",
  "cough suppressants, excl. combinations with expectorants" = "antitussive_agents",
  "dihydropyridine derivatives" = "dihydropyridine_ccbs",
  "high-ceiling diuretics" = "diuretics")


marker_events <- dplyr::recode(
  marker_events,
  "hmg coa reductase inhibitors" = "statins",
  "thyroid hormones" = "thyroid_hormones",
  "antiinflammatory and antirheumatic products, non-steroids" = "nsaids",
  "ace inhibitors, plain" = "ace_inhibitors",
  "aromatase inhibitors" = "aromatase_inhibitors",
  "benzodiazepine derivatives" = "benzodiazepine_derivatives",
  "insulins and analogues" = "insulins",
  "proton pump inhibitors" = "proton_pump_inhibitors",
  "drugs for constipation" = "laxatives",
  "cough suppressants, excl. combinations with expectorants" = "antitussive_agents",
  "dihydropyridine derivatives" = "dihydropyridine_ccbs",
  "high-ceiling diuretics" = "diuretics"
)


tryCatch({
  for (i in (1:length(index_events))){
    tictoc::tic()
    if (
      cohortDateRangeCheck(cdm = cdm,
                           cdm[[index_events[[i]]]],
                           cohortDateRange = c(starting_date, ending_date))
    )
      next
    
    if (
      cohortDateRangeCheck(cdm = cdm,
                           cdm[[marker_events[[i]]]],
                           cohortDateRange = c(starting_date, ending_date))
    )
      next
    cdm[[paste0(substring(index_events[[i]],1,5), "_", substring(marker_events[[i]],1,5))]] <- CohortSymmetry::sequenceCohort(cdm = cdm,
                                                     name = paste0(substring(index_events[[i]],1,5), "_", substring(marker_events[[i]],1,5)),
                                                     cohortDateRange = c(starting_date, ending_date),
                                                     sequencePriorObservation = 365,
                                                     indexMarkerWashout = 365,
                                                     indexCohortTable = index_events[[i]],
                                                     markerCohortTable = marker_events[[i]])
    
    
    if (
      cdm[[paste0(substring(index_events[[i]],1,5), "_", substring(marker_events[[i]],1,5))]] |>
      omopgenerics::settings() |>
      nrow() == 0
    ) next
    
    if (
      cdm[[paste0(substring(index_events[[i]],1,5), "_", substring(marker_events[[i]],1,5))]] |>
      omopgenerics::cohortCount() |>
      dplyr::pull("number_records") < 50
    ) next
    
    negative_controls_results[[paste0(index_events[[i]], "_", marker_events[[i]])]] <- 
      CohortSymmetry::summariseSequenceRatios(cdm[[paste0(substring(index_events[[i]],1,5), "_", substring(marker_events[[i]],1,5))]])
    
    getCohortSeqtime <- tictoc::toc()$callback_msg 
    
  }
}, error = function(e) {
  writeLines(as.character(e),
             here(output_folder, paste0("/", db_name, "_negative_control_error.txt"
             )))
})

negative_control_res <- bind_rows(negative_controls_results) |>
  omopgenerics::newSummarisedResult()

settings <- omopgenerics::settings(negative_control_res) |>
  dplyr::mutate(ground_truth = 0)

negative_control_res <- negative_control_res |>
  omopgenerics::newSummarisedResult(
    settings = settings
  )

# negative_control_res <- negative_control_res |>
#   omopgenerics::suppress(minCellCount = minCellCount)

result <- omopgenerics::bind(positive_control_res, negative_control_res)

omopgenerics::exportSummarisedResult(result, 
                                     minCellCount = minCellCount,
                                     fileName = here::here(output_folder, "primary_analysis_{cdm_name}_{date}.csv"))

results[["result"]] <- result
