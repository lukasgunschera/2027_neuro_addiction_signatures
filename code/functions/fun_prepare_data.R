## ======================================================================================================================= ##
## Script:       DATA SHARING: REBUILD THE PROCESSED DATA FROM THE SHARED DATA
## ======================================================================================================================= ##
## Authors:      Lukas J. Gunschera
## Contact:      l.gunschera@outlook.com
## Date created: 2026-12-12
## ======================================================================================================================= ##
## The raw data are not shared. experiment1/00_parsing.R and experiment2/01_parsing.R parse them and apply the
## preregistered exclusions; the shared data (data/shared/) are the parsed data before exclusions. The functions below
## apply the same exclusions to the shared data and return the objects the analysis scripts read (data.RDS for
## Experiment 1; data_clean, data_sensitivity_full, data_sensitivity_strict, excluded_ids and exclusion_summary for
## Experiment 2).
##
## Needs: dplyr. Uses read_shared() from fun_shared_data.R to read the shared data. The shared model estimates
## (m3_parabolic_estimates, m3_parabolic_estimates_full) are joined to the data by the modelling scripts.
## ======================================================================================================================= ##

## EXPERIMENT 1 =============================================================================================================

# Exclusion of participants who failed the catch questions, as in experiment1/00_parsing.R ("Exclude Participants").
# data: list(demographics, task_meta_data, task_data, questionnaires) as returned by read_shared()
prepare_exp1 <- function(data, dataset = "main") {
  if (!dataset %in% c("main", "full")) stop("dataset must be \"main\" or \"full\"")
  data <- data[setdiff(names(data), c("m3_parabolic_estimates", "m3_parabolic_estimates_full"))]

  f_hard <- data$questionnaires |>
    dplyr::filter(catch_questions_hard == "fail") |>
    dplyr::select(subj_id) |>
    dplyr::pull()
  f_easy <- data$questionnaires |>
    dplyr::filter(catch_questions_easy == "fail") |>
    dplyr::select(subj_id) |>
    dplyr::pull()
  subj_ids_to_exclude <- unique(c(f_hard, f_easy))
  message("Experiment 1: participants excluded for failed catch questions: ", length(subj_ids_to_exclude))

  data$demographics <- subset(data$demographics, !(subj_id %in% subj_ids_to_exclude))
  data$task_meta_data <- subset(data$task_meta_data, !(subj_id %in% subj_ids_to_exclude))
  data$task_data <- subset(data$task_data, !(subj_id %in% subj_ids_to_exclude))
  data$questionnaires <- subset(data$questionnaires, !(subj_id %in% subj_ids_to_exclude))
  if (dataset == "full") return(data)

  compliance <- dplyr::left_join(data$demographics, data$questionnaires, by = "subj_id")
  compliance_exclusions <- unique(c(
    compliance$subj_id[!(compliance$watch_tiktok_compliance %in% TRUE)],
    79
  ))
  stopifnot(all(compliance_exclusions %in% data$demographics$subj_id))
  message("Experiment 1: participants excluded for non-compliance: ", length(compliance_exclusions))

  data$demographics <- subset(data$demographics, !(subj_id %in% compliance_exclusions))
  data$task_meta_data <- subset(data$task_meta_data, !(subj_id %in% compliance_exclusions))
  data$task_data <- subset(data$task_data, !(subj_id %in% compliance_exclusions))
  data$questionnaires <- subset(data$questionnaires, !(subj_id %in% compliance_exclusions))
  data
}

## EXPERIMENT 2 =============================================================================================================

# Preregistered exclusions, as in experiment2/01_parsing.R ("CLEANING AND EXCLUSION").
# data: list(demographics, game, game_meta, modelling_data, tiktok_use, questionnaires) as returned by read_shared().
# The shared demographics table was saved after 01_parsing.R merged the questionnaire and TikTok-use columns into it
# and added the exclusion flags, so the merge is not repeated here; the flags are recomputed and must equal the stored
# ones (this checks that the exclusion lists below match those used for the shared data).
prepare_exp2 <- function(data) {
  # the shared model estimates are not part of the processed data
  data <- data[setdiff(names(data), c("m3_parabolic_estimates", "m3_parabolic_estimates_full"))]

  stored_demographics <- data$demographics

  ### (1 & 2) Failed catch question exclusions ------------------------------------------------------------------------------

  data$demographics <- data$demographics |>
    dplyr::mutate(
      exclude_catch = ifelse(
        catch_pass_easy == FALSE | catch_pass_hard == FALSE,
        TRUE,
        FALSE
      )
    )

  # IDs of excluded people
  catch_exclusions <- data$demographics |>
    dplyr::filter(exclude_catch == TRUE) |>
    dplyr::pull(subj_id)

  ### (4) Non-compliance manual inspection and inclusion --------------------------------------------------------------------

  # Task compliance - baseline
  task_noncompliant_b <- data$demographics |>
    dplyr::filter(task_compliance_b == "yes") |>
    dplyr::select(subj_id, group, task_compliance_b, task_compliance_text_b)

  # Task compliance - devalued
  task_noncompliant_d <- data$demographics |>
    dplyr::filter(task_compliance_d == "yes") |>
    dplyr::select(subj_id, group, task_compliance_d, task_compliance_text_d)

  # TikTok compliance - usage during waiting period
  tiktok_noncompliant <- data$demographics |>
    dplyr::filter(
      tiktok_compliance_confirmation == 0 |
        tiktok_compliance_confirmation == "other"
    ) |>
    dplyr::select(
      subj_id,
      group,
      tiktok_compliance_confirmation,
      tiktok_non_compliance_session,
      tiktok_non_compliance_explanation
    )

  # Devaluation compliance - settings (greyscale, no sound)
  dev_noncompliant <- data$demographics |>
    dplyr::filter(
      dev_compliance_confirmation == 0 | dev_compliance_confirmation == "other"
    ) |>
    dplyr::select(
      subj_id,
      group,
      dev_compliance_confirmation,
      dev_non_compliance_session,
      dev_non_compliance_explanation
    )

  # Manual review of non-compliance reasons to gauge severity and impact on data quality
  manual_compliance_exclusions <- c(
    "P005",
    "P017",
    "P060"
  )

  ### (4) Extra manual exclusions -------------------------------------------------------------------------------------------

  # Manual exclusion of participants with missing task data
  manual_extra_exclusions <- c("P133")

  ### (5) Combine all exclusions and create clean data set ------------------------------------------------------------------

  # Strict exclusions for sensitivity analyses
  strict_exclusion_sensitivity <- unique(c(
    task_noncompliant_b$subj_id,
    task_noncompliant_d$subj_id,
    tiktok_noncompliant$subj_id,
    dev_noncompliant$subj_id,
    manual_extra_exclusions,
    catch_exclusions
  ))

  # Combine all exclusion vectors
  all_exclusions <- unique(c(
    catch_exclusions,
    manual_compliance_exclusions,
    manual_extra_exclusions
  ))

  # Add exclusion flags to demographics
  data$demographics <- data$demographics |>
    dplyr::mutate(
      exclude_manual_compliance = subj_id %in% manual_compliance_exclusions,
      exclude_manual_extra = subj_id %in% manual_extra_exclusions,
      exclude_final = subj_id %in% all_exclusions
    )

  # the recomputed flags must equal the stored ones
  if (!identical(data$demographics, stored_demographics)) {
    flags <- c("exclude_catch", "exclude_manual_compliance", "exclude_manual_extra", "exclude_final")
    differing <- flags[!vapply(flags, function(f) identical(data$demographics[[f]], stored_demographics[[f]]), logical(1))]
    stop("Experiment 2: recomputed exclusion flags differ from the shared data: ", paste(differing, collapse = ", "))
  }

  # Vector of included identifiers
  included_ids <- data$demographics$subj_id[!data$demographics$exclude_final]

  # Create cleaned data object (excluding all flagged participants)
  data_clean <- list(
    demographics = data$demographics |>
      dplyr::filter(subj_id %in% included_ids),
    questionnaires = data$questionnaires |>
      dplyr::filter(subj_id %in% included_ids),
    tiktok_use = data$tiktok_use |> dplyr::filter(subj_id %in% included_ids),
    game = data$game |> dplyr::filter(subj_id %in% included_ids),
    game_meta = data$game_meta |> dplyr::filter(subj_id %in% included_ids),
    modelling_data = data$modelling_data |>
      dplyr::filter(subjID %in% included_ids)
  )

  # Vector of included identifiers for strict sensitivity analyses
  included_ids_strict_sensitivity <- data$demographics$subj_id[
    !data$demographics$subj_id %in% strict_exclusion_sensitivity
  ]

  # Create strict dataset for sensitivity analyses
  data_strict_sensitivity <- list(
    demographics = data$demographics |>
      dplyr::filter(subj_id %in% included_ids_strict_sensitivity),
    questionnaires = data$questionnaires |>
      dplyr::filter(subj_id %in% included_ids_strict_sensitivity),
    tiktok_use = data$tiktok_use |>
      dplyr::filter(subj_id %in% included_ids_strict_sensitivity),
    game = data$game |>
      dplyr::filter(subj_id %in% included_ids_strict_sensitivity),
    game_meta = data$game_meta |>
      dplyr::filter(subj_id %in% included_ids_strict_sensitivity),
    modelling_data = data$modelling_data |>
      dplyr::filter(subjID %in% included_ids_strict_sensitivity)
  )

  # Final exclusion summary
  final_exclusion_summary <- data.frame(
    criterion = c(
      "Original sample",
      "Catch questions",
      "Manual compliance",
      "Manual extra",
      "Total excluded",
      "Final sample"
    ),
    n = c(
      nrow(data$demographics),
      length(catch_exclusions),
      length(manual_compliance_exclusions),
      length(manual_extra_exclusions),
      length(all_exclusions),
      sum(!data$demographics$exclude_final)
    )
  )

  message(
    "Experiment 2: ", nrow(data$demographics), " participants; main dataset ", length(included_ids),
    ", strict dataset ", length(included_ids_strict_sensitivity)
  )

  list(
    data_clean = data_clean,
    data_sensitivity_full = data,
    data_sensitivity_strict = data_strict_sensitivity,
    excluded_ids = all_exclusions,
    exclusion_summary = final_exclusion_summary
  )
}