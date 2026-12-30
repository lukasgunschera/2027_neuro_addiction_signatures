## ======================================================================================================================= ##
## Script:       LOAD THE SHARED DATA
## ======================================================================================================================= ##
## Authors:      Lukas J. Gunschera
## Contact:      l.gunschera@outlook.com
## Date created: 2026-12-12
## ======================================================================================================================= ##
## Every analysis script reads its data with the functions below. They read the anonymised participant-level data in
## data/shared/ and apply the preregistered exclusions, so all analyses run from the shared data alone.
##
##   load_data("experiment1")                  participants who passed the catch questions
##   load_data("experiment2")                  main dataset: preregistered exclusions
##   load_data("experiment2", "full")          all participants (sensitivity analyses)
##   load_data("experiment2", "strict")        strict exclusions (sensitivity analyses)
##   load_data("pilot")                        pilot: rating and compliance rows, age and sex
##   load_parameters("experiment1")            participants' data joined with their model estimates
##   load_parameters("experiment2")            main dataset joined with the model estimates
##   load_estimates("experiment1", "full")     model estimates of the full-sample fit (04_sensitivity_analyses.qmd)
##   load_estimates("experiment2", "full")     model estimates of the full-sample fit (05_sensitivity_analyses.qmd)
##
## The model estimates are those reported in the paper (data/shared/*/m3_parabolic_estimates*.csv). Experiment 1 was
## fitted with a fixed seed (777) and Experiment 2 without a fixed sampler seed, so refitting the Experiment 2 models
## (fit_models <- TRUE in the modelling scripts) reproduces their estimates only within Monte Carlo error.
## ======================================================================================================================= ##

.shared_data_tools <- new.env()
sys.source(here::here("code", "functions", "fun_shared_data.R"), envir = .shared_data_tools)
sys.source(here::here("code", "functions", "fun_prepare_data.R"), envir = .shared_data_tools)

read_shared_folder <- function(experiment) {
  if (!experiment %in% c("experiment1", "experiment2", "pilot")) stop("Unknown experiment: ", experiment)
  .shared_data_tools$read_shared(here::here("data", "shared", experiment))
}

load_data <- function(experiment, dataset = "main") {
  shared <- read_shared_folder(experiment)
  if (experiment == "pilot") return(shared)
  if (experiment == "experiment1") {
    if (!dataset %in% c("main", "full")) stop("dataset must be \"main\" or \"full\" for experiment1")
    return(suppressMessages(.shared_data_tools$prepare_exp1(shared, dataset)))
  }
  prepared <- suppressMessages(.shared_data_tools$prepare_exp2(shared))
  switch(dataset,
    main = prepared$data_clean,
    full = prepared$data_sensitivity_full,
    strict = prepared$data_sensitivity_strict,
    stop("dataset must be \"main\", \"full\" or \"strict\"")
  )
}

load_estimates <- function(experiment, dataset = "main") {
  shared <- read_shared_folder(experiment)
  name <- switch(dataset,
    main = "m3_parabolic_estimates",
    full = "m3_parabolic_estimates_full",
    stop("dataset must be \"main\" or \"full\"")
  )
  if (is.null(shared[[name]])) stop("No ", name, " in data/shared/", experiment)
  shared[[name]]
}

load_parameters <- function(experiment) {
  data <- load_data(experiment)
  m3_parabolic_parameters <- load_estimates(experiment)

  if (experiment == "experiment1") {
    data$demographics |>
      dplyr::left_join(data$questionnaires, by = "subj_id") |>
      dplyr::left_join(m3_parabolic_parameters, by = "subj_id") |>
      dplyr::mutate(
        wl_netflix = a_netflix - strap_netflix_avg,
        wl_tiktok = a_tiktok - strap_tiktok_avg
      )
  } else if (experiment == "experiment2") {
    data$demographics |>
      dplyr::left_join(m3_parabolic_parameters, by = "subj_id") |>
      dplyr::mutate(
        devaluation_sens = a_baseline - a_devalued,
        wl_baseline = a_baseline - liking_b,
        wl_devalued = a_devalued - liking_d
      )
  } else {
    stop("Model estimates exist for experiment1 and experiment2")
  }
}
