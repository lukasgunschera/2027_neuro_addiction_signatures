## ======================================================================================================================= ##
## Script:       MODELLING (WINNING MODEL)
## ======================================================================================================================= ##
## Authors:      Lukas J. Gunschera
## Contact:      l.gunschera@outlook.com
## Date created: 2025-11-17
## ======================================================================================================================= ##

## SETUP ====================================================================================================================

# setup and seed
source(here::here("code", "00_setup.R"))
set.seed(777)

### Set Parameters ----------------------------------------------------------------------------------------------------------

fit_models <- FALSE # TRUE = model(s) are fitted, FALSE = model(s) are loaded from file
models_to_run <- c("m3_parabolic") # character vector specifying the models to run

# model space: "ed_m1_parabolic.stan", "ed_m2_parabolic.stan", "ed_m3_parabolic.stan"
# model space: "ed_m1_linear.stan", "ed_m2_linear.stan", "ed_m3_linear.stan"
# model space: "ed_m1_exponential.stan", "ed_m2_exponential.stan", "ed_m3_exponential.stan"

# load dependencies
pacman::p_load(zoo, plm, ragg, here, purrr, dplyr, rstatix, janitor, ggplot2, cmdstanr, magrittr, hBayesDM, ggpattern, bayesplot, lubridate, BayesFactor)

here::i_am("renv.lock")

source(here::here("code", "functions", "fun_load_data.R"))
source(here::here("code", "experiment2", "functions", "fun_plots.R"))
source(here::here("code", "experiment2", "functions", "fun_helper.R"))
source(here::here("code", "experiment2", "functions", "fun_fit_models.R"))
source(here::here("code", "experiment2", "functions", "fun_model_preprocess.R"))
source(here::here("code", "experiment2", "functions", "fun_model_comparison.R"))
source(here::here("code", "experiment2", "functions", "fun_modeling_cleandata.R"))
source(here::here("code", "experiment2", "functions", "fun_parameter_estimates.R"))
source(here::here("code", "experiment2", "functions", "fun_posterior_predictions.R"))
source(here::here("code", "experiment2", "functions", "fun_model_convergence_check.R"))

# load data from file (preprocessed anonymised data)
data <- load_data("experiment2")

## FIT OR LOAD MODELS =======================================================================================================

### Fit Models --------------------------------------------------------------------------------------------------------------

if (fit_models) {
  fit_stan_models(models_to_run)

  ### Load Model Results ----------------------------------------------------------------------------------------------------
} else {
  for (m in models_to_run) {
    for (cond in c("baseline", "devalued")) {
      assign(paste0(m, "_", cond),
             readRDS(here::here("data", "experiment2", "modelling", paste0(m, "_", cond, "_results.RDS"))))
    }
  }
}

## PROCESS DATA =============================================================================================================

# format model parameters for comparison
m3_parabolic_parameters <- dplyr::left_join(
  m3_parabolic_devalued$parameters$individual_params,
  m3_parabolic_baseline$parameters$individual_params,
  by = "subj_id",
  suffix = c("_devalued", "_baseline")
)

# remove estimate from colnames for conciseness
colnames(m3_parabolic_parameters) <- gsub(
  "estimate_",
  "",
  colnames(m3_parabolic_parameters)
)

if (!all(grepl("^P[0-9]+$", m3_parabolic_parameters$subj_id))) {
  id_mapping <- read.csv(here::here("data", "experiment2", "id_mapping.csv"), colClasses = "character")
  m3_parabolic_parameters$subj_id <- id_mapping$anon_id[match(m3_parabolic_parameters$subj_id, id_mapping$original_id)]
  stopifnot(!anyNA(m3_parabolic_parameters$subj_id))
}

# reformat data to add parameters to the participants' data
data_params <- data$demographics |>
  dplyr::left_join(m3_parabolic_parameters, by = "subj_id") |>
  dplyr::mutate(
    devaluation_sens = a_baseline - a_devalued,
    wl_baseline = a_baseline - liking_b,
    wl_devalued = a_devalued - liking_d
  )

### Save Data ---------------------------------------------------------------------------------------------------------------
saveRDS(data_params, here::here("data", "experiment2", "modelling", "parameters", "m3_para_data.RDS"))

## Level 1 ==================================================================================================================
