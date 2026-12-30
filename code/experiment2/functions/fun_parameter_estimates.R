## ======================================================================================================================= ##
## Script:       PARAMETER ESTIMATES FUNCTION
## ======================================================================================================================= ##
## Authors:      Sara Mehrhof, Lukas J. Gunschera
## Contact:      sara.mehrhof@gmail.com
## Date created: 2025-02-10
## ======================================================================================================================= ##
## Extracts individual and group-level parameter estimates.
## ======================================================================================================================= ##

# highest density interval of MCMC samples (shortest credible interval; Kruschke)
# local copy of hBayesDM::HDIofMCMC (hBayesDM <= 1.2.1), which hBayesDM 2.0.1 renamed to hdi();
# defined here so results do not depend on the installed hBayesDM version
hdi_of_mcmc <- function(sampleVec, credMass = 0.95) {
  sortedPts <- sort(sampleVec)
  ciIdxInc  <- floor(credMass * length(sortedPts))
  nCIs      <- length(sortedPts) - ciIdxInc
  ciWidth   <- rep(0, nCIs)
  for (i in 1:nCIs) {
    ciWidth[i] <- sortedPts[i + ciIdxInc] - sortedPts[i]
  }
  HDImin <- sortedPts[which.min(ciWidth)]
  HDImax <- sortedPts[which.min(ciWidth) + ciIdxInc]
  c(HDImin, HDImax)
}

## Parameters ===============================================================================================================
# @ subj_id: vector of subject ids
# @ model_fit: model fit object
# @ n_subj: sample size
# @ n_params: number of parameters
# @ param_names: character vector with names of parameters

## Function: get_params =====================================================================================================

get_params <- function(subj_id,
                       model_fit,
                       n_subj,
                       n_params,
                       param_names) {
  # Group-level parameters
  group_params <- tibble(
    "parameter" = paste("mu", param_names, sep = "_"),
    "estimate" = model_fit$draws(
      variables = paste("mu", param_names, sep = "_"),
      format = "df", inc_warmup = FALSE
    ) %>%
      colMeans() %>% unname() %>% .[1:n_params]
  )

  # Individual-level parameters
  individual_params <- tibble(
    "subj_id" = rep(subj_id, n_params),
    "parameter" = rep(param_names, each = n_subj),
    "estimate" = model_fit$draws(
      variables = param_names,
      format = "df", inc_warmup = FALSE
    ) %>%
      colMeans() %>% unname() %>% .[1:(n_subj * n_params)],
    "hdi_lower" = model_fit$draws(
      variables = param_names,
      format = "df", inc_warmup = FALSE
    ) %>%
      map(hdi_of_mcmc) %>%
      as_tibble() %>% .[1, 1:(n_subj * n_params)] %>% as_vector() %>% unname(),
    "hdi_upper" = model_fit$draws(
      variables = param_names,
      format = "df", inc_warmup = FALSE
    ) %>%
      map(hdi_of_mcmc) %>%
      as_tibble() %>% .[2, 1:(n_subj * n_params)] %>% as_vector() %>% unname()
  )


  return(list(
    "group_params" = group_params,
    "individual_params" = individual_params
  ))
}
