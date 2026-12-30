## ======================================================================================================================= ##
## Script:       HELPER FUNCTIONS
## ======================================================================================================================= ##
## Authors:      Sara Mehrhof, Lukas J. Gunschera
## Contact:      sara.mehrhof@gmail.com
## Date created: 2025-02-10
## ======================================================================================================================= ##

#### Population standard deviation ------------------------------------------------------------------------------------------
# @ x: A numerical vector of values

sdP <- function(x) {
  sqrt(mean(x^2) - (mean(x))^2)
}

#### Standard error ---------------------------------------------------------------------------------------------------------
# @ x: A numerical vector of values

se <- function(x) sd(x) / sqrt(length(x))

#### Mode -------------------------------------------------------------------------------------------------------------------
# @ x: A numerical vector of values

getmode <- function(x) {
  uniqX <- unique(x)
  uniqX[which.max(tabulate(match(x, uniqX)))]
}

#### Task data standardization ----------------------------------------------------------------------------------------------
# @ x: A numerical vector of values
# @ ref: A single numerical values to be used as the reference
# @ levels: Possible values the data to be standardized can take

standardization <- function(x, ref = 0, levels = 1:4) {
  (x - ref) / sdP(levels)
}

#### Scale variables to 0-1 -------------------------------------------------------------------------------------------------
# @ x: Variable vector

rescale <- function(x) {
  (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
}

#### Normalize negatively skewed data ---------------------------------------------------------------------------------------
# @ x: Variable vector

norm_neg_skew <- function(x) {
  (1 - sqrt(1 - x))
}
