## ======================================================================================================================= ##
## Script:       PROJECT FOLDER STRUCTURE
## ======================================================================================================================= ##
## Authors:      Lukas J. Gunschera
## Contact:      l.gunschera@outlook.com
## Date created: 2026-04-01
## ======================================================================================================================= ##

create_project_structure <- function(folders) {
  results <- sapply(folders, function(f) {
    if (!dir.exists(f)) {
      dir.create(f, recursive = TRUE)
      message("Created: ", f)
    } else {
      message("Already exists: ", f)
    }
  })
}
