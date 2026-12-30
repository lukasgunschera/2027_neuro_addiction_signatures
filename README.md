# Does social media use show established neurocognitive signatures of addiction?

## Overview

This repository contains the analysis code for the research project investigating whether social media use shows established neurocognitive signatures of addiction. The project comprises an in-person, two-session within-subjects experiment (Experiment 1), an online pilot study, and an online, single-session experiment with a self-identified addiction group and a control group (Experiment 2).

### Preregistration

Both experiments were preregistered before data collection. The preregistrations for Experiment 1 and 2 are available on OSF at https://doi.org/10.17605/OSF.IO/UWZ5B and https://doi.org/10.17605/OSF.IO/MNK3B.

### Data

The anonymised participant-level data are available on Zenodo at https://doi.org/10.5281/zenodo.25127061. Download the data and place the `shared/` folder in `data/`, so that the files are in `data/shared/experiment1/`, `data/shared/experiment2/` and `data/shared/pilot/`. The shared data also include the per-participant model estimates reported in the manuscript.

The raw data are not shared to protect participant anonymity. The parsing scripts (`experiment1/00_parsing.R`, `experiment2/01_parsing.R`) document how the raw data were processed and require the raw data to run. The preregistered exclusions are applied to the shared data when they are loaded (`code/functions/fun_load_data.R`).

## Setup

The project uses R with `renv`; `renv.lock` records the package versions. The computational models are fitted with CmdStan through `cmdstanr`.

1. Open the project folder in R (the folder containing `renv.lock`).
2. Run the setup script once with `firstrun <- TRUE; source(here::here("code", "00_setup.R"))`. This restores the package library from `renv.lock`, installs packages that are missing, creates the output folders and imports fonts.
3. To refit the computational models, install CmdStan once with `cmdstanr::install_cmdstan()`.

All other scripts source `00_setup.R` themselves.

## Reproducing the results

The analysis documents run from the shared data alone. Render them in the order listed; `99_manuscript_figures.R` combines the figures saved by the analysis documents into the manuscript figures.

### Experiment 1

| Order | File | Description |
|---|---|---|
| 1 | `01_modelling.R` | Fits the winning model (m3 parabolic) to the choice data |
| 2 | `02_modelvalidation.R` | Fits the full model space for model comparison and validation |
| 3 | `03_analyses.qmd` | Main analyses |
| 4 | `04_sensitivity_analyses.qmd` | Sensitivity analyses |

### Experiment 2

| Order | File | Description |
|---|---|---|
| 1 | `00_pilot_devaluation.qmd` | Pilot study used to select the devaluation manipulation |
| 2 | `02_modelling.R` | Fits the winning model (m3 parabolic) to the choice data |
| 3 | `03_modelvalidation.R` | Fits the full model space for model comparison and validation |
| 4 | `04_analyses.qmd` | Main analyses |
| 5 | `05_sensitivity_analyses.qmd` | Sensitivity analyses |

### Manuscript figures

Run `code/99_manuscript_figures.R` after the analysis documents of both experiments.

### Model fitting

The analysis documents use the shared model estimates, so the modelling scripts do not need to be run to reproduce the reported results. To refit the models, set `fit_models <- TRUE` in the modelling scripts (and in the sensitivity analysis documents for the full-sample fits); the model validation scripts refit the full model space by default. Model fitting takes several hours.

Experiment 1 models were fitted with a fixed seed (777) and Experiment 2 models without a fixed sampler seed, so refitted estimates can differ from the shared estimates within Monte Carlo error (and, for Experiment 1, across software versions and hardware).

## Project structure

```
├── README.md
├── LICENSE                              # CC0 1.0 Universal
├── renv.lock                            # Package versions
├── data/
│   └── shared/                          # Anonymised participant data (download from Zenodo)
│       ├── experiment1/
│       ├── experiment2/
│       └── pilot/
├── code/
│   ├── 00_setup.R                       # Installs dependencies, creates the folder structure, sets global options
│   ├── 99_manuscript_figures.R          # Combines the saved figures into the manuscript figures
│   ├── functions/                       # Functions that load the shared data and apply the preregistered exclusions
│   ├── experiment1/
│   │   ├── 00_parsing.R                 # Processes the raw data (requires the raw data, not shared)
│   │   ├── 01_modelling.R               # Fits the winning computational model
│   │   ├── 02_modelvalidation.R         # Model comparison and validation
│   │   ├── 03_analyses.qmd              # Main analyses
│   │   ├── 04_sensitivity_analyses.qmd  # Sensitivity analyses
│   │   └── functions/                   # Functions used by the Experiment 1 scripts
│   ├── experiment2/
│   │   ├── 00_pilot_devaluation.qmd     # Pilot study analyses
│   │   ├── 01_parsing.R                 # Processes the raw data (requires the raw data, not shared)
│   │   ├── 02_modelling.R               # Fits the winning computational model
│   │   ├── 03_modelvalidation.R         # Model comparison and validation
│   │   ├── 04_analyses.qmd              # Main analyses
│   │   ├── 05_sensitivity_analyses.qmd  # Sensitivity analyses
│   │   └── functions/                   # Functions used by the Experiment 2 scripts
│   └── stan/                            # Stan models of effort-based decision-making (parabolic, linear, exponential)
└── output/                              # Figures and saved plot objects created by the scripts
```
