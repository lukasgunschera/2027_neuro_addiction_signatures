## ======================================================================================================================= ##
## Script:       MANUSCRIPT FIGURES
## ======================================================================================================================= ##
## Authors:      Lukas J. Gunschera
## Contact:      l.gunschera@outlook.com
## Date created: 2026-03-30
## ======================================================================================================================= ##
## Combines the plot objects saved in output/rds/ by the analysis scripts into the manuscript figures.
## ======================================================================================================================= ##

# setup and seed
source(here::here("code", "00_setup.R"))
set.seed(777)
pacman::p_load(ggpubr, png, grid, ggplot2, cowplot, magick, dplyr)

# load rds plots
gg_wantlike_exp1 <- readRDS(here::here("output", "rds", "gg_wantlike_exp1.rds"))
gg_wantlike_exp2 <- readRDS(here::here("output", "rds", "gg_wantlike_exp2.rds"))
gg_want_exp1 <- readRDS(here::here("output", "rds", "gg_wanting_exp1.rds"))
gg_want_exp2 <- readRDS(here::here("output", "rds", "gg_wanting_exp2.rds"))
gg_want_group_exp2 <- readRDS(here::here("output", "rds", "gg_wanting_group_exp2.rds"))
gg_devalsens_exp2 <- readRDS(here::here("output", "rds", "gg_devaluation_sensitivity_exp2.rds"))

gg_wlbsmas_exp1 <- readRDS(here::here("output", "rds", "gg_wlbsmas_exp1.rds"))
gg_wlbsmas_exp2 <- readRDS(here::here("output", "rds", "gg_wlbsmas_exp2.rds"))
gg_dsbsmas_exp2 <- readRDS(here::here("output", "rds", "gg_dsbsmas_exp2.rds"))
gg_wantbsmas_exp1 <- readRDS(here::here("output", "rds", "gg_wantingbsmas_exp1.rds"))
gg_wantbsmas_exp2 <- readRDS(here::here("output", "rds", "gg_wantingbsmas_exp2.rds"))

gg_taskbehaviour_exp1 <- readRDS(here::here("output", "rds", "gg_taskbehaviour_exp1.rds"))
gg_taskbehaviour_exp2 <- readRDS(here::here("output", "rds", "gg_taskbehaviour_exp2.rds"))

gg_taskbehaviour_bar_exp1 <- readRDS(here::here("output", "rds", "gg_taskbehaviour_exp1_bar.rds"))
gg_taskbehaviour_bar_exp2 <- readRDS(here::here("output", "rds", "gg_taskbehaviour_exp2_bar.rds"))

gg_kekr_distributions_exp1 <- readRDS(here::here("output", "rds", "kekr_parameter_distributions_exp1.rds"))
gg_kekr_distributions_exp2 <- readRDS(here::here("output", "rds", "kekr_parameter_distributions_exp2.rds"))

# Load images as raster grobs
img_a <- rasterGrob(readPNG(here::here("output", "2025_devaluation_procedure.png")), interpolate = TRUE)
img_b <- rasterGrob(readPNG(here::here("output", "2025_wantingliking_procedure.png")), interpolate = TRUE)

## MANUSCRIPT FIGURES =======================================================================================================

# Fig. 1: experimental procedures
p1 <- ggplot() +
  annotation_custom(img_a) +
  theme_void() +
  theme(plot.margin = margin(t = 20)) # bottom margin in pts

p2 <- ggplot() +
  annotation_custom(img_b) +
  theme_void() +
  theme(plot.margin = margin(b = 20))

ggarrange(p2, p1,
          labels = c("A", "B"),
          ncol = 1,
          font.label = list(size = 14, face = "bold")
) |>
  ggplot2::ggsave(
    path = here::here("output", "figures", "manuscript"), filename = "fig1_experimental_procedures.png",
    device = "png", dpi = 800, bg = "white", width = 6, height = 8
  )

# Fig. 2: distribution of neurocognitive signatures of addiction
axis_theme <- ggplot2::theme(
  axis.title = ggplot2::element_text(size = 18),
  axis.text = ggplot2::element_text(size = 16),
  legend.text = ggplot2::element_text(size = 16),
)

ggpubr::ggarrange(
  gg_want_exp1 + axis_theme + ggplot2::scale_x_continuous(breaks = c(-6, -3, 0, 3, 6), limits = c(-6, 6)),
  gg_want_exp2 + axis_theme + ggplot2::scale_x_continuous(breaks = c(-6, -3, 0, 3, 6), limits = c(-6, 6)),
  gg_want_group_exp2 + axis_theme + ggplot2::scale_x_continuous(breaks = c(-6, -3, 0, 3, 6), limits = c(-6, 6)),
  gg_wantlike_exp1 + axis_theme + ggplot2::scale_x_continuous(breaks = c(-4, -2, 0, 2, 4), limits = c(-5, 5)) + labs(x = "Wanting-liking dissociation (z)"),
  gg_wantlike_exp2 + axis_theme + ggplot2::scale_x_continuous(breaks = c(-4, -2, 0, 2, 4), limits = c(-5, 5)) + labs(x = "Wanting-liking dissociation (z)"),
  gg_devalsens_exp2 + axis_theme + ggplot2::scale_x_continuous(breaks = c(-6, -3, 0, 3, 6)),
  align = "hv",
  labels = c("A", "B", "C", "D", "E", "F"),
  font.label = list(size = 20, face = "bold")
) |>
  ggplot2::ggsave(
    path = here::here("output", "figures", "manuscript"),
    filename = "fig2_signature_distributions.png",
    device = "png", width = 20, height = 12, dpi = 1000, bg = "white"
  )

# Fig. 3: correlations between neurocognitive signatures of addiction and self-reported addiction
axis_theme <- ggplot2::theme(
  axis.title = ggplot2::element_text(size = 24),
  axis.text = ggplot2::element_text(size = 22),
  legend.text = ggplot2::element_text(size = 20),
)

ggpubr::ggarrange(
  gg_wantbsmas_exp1 + axis_theme + ggplot2::scale_x_continuous(breaks = c(-4, -2, 0, 2, 4), limits = c(-6.5, 6.5)),
  gg_wantbsmas_exp2 + axis_theme + ggplot2::scale_x_continuous(breaks = c(-4, -2, 0, 2, 4), limits = c(-6.5, 6.5)) + labs(x = "Wanting"),
  gg_wlbsmas_exp1 + axis_theme + ggplot2::scale_x_continuous(breaks = c(-4, -2, 0, 2, 4), limits = c(-5, 5)) + labs(x = "Wanting-liking dissociation (z)"),
  gg_wlbsmas_exp2 + axis_theme + ggplot2::scale_x_continuous(breaks = c(-4, -2, 0, 2, 4), limits = c(-5, 5)) + labs(x = "Wanting-liking dissociation (z)"),
  gg_dsbsmas_exp2 + axis_theme + ggplot2::scale_x_continuous(breaks = c(-8, -4, 0, 4, 8)),
  nrow = 2, ncol = 3, align = "hv", labels = c("A", "B", "C", "D", "E"), font.label = list(size = 16, face = "bold")
) |>
  ggplot2::ggsave(
    path = here::here("output", "figures", "manuscript"), filename = "fig3_signature_correlations.png",
    device = "png", width = 18, height = 12, dpi = 800, bg = "white"
  )

## SUPPLEMENTARY FIGURES ====================================================================================================

# Fig. S11: acceptance behaviour on the effort-expenditure task
ggpubr::ggarrange(
  gg_taskbehaviour_exp1, gg_taskbehaviour_exp2 + labs(y = ""),
  common.legend = TRUE, legend = "right",
  nrow = 1, ncol = 2, align = "hv", labels = c("A", "B"), font.label = list(size = 16, face = "bold")
) |>
  ggplot2::ggsave(
    path = here::here("output", "figures", "manuscript"), filename = "figS11_acceptance_behaviour.png",
    device = "png", width = 12, height = 6, dpi = 800, bg = "white"
  )

# Fig. S12: acceptance proportion by effort and reward level
ggpubr::ggarrange(
  gg_taskbehaviour_bar_exp1 + labs(y = ""), gg_taskbehaviour_bar_exp2 + scale_y_continuous(name = NULL) + labs(y = NULL),
  common.legend = TRUE, legend = "right",
  nrow = 1, ncol = 2, align = "hv", labels = c("A", "B"), font.label = list(size = 16, face = "bold")
) |>
  ggplot2::ggsave(
    path = here::here("output", "figures", "manuscript"), filename = "figS12_acceptance_proportion.png",
    device = "png", width = 12, height = 6, dpi = 800, bg = "white"
  )

# Fig. S27: computational parameter estimates
ggpubr::ggarrange(
  gg_kekr_distributions_exp1, gg_kekr_distributions_exp2,
  nrow = 1, ncol = 2, align = "hv", labels = c("", ""), font.label = list(size = 16, face = "bold")
) |>
  ggplot2::ggsave(
    path = here::here("output", "figures", "manuscript"), filename = "figS27_parameter_estimates.png",
    device = "png", width = 12, height = 4, dpi = 800, bg = "white"
  )

