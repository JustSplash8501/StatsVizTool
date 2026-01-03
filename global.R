# global.R
# Load required packages and source module files

# Load packages ----
library(shiny)
library(bslib)
library(ggplot2)
library(plotly)
library(pwr)
library(shinyWidgets)

# Set global ggplot2 theme ----
theme_set(
  theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(face = "bold", size = 16),
      plot.subtitle = element_text(color = "gray40"),
      panel.grid.minor = element_blank()
    )
)

# Define color palette for visualizations ----
stats_colors <- list(
  primary = "#2C3E50",
  secondary = "#3498DB",
  success = "#27AE60",
  warning = "#F39C12",
  danger = "#E74C3C",
  null_hypothesis = "#95A5A6",
  alternative = "#3498DB",
  reject_region = "#E74C3C",
  accept_region = "#27AE60",
  effect_small = "#3498DB",
  effect_medium = "#F39C12",
  effect_large = "#E74C3C"
)

# Source module files
source("modules/ttest_module.R")
source("modules/power_module.R")
source("modules/effect_size_module.R")
source("modules/anova_module.R")

# Util files
source("utils/plotting_functions.R")
source("utils/calculation_functions.R")
source("utils/interpretation_text.R")
source("data/example_datasets.R")

# Example datasets
source("data/example_datasets.R")

# App metadata ----
app_version <- "0.1.0"
app_title <- "Interactive Statistics Teaching Tool"
app_description <- "Visualize and understand statistical concepts through interactive exploration"
