# global.R
# Load required packages and source module files

# Load packages ----
library(shiny)
library(bslib)
library(ggplot2)
library(plotly)
library(pwr)
library(shinyWidgets)
library(fs)

# Set global ggplot2 theme ----
theme_set(
  theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(face = "bold", size = 13),
      plot.subtitle = element_text(color = "gray40", size = 10),
      plot.margin = margin(10, 10, 10, 10),
      panel.grid.minor = element_blank()
    )
)

# Define color palette for visualizations ----
stats_colors <- list(
  primary = "#203040",
  secondary = "#2F80ED",
  success = "#2F9E6D",
  warning = "#D98E04",
  danger = "#D64550",
  null_hypothesis = "#7C8794",
  alternative = "#2F80ED",
  reject_region = "#D64550",
  accept_region = "#2F9E6D",
  effect_small = "#2F80ED",
  effect_medium = "#D98E04",
  effect_large = "#D64550"
)

# App theme and custom styling ----
app_theme <- bs_theme(
  version = 5,
  bootswatch = "flatly",
  primary = stats_colors$primary,
  secondary = stats_colors$secondary,
  success = stats_colors$success,
  warning = stats_colors$warning,
  danger = stats_colors$danger,
  base_font = "Inter, Segoe UI, Roboto, Helvetica Neue, Arial, sans-serif",
  heading_font = "Inter, Segoe UI, Roboto, Helvetica Neue, Arial, sans-serif",
  "body-bg" = "#F5F7FA",
  "body-color" = "#1F2933",
  "border-color" = "#D8DEE8",
  "card-border-radius" = "0.5rem",
  "input-border-radius" = "0.35rem"
)

app_css <- "
:root {
  --surface: #FFFFFF;
  --surface-soft: #F8FAFC;
  --ink-muted: #607080;
  --border-soft: #DDE4EE;
  --shadow-soft: 0 14px 35px rgba(32, 48, 64, 0.08);
}

body {
  background:
    linear-gradient(180deg, #EEF3F8 0%, #F8FAFC 280px, #F5F7FA 100%);
}

.navbar {
  box-shadow: 0 10px 26px rgba(32, 48, 64, 0.18);
}

.navbar-brand {
  font-weight: 800;
  letter-spacing: 0;
}

.navbar .nav-link {
  border-radius: 0.35rem;
  font-weight: 650;
  margin-inline: 0.1rem;
}

.navbar .nav-link.active {
  background: rgba(255, 255, 255, 0.16);
}

.bslib-page-navbar > .container-fluid,
.bslib-page-navbar > .bslib-page-fill {
  max-width: 1420px;
}

.bslib-sidebar-layout {
  gap: 1rem;
  align-items: flex-start;
  min-height: auto !important;
}

.bslib-sidebar-layout > .sidebar {
  background: var(--surface);
  border: 1px solid var(--border-soft);
  border-radius: 0.5rem;
  box-shadow: var(--shadow-soft);
}

.sidebar-title,
.card-header {
  color: #203040;
  font-weight: 800;
}

.card {
  border: 1px solid var(--border-soft);
  box-shadow: var(--shadow-soft);
  height: auto !important;
  min-height: 0 !important;
  overflow: visible !important;
}

.card-header {
  background: linear-gradient(180deg, #FFFFFF 0%, #F6F9FC 100%);
  border-bottom: 1px solid var(--border-soft);
}

.card-body {
  background: var(--surface);
  height: auto !important;
  min-height: 0 !important;
  overflow: visible !important;
  flex: 0 0 auto !important;
}

.main,
.tab-content,
.tab-pane,
.bslib-grid,
.bslib-grid-item,
.html-fill-container,
.html-fill-item {
  height: auto !important;
  min-height: 0 !important;
}

.bslib-grid,
bslib-layout-columns {
  align-items: start !important;
}

.bslib-grid-item,
.bslib-card {
  overflow: visible !important;
}

.form-label,
.control-label,
.radio label,
.checkbox label {
  color: #334155;
  font-weight: 650;
}

.irs--shiny .irs-bar,
.irs--shiny .irs-single,
.irs--shiny .irs-from,
.irs--shiny .irs-to {
  background: #2F80ED;
  border-color: #2F80ED;
}

.irs--shiny .irs-line {
  background: #E6ECF3;
  border-color: #D5DEE9;
}

.btn {
  border-radius: 0.35rem;
  font-weight: 700;
}

.table {
  --bs-table-bg: transparent;
  margin-bottom: 0;
  table-layout: fixed;
  width: 100%;
  max-width: 100%;
}

.table td,
.table th {
  border-color: #E6ECF3;
  white-space: normal;
  overflow-wrap: anywhere;
  vertical-align: middle;
}

.table td:last-child {
  text-align: right;
}

.metric-table td:first-child {
  width: 58%;
}

.metric-table td:last-child {
  width: 42%;
}

.plotly,
.html-widget {
  border-radius: 0.35rem;
}

.alert {
  border: 0;
  border-radius: 0.5rem;
}

.module-note {
  color: var(--ink-muted);
  margin-bottom: 1rem;
}

@media (max-width: 575.98px) {
  .card-header,
  .card-body {
    padding-inline: 1rem;
  }

  .table {
    font-size: 0.92rem;
  }

  .table td,
  .table th {
    padding-inline: 0.25rem;
  }
}
"

# Util files
source(path("utils/plotting_functions.R"))
source(path("utils/calculation_functions.R"))
source(path("utils/interpretation_text.R"))
source(path("data/example_datasets.R"))

# Source module files
source(path("modules/ttest_module.R"))
source(path("modules/power_module.R"))
source(path("modules/effect_size_module.R"))
source(path("modules/anova_module.R"))
source(path("modules/correlation_regression_module.R"))
source(path("modules/clt_module.R"))

# App metadata ----
app_version <- "0.1.0"
app_title <- "StatsViz Tool"
app_description <- "Visualize and understand statistical concepts through interactive exploration"
