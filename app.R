# app.R
# Main application logic
source("global.R")

# UI ----
ui <- page_navbar(
  title = app_title,
  theme = app_theme,
  header = tags$head(tags$style(HTML(app_css))),

  # T-Test Tab ----
  nav_panel(
    title = "T-Test",
    icon = icon("chart-line"),
    ttest_ui("ttest")
  ),

  # ANOVA tab ----
  nav_panel(
    title = "ANOVA",
    icon = icon("layer-group"),
    anova_ui("anova")
  ),

  # Power Analysis Tab ----
  nav_panel(
    title = "Power Analysis",
    icon = icon("bolt"),
    power_ui("power")
  ),

  # Effect Size Tab ----
  nav_panel(
    title = "Effect Size",
    icon = icon("ruler"),
    effect_size_ui("effect")
  ),

  # Correlation and Regression Tab ----
  nav_panel(
    title = "Correlation & Regression",
    icon = icon("project-diagram"),
    correlation_regression_ui("correlation")
  ),

  # Central Limit Theorem Tab ----
  nav_panel(
    title = "CLT Simulation",
    icon = icon("dice"),
    clt_ui("clt")
  ),

  # About Tab ----
  nav_panel(
    title = "About",
    icon = icon("info-circle"),
    layout_columns(
      col_widths = c(8, 4),
      card(
        card_header("About This Tool"),
        card_body(
          h4("Interactive Statistics Teaching Tool"),
          p(
            "This application helps students and educators visualize and understand 
            fundamental statistical concepts through interactive exploration."
          ),
          h5("Features:"),
          tags$ul(
            tags$li("Visualize t-tests with adjustable parameters"),
            tags$li("Visualize ANOVA with adjustable parameters"),
            tags$li("Explore power analysis and sample size calculations"),
            tags$li("Understand effect sizes with visual representations"),
            tags$li("Explore correlation and simple linear regression"),
            tags$li("Simulate the Central Limit Theorem"),
            tags$li("Real-time updates as you adjust inputs")
          ),
          h5("How to Use:"),
          p(
            "Navigate between tabs to explore different statistical concepts. 
            Use the sidebar controls to adjust parameters and watch the visualizations 
            update in real-time. Hover over plots for additional information."
          ),
          hr(),
          p(
            "Built with R Shiny |",
            tags$a("View on GitHub", href = "#", target = "_blank"),
            "| Version",
            app_version
          )
        )
      ),
      card(
        card_header("Quick Tips"),
        card_body(
          h5("Understanding T-Tests:"),
          p(
            "Adjust the means and standard deviations to see how separation 
            between groups affects statistical significance."
          ),
          h5("Analysis of Variance (ANOVA)"),
          p(
            "Adjust the means and standard deviations to see how separation 
            between and within groups affects statistical significance."
          ),
          h5("Power Analysis:"),
          p(
            "Change any three parameters to calculate the fourth. Watch how 
            sample size requirements change with effect size."
          ),
          h5("Effect Size:"),
          p(
            "Visualize what 'small', 'medium', and 'large' effect sizes actually 
            look like in terms of distribution overlap."
          ),
          h5("Correlation & Regression:"),
          p(
            "Adjust the strength of a relationship and see how correlation, slope,
            residuals, and R-squared respond."
          ),
          h5("CLT Simulation:"),
          p(
            "Draw repeated samples from different parent distributions and watch
            the sampling distribution of the mean take shape."
          )
        )
      )
    )
  ),

  # Footer ----
  nav_spacer(),
  nav_item(
    tags$a(
      icon("github"),
      "GitHub",
      href = "#",
      target = "_blank",
      style = "color: white;"
    )
  )
)

# Server ----
server <- function(input, output, session) {
  ttest_server("ttest")
  anova_server("anova")
  power_server("power")
  effect_size_server("effect")
  correlation_regression_server("correlation")
  clt_server("clt")
}

# Run app ----
shinyApp(ui = ui, server = server)
