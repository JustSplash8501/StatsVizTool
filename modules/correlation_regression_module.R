# modules/correlation_regression_module.R
# Correlation and simple linear regression visualization module

# UI ----
correlation_regression_ui <- function(id) {
  ns <- NS(id)

  layout_sidebar(
    sidebar = sidebar(
      title = "Relationship Parameters",
      width = 300,

      sliderInput(
        ns("sample_size"),
        "Sample Size:",
        min = 20,
        max = 500,
        value = 120,
        step = 10
      ),

      sliderInput(
        ns("target_r"),
        "Target Correlation (r):",
        min = -0.95,
        max = 0.95,
        value = 0.60,
        step = 0.05
      ),

      sliderInput(
        ns("x_mean"),
        "X Mean:",
        min = 0,
        max = 100,
        value = 50,
        step = 1
      ),

      sliderInput(
        ns("x_sd"),
        "X Standard Deviation:",
        min = 5,
        max = 30,
        value = 15,
        step = 1
      ),

      sliderInput(
        ns("y_mean"),
        "Y Mean:",
        min = 0,
        max = 100,
        value = 50,
        step = 1
      ),

      sliderInput(
        ns("y_sd"),
        "Y Standard Deviation:",
        min = 5,
        max = 30,
        value = 15,
        step = 1
      ),

      hr(),

      checkboxInput(
        ns("show_ci"),
        "Show Confidence Band",
        value = TRUE
      ),

      checkboxInput(
        ns("show_residuals"),
        "Show Residual Segments",
        value = FALSE
      ),

      numericInput(
        ns("seed"),
        "Simulation Seed:",
        value = 2026,
        min = 1,
        step = 1
      )
    ),

    layout_columns(
      col_widths = c(12, 5, 7, 12),

      card(
        card_header("Scatterplot with Regression Line"),
        card_body(
          plotlyOutput(ns("scatter_plot"), height = "430px")
        )
      ),

      card(
        card_header("Model Summary"),
        card_body(
          uiOutput(ns("model_summary"))
        )
      ),

      card(
        card_header("Residual Diagnostics"),
        card_body(
          plotlyOutput(ns("residual_plot"), height = "320px")
        )
      ),

      card(
        card_header("Interpretation"),
        card_body(
          uiOutput(ns("interpretation"))
        )
      )
    )
  )
}

# Server ----
correlation_regression_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    simulated_data <- reactive({
      req(input$sample_size, input$target_r, input$x_sd, input$y_sd, input$seed)
      set.seed(input$seed)

      x_standard <- rnorm(input$sample_size)
      noise <- rnorm(input$sample_size)
      y_standard <- input$target_r * x_standard +
        sqrt(1 - input$target_r^2) * noise

      data.frame(
        x = input$x_mean + input$x_sd * x_standard,
        y = input$y_mean + input$y_sd * y_standard
      )
    })

    model_results <- reactive({
      df <- simulated_data()
      model <- lm(y ~ x, data = df)
      model_summary <- summary(model)

      list(
        data = df,
        model = model,
        summary = model_summary,
        correlation = cor(df$x, df$y),
        r_squared = model_summary$r.squared,
        intercept = coef(model)[1],
        slope = coef(model)[2],
        p_value = coef(model_summary)[2, 4],
        residual_se = model_summary$sigma
      )
    })

    output$scatter_plot <- renderPlotly({
      results <- model_results()
      df <- results$data

      p <- ggplot(df, aes(x = x, y = y)) +
        geom_point(
          color = stats_colors$secondary,
          alpha = 0.65,
          size = 2.2
        )

      if (input$show_residuals) {
        fitted_values <- fitted(results$model)
        residual_df <- data.frame(
          x = df$x,
          y = df$y,
          fitted = fitted_values
        )

        p <- p +
          geom_segment(
            data = residual_df,
            aes(x = x, xend = x, y = fitted, yend = y),
            color = stats_colors$warning,
            alpha = 0.35,
            inherit.aes = FALSE
          )
      }

      p <- p +
        geom_smooth(
          method = "lm",
          se = input$show_ci,
          color = stats_colors$primary,
          fill = stats_colors$secondary,
          linewidth = 1.2
        ) +
        labs(
          x = "X Variable",
          y = "Y Variable"
        )

      to_card_plotly(p, tooltip = c("x", "y"), showlegend = FALSE)
    })

    output$model_summary <- renderUI({
      results <- model_results()

      tagList(
        div(
          style = "text-align: center; padding: 12px;",
          h3(
            style = paste0("color:", stats_colors$primary),
            sprintf("r = %.3f", results$correlation)
          ),
          p(
            class = "text-muted",
            sprintf("R² = %.1f%%", results$r_squared * 100)
          )
        ),
        hr(),
        tags$table(
          class = "table table-sm metric-table",
          tags$tr(
            tags$td(tags$strong("Intercept:")),
            tags$td(sprintf("%.3f", results$intercept))
          ),
          tags$tr(
            tags$td(tags$strong("Slope:")),
            tags$td(sprintf("%.3f", results$slope))
          ),
          tags$tr(
            tags$td(tags$strong("p-value:")),
            tags$td(format_p_value(results$p_value))
          ),
          tags$tr(
            tags$td(tags$strong("Residual SE:")),
            tags$td(sprintf("%.3f", results$residual_se))
          )
        )
      )
    })

    output$residual_plot <- renderPlotly({
      results <- model_results()

      residual_df <- data.frame(
        fitted = fitted(results$model),
        residual = residuals(results$model)
      )

      p <- ggplot(residual_df, aes(x = fitted, y = residual)) +
        geom_hline(
          yintercept = 0,
          color = stats_colors$null_hypothesis,
          linewidth = 1,
          linetype = "dashed"
        ) +
        geom_point(
          color = stats_colors$secondary,
          alpha = 0.65,
          size = 2.1
        ) +
        labs(
          x = "Fitted Value",
          y = "Residual"
        )

      to_card_plotly(p, tooltip = c("fitted", "residual"), showlegend = FALSE)
    })

    output$interpretation <- renderUI({
      results <- model_results()
      abs_r <- abs(results$correlation)
      direction <- if (results$correlation >= 0) "positive" else "negative"
      strength <- if (abs_r < 0.10) {
        "negligible"
      } else if (abs_r < 0.30) {
        "weak"
      } else if (abs_r < 0.50) {
        "moderate"
      } else if (abs_r < 0.70) {
        "strong"
      } else {
        "very strong"
      }

      tagList(
        p(
          sprintf(
            "The simulated data show a %s %s linear relationship. The Pearson correlation is r = %.3f, and the fitted regression line is y = %.2f + %.2fx.",
            strength,
            direction,
            results$correlation,
            results$intercept,
            results$slope
          )
        ),
        tags$ul(
          tags$li(
            tags$strong("Correlation: "),
            "summarizes direction and strength on a -1 to 1 scale."
          ),
          tags$li(
            tags$strong("Slope: "),
            "estimates the expected change in Y for a one-unit increase in X."
          ),
          tags$li(
            tags$strong("R²: "),
            sprintf(
              "suggests that about %.1f%% of the variation in Y is explained by X in this simulated sample.",
              results$r_squared * 100
            )
          )
        )
      )
    })
  })
}
