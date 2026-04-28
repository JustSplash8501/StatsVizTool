# modules/ttest_module.R
# T-test visualization and exploration module

# UI ----
ttest_ui <- function(id) {
  ns <- NS(id)

  layout_sidebar(
    sidebar = sidebar(
      title = "T-Test Parameters",
      width = 300,

      # Test type selection
      selectInput(
        ns("test_type"),
        "Test Type:",
        choices = c(
          "Independent Samples" = "independent",
          "One Sample" = "one_sample",
          "Paired Samples" = "paired"
        ),
        selected = "independent"
      ),

      hr(),

      # Group 1 parameters
      h5("Group 1"),
      sliderInput(
        ns("mean1"),
        "Mean:",
        min = 0,
        max = 100,
        value = 50,
        step = 1
      ),
      sliderInput(
        ns("sd1"),
        "Standard Deviation:",
        min = 1,
        max = 30,
        value = 10,
        step = 0.5
      ),
      sliderInput(
        ns("n1"),
        "Sample Size:",
        min = 5,
        max = 200,
        value = 30,
        step = 5
      ),

      hr(),

      # Group 2 parameters
      conditionalPanel(
        condition = "input.test_type == 'independent' || input.test_type == 'paired'",
        ns = ns,
        h5("Group 2"),
        sliderInput(
          ns("mean2"),
          "Mean:",
          min = 0,
          max = 100,
          value = 55,
          step = 1
        ),
        sliderInput(
          ns("sd2"),
          "Standard Deviation:",
          min = 1,
          max = 30,
          value = 10,
          step = 0.5
        ),
        conditionalPanel(
          condition = "input.test_type == 'independent'",
          ns = ns,
          sliderInput(
            ns("n2"),
            "Sample Size:",
            min = 5,
            max = 200,
            value = 30,
            step = 5
          )
        )
      ),

      # One-sample test value
      conditionalPanel(
        condition = "input.test_type == 'one_sample'",
        ns = ns,
        numericInput(
          ns("mu"),
          "Test Value (μ₀):",
          value = 50,
          step = 1
        )
      ),

      hr(),

      # Significance level
      sliderInput(
        ns("alpha"),
        "Significance Level (α):",
        min = 0.001,
        max = 0.10,
        value = 0.05,
        step = 0.001
      ),

      # Alternative hypothesis
      radioButtons(
        ns("alternative"),
        "Alternative Hypothesis:",
        choices = c(
          "Two-tailed (≠)" = "two.sided",
          "Greater (>)" = "greater",
          "Less (<)" = "less"
        ),
        selected = "two.sided"
      )
    ),

    # Main panel
    layout_columns(
      col_widths = c(12, 6, 6),

      # Data distribution card
      card(
        card_header("Distribution Visualization"),
        card_body(
          plotlyOutput(ns("dist_plot"), height = "400px")
        )
      ),

      # T-distribution card
      card(
        card_header("T-Distribution & Rejection Region"),
        card_body(
          plotlyOutput(ns("t_dist_plot"), height = "350px")
        )
      ),

      # Results card
      card(
        card_header("Test Results"),
        card_body(
          uiOutput(ns("results_summary"))
        )
      ),

      # Interpretation card
      card(
        full_screen = TRUE,
        card_header("Interpretation"),
        card_body(
          uiOutput(ns("interpretation"))
        )
      )
    )
  )
}

# Server ----
ttest_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Reactive: Calculate t-test results ----
    ttest_results <- reactive({
      if (input$test_type == "independent") {
        result <- calculate_independent_ttest(
          mean1 = input$mean1,
          mean2 = input$mean2,
          sd1 = input$sd1,
          sd2 = input$sd2,
          n1 = input$n1,
          n2 = input$n2,
          alpha = input$alpha,
          alternative = input$alternative
        )

        return(
          list(
            t_stat = result$t_stat,
            df = result$df,
            p_value = result$p_value,
            cohens_d = result$cohens_d,
            significant = result$significant
          )
        )
      } else if (input$test_type == "one_sample") {
        # One-sample t-test
        t_stat <- (input$mean1 - input$mu) / (input$sd1 / sqrt(input$n1))
        df <- input$n1 - 1
      } else {
        # Paired
        mean_diff <- input$mean1 - input$mean2
        sd_diff <- sqrt(input$sd1^2 + input$sd2^2)
        t_stat <- mean_diff / (sd_diff / sqrt(input$n1))
        df <- input$n1 - 1
      }

      # Calculate p-value
      p_value <- if (input$alternative == "two.sided") {
        2 * pt(-abs(t_stat), df)
      } else if (input$alternative == "greater") {
        pt(t_stat, df, lower.tail = FALSE)
      } else {
        pt(t_stat, df, lower.tail = TRUE)
      }

      # Cohen's d
      if (input$test_type == "independent") {
        pooled_sd <- sqrt(
          ((input$n1 - 1) * input$sd1^2 + (input$n2 - 1) * input$sd2^2) /
            (input$n1 + input$n2 - 2)
        )
        cohens_d <- (input$mean1 - input$mean2) / pooled_sd
      } else if (input$test_type == "one_sample") {
        cohens_d <- (input$mean1 - input$mu) / input$sd1
      } else {
        sd_pooled <- sqrt((input$sd1^2 + input$sd2^2) / 2)
        cohens_d <- (input$mean1 - input$mean2) / sd_pooled
      }

      list(
        t_stat = t_stat,
        df = df,
        p_value = p_value,
        cohens_d = cohens_d,
        significant = p_value < input$alpha
      )
    })

    # Output: Distribution plot ----
    output$dist_plot <- renderPlotly({
      if (input$test_type == "one_sample") {
        # One-sample distribution
        x <- seq(
          input$mean1 - 4 * input$sd1,
          input$mean1 + 4 * input$sd1,
          length.out = 300
        )
        y <- dnorm(x, input$mean1, input$sd1)

        df <- data.frame(x = x, y = y)

        p <- ggplot(df, aes(x = x, y = y)) +
          geom_line(color = stats_colors$primary, linewidth = 1.5) +
          geom_area(fill = stats_colors$primary, alpha = 0.3) +
          geom_vline(
            xintercept = input$mu,
            color = stats_colors$danger,
            linetype = "dashed",
            linewidth = 1
          ) +
          annotate(
            "text",
            x = input$mu,
            y = max(y) * 0.9,
            label = paste("Test Value =", input$mu),
            color = stats_colors$danger,
            hjust = -0.1
          ) +
          labs(
            x = "Value",
            y = "Density"
          )
      } else {
        # Two samples distribution
        x_range <- c(
          min(input$mean1 - 4 * input$sd1, input$mean2 - 4 * input$sd2),
          max(input$mean1 + 4 * input$sd1, input$mean2 + 4 * input$sd2)
        )
        x <- seq(x_range[1], x_range[2], length.out = 300)

        df <- data.frame(
          x = rep(x, 2),
          y = c(
            dnorm(x, input$mean1, input$sd1),
            dnorm(x, input$mean2, input$sd2)
          ),
          group = rep(c("Group 1", "Group 2"), each = length(x))
        )

        p <- ggplot(df, aes(x = x, y = y, fill = group, color = group)) +
          geom_line(linewidth = 1.5) +
          geom_area(alpha = 0.3, position = "identity") +
          scale_fill_manual(
            values = c(stats_colors$primary, stats_colors$secondary)
          ) +
          scale_color_manual(
            values = c(stats_colors$primary, stats_colors$secondary)
          ) +
          labs(
            x = "Value",
            y = "Density",
            fill = NULL,
            color = NULL
          ) +
          theme(legend.position = "top")
      }

      to_card_plotly(p, tooltip = c("x", "y"))
    })

    # Output: T-distribution plot ----
    output$t_dist_plot <- renderPlotly({
      results <- ttest_results()

      x <- seq(-5, 5, length.out = 500)
      y <- dt(x, results$df)

      df_data <- data.frame(x = x, y = y)

      # Create plot
      p <- ggplot(df_data, aes(x = x, y = y)) +
        geom_line(linewidth = 1.2)

      # Add rejection regions based on alternative hypothesis
      if (input$alternative == "two.sided") {
        crit_lower <- qt(input$alpha / 2, results$df)
        crit_upper <- qt(1 - input$alpha / 2, results$df)

        # Plot reject / accept regions
        p <- p +
          annotate(
            "rect",
            xmin = crit_lower,
            xmax = crit_upper,
            ymin = 0,
            ymax = max(y) * 1.05,
            fill = stats_colors$accept_region,
            alpha = 0.2
          ) +
          annotate(
            "rect",
            xmin = -5,
            xmax = crit_lower,
            ymin = 0,
            ymax = max(y) * 1.05,
            fill = stats_colors$reject_region,
            alpha = 0.2
          ) +
          annotate(
            "rect",
            xmin = crit_upper,
            xmax = 5,
            ymin = 0,
            ymax = max(y) * 1.05,
            fill = stats_colors$reject_region,
            alpha = 0.2
          )

        # Critical value lines
        p <- p +
          geom_vline(
            xintercept = crit_lower,
            linetype = "dotted",
            alpha = 0.5
          ) +
          geom_vline(xintercept = crit_upper, linetype = "dotted", alpha = 0.5)
      } else if (input$alternative == "greater") {
        crit_upper <- qt(1 - input$alpha, results$df)

        # Left region
        p <- p +
          annotate(
            "rect",
            xmin = min(x),
            xmax = crit_upper,
            ymin = 0,
            ymax = max(y) * 1.05,
            fill = stats_colors$accept_region,
            alpha = 0.2
          ) +
          annotate(
            "rect",
            xmin = crit_upper,
            xmax = 5,
            ymin = 0,
            ymax = max(y) * 1.05,
            fill = stats_colors$reject_region,
            alpha = 0.2
          )

        p <- p +
          geom_vline(xintercept = crit_upper, linetype = "dotted", alpha = 0.5)
      } else {
        crit_lower <- qt(input$alpha, results$df)

        # Right region
        p <- p +
          annotate(
            "rect",
            xmin = crit_lower,
            xmax = max(x),
            ymin = 0,
            ymax = max(y) * 1.05,
            fill = stats_colors$accept_region,
            alpha = 0.2
          ) +
          annotate(
            "rect",
            xmin = min(x),
            xmax = crit_lower,
            ymin = 0,
            ymax = max(y) * 1.05,
            fill = stats_colors$reject_region,
            alpha = 0.2
          )

        p <- p +
          geom_vline(xintercept = crit_lower, linetype = "dotted", alpha = 0.5)
      }

      # Add t-statistic line
      p <- p +
        geom_vline(
          xintercept = results$t_stat,
          color = if (results$significant) {
            stats_colors$danger
          } else {
            stats_colors$success
          },
          linetype = "dashed",
          linewidth = 1.2
        ) +
        annotate(
          "text",
          x = results$t_stat,
          y = max(y) * 0.9,
          label = sprintf("t = %.3f", results$t_stat),
          hjust = if (results$t_stat > 0) -0.1 else 1.1
        )

      p <- p +
        labs(
          x = "t-value",
          y = "Density"
        )

      to_card_plotly(p, showlegend = FALSE)
    })

    # Output: Results summary ----
    output$results_summary <- renderUI({
      results <- ttest_results()

      tagList(
        h5(
          if (results$significant) {
            tags$span(
              icon("check-circle"),
              "Significant Result",
              style = paste0("color:", stats_colors$danger)
            )
          } else {
            tags$span(
              icon("times-circle"),
              "Not Significant",
              style = paste0("color:", stats_colors$null_hypothesis)
            )
          }
        ),
        hr(),
        tags$table(
          class = "table table-sm metric-table",
          tags$tr(
            tags$td(tags$strong("t-statistic:")),
            tags$td(sprintf("%.4f", results$t_stat))
          ),
          tags$tr(
            tags$td(tags$strong("Degrees of freedom:")),
            tags$td(sprintf("%.1f", results$df))
          ),
          tags$tr(
            tags$td(tags$strong("p-value:")),
            tags$td(
              sprintf("%.4f", results$p_value),
              if (results$significant) {
                tags$span(" *", style = paste0("color:", stats_colors$danger))
              }
            )
          ),
          tags$tr(
            tags$td(tags$strong("Cohen's d:")),
            tags$td(sprintf("%.3f", results$cohens_d))
          ),
          tags$tr(
            tags$td(tags$strong("Effect size:")),
            tags$td(
              if (abs(results$cohens_d) < 0.2) {
                "Negligible"
              } else if (abs(results$cohens_d) < 0.5) {
                "Small"
              } else if (abs(results$cohens_d) < 0.8) {
                "Medium"
              } else {
                "Large"
              }
            )
          )
        ),
        if (results$significant) {
          tags$p(
            class = "text-muted small",
            "* Significant at α = ",
            input$alpha
          )
        }
      )
    })

    # Output: Interpretation ----
    output$interpretation <- renderUI({
      results <- ttest_results()

      interpretation <- if (results$significant) {
        sprintf(
          "The test is statistically significant (p = %.4f < α = %.3f). 
          We reject the null hypothesis. There is sufficient evidence to suggest 
          a difference between the groups. The effect size (Cohen's d = %.3f) is %s.",
          results$p_value,
          input$alpha,
          results$cohens_d,
          if (abs(results$cohens_d) < 0.2) {
            "negligible"
          } else if (abs(results$cohens_d) < 0.5) {
            "small"
          } else if (abs(results$cohens_d) < 0.8) {
            "medium"
          } else {
            "large"
          }
        )
      } else {
        sprintf(
          "The test is not statistically significant (p = %.4f ≥ α = %.3f). 
          We fail to reject the null hypothesis. There is insufficient evidence 
          to suggest a difference between the groups.",
          results$p_value,
          input$alpha
        )
      }

      tagList(
        p(interpretation),
        hr(),
        h6("What This Means:"),
        tags$ul(
          tags$li(
            tags$strong("T-statistic: "),
            "Measures how many standard errors the means are apart. Larger absolute values indicate greater separation."
          ),
          tags$li(
            tags$strong("P-value: "),
            "Probability of observing this result (or more extreme) if the null hypothesis were true."
          ),
          tags$li(
            tags$strong("Effect size: "),
            "Standardized measure of the magnitude of difference, independent of sample size."
          )
        )
      )
    })
  })
}
