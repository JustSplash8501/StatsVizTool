# modules/power_module.R
# Power analysis visualization and exploration module

# UI ----
power_ui <- function(id) {
  ns <- NS(id)

  layout_sidebar(
    sidebar = sidebar(
      title = "Power Analysis Parameters",
      width = 300,

      # Test type
      selectInput(
        ns("test_type"),
        "Test Type:",
        choices = c(
          "Two Sample T-Test" = "two.sample",
          "One Sample T-Test" = "one.sample",
          "Paired T-Test" = "paired"
        ),
        selected = "two.sample"
      ),

      hr(),

      h5("Solve For:"),
      radioButtons(
        ns("solve_for"),
        NULL,
        choices = c(
          "Sample Size (n)" = "n",
          "Effect Size (d)" = "d",
          "Power (1-β)" = "power",
          "Significance (α)" = "alpha"
        ),
        selected = "n"
      ),

      hr(),

      # Effect size
      conditionalPanel(
        condition = "input.solve_for != 'd'",
        ns = ns,
        sliderInput(
          ns("effect_size"),
          "Effect Size (Cohen's d):",
          min = 0.1,
          max = 2.0,
          value = 0.5,
          step = 0.05
        ),
        tags$small(
          class = "text-muted",
          "Small: 0.2 | Medium: 0.5 | Large: 0.8"
        )
      ),

      # Sample size
      conditionalPanel(
        condition = "input.solve_for != 'n'",
        ns = ns,
        sliderInput(
          ns("sample_size"),
          "Sample Size (per group):",
          min = 5,
          max = 500,
          value = 50,
          step = 5
        )
      ),

      # Power
      conditionalPanel(
        condition = "input.solve_for != 'power'",
        ns = ns,
        sliderInput(
          ns("power"),
          "Power (1-β):",
          min = 0.50,
          max = 0.99,
          value = 0.80,
          step = 0.01
        )
      ),

      # Alpha
      conditionalPanel(
        condition = "input.solve_for != 'alpha'",
        ns = ns,
        sliderInput(
          ns("alpha"),
          "Significance Level (α):",
          min = 0.001,
          max = 0.10,
          value = 0.05,
          step = 0.001
        )
      ),

      hr(),

      # Alternative hypothesis
      radioButtons(
        ns("alternative"),
        "Alternative Hypothesis:",
        choices = c(
          "Two-tailed" = "two.sided",
          "One-tailed" = "greater"
        ),
        selected = "two.sided"
      )
    ),

    # Main panel
    layout_columns(
      col_widths = c(12, 6, 6),

      # Distribution visualization
      card(
        card_header("Statistical Power Visualization"),
        card_body(
          plotlyOutput(ns("power_viz"), height = "400px")
        )
      ),

      # Results
      card(
        card_header("Calculated Result"),
        card_body(
          uiOutput(ns("result_display"))
        )
      ),

      # Power curve
      card(
        card_header("Power Curve"),
        card_body(
          plotlyOutput(ns("power_curve"), height = "350px")
        )
      ),

      # Interpretation and guidance
      card(
        full_screen = TRUE,
        card_header("Interpretation & Guidance"),
        card_body(
          uiOutput(ns("interpretation"))
        )
      )
    )
  )
}

# Server ----
power_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Reactive: Calculate power analysis result ----
    power_result <- reactive({
      test_type <- switch(
        input$test_type,
        "two.sample" = "two.sample",
        "one.sample" = "one.sample",
        "paired" = "paired"
      )

      alternative <- input$alternative

      result <- tryCatch(
        {
          if (input$solve_for == "n") {
            # Solve for sample size
            pwr_result <- pwr.t.test(
              d = input$effect_size,
              power = input$power,
              sig.level = input$alpha,
              type = test_type,
              alternative = alternative
            )
            list(
              parameter = "Sample Size",
              value = ceiling(pwr_result$n),
              unit = "per group",
              d = input$effect_size,
              n = ceiling(pwr_result$n),
              power = input$power,
              alpha = input$alpha
            )
          } else if (input$solve_for == "d") {
            # Solve for effect size
            pwr_result <- pwr.t.test(
              n = input$sample_size,
              power = input$power,
              sig.level = input$alpha,
              type = test_type,
              alternative = alternative
            )
            list(
              parameter = "Effect Size",
              value = pwr_result$d,
              unit = "(Cohen's d)",
              d = pwr_result$d,
              n = input$sample_size,
              power = input$power,
              alpha = input$alpha
            )
          } else if (input$solve_for == "power") {
            # Solve for power
            pwr_result <- pwr.t.test(
              n = input$sample_size,
              d = input$effect_size,
              sig.level = input$alpha,
              type = test_type,
              alternative = alternative
            )
            list(
              parameter = "Power",
              value = pwr_result$power,
              unit = "(1-β)",
              d = input$effect_size,
              n = input$sample_size,
              power = pwr_result$power,
              alpha = input$alpha
            )
          } else {
            # solve for alpha
            # Solve for alpha
            pwr_result <- pwr.t.test(
              n = input$sample_size,
              d = input$effect_size,
              power = input$power,
              type = test_type,
              alternative = alternative
            )
            list(
              parameter = "Significance Level",
              value = pwr_result$sig.level,
              unit = "(α)",
              d = input$effect_size,
              n = input$sample_size,
              power = input$power,
              alpha = pwr_result$sig.level
            )
          }
        },
        error = function(e) {
          list(
            parameter = "Error",
            value = NA,
            unit = "",
            error_msg = "Cannot solve with given parameters"
          )
        }
      )

      result
    })

    # Output: Result display ----
    output$result_display <- renderUI({
      result <- power_result()

      if (!is.null(result$error_msg)) {
        return(
          div(
            class = "alert alert-warning",
            icon("exclamation-triangle"),
            result$error_msg
          )
        )
      }

      tagList(
        div(
          style = "text-align: center; padding: 20px;",
          h3(
            style = paste0("color: ", stats_colors$primary),
            result$parameter
          ),
          h1(
            style = paste0(
              "color: ",
              stats_colors$secondary,
              "; font-size: 3em;"
            ),
            if (result$parameter == "Sample Size") {
              as.character(result$value)
            } else {
              sprintf("%.4f", result$value)
            }
          ),
          p(
            style = "color: gray; font-size: 1.2em;",
            result$unit
          )
        ),
        hr(),
        tags$table(
          class = "table table-sm",
          tags$tr(
            tags$td(tags$strong("Effect Size (d):")),
            tags$td(sprintf("%.3f", result$d))
          ),
          tags$tr(
            tags$td(tags$strong("Sample Size (n):")),
            tags$td(as.character(result$n))
          ),
          tags$tr(
            tags$td(tags$strong("Power (1-β):")),
            tags$td(sprintf("%.3f", result$power))
          ),
          tags$tr(
            tags$td(tags$strong("Significance (α):")),
            tags$td(sprintf("%.3f", result$alpha))
          )
        )
      )
    })

    # Output: Power visualization ----
    output$power_viz <- renderPlotly({
      result <- power_result()

      if (!is.null(result$error_msg)) {
        return(ggplotly(ggplot() + theme_void()))
      }

      # Create distributions for null and alternative hypotheses
      x <- seq(-4, 4 + result$d, length.out = 500)

      # Null distribution (centered at 0)
      y_null <- dnorm(x, mean = 0, sd = 1)

      # Alternative distribution (centered at effect size)
      y_alt <- dnorm(x, mean = result$d, sd = 1)

      # Critical value
      critical_value <- qnorm(1 - result$alpha / 2) # Two-tailed

      df <- data.frame(
        x = rep(x, 2),
        y = c(y_null, y_alt),
        distribution = rep(
          c("Null Hypothesis", "Alternative Hypothesis"),
          each = length(x)
        )
      )

      # Determine rejection regions
      alpha_region <- x >= critical_value | x <= -critical_value
      beta_region <- x > -critical_value & x < critical_value & x > result$d / 2
      power_region <- (x >= critical_value) & (x <= max(x))

      p <- ggplot() +
        # Acceptance/Fail to reject region - full height rectangle
        annotate(
          "rect",
          xmin = min(x),
          xmax = critical_value,
          ymin = 0,
          ymax = max(c(y_null, y_alt)) * 1.05,
          fill = stats_colors$accept_region,
          alpha = 0.2
        ) +
        # Null distribution
        geom_line(
          data = df[df$distribution == "Null Hypothesis", ],
          aes(x = x, y = y),
          color = stats_colors$null_hypothesis,
          size = 1.5
        ) +
        # Alternative distribution
        geom_line(
          data = df[df$distribution == "Alternative Hypothesis", ],
          aes(x = x, y = y),
          color = stats_colors$alternative,
          size = 1.5
        ) +
        # Type II error region (area under alternative in acceptance region - BETA)
        geom_area(
          data = df[
            df$distribution == "Alternative Hypothesis" & !power_region,
          ],
          aes(x = x, y = y),
          fill = stats_colors$warning,
          alpha = 0.4
        ) +
        # Power region (area under alternative in rejection region)
        geom_area(
          data = df[
            df$distribution == "Alternative Hypothesis" & power_region,
          ],
          aes(x = x, y = y),
          fill = stats_colors$success,
          alpha = 0.5
        ) +
        # Critical value line
        geom_vline(
          xintercept = critical_value,
          linetype = "dashed",
          color = "black",
          size = 1
        ) +
        annotate(
          "text",
          x = critical_value,
          y = max(c(y_null, y_alt)) * 0.95,
          label = "Critical Value",
          angle = 90,
          vjust = -0.5,
          size = 3
        ) +
        # Labels
        annotate(
          "text",
          x = 0,
          y = max(y_null) * 0.5,
          label = "H₀",
          size = 6,
          color = stats_colors$null_hypothesis
        ) +
        annotate(
          "text",
          x = result$d,
          y = max(y_alt) * 0.5,
          label = "H₁",
          size = 6,
          color = stats_colors$alternative
        ) +
        annotate(
          "text",
          x = critical_value - 0.5,
          y = max(y_alt) * 0.3,
          label = sprintf("β = %.2f\n(Type II Error)", 1 - result$power),
          color = stats_colors$warning,
          size = 3.5
        ) +
        annotate(
          "text",
          x = critical_value + 0.5,
          y = max(y_alt) * 0.3,
          label = sprintf("Power = %.2f", result$power),
          color = stats_colors$success,
          size = 4
        ) +
        labs(
          title = "Null vs. Alternative Hypothesis",
          subtitle = "Showing Type I Error (α) and Power (1-β)",
          x = "Standardized Effect",
          y = "Density"
        ) +
        theme(legend.position = "none")

      ggplotly(p, tooltip = c("x", "y"))
    })

    # Output: Power curve ----
    output$power_curve <- renderPlotly({
      result <- power_result()

      if (!is.null(result$error_msg)) {
        return(ggplotly(ggplot() + theme_void()))
      }

      # Vary the parameter that's NOT being solved for
      if (input$solve_for == "n") {
        # Show how power changes with sample size
        n_range <- seq(5, 500, by = 5)
        power_values <- sapply(n_range, function(n) {
          pwr.t.test(
            n = n,
            d = result$d,
            sig.level = result$alpha,
            type = switch(
              input$test_type,
              "two.sample" = "two.sample",
              "one.sample" = "one.sample",
              "paired" = "paired"
            ),
            alternative = input$alternative
          )$power
        })

        df <- data.frame(x = n_range, y = power_values)
        x_lab <- "Sample Size (n)"
        current_x <- result$n
      } else if (input$solve_for == "d") {
        # Show how power changes with effect size
        d_range <- seq(0.1, 2, by = 0.05)
        power_values <- sapply(d_range, function(d) {
          pwr.t.test(
            n = result$n,
            d = d,
            sig.level = result$alpha,
            type = switch(
              input$test_type,
              "two.sample" = "two.sample",
              "one.sample" = "one.sample",
              "paired" = "paired"
            ),
            alternative = input$alternative
          )$power
        })

        df <- data.frame(x = d_range, y = power_values)
        x_lab <- "Effect Size (Cohen's d)"
        current_x <- result$d
      } else {
        # Show how effect size changes with sample size
        n_range <- seq(5, 500, by = 5)
        d_values <- sapply(n_range, function(n) {
          pwr.t.test(
            n = n,
            power = result$power,
            sig.level = result$alpha,
            type = switch(
              input$test_type,
              "two.sample" = "two.sample",
              "one.sample" = "one.sample",
              "paired" = "paired"
            ),
            alternative = input$alternative
          )$d
        })

        df <- data.frame(x = n_range, y = d_values)
        x_lab <- "Sample Size (n)"
        current_x <- result$n
      }

      p <- ggplot(df, aes(x = x, y = y)) +
        geom_line(color = stats_colors$primary, size = 1.5) +
        geom_point(
          x = current_x,
          y = df$y[which.min(abs(df$x - current_x))],
          color = stats_colors$danger,
          size = 4
        ) +
        geom_hline(
          yintercept = 0.8,
          linetype = "dashed",
          color = stats_colors$success,
          alpha = 0.5
        ) +
        labs(
          title = if (input$solve_for %in% c("n", "d")) {
            "Power Curve"
          } else {
            "Effect Size Requirements"
          },
          x = x_lab,
          y = if (input$solve_for %in% c("n", "d")) {
            "Statistical Power"
          } else {
            "Required Effect Size"
          }
        )

      ggplotly(p)
    })

    # Output: Interpretation ----
    output$interpretation <- renderUI({
      result <- power_result()

      if (!is.null(result$error_msg)) {
        return(div(class = "alert alert-warning", result$error_msg))
      }

      tagList(
        h5("What These Results Mean:"),
        p(
          sprintf(
            "With an effect size of %.3f, sample size of %d per group, and significance level of %.3f, 
            your study will have %.1f%% power to detect a true effect.",
            result$d,
            result$n,
            result$alpha,
            result$power * 100
          )
        ),

        if (result$power < 0.8) {
          div(
            class = "alert alert-warning",
            icon("exclamation-triangle"),
            strong(" Low Power Warning: "),
            sprintf(
              "Your power (%.1f%%) is below the conventional threshold of 80%%. 
              Consider increasing your sample size or accepting a larger effect size.",
              result$power * 100
            )
          )
        } else {
          div(
            class = "alert alert-success",
            icon("check-circle"),
            strong(" Adequate Power: "),
            sprintf(
              "Your power (%.1f%%) meets or exceeds the conventional 80%% threshold.",
              result$power * 100
            )
          )
        },

        hr(),

        h5("Key Concepts:"),
        tags$ul(
          tags$li(
            tags$strong("Power (1-β): "),
            "Probability of correctly rejecting the null hypothesis when it's false. 
            Higher power means you're more likely to detect a real effect."
          ),
          tags$li(
            tags$strong("Effect Size (d): "),
            "Standardized measure of the magnitude of difference. 
            Cohen's conventions: 0.2 = small, 0.5 = medium, 0.8 = large."
          ),
          tags$li(
            tags$strong("Sample Size (n): "),
            "Number of observations per group. Larger samples increase power but cost more."
          ),
          tags$li(
            tags$strong("Significance (α): "),
            "Probability of Type I error (false positive). 
            Typically set at 0.05."
          )
        ),

        hr(),

        h5("Practical Guidance:"),
        tags$ul(
          tags$li("Aim for at least 80% power in your studies"),
          tags$li("Smaller effect sizes require larger sample sizes to detect"),
          tags$li("Doubling your sample size doesn't double your power"),
          tags$li(
            "Consider the cost-benefit tradeoff of additional participants"
          )
        )
      )
    })
  })
}
