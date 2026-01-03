# modules/effect_size_module.R
# Effect size visualization and exploration module

# UI ----
effect_size_ui <- function(id) {
  ns <- NS(id)

  layout_sidebar(
    sidebar = sidebar(
      title = "Effect Size Parameters",
      width = 300,

      # Effect size selector
      sliderInput(
        ns("cohens_d"),
        "Cohen's d:",
        min = 0,
        max = 2,
        value = 0.5,
        step = 0.05
      ),

      # Quick buttons for standard effect sizes
      div(
        style = "margin-bottom: 20px;",
        actionButton(
          ns("set_small"),
          "Small (0.2)",
          class = "btn-sm",
          style = "margin: 2px;"
        ),
        actionButton(
          ns("set_medium"),
          "Medium (0.5)",
          class = "btn-sm",
          style = "margin: 2px;"
        ),
        actionButton(
          ns("set_large"),
          "Large (0.8)",
          class = "btn-sm",
          style = "margin: 2px;"
        )
      ),

      hr(),

      # Distribution parameters
      h5("Distribution Parameters"),
      sliderInput(
        ns("mean1"),
        "Group 1 Mean:",
        min = 0,
        max = 100,
        value = 50,
        step = 1
      ),

      sliderInput(
        ns("sd"),
        "Standard Deviation (both groups):",
        min = 5,
        max = 30,
        value = 15,
        step = 1
      ),

      # Calculate Group 2 mean based on effect size
      uiOutput(ns("mean2_display")),

      hr(),

      # Sample size for demonstrations
      sliderInput(
        ns("sample_size"),
        "Sample Size (for visualization):",
        min = 20,
        max = 200,
        value = 50,
        step = 10
      ),

      hr(),

      # Show/hide options
      checkboxInput(
        ns("show_overlap"),
        "Highlight Overlap",
        value = TRUE
      ),

      checkboxInput(
        ns("show_percentiles"),
        "Show Percentiles",
        value = FALSE
      )
    ),

    # Main panel
    layout_columns(
      col_widths = c(12, 6, 6),

      # Main distribution comparison
      card(
        card_header("Distribution Comparison"),
        card_body(
          plotlyOutput(ns("dist_plot"), height = "400px")
        )
      ),

      # Effect size interpretation
      card(
        card_header("Effect Size Interpretation"),
        card_body(
          uiOutput(ns("effect_interpretation"))
        )
      ),

      # Overlap visualization
      card(
        card_header("Distribution Overlap"),
        card_body(
          plotlyOutput(ns("overlap_plot"), height = "350px")
        )
      ),

      # Practical examples and metrics
      card(
        full_screen = TRUE,
        card_header("Understanding Effect Sizes"),
        card_body(
          uiOutput(ns("practical_examples"))
        )
      )
    )
  )
}

# Server ----
effect_size_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Observe quick-set buttons ----
    observeEvent(input$set_small, {
      updateSliderInput(session, "cohens_d", value = 0.2)
    })

    observeEvent(input$set_medium, {
      updateSliderInput(session, "cohens_d", value = 0.5)
    })

    observeEvent(input$set_large, {
      updateSliderInput(session, "cohens_d", value = 0.8)
    })

    # Reactive: Calculate mean2 based on effect size ----
    mean2 <- reactive({
      input$mean1 + (input$cohens_d * input$sd)
    })

    # Output: Display calculated mean2 ----
    output$mean2_display <- renderUI({
      div(
        style = "padding: 10px; background-color: #f8f9fa; border-radius: 5px;",
        p(
          tags$strong("Group 2 Mean: "),
          sprintf("%.2f", mean2()),
          style = "margin: 0;"
        ),
        tags$small(
          class = "text-muted",
          "(Calculated from effect size)"
        )
      )
    })

    # Reactive: Calculate overlap statistics ----
    overlap_stats <- reactive({
      m1 <- input$mean1
      m2 <- mean2()
      sd <- input$sd

      # Calculate probability of superiority
      prob_superiority <- pnorm(input$cohens_d / sqrt(2))

      # Calculate overlap coefficient (common language effect size)
      overlap <- 2 * pnorm(-abs(input$cohens_d) / 2)

      # Calculate percent of non-overlap
      non_overlap <- 1 - overlap

      # U3 (percent of Group 1 below mean of Group 2)
      u3 <- pnorm(input$cohens_d)

      list(
        prob_superiority = prob_superiority,
        overlap = overlap,
        non_overlap = non_overlap,
        u3 = u3
      )
    })

    # Output: Distribution plot ----
    output$dist_plot <- renderPlotly({
      m1 <- input$mean1
      m2 <- mean2()
      sd <- input$sd

      # Create x range
      x_min <- min(m1, m2) - 4 * sd
      x_max <- max(m1, m2) + 4 * sd
      x <- seq(x_min, x_max, length.out = 500)

      # Calculate densities
      y1 <- dnorm(x, m1, sd)
      y2 <- dnorm(x, m2, sd)

      # Create data frame
      df <- data.frame(
        x = rep(x, 2),
        y = c(y1, y2),
        group = rep(c("Group 1", "Group 2"), each = length(x))
      )

      # Base plot
      p <- ggplot(df, aes(x = x, y = y, color = group, fill = group)) +
        geom_line(size = 1.5) +
        geom_area(alpha = 0.3, position = "identity") +
        scale_color_manual(
          values = c(stats_colors$primary, stats_colors$secondary)
        ) +
        scale_fill_manual(
          values = c(stats_colors$primary, stats_colors$secondary)
        )

      # Add overlap shading if requested
      if (input$show_overlap) {
        # Calculate overlap region
        overlap_y <- pmin(y1, y2)
        overlap_df <- data.frame(x = x, y = overlap_y)

        p <- p +
          geom_area(
            data = overlap_df,
            aes(x = x, y = y),
            fill = stats_colors$warning,
            alpha = 0.4,
            inherit.aes = FALSE
          ) +
          annotate(
            "text",
            x = (m1 + m2) / 2,
            y = max(overlap_y) * 0.5,
            label = sprintf("Overlap:\n%.1f%%", overlap_stats()$overlap * 100),
            size = 4,
            color = stats_colors$warning
          )
      }

      # Add mean lines
      p <- p +
        geom_vline(
          xintercept = m1,
          color = stats_colors$primary,
          linetype = "dashed",
          alpha = 0.7
        ) +
        geom_vline(
          xintercept = m2,
          color = stats_colors$secondary,
          linetype = "dashed",
          alpha = 0.7
        )

      # Add percentile markers if requested
      if (input$show_percentiles) {
        percentiles <- c(0.25, 0.50, 0.75)
        p1_vals <- qnorm(percentiles, m1, sd)
        p2_vals <- qnorm(percentiles, m2, sd)

        for (i in seq_along(percentiles)) {
          p <- p +
            geom_vline(
              xintercept = p1_vals[i],
              color = stats_colors$primary,
              linetype = "dotted",
              alpha = 0.5
            ) +
            geom_vline(
              xintercept = p2_vals[i],
              color = stats_colors$secondary,
              linetype = "dotted",
              alpha = 0.5
            )
        }
      }

      p <- p +
        labs(
          title = sprintf("Effect Size: d = %.3f", input$cohens_d),
          subtitle = sprintf("Group 1 (M=%.1f) vs Group 2 (M=%.1f)", m1, m2),
          x = "Value",
          y = "Density",
          color = NULL,
          fill = NULL
        ) +
        theme(legend.position = "top")

      ggplotly(p, tooltip = c("x", "y"))
    })

    # Output: Effect interpretation ----
    output$effect_interpretation <- renderUI({
      d <- input$cohens_d
      stats <- overlap_stats()

      # Determine effect size category
      category <- if (d < 0.2) {
        list(label = "Negligible", color = stats_colors$null_hypothesis)
      } else if (d < 0.5) {
        list(label = "Small", color = stats_colors$effect_small)
      } else if (d < 0.8) {
        list(label = "Medium", color = stats_colors$effect_medium)
      } else {
        list(label = "Large", color = stats_colors$effect_large)
      }

      tagList(
        div(
          style = "text-align: center; padding: 15px;",
          h4(
            style = paste0("color: ", category$color),
            category$label,
            " Effect Size"
          ),
          h2(
            style = paste0("color: ", stats_colors$primary),
            sprintf("d = %.3f", d)
          )
        ),
        hr(),
        tags$table(
          class = "table table-sm",
          tags$tr(
            tags$td(tags$strong("Cohen's d:")),
            tags$td(sprintf("%.3f", d))
          ),
          tags$tr(
            tags$td(tags$strong("Mean difference:")),
            tags$td(sprintf("%.2f", mean2() - input$mean1))
          ),
          tags$tr(
            tags$td(tags$strong("Probability of superiority:")),
            tags$td(sprintf("%.1f%%", stats$prob_superiority * 100))
          ),
          tags$tr(
            tags$td(tags$strong("Distribution overlap:")),
            tags$td(sprintf("%.1f%%", stats$overlap * 100))
          ),
          tags$tr(
            tags$td(tags$strong("U3 (percentile gain):")),
            tags$td(sprintf("%.1f%%", stats$u3 * 100))
          )
        ),
        tags$small(
          class = "text-muted",
          p(
            "Probability of superiority: chance that a random person from Group 2 scores higher than a random person from Group 1"
          ),
          p(
            "U3: percentile standing of average Group 2 member in Group 1 distribution"
          )
        )
      )
    })

    # Output: Overlap plot ----
    output$overlap_plot <- renderPlotly({
      stats <- overlap_stats()

      # Create visualization of different effect size metrics
      metrics <- data.frame(
        metric = c("Overlap", "Non-Overlap", "Prob. Superiority", "U3"),
        value = c(
          stats$overlap * 100,
          stats$non_overlap * 100,
          stats$prob_superiority * 100,
          stats$u3 * 100
        ),
        category = c("Overlap", "Non-Overlap", "Superiority", "Percentile")
      )

      p <- ggplot(metrics, aes(x = metric, y = value, fill = category)) +
        geom_col(width = 0.7) +
        geom_text(
          aes(label = sprintf("%.1f%%", value)),
          vjust = -0.5,
          size = 5
        ) +
        scale_fill_manual(
          values = c(
            "Overlap" = stats_colors$null_hypothesis,
            "Non-Overlap" = stats_colors$danger,
            "Superiority" = stats_colors$success,
            "Percentile" = stats_colors$secondary
          )
        ) +
        labs(
          title = "Effect Size Metrics",
          x = NULL,
          y = "Percentage (%)"
        ) +
        theme(
          legend.position = "none",
          axis.text.x = element_text(angle = 45, hjust = 1)
        ) +
        ylim(0, 100)

      ggplotly(p)
    })

    # Output: Practical examples ----
    output$practical_examples <- renderUI({
      d <- input$cohens_d
      stats <- overlap_stats()

      tagList(
        h5("What Does This Effect Size Mean in Practice?"),

        p(
          sprintf(
            "An effect size of d = %.3f means that the two group means are %.3f standard deviations apart.",
            d,
            d
          )
        ),

        h6("Real-World Interpretation:"),
        tags$ul(
          tags$li(
            sprintf(
              "If you randomly selected one person from each group, there's a %.1f%% chance 
              the person from Group 2 would score higher.",
              stats$prob_superiority * 100
            )
          ),
          tags$li(
            sprintf(
              "The average person in Group 2 scores at the %.1f percentile of Group 1's distribution.",
              stats$u3 * 100
            )
          ),
          tags$li(
            sprintf(
              "The distributions overlap by %.1f%%, meaning %.1f%% of the scores are distinct between groups.",
              stats$overlap * 100,
              stats$non_overlap * 100
            )
          )
        ),

        hr(),

        h6("Cohen's Benchmarks:"),
        tags$ul(
          tags$li(
            tags$strong("Small (d = 0.2): "),
            "Noticeable only through careful measurement. Example: 1-2 IQ points difference."
          ),
          tags$li(
            tags$strong("Medium (d = 0.5): "),
            "Large enough to be visible to the naked eye. Example: height difference between 15 and 16 year old girls."
          ),
          tags$li(
            tags$strong("Large (d = 0.8): "),
            "Grossly perceptible and obvious. Example: height difference between 13 and 18 year old girls."
          )
        ),

        hr(),

        h6("Important Considerations:"),
        tags$ul(
          tags$li(
            "Effect size is independent of sample size—it measures the magnitude of difference, 
            not statistical significance."
          ),
          tags$li(
            "A small effect size can be statistically significant with a large sample, 
            and a large effect size may not be significant with a small sample."
          ),
          tags$li(
            "Cohen's benchmarks (0.2, 0.5, 0.8) are general guidelines. 
            In your field, different standards may apply."
          ),
          tags$li(
            "Always consider practical significance alongside statistical significance. 
            A statistically significant small effect may not be practically meaningful."
          )
        )
      )
    })
  })
}
