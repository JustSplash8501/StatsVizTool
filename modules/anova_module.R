# modules/anova_module.R
# ANOVA visualization and exploration module

# UI ----
anova_ui <- function(id) {
  ns <- NS(id)
  
  layout_sidebar(
    sidebar = sidebar(
      title = "ANOVA Parameters",
      width = 300,
      
      # Number of groups
      sliderInput(
        ns("n_groups"),
        "Number of Groups:",
        min = 3,
        max = 6,
        value = 3,
        step = 1
      ),
      
      hr(),
      
      # Group parameters (dynamic based on n_groups)
      h5("Group Parameters"),
      uiOutput(ns("group_controls")),
      
      hr(),
      
      # Common parameters
      sliderInput(
        ns("common_sd"),
        "Common Standard Deviation:",
        min = 5,
        max = 30,
        value = 15,
        step = 1
      ),
      
      sliderInput(
        ns("sample_size"),
        "Sample Size per Group:",
        min = 10,
        max = 100,
        value = 30,
        step = 5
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
      
      hr(),
      
      # Post-hoc options
      checkboxInput(
        ns("show_posthoc"),
        "Show Post-hoc Comparisons",
        value = FALSE
      )
    ),
    
    # Main panel
    layout_columns(
      col_widths = c(12, 6, 6, 12),
      
      # Group distributions
      card(
        card_header("Group Distributions"),
        card_body(
          plotlyOutput(ns("dist_plot"), height = "400px")
        )
      ),
      
      # F-distribution
      card(
        card_header("F-Distribution & Test Statistic"),
        card_body(
          plotlyOutput(ns("f_dist_plot"), height = "350px")
        )
      ),
      
      # ANOVA results
      card(
        card_header("ANOVA Results"),
        card_body(
          uiOutput(ns("anova_table"))
        )
      ),
      
      # Post-hoc comparisons (conditional)
      conditionalPanel(
        condition = "input.show_posthoc",
        ns = ns,
        card(
          card_header("Post-hoc Pairwise Comparisons"),
          card_body(
            plotlyOutput(ns("posthoc_plot"), height = "300px"),
            hr(),
            uiOutput(ns("posthoc_table"))
          )
        )
      ),
      
      # Interpretation
      card(
        full_screen = TRUE,
        card_header("Interpretation & Effect Size"),
        card_body(
          uiOutput(ns("interpretation"))
        )
      )
    )
  )
}

# Server ----
anova_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    # Reactive: Group means (dynamic based on n_groups) ----
    group_means <- reactive({
      req(input$n_groups)

      means <- vapply(
        seq_len(input$n_groups),
        function(i) {
          req(input[[paste0("mean_", i)]])
          input[[paste0("mean_", i)]]
        },
        numeric(1)
      )

      means
    })
    
    # Output: Dynamic group controls ----
    output$group_controls <- renderUI({
      n <- input$n_groups
      
      controls <- lapply(1:n, function(i) {
        tagList(
          sliderInput(
            session$ns(paste0("mean_", i)),
            paste0("Group ", i, " Mean:"),
            min = 0,
            max = 100,
            value = 50 + (i - 1) * 5,  # Stagger initial values
            step = 1
          )
        )
      })
      
      do.call(tagList, controls)
    })
    
    # Reactive: Calculate ANOVA results ----
    anova_results <- reactive({
      req(group_means())
      
      means <- group_means()
      n <- input$sample_size
      k <- input$n_groups
      sd <- input$common_sd
      
      # Grand mean
      grand_mean <- mean(means)
      
      # Between-group sum of squares
      ss_between <- n * sum((means - grand_mean)^2)
      df_between <- k - 1
      ms_between <- ss_between / df_between
      
      # Within-group sum of squares
      ss_within <- k * n * sd^2
      df_within <- k * (n - 1)
      ms_within <- ss_within / df_within
      
      # Total
      ss_total <- ss_between + ss_within
      df_total <- k * n - 1
      
      # F-statistic
      f_stat <- ms_between / ms_within
      
      # P-value
      p_value <- pf(f_stat, df_between, df_within, lower.tail = FALSE)
      
      # Effect size - Eta-squared
      eta_squared <- ss_between / ss_total
      
      # Omega-squared (less biased)
      omega_squared <- (ss_between - df_between * ms_within) / 
                       (ss_total + ms_within)
      
      list(
        means = means,
        grand_mean = grand_mean,
        ss_between = ss_between,
        ss_within = ss_within,
        ss_total = ss_total,
        df_between = df_between,
        df_within = df_within,
        df_total = df_total,
        ms_between = ms_between,
        ms_within = ms_within,
        f_stat = f_stat,
        p_value = p_value,
        eta_squared = eta_squared,
        omega_squared = omega_squared,
        significant = p_value < input$alpha
      )
    })
    
    # Output: Distribution plot ----
    output$dist_plot <- renderPlotly({
      results <- anova_results()
      means <- results$means
      k <- input$n_groups
      sd <- input$common_sd
      
      # Create x range
      x_min <- min(means) - 4 * sd
      x_max <- max(means) + 4 * sd
      x <- seq(x_min, x_max, length.out = 300)
      
      # Create data frame for all groups
      df_list <- lapply(1:k, function(i) {
        data.frame(
          x = x,
          y = dnorm(x, means[i], sd),
          group = paste0("Group ", i)
        )
      })
      
      df <- do.call(rbind, df_list)
      
      # Color palette
      colors <- colorRampPalette(c(stats_colors$primary, stats_colors$secondary, 
                                   stats_colors$warning))(k)
      
      p <- ggplot(df, aes(x = x, y = y, color = group, fill = group)) +
        geom_line(size = 1.2) +
        geom_area(alpha = 0.2, position = "identity") +
        scale_color_manual(values = colors) +
        scale_fill_manual(values = colors) +
        geom_vline(xintercept = results$grand_mean, 
                   linetype = "dashed", 
                   color = "black", 
                   size = 1) +
        annotate("text", 
                 x = results$grand_mean, 
                 y = max(df$y) * 0.95,
                 label = sprintf("Grand Mean = %.1f", results$grand_mean),
                 hjust = -0.1) +
        labs(
          title = "Group Distributions",
          subtitle = sprintf("%d groups, n = %d per group", k, input$sample_size),
          x = "Value",
          y = "Density",
          color = NULL,
          fill = NULL
        ) +
        theme(legend.position = "top")
      
      ggplotly(p, tooltip = c("x", "y", "group"))
    })
    
    # Output: F-distribution plot ----
    output$f_dist_plot <- renderPlotly({
      results <- anova_results()
      
      x <- seq(0, max(results$f_stat * 1.5, 6), length.out = 500)
      y <- df(x, results$df_between, results$df_within)
      
      df_data <- data.frame(x = x, y = y)
      
      # Critical F-value
      f_crit <- qf(1 - input$alpha, results$df_between, results$df_within)
      
      p <- ggplot(df_data, aes(x = x, y = y)) +
        geom_line(size = 1.2) +
        # Fail to reject region (left of critical value) - GREEN
        annotate("rect",
                 xmin = 0,
                 xmax = f_crit,
                 ymin = 0,
                 ymax = max(y) * 1.05,
                 fill = "#27AE60",
                 alpha = 0.3) +
        # Rejection region (right of critical value) - RED
        annotate("rect",
                 xmin = f_crit,
                 xmax = max(x),
                 ymin = 0,
                 ymax = max(y) * 1.05,
                 fill = "#E74C3C",
                 alpha = 0.3) +
        # Critical value line
        geom_vline(xintercept = f_crit, 
                   linetype = "dashed", 
                   alpha = 0.6) +
        # Observed F-statistic
        geom_vline(xintercept = results$f_stat,
                   color = if(results$significant) stats_colors$danger else stats_colors$success,
                   linetype = "dashed",
                   size = 1.2) +
        annotate("text",
                 x = results$f_stat,
                 y = max(y) * 0.9,
                 label = sprintf("F = %.3f", results$f_stat),
                 hjust = if(results$f_stat > f_crit) -0.1 else 1.1) +
        labs(
          title = "F-Distribution",
          subtitle = sprintf("df = (%d, %d)", results$df_between, results$df_within),
          x = "F-value",
          y = "Density"
        )
      
      ggplotly(p)
    })
    
    # Output: ANOVA table ----
    output$anova_table <- renderUI({
      results <- anova_results()
      
      tagList(
        h5(
          if(results$significant) {
            tags$span(icon("check-circle"), "Significant Result", 
                      style = paste0("color:", stats_colors$danger))
          } else {
            tags$span(icon("times-circle"), "Not Significant", 
                      style = paste0("color:", stats_colors$null_hypothesis))
          }
        ),
        hr(),
        tags$table(
          class = "table table-sm",
          tags$thead(
            tags$tr(
              tags$th("Source"),
              tags$th("SS"),
              tags$th("df"),
              tags$th("MS"),
              tags$th("F"),
              tags$th("p-value")
            )
          ),
          tags$tbody(
            tags$tr(
              tags$td("Between Groups"),
              tags$td(sprintf("%.2f", results$ss_between)),
              tags$td(sprintf("%d", results$df_between)),
              tags$td(sprintf("%.2f", results$ms_between)),
              tags$td(sprintf("%.3f", results$f_stat)),
              tags$td(
                sprintf("%.4f", results$p_value),
                if(results$significant) {
                  tags$span(" *", style = paste0("color:", stats_colors$danger))
                }
              )
            ),
            tags$tr(
              tags$td("Within Groups"),
              tags$td(sprintf("%.2f", results$ss_within)),
              tags$td(sprintf("%d", results$df_within)),
              tags$td(sprintf("%.2f", results$ms_within)),
              tags$td(""),
              tags$td("")
            ),
            tags$tr(
              tags$td(tags$strong("Total")),
              tags$td(tags$strong(sprintf("%.2f", results$ss_total))),
              tags$td(tags$strong(sprintf("%d", results$df_total))),
              tags$td(""),
              tags$td(""),
              tags$td("")
            )
          )
        ),
        hr(),
        tags$table(
          class = "table table-sm",
          tags$tr(
            tags$td(tags$strong("Eta-squared (η²):")),
            tags$td(sprintf("%.4f (%.1f%% of variance)", 
                           results$eta_squared, 
                           results$eta_squared * 100))
          ),
          tags$tr(
            tags$td(tags$strong("Omega-squared (ω²):")),
            tags$td(sprintf("%.4f", results$omega_squared))
          )
        ),
        if(results$significant) {
          tags$p(
            class = "text-muted small",
            "* Significant at α = ", input$alpha
          )
        }
      )
    })
    
    # Output: Post-hoc plot ----
    output$posthoc_plot <- renderPlotly({
      req(input$show_posthoc)
      
      results <- anova_results()
      means <- results$means
      k <- input$n_groups
      n <- input$sample_size
      sd <- input$common_sd
      
      # Standard error for comparisons
      se <- sqrt(2 * results$ms_within / n)
      
      # Critical value for Tukey HSD
      q_crit <- qtukey(1 - input$alpha, k, results$df_within)
      hsd <- q_crit * se / sqrt(2)
      
      # Create comparison plot
      df_means <- data.frame(
        group = paste0("Group ", 1:k),
        mean = means,
        lower = means - hsd,
        upper = means + hsd
      )
      
      p <- ggplot(df_means, aes(x = group, y = mean)) +
        geom_point(size = 4, color = stats_colors$primary) +
        geom_errorbar(aes(ymin = lower, ymax = upper), 
                      width = 0.2, 
                      color = stats_colors$primary) +
        geom_hline(yintercept = results$grand_mean, 
                   linetype = "dashed", 
                   color = "gray50") +
        labs(
          title = "Group Means with 95% Tukey HSD Intervals",
          x = "Group",
          y = "Mean"
        )
      
      ggplotly(p)
    })
    
    # Output: Post-hoc table ----
    output$posthoc_table <- renderUI({
      req(input$show_posthoc)
      
      results <- anova_results()
      means <- results$means
      k <- input$n_groups
      n <- input$sample_size
      
      # Calculate all pairwise comparisons
      comparisons <- list()
      idx <- 1
      
      for (i in 1:(k-1)) {
        for (j in (i+1):k) {
          diff <- means[j] - means[i]
          
          # Tukey HSD test
          se <- sqrt(results$ms_within / n)
          q_stat <- abs(diff) / se
          p_adj <- ptukey(q_stat * sqrt(2), k, results$df_within, lower.tail = FALSE)
          
          comparisons[[idx]] <- list(
            pair = sprintf("Group %d vs Group %d", i, j),
            diff = diff,
            p_value = p_adj,
            significant = p_adj < input$alpha
          )
          idx <- idx + 1
        }
      }
      
      # Create table
      rows <- lapply(comparisons, function(comp) {
        tags$tr(
          tags$td(comp$pair),
          tags$td(sprintf("%.2f", comp$diff)),
          tags$td(
            sprintf("%.4f", comp$p_value),
            if(comp$significant) {
              tags$span(" *", style = paste0("color:", stats_colors$danger))
            }
          )
        )
      })
      
      tags$table(
        class = "table table-sm",
        tags$thead(
          tags$tr(
            tags$th("Comparison"),
            tags$th("Mean Difference"),
            tags$th("Adjusted p-value")
          )
        ),
        tags$tbody(rows)
      )
    })
    
    # Output: Interpretation ----
    output$interpretation <- renderUI({
      results <- anova_results()
      
      # Interpret eta-squared
      effect_interp <- if (results$eta_squared < 0.01) {
        "negligible"
      } else if (results$eta_squared < 0.06) {
        "small"
      } else if (results$eta_squared < 0.14) {
        "medium"
      } else {
        "large"
      }
      
      interpretation <- if(results$significant) {
        sprintf(
          "The ANOVA is statistically significant (F(%d, %d) = %.3f, p = %.4f < α = %.3f). 
          We reject the null hypothesis that all group means are equal. There is sufficient 
          evidence to suggest that at least one group differs from the others. 
          
          The effect size (η² = %.4f) is %s, indicating that %.1f%% of the variance in 
          the outcome is explained by group membership.",
          results$df_between,
          results$df_within,
          results$f_stat,
          results$p_value,
          input$alpha,
          results$eta_squared,
          effect_interp,
          results$eta_squared * 100
        )
      } else {
        sprintf(
          "The ANOVA is not statistically significant (F(%d, %d) = %.3f, p = %.4f ≥ α = %.3f). 
          We fail to reject the null hypothesis. There is insufficient evidence to conclude 
          that the group means differ.",
          results$df_between,
          results$df_within,
          results$f_stat,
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
            tags$strong("F-statistic: "),
            "Ratio of between-group variance to within-group variance. Larger values 
            indicate greater separation between groups."
          ),
          tags$li(
            tags$strong("P-value: "),
            "Probability of observing this much variation between groups if all population 
            means were truly equal."
          ),
          tags$li(
            tags$strong("Eta-squared (η²): "),
            "Proportion of total variance explained by group membership. Similar to R² in regression."
          ),
          tags$li(
            tags$strong("Omega-squared (ω²): "),
            "Less biased estimate of effect size, especially with small samples."
          )
        ),
        if(results$significant && !input$show_posthoc) {
          div(
            class = "alert alert-info",
            icon("info-circle"),
            " Since the overall ANOVA is significant, consider enabling post-hoc comparisons 
            to determine which specific groups differ from each other."
          )
        }
      )
    })
  })
}
