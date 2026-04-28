# modules/clt_module.R
# Central Limit Theorem simulation module

# UI ----
clt_ui <- function(id) {
  ns <- NS(id)

  layout_sidebar(
    sidebar = sidebar(
      title = "CLT Parameters",
      width = 300,

      selectInput(
        ns("distribution"),
        "Parent Distribution:",
        choices = c(
          "Right-skewed (Exponential)" = "exponential",
          "Uniform" = "uniform",
          "Normal" = "normal",
          "Binary (Bernoulli)" = "bernoulli"
        ),
        selected = "exponential"
      ),

      sliderInput(
        ns("sample_size"),
        "Sample Size per Sample:",
        min = 1,
        max = 100,
        value = 10,
        step = 1
      ),

      sliderInput(
        ns("n_samples"),
        "Number of Repeated Samples:",
        min = 100,
        max = 5000,
        value = 1000,
        step = 100
      ),

      conditionalPanel(
        condition = "input.distribution == 'bernoulli'",
        ns = ns,
        sliderInput(
          ns("bernoulli_p"),
          "Probability of Success:",
          min = 0.05,
          max = 0.95,
          value = 0.30,
          step = 0.05
        )
      ),

      hr(),

      checkboxInput(
        ns("show_normal_overlay"),
        "Show Normal Approximation",
        value = TRUE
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
      col_widths = c(6, 6, 5, 7),

      card(
        card_header("Parent Distribution"),
        card_body(
          plotlyOutput(ns("population_plot"), height = "360px")
        )
      ),

      card(
        card_header("Sampling Distribution of the Mean"),
        card_body(
          plotlyOutput(ns("sampling_plot"), height = "360px")
        )
      ),

      card(
        card_header("Simulation Summary"),
        card_body(
          uiOutput(ns("summary_table"))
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
clt_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    draw_parent <- function(n) {
      if (input$distribution == "exponential") {
        rexp(n, rate = 1)
      } else if (input$distribution == "uniform") {
        runif(n, min = 0, max = 1)
      } else if (input$distribution == "normal") {
        rnorm(n, mean = 0, sd = 1)
      } else {
        rbinom(n, size = 1, prob = input$bernoulli_p)
      }
    }

    theoretical_values <- reactive({
      if (input$distribution == "exponential") {
        list(mean = 1, sd = 1, label = "Exponential")
      } else if (input$distribution == "uniform") {
        list(mean = 0.5, sd = sqrt(1 / 12), label = "Uniform")
      } else if (input$distribution == "normal") {
        list(mean = 0, sd = 1, label = "Normal")
      } else {
        p <- input$bernoulli_p
        list(mean = p, sd = sqrt(p * (1 - p)), label = "Bernoulli")
      }
    })

    simulation <- reactive({
      req(input$sample_size, input$n_samples, input$seed)
      set.seed(input$seed)

      parent_sample <- draw_parent(10000)
      sample_means <- replicate(
        input$n_samples,
        mean(draw_parent(input$sample_size))
      )

      list(
        parent = parent_sample,
        means = sample_means
      )
    })

    output$population_plot <- renderPlotly({
      sim <- simulation()
      theory <- theoretical_values()
      df <- data.frame(value = sim$parent)

      binwidth <- if (input$distribution == "bernoulli") {
        0.10
      } else {
        NULL
      }

      p <- ggplot(df, aes(x = value)) +
        geom_histogram(
          aes(y = after_stat(density)),
          bins = if (is.null(binwidth)) 40 else NULL,
          binwidth = binwidth,
          fill = stats_colors$secondary,
          color = "white",
          alpha = 0.75
        ) +
        geom_vline(
          xintercept = theory$mean,
          color = stats_colors$danger,
          linewidth = 1.1,
          linetype = "dashed"
        ) +
        labs(
          x = "Value",
          y = "Density"
        )

      to_card_plotly(p, tooltip = c("value"), showlegend = FALSE)
    })

    output$sampling_plot <- renderPlotly({
      sim <- simulation()
      theory <- theoretical_values()
      sample_mean_sd <- theory$sd / sqrt(input$sample_size)
      df <- data.frame(mean = sim$means)

      p <- ggplot(df, aes(x = mean)) +
        geom_histogram(
          aes(y = after_stat(density)),
          bins = 40,
          fill = stats_colors$success,
          color = "white",
          alpha = 0.75
        ) +
        geom_vline(
          xintercept = theory$mean,
          color = stats_colors$danger,
          linewidth = 1.1,
          linetype = "dashed"
        )

      if (input$show_normal_overlay && sample_mean_sd > 0) {
        x_min <- min(sim$means)
        x_max <- max(sim$means)
        normal_df <- data.frame(
          x = seq(x_min, x_max, length.out = 300)
        )
        normal_df$y <- dnorm(
          normal_df$x,
          mean = theory$mean,
          sd = sample_mean_sd
        )

        p <- p +
          geom_line(
            data = normal_df,
            aes(x = x, y = y),
            color = stats_colors$primary,
            linewidth = 1.2,
            inherit.aes = FALSE
          )
      }

      p <- p +
        labs(
          x = "Sample Mean",
          y = "Density"
        )

      to_card_plotly(p, tooltip = c("mean"), showlegend = FALSE)
    })

    output$summary_table <- renderUI({
      sim <- simulation()
      theory <- theoretical_values()
      empirical_mean <- mean(sim$means)
      empirical_se <- sd(sim$means)
      theoretical_se <- theory$sd / sqrt(input$sample_size)

      tagList(
        tags$table(
          class = "table table-sm metric-table",
          tags$tr(
            tags$td(tags$strong("Parent Mean:")),
            tags$td(sprintf("%.3f", theory$mean))
          ),
          tags$tr(
            tags$td(tags$strong("Mean of Sample Means:")),
            tags$td(sprintf("%.3f", empirical_mean))
          ),
          tags$tr(
            tags$td(tags$strong("Theoretical SE:")),
            tags$td(sprintf("%.3f", theoretical_se))
          ),
          tags$tr(
            tags$td(tags$strong("Simulated SE:")),
            tags$td(sprintf("%.3f", empirical_se))
          )
        ),
        hr(),
        p(
          class = "text-muted",
          sprintf(
            "%d repeated samples of size %d from a %s parent distribution.",
            input$n_samples,
            input$sample_size,
            theory$label
          )
        )
      )
    })

    output$interpretation <- renderUI({
      theory <- theoretical_values()

      tagList(
        p(
          sprintf(
            "The Central Limit Theorem says that the distribution of sample means tends to become more normal as sample size increases, even when the parent distribution is not normal. The center should stay near the parent mean of %.3f.",
            theory$mean
          )
        ),
        tags$ul(
          tags$li(
            tags$strong("Sample size controls spread: "),
            "larger samples make the sampling distribution narrower."
          ),
          tags$li(
            tags$strong("Repeated samples reveal the pattern: "),
            "each dot of the histogram is one sample mean, not one raw observation."
          ),
          tags$li(
            tags$strong("Normal approximation: "),
            "the overlay shows the theoretical normal curve using the parent mean and standard error."
          )
        )
      )
    })
  })
}
