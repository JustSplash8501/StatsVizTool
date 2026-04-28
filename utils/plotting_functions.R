# utils/plotting_functions.R
# Shared plotting functions and themes

#' Create a standard normal distribution plot
#'
#' @param mean Mean of the distribution
#' @param sd Standard deviation
#' @param fill Fill color
#' @param alpha Transparency level
#' @return ggplot object
plot_normal_dist <- function(
  mean = 0,
  sd = 1,
  fill = stats_colors$primary,
  alpha = 0.3
) {
  x <- seq(mean - 4 * sd, mean + 4 * sd, length.out = 300)
  y <- dnorm(x, mean, sd)

  df <- data.frame(x = x, y = y)

  ggplot(df, aes(x = x, y = y)) +
    geom_line(color = fill, linewidth = 1.5) +
    geom_area(fill = fill, alpha = alpha)
}

#' Add rejection region shading to a plot
#'
#' @param p ggplot object
#' @param critical_values Vector of critical values
#' @param df_values Data frame with x and y values
#' @param fill Fill color for rejection region
#' @return Modified ggplot object
add_rejection_region <- function(
  p,
  critical_values,
  df_values,
  fill = stats_colors$reject_region
) {
  if (length(critical_values) == 1) {
    # One-tailed test
    reject_region <- df_values$x >= critical_values[1]
  } else {
    # Two-tailed test
    reject_region <- df_values$x <= critical_values[1] |
      df_values$x >= critical_values[2]
  }

  p +
    geom_area(
      data = df_values[reject_region, ],
      aes(x = x, y = y),
      fill = fill,
      alpha = 0.4,
      inherit.aes = FALSE
    )
}

#' Plot overlapping distributions
#'
#' @param mean1 Mean of first distribution
#' @param mean2 Mean of second distribution
#' @param sd1 SD of first distribution
#' @param sd2 SD of second distribution
#' @param labels Vector of group labels
#' @param colors Vector of colors for each group
#' @return ggplot object
plot_two_distributions <- function(
  mean1,
  mean2,
  sd1,
  sd2,
  labels = c("Group 1", "Group 2"),
  colors = c(stats_colors$primary, stats_colors$secondary)
) {
  x_min <- min(mean1 - 4 * sd1, mean2 - 4 * sd2)
  x_max <- max(mean1 + 4 * sd1, mean2 + 4 * sd2)
  x <- seq(x_min, x_max, length.out = 300)

  df <- data.frame(
    x = rep(x, 2),
    y = c(dnorm(x, mean1, sd1), dnorm(x, mean2, sd2)),
    group = rep(labels, each = length(x))
  )

  ggplot(df, aes(x = x, y = y, color = group, fill = group)) +
    geom_line(linewidth = 1.5) +
    geom_area(alpha = 0.3, position = "identity") +
    scale_color_manual(values = colors) +
    scale_fill_manual(values = colors) +
    labs(color = NULL, fill = NULL) +
    theme(legend.position = "top")
}

#' Plot t-distribution with critical values
#'
#' @param df Degrees of freedom
#' @param alpha Significance level
#' @param alternative Type of test ("two.sided", "greater", "less")
#' @param t_stat Observed t-statistic (optional)
#' @return ggplot object
plot_t_distribution <- function(
  df,
  alpha = 0.05,
  alternative = "two.sided",
  t_stat = NULL
) {
  x <- seq(-5, 5, length.out = 500)
  y <- dt(x, df)

  df_data <- data.frame(x = x, y = y)

  # Calculate critical values
  if (alternative == "two.sided") {
    crit_lower <- qt(alpha / 2, df)
    crit_upper <- qt(1 - alpha / 2, df)
    reject_region <- x <= crit_lower | x >= crit_upper
  } else if (alternative == "greater") {
    crit_upper <- qt(1 - alpha, df)
    reject_region <- x >= crit_upper
  } else {
    crit_lower <- qt(alpha, df)
    reject_region <- x <= crit_lower
  }

  p <- ggplot(df_data, aes(x = x, y = y)) +
    geom_line(linewidth = 1.2) +
    geom_area(
      data = df_data[reject_region, ],
      fill = stats_colors$reject_region,
      alpha = 0.4
    )

  # Add observed t-statistic if provided
  if (!is.null(t_stat)) {
    significant <- if (alternative == "two.sided") {
      abs(t_stat) >= abs(crit_upper)
    } else if (alternative == "greater") {
      t_stat >= crit_upper
    } else {
      t_stat <= crit_lower
    }

    p <- p +
      geom_vline(
        xintercept = t_stat,
        color = if (significant) stats_colors$danger else stats_colors$success,
        linetype = "dashed",
        linewidth = 1.2
      )
  }

  p +
    labs(
      x = "t-value",
      y = "Density",
      title = "T-Distribution",
      subtitle = sprintf("df = %.0f, α = %.3f", df, alpha)
    )
}

#' Plot power curve
#'
#' @param x_values Vector of x values (e.g., sample sizes or effect sizes)
#' @param y_values Vector of corresponding power values
#' @param x_label X-axis label
#' @param current_x Current x value to highlight
#' @param power_threshold Power threshold line (default 0.8)
#' @return ggplot object
plot_power_curve <- function(
  x_values,
  y_values,
  x_label = "Sample Size",
  current_x = NULL,
  power_threshold = 0.8
) {
  df <- data.frame(x = x_values, y = y_values)

  p <- ggplot(df, aes(x = x, y = y)) +
    geom_line(color = stats_colors$primary, linewidth = 1.5) +
    geom_hline(
      yintercept = power_threshold,
      linetype = "dashed",
      color = stats_colors$success,
      alpha = 0.5
    ) +
    annotate(
      "text",
      x = max(x_values) * 0.9,
      y = power_threshold,
      label = sprintf("Target Power = %.0f%%", power_threshold * 100),
      vjust = -0.5,
      color = stats_colors$success
    )

  # Highlight current point if provided
  if (!is.null(current_x)) {
    current_y <- y_values[which.min(abs(x_values - current_x))]
    p <- p +
      geom_point(
        x = current_x,
        y = current_y,
        color = stats_colors$danger,
        size = 4
      )
  }

  p +
    labs(
      x = x_label,
      y = "Statistical Power",
      title = "Power Analysis Curve"
    ) +
    scale_y_continuous(labels = scales::percent_format())
}

#' Create a bar plot for effect size metrics
#'
#' @param metrics_df Data frame with columns: metric, value, category
#' @return ggplot object
plot_effect_metrics <- function(metrics_df) {
  ggplot(metrics_df, aes(x = metric, y = value, fill = category)) +
    geom_col(width = 0.7) +
    geom_text(
      aes(label = sprintf("%.1f%%", value)),
      vjust = -0.5,
      size = 5,
      fontface = "bold"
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
      x = NULL,
      y = "Percentage (%)",
      title = "Effect Size Metrics"
    ) +
    theme(
      legend.position = "none",
      axis.text.x = element_text(angle = 45, hjust = 1)
    ) +
    ylim(0, 110)
}

#' Add confidence interval ribbon to a plot
#'
#' @param p ggplot object
#' @param x Vector of x values
#' @param y_lower Vector of lower CI bounds
#' @param y_upper Vector of upper CI bounds
#' @param fill Fill color
#' @return Modified ggplot object
add_confidence_ribbon <- function(
  p,
  x,
  y_lower,
  y_upper,
  fill = stats_colors$secondary
) {
  ci_df <- data.frame(x = x, ymin = y_lower, ymax = y_upper)

  p +
    geom_ribbon(
      data = ci_df,
      aes(x = x, ymin = ymin, ymax = ymax),
      fill = fill,
      alpha = 0.2,
      inherit.aes = FALSE
    )
}

#' Create a density plot with shaded regions
#'
#' @param x Vector of x values
#' @param density Vector of density values
#' @param shade_regions List of regions to shade (each with min, max, color)
#' @return ggplot object
plot_density_with_regions <- function(x, density, shade_regions = NULL) {
  df <- data.frame(x = x, y = density)

  p <- ggplot(df, aes(x = x, y = y)) +
    geom_line(linewidth = 1.2)

  # Add shaded regions if provided
  if (!is.null(shade_regions)) {
    for (region in shade_regions) {
      region_data <- df[df$x >= region$min & df$x <= region$max, ]
      p <- p +
        geom_area(
          data = region_data,
          fill = region$color,
          alpha = 0.4
        )
    }
  }

  p + labs(x = "Value", y = "Density")
}

#' Format p-value for display
#'
#' @param p_value Numeric p-value
#' @return Formatted string
format_p_value <- function(p_value) {
  if (p_value < 0.001) {
    "< 0.001"
  } else if (p_value < 0.01) {
    sprintf("= %.3f", p_value)
  } else {
    sprintf("= %.3f", p_value)
  }
}

#' Create significance stars based on p-value
#'
#' @param p_value Numeric p-value
#' @return String with significance stars
get_significance_stars <- function(p_value) {
  if (p_value < 0.001) {
    "***"
  } else if (p_value < 0.01) {
    "**"
  } else if (p_value < 0.05) {
    "*"
  } else {
    "ns"
  }
}

#' Create a styled info box
#'
#' @param title Box title
#' @param value Main value to display
#' @param subtitle Subtitle text
#' @param color Background color
#' @return HTML div
create_info_box <- function(
  title,
  value,
  subtitle = NULL,
  color = stats_colors$primary
) {
  div(
    style = sprintf(
      "text-align: center; padding: 20px; background-color: %s; 
       color: white; border-radius: 8px; margin: 10px 0;",
      color
    ),
    h4(title, style = "margin: 0;"),
    h2(value, style = "margin: 10px 0; font-size: 2.5em;"),
    if (!is.null(subtitle)) p(subtitle, style = "margin: 0; opacity: 0.9;")
  )
}

#' Apply consistent Plotly layout for Shiny cards
#'
#' @param p ggplot object
#' @param tooltip Plotly tooltip fields
#' @param showlegend Logical, whether to show the legend
#' @return Plotly object
to_card_plotly <- function(p, tooltip = NULL, showlegend = TRUE) {
  plotly::layout(
    ggplotly(p, tooltip = tooltip),
    legend = list(orientation = "h", x = 0, y = -0.18),
    margin = list(l = 56, r = 16, t = 16, b = 56),
    showlegend = showlegend
  )
}
