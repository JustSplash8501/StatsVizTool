# utils/calculation_functions.R
# Statistical calculation functions

#' Calculate Cohen's d effect size
#'
#' @param mean1 Mean of group 1
#' @param mean2 Mean of group 2
#' @param sd1 Standard deviation of group 1
#' @param sd2 Standard deviation of group 2
#' @param n1 Sample size of group 1
#' @param n2 Sample size of group 2
#' @param pooled Logical, whether to use pooled SD (default TRUE)
#' @return Cohen's d value
calculate_cohens_d <- function(mean1, mean2, sd1, sd2, n1, n2, pooled = TRUE) {
  if (pooled && !is.null(n1) && !is.null(n2)) {
    # Pooled standard deviation
    pooled_sd <- sqrt(((n1 - 1) * sd1^2 + (n2 - 1) * sd2^2) / (n1 + n2 - 2))
    d <- (mean1 - mean2) / pooled_sd
  } else {
    # Average standard deviation
    avg_sd <- sqrt((sd1^2 + sd2^2) / 2)
    d <- (mean1 - mean2) / avg_sd
  }

  return(d)
}

#' Interpret Cohen's d magnitude
#'
#' @param d Cohen's d value
#' @return Character string describing magnitude
interpret_cohens_d <- function(d) {
  abs_d <- abs(d)

  if (abs_d < 0.2) {
    "negligible"
  } else if (abs_d < 0.5) {
    "small"
  } else if (abs_d < 0.8) {
    "medium"
  } else {
    "large"
  }
}

#' Calculate independent samples t-test
#'
#' @param mean1 Mean of group 1
#' @param mean2 Mean of group 2
#' @param sd1 Standard deviation of group 1
#' @param sd2 Standard deviation of group 2
#' @param n1 Sample size of group 1
#' @param n2 Sample size of group 2
#' @param alpha Significance level
#' @param alternative Type of alternative hypothesis
#' @return List with test results
calculate_independent_ttest <- function(
  mean1,
  mean2,
  sd1,
  sd2,
  n1,
  n2,
  alpha = 0.05,
  alternative = "two.sided"
) {
  # Standard error
  se <- sqrt((sd1^2 / n1) + (sd2^2 / n2))

  # T-statistic
  t_stat <- (mean1 - mean2) / se

  # Degrees of freedom (Welch's approximation)
  df <- ((sd1^2 / n1 + sd2^2 / n2)^2) /
    ((sd1^2 / n1)^2 / (n1 - 1) + (sd2^2 / n2)^2 / (n2 - 1))

  # P-value
  p_value <- calculate_p_value(t_stat, df, alternative)

  # Cohen's d
  cohens_d <- calculate_cohens_d(mean1, mean2, sd1, sd2, n1, n2)

  # Confidence interval
  if (alternative == "two.sided") {
    t_crit <- qt(1 - alpha / 2, df)
    ci_lower <- (mean1 - mean2) - t_crit * se
    ci_upper <- (mean1 - mean2) + t_crit * se
  } else {
    ci_lower <- -Inf
    ci_upper <- Inf
  }

  list(
    t_stat = t_stat,
    df = df,
    p_value = p_value,
    cohens_d = cohens_d,
    mean_diff = mean1 - mean2,
    se = se,
    ci_lower = ci_lower,
    ci_upper = ci_upper,
    significant = p_value < alpha
  )
}

#' Calculate one-sample t-test
#'
#' @param sample_mean Sample mean
#' @param population_mean Population mean to test against
#' @param sd Sample standard deviation
#' @param n Sample size
#' @param alpha Significance level
#' @param alternative Type of alternative hypothesis
#' @return List with test results
calculate_one_sample_ttest <- function(
  sample_mean,
  population_mean,
  sd,
  n,
  alpha = 0.05,
  alternative = "two.sided"
) {
  # Standard error
  se <- sd / sqrt(n)

  # T-statistic
  t_stat <- (sample_mean - population_mean) / se

  # Degrees of freedom
  df <- n - 1

  # P-value
  p_value <- calculate_p_value(t_stat, df, alternative)

  # Cohen's d
  cohens_d <- (sample_mean - population_mean) / sd

  list(
    t_stat = t_stat,
    df = df,
    p_value = p_value,
    cohens_d = cohens_d,
    mean_diff = sample_mean - population_mean,
    se = se,
    significant = p_value < alpha
  )
}

#' Calculate p-value from t-statistic
#'
#' @param t_stat T-statistic
#' @param df Degrees of freedom
#' @param alternative Type of alternative hypothesis
#' @return P-value
calculate_p_value <- function(t_stat, df, alternative = "two.sided") {
  if (alternative == "two.sided") {
    p_value <- 2 * pt(-abs(t_stat), df)
  } else if (alternative == "greater") {
    p_value <- pt(t_stat, df, lower.tail = FALSE)
  } else {
    # less
    p_value <- pt(t_stat, df, lower.tail = TRUE)
  }

  return(p_value)
}

#' Calculate power for t-test
#'
#' @param n Sample size per group
#' @param d Effect size (Cohen's d)
#' @param alpha Significance level
#' @param type Type of t-test
#' @param alternative Type of alternative hypothesis
#' @return Power value
calculate_power <- function(
  n,
  d,
  alpha = 0.05,
  type = "two.sample",
  alternative = "two.sided"
) {
  result <- pwr.t.test(
    n = n,
    d = d,
    sig.level = alpha,
    type = type,
    alternative = alternative
  )

  return(result$power)
}

#' Calculate required sample size for desired power
#'
#' @param d Effect size (Cohen's d)
#' @param power Desired power
#' @param alpha Significance level
#' @param type Type of t-test
#' @param alternative Type of alternative hypothesis
#' @return Required sample size (per group)
calculate_sample_size <- function(
  d,
  power = 0.80,
  alpha = 0.05,
  type = "two.sample",
  alternative = "two.sided"
) {
  result <- pwr.t.test(
    d = d,
    power = power,
    sig.level = alpha,
    type = type,
    alternative = alternative
  )

  return(ceiling(result$n))
}

#' Calculate probability of superiority from Cohen's d
#'
#' @param d Cohen's d value
#' @return Probability that random observation from group 2 > group 1
calculate_prob_superiority <- function(d) {
  pnorm(d / sqrt(2))
}

#' Calculate distribution overlap coefficient
#'
#' @param d Cohen's d value
#' @return Overlap coefficient (proportion of overlap)
calculate_overlap <- function(d) {
  2 * pnorm(-abs(d) / 2)
}

#' Calculate U3 statistic (percentile standing)
#'
#' @param d Cohen's d value
#' @return Percentile of group 2 mean in group 1 distribution
calculate_u3 <- function(d) {
  pnorm(d)
}

#' Calculate confidence interval for Cohen's d
#'
#' @param d Cohen's d value
#' @param n1 Sample size group 1
#' @param n2 Sample size group 2
#' @param conf_level Confidence level (default 0.95)
#' @return List with lower and upper CI bounds
calculate_d_confidence_interval <- function(d, n1, n2, conf_level = 0.95) {
  # Calculate non-centrality parameter
  ncp <- d * sqrt((n1 * n2) / (n1 + n2))

  # Calculate SE of d
  se_d <- sqrt((n1 + n2) / (n1 * n2) + d^2 / (2 * (n1 + n2)))

  # Calculate CI
  z_crit <- qnorm((1 + conf_level) / 2)
  ci_lower <- d - z_crit * se_d
  ci_upper <- d + z_crit * se_d

  list(
    lower = ci_lower,
    upper = ci_upper,
    se = se_d
  )
}

#' Calculate minimum detectable effect size
#'
#' @param n Sample size per group
#' @param power Desired power
#' @param alpha Significance level
#' @param type Type of t-test
#' @param alternative Type of alternative hypothesis
#' @return Minimum detectable Cohen's d
calculate_mdes <- function(
  n,
  power = 0.80,
  alpha = 0.05,
  type = "two.sample",
  alternative = "two.sided"
) {
  result <- pwr.t.test(
    n = n,
    power = power,
    sig.level = alpha,
    type = type,
    alternative = alternative
  )

  return(result$d)
}

#' Calculate critical t-value
#'
#' @param df Degrees of freedom
#' @param alpha Significance level
#' @param alternative Type of alternative hypothesis
#' @return Critical t-value(s)
calculate_critical_t <- function(df, alpha = 0.05, alternative = "two.sided") {
  if (alternative == "two.sided") {
    c(qt(alpha / 2, df), qt(1 - alpha / 2, df))
  } else if (alternative == "greater") {
    qt(1 - alpha, df)
  } else {
    qt(alpha, df)
  }
}

#' Simulate power through Monte Carlo
#'
#' @param n Sample size per group
#' @param d Effect size
#' @param alpha Significance level
#' @param n_sims Number of simulations
#' @param sd Standard deviation (default 1)
#' @return Simulated power estimate
simulate_power <- function(n, d, alpha = 0.05, n_sims = 10000, sd = 1) {
  significant_count <- 0

  for (i in 1:n_sims) {
    # Generate data
    group1 <- rnorm(n, mean = 0, sd = sd)
    group2 <- rnorm(n, mean = d * sd, sd = sd)

    # Perform t-test
    test_result <- t.test(group1, group2)

    # Check if significant
    if (test_result$p.value < alpha) {
      significant_count <- significant_count + 1
    }
  }

  return(significant_count / n_sims)
}

#' Calculate effect size from t-statistic
#'
#' @param t_stat T-statistic
#' @param n1 Sample size group 1
#' @param n2 Sample size group 2
#' @return Cohen's d
t_to_d <- function(t_stat, n1, n2) {
  t_stat * sqrt((n1 + n2) / (n1 * n2))
}

#' Calculate effect size from F-statistic
#'
#' @param f_stat F-statistic
#' @param df1 Numerator degrees of freedom
#' @param df2 Denominator degrees of freedom
#' @return Cohen's d
f_to_d <- function(f_stat, df1, df2) {
  2 * sqrt(f_stat / df2)
}

#' Calculate Hedges' g (bias-corrected Cohen's d)
#'
#' @param d Cohen's d
#' @param n1 Sample size group 1
#' @param n2 Sample size group 2
#' @return Hedges' g
cohens_d_to_hedges_g <- function(d, n1, n2) {
  # Correction factor
  j <- 1 - (3 / (4 * (n1 + n2 - 2) - 1))

  g <- d * j
  return(g)
}
