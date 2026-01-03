# utils/interpretation_text.R
# Functions for generating plain-language interpretations

#' Generate interpretation for t-test results
#'
#' @param t_stat T-statistic
#' @param p_value P-value
#' @param alpha Significance level
#' @param cohens_d Effect size
#' @param test_type Type of t-test
#' @param alternative Alternative hypothesis type
#' @return Character string with interpretation
interpret_ttest <- function(
  t_stat,
  p_value,
  alpha,
  cohens_d,
  test_type = "independent",
  alternative = "two.sided"
) {
  # Determine significance
  is_significant <- p_value < alpha

  # Effect size interpretation
  abs_d <- abs(cohens_d)
  effect_magnitude <- if (abs_d < 0.2) {
    "negligible"
  } else if (abs_d < 0.5) {
    "small"
  } else if (abs_d < 0.8) {
    "medium"
  } else {
    "large"
  }

  # Direction
  direction <- if (t_stat > 0) "higher" else "lower"

  # Build interpretation
  if (is_significant) {
    interpretation <- sprintf(
      "The test is statistically significant (p %s, α = %.3f). 
      We reject the null hypothesis. There is sufficient evidence to suggest 
      that the groups differ. The effect size (Cohen's d = %.3f) is %s, 
      indicating a %s practical difference between groups.",
      format_p_value(p_value),
      alpha,
      cohens_d,
      effect_magnitude,
      effect_magnitude
    )
  } else {
    interpretation <- sprintf(
      "The test is not statistically significant (p %s, α = %.3f). 
      We fail to reject the null hypothesis. There is insufficient evidence 
      to conclude that the groups differ. Even though the effect size is %s 
      (d = %.3f), we cannot rule out that this difference occurred by chance.",
      format_p_value(p_value),
      alpha,
      effect_magnitude,
      cohens_d
    )
  }

  return(interpretation)
}

#' Generate interpretation for power analysis
#'
#' @param power Statistical power
#' @param n Sample size
#' @param d Effect size
#' @param alpha Significance level
#' @return Character string with interpretation
interpret_power <- function(power, n, d, alpha) {
  power_adequate <- power >= 0.80

  base_text <- sprintf(
    "With a sample size of %d per group and an effect size of %.3f, 
    your study will have %.1f%% power to detect a true effect at the α = %.3f level.",
    n,
    d,
    power * 100,
    alpha
  )

  if (power_adequate) {
    recommendation <- sprintf(
      " This meets the conventional 80%% power threshold, meaning you have a 
      %.1f%% chance of correctly detecting the effect if it truly exists.",
      power * 100
    )
  } else {
    # Calculate required n for 80% power
    required_n_result <- pwr.t.test(
      d = d,
      power = 0.80,
      sig.level = alpha,
      type = "two.sample",
      alternative = "two.sided"
    )
    required_n <- ceiling(required_n_result$n)

    recommendation <- sprintf(
      " This is below the conventional 80%% threshold. To achieve 80%% power 
      with this effect size, you would need approximately %d participants per group 
      (an increase of %d per group).",
      required_n,
      required_n - n
    )
  }

  paste0(base_text, recommendation)
}

#' Generate interpretation for effect size
#'
#' @param d Cohen's d
#' @param prob_superiority Probability of superiority
#' @param u3 U3 statistic
#' @param overlap Overlap coefficient
#' @return Character string with interpretation
interpret_effect_size <- function(d, prob_superiority, u3, overlap) {
  magnitude <- interpret_cohens_d(d)

  interpretation <- sprintf(
    "An effect size of d = %.3f is considered %s according to Cohen's conventions. 
    
    In practical terms:
    
    • If you randomly select one person from each group, there is a %.1f%% chance 
      that the person from the higher-scoring group will have a higher score.
    
    • The average person in the higher-scoring group performs at the %.1f percentile 
      of the lower-scoring group.
    
    • The two distributions overlap by %.1f%%, meaning %.1f%% of scores are distinct 
      between groups.
    
    This %s effect suggests that the difference between groups is %s in magnitude 
    and %s likely to be noticed in practical settings.",
    d,
    magnitude,
    prob_superiority * 100,
    u3 * 100,
    overlap * 100,
    (1 - overlap) * 100,
    magnitude,
    magnitude,
    if (abs(d) >= 0.8) {
      "very"
    } else if (abs(d) >= 0.5) {
      "moderately"
    } else {
      "not very"
    }
  )

  return(interpretation)
}

#' Generate recommendations for sample size
#'
#' @param current_n Current sample size
#' @param required_n Required sample size for adequate power
#' @param d Effect size
#' @param power Current power
#' @return Character string with recommendations
recommend_sample_size <- function(current_n, required_n, d, power) {
  if (current_n >= required_n) {
    recommendation <- sprintf(
      "Your current sample size of %d per group is adequate for detecting 
      an effect of d = %.3f with at least 80%% power. You currently have %.1f%% power.",
      current_n,
      d,
      power * 100
    )
  } else {
    difference <- required_n - current_n
    percent_increase <- (difference / current_n) * 100

    recommendation <- sprintf(
      "To achieve 80%% power for detecting an effect of d = %.3f, you need 
      approximately %d participants per group. This is %d more than your current 
      sample of %d (a %.0f%% increase). 
      
      With your current sample size, you only have %.1f%% power, meaning you have 
      a %.0f%% chance of missing a true effect (Type II error).",
      d,
      required_n,
      difference,
      current_n,
      percent_increase,
      power * 100,
      (1 - power) * 100
    )
  }

  return(recommendation)
}

#' Generate explanation of p-value
#'
#' @param p_value P-value
#' @param alpha Significance level
#' @return Character string explaining p-value
explain_p_value <- function(p_value, alpha = 0.05) {
  is_significant <- p_value < alpha

  explanation <- sprintf(
    "The p-value of %.4f represents the probability of observing results 
    at least as extreme as yours, assuming the null hypothesis is true. 
    
    %s
    
    Remember: A p-value does NOT tell you:
    • The probability that the null hypothesis is true
    • The size or importance of the effect
    • Whether your result is practically meaningful
    
    It only tells you how surprising your data would be if there were truly no effect.",
    p_value,
    if (is_significant) {
      sprintf(
        "Since p < %.3f, we consider this result statistically significant. 
        This means the observed difference would be quite unlikely (less than %.0f%% chance) 
        if the groups were truly identical.",
        alpha,
        alpha * 100
      )
    } else {
      sprintf(
        "Since p ≥ %.3f, we do not consider this result statistically significant. 
        This means we cannot confidently rule out that the observed difference 
        occurred by chance alone.",
        alpha
      )
    }
  )

  return(explanation)
}

#' Generate explanation of confidence interval
#'
#' @param ci_lower Lower bound of CI
#' @param ci_upper Upper bound of CI
#' @param conf_level Confidence level (e.g., 0.95)
#' @param parameter Parameter being estimated (e.g., "mean difference")
#' @return Character string explaining CI
explain_confidence_interval <- function(
  ci_lower,
  ci_upper,
  conf_level = 0.95,
  parameter = "mean difference"
) {
  contains_zero <- (ci_lower <= 0 && ci_upper >= 0)

  explanation <- sprintf(
    "The %.0f%% confidence interval for the %s is [%.3f, %.3f]. 
    
    This means we can be %.0f%% confident that the true %s in the population 
    falls somewhere within this range. 
    
    %s
    
    Remember: This is NOT saying there's a %.0f%% probability the true value 
    is in this interval. The true value either is or isn't in this specific interval. 
    Rather, if we repeated this study many times, about %.0f%% of the confidence 
    intervals we calculated would contain the true value.",
    conf_level * 100,
    parameter,
    ci_lower,
    ci_upper,
    conf_level * 100,
    parameter,
    if (contains_zero) {
      sprintf(
        "Since this interval includes zero, we cannot rule out that there is 
        no difference between groups at the %.0f%% confidence level.",
        conf_level * 100
      )
    } else {
      sprintf(
        "Since this interval does not include zero, we can be fairly confident 
        (%.0f%% confident) that there is a non-zero difference between groups.",
        conf_level * 100
      )
    },
    conf_level * 100,
    conf_level * 100
  )

  return(explanation)
}

#' Generate comparison of statistical vs practical significance
#'
#' @param p_value P-value
#' @param alpha Significance level
#' @param d Effect size
#' @param n Sample size
#' @return Character string comparing significance types
compare_significance_types <- function(p_value, alpha, d, n) {
  statistically_significant <- p_value < alpha
  practically_significant <- abs(d) >= 0.5 # Arbitrary threshold

  if (statistically_significant && practically_significant) {
    message <- sprintf(
      "Your result is both statistically significant (p < %.3f) and 
      practically significant (d = %.3f is medium or larger). This is ideal! 
      You have strong evidence for a meaningful difference.",
      alpha,
      d
    )
  } else if (statistically_significant && !practically_significant) {
    message <- sprintf(
      "Your result is statistically significant (p < %.3f) but the effect size 
      is small (d = %.3f). With a large sample size (n = %d), even tiny differences 
      can be statistically significant. Consider whether this small effect is 
      meaningful in your context.",
      alpha,
      d,
      n
    )
  } else if (!statistically_significant && practically_significant) {
    message <- sprintf(
      "Your result shows a potentially meaningful effect size (d = %.3f) but is 
      not statistically significant (p ≥ %.3f). This might indicate insufficient 
      statistical power. Consider increasing your sample size from n = %d to 
      detect this effect reliably.",
      d,
      alpha,
      n
    )
  } else {
    message <- sprintf(
      "Your result is neither statistically significant (p ≥ %.3f) nor shows 
      a substantial effect size (d = %.3f). There is little evidence for a 
      meaningful difference between groups.",
      alpha,
      d
    )
  }

  return(message)
}

#' Generate explanation of Type I and Type II errors
#'
#' @param alpha Type I error rate
#' @param power Statistical power
#' @return Character string explaining error types
explain_errors <- function(alpha = 0.05, power = 0.80) {
  beta <- 1 - power

  explanation <- sprintf(
    "Understanding Type I and Type II Errors:
    
    TYPE I ERROR (False Positive, α = %.3f):
    • Rejecting the null hypothesis when it's actually true
    • Concluding there IS an effect when there really ISN'T
    • Your risk of making this error is %.1f%%
    • This is what your significance level (α) controls
    
    TYPE II ERROR (False Negative, β = %.3f):
    • Failing to reject the null hypothesis when it's actually false
    • Concluding there is NO effect when there really IS one
    • Your risk of making this error is %.1f%%
    • Reducing this risk is what statistical power addresses
    
    STATISTICAL POWER (1-β = %.3f):
    • The probability of correctly detecting a real effect
    • Your chance of avoiding a Type II error
    • Conventionally, we aim for at least 80%% power
    
    You cannot eliminate both types of errors simultaneously. Decreasing one 
    typically increases the other, unless you increase your sample size.",
    alpha,
    alpha * 100,
    beta,
    beta * 100,
    power
  )

  return(explanation)
}

#' Generate guidance for improving study design
#'
#' @param power Current power
#' @param n Current sample size
#' @param d Target effect size
#' @return Character string with improvement suggestions
suggest_improvements <- function(power, n, d) {
  suggestions <- "Ways to Improve Your Study Design:\n\n"

  if (power < 0.80) {
    # Calculate required n for 80% power
    required_n_result <- pwr.t.test(
      d = d,
      power = 0.80,
      sig.level = 0.05,
      type = "two.sample",
      alternative = "two.sided"
    )
    required_n <- ceiling(required_n_result$n)

    suggestions <- paste0(
      suggestions,
      sprintf(
        "1. INCREASE SAMPLE SIZE: Your current power (%.1f%%) is below the 80%% threshold. 
        Increasing from %d to %d participants per group would achieve 80%% power.\n\n",
        power * 100,
        n,
        required_n
      )
    )
  }

  if (abs(d) < 0.5) {
    suggestions <- paste0(
      suggestions,
      sprintf(
        "2. INCREASE EFFECT SIZE: The target effect (d = %.3f) is small. 
        Consider whether you can strengthen your intervention or treatment to 
        produce a larger effect.\n\n",
        d
      )
    )
  }

  suggestions <- paste0(
    suggestions,
    "3. REDUCE NOISE: Decrease measurement error and control for confounding 
    variables to make it easier to detect your effect.\n\n",

    "4. USE WITHIN-SUBJECTS DESIGN: If appropriate, repeated measures designs 
    typically require fewer participants than between-subjects designs.\n\n",

    "5. OPTIMIZE α LEVEL: If Type II errors are more costly in your context, 
    consider using α = 0.10 instead of 0.05 (though this increases Type I error risk)."
  )

  return(suggestions)
}
