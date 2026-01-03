# data/example_datasets.R
# Pre-loaded example datasets for teaching and demonstration

#' Create example dataset: Student test scores
#'
#' @return Data frame with test scores from two teaching methods
create_teaching_methods_data <- function() {
  set.seed(42)

  n <- 30

  # Traditional method (control)
  traditional <- data.frame(
    method = "Traditional",
    score = rnorm(n, mean = 75, sd = 10),
    student_id = paste0("T", 1:n)
  )

  # New method (experimental) - slightly higher mean
  new_method <- data.frame(
    method = "New Method",
    score = rnorm(n, mean = 80, sd = 10),
    student_id = paste0("N", 1:n)
  )

  data <- rbind(traditional, new_method)
  data$method <- factor(data$method, levels = c("Traditional", "New Method"))

  return(data)
}

#' Create example dataset: Drug efficacy study
#'
#' @return Data frame with symptom scores from placebo and treatment groups
create_drug_study_data <- function() {
  set.seed(123)

  n <- 40

  # Placebo group
  placebo <- data.frame(
    group = "Placebo",
    symptom_score = rnorm(n, mean = 50, sd = 15),
    patient_id = paste0("P", 1:n)
  )

  # Treatment group - moderate effect size (d ≈ 0.5)
  treatment <- data.frame(
    group = "Treatment",
    symptom_score = rnorm(n, mean = 42, sd = 15),
    patient_id = paste0("T", 1:n)
  )

  data <- rbind(placebo, treatment)
  data$group <- factor(data$group, levels = c("Placebo", "Treatment"))

  return(data)
}

#' Create example dataset: Exercise and heart rate
#'
#' @return Data frame with resting heart rates for sedentary and active groups
create_exercise_data <- function() {
  set.seed(456)

  n <- 50

  # Sedentary group
  sedentary <- data.frame(
    activity_level = "Sedentary",
    resting_hr = rnorm(n, mean = 75, sd = 8),
    participant_id = paste0("S", 1:n)
  )

  # Active group - large effect size (d ≈ 0.8)
  active <- data.frame(
    activity_level = "Active",
    resting_hr = rnorm(n, mean = 68, sd = 8),
    participant_id = paste0("A", 1:n)
  )

  data <- rbind(sedentary, active)
  data$activity_level <- factor(
    data$activity_level,
    levels = c("Sedentary", "Active")
  )

  return(data)
}

#' Create example dataset: Sleep intervention (paired data)
#'
#' @return Data frame with sleep hours before and after intervention
create_sleep_study_data <- function() {
  set.seed(789)

  n <- 25

  # Generate correlated before/after measurements
  participant_effect <- rnorm(n, mean = 0, sd = 0.5)

  data <- data.frame(
    participant_id = paste0("P", 1:n),
    before = 6.5 + participant_effect + rnorm(n, mean = 0, sd = 0.8),
    after = 7.2 + participant_effect + rnorm(n, mean = 0, sd = 0.8)
  )

  # Calculate difference
  data$difference <- data$after - data$before

  return(data)
}

#' Create example dataset: Reaction time experiment
#'
#' @return Data frame with reaction times under different conditions
create_reaction_time_data <- function() {
  set.seed(321)

  n <- 35

  # Baseline condition
  baseline <- data.frame(
    condition = "Baseline",
    reaction_time = rnorm(n, mean = 250, sd = 40),
    subject_id = paste0("S", 1:n)
  )

  # Distraction condition - small effect size (d ≈ 0.3)
  distraction <- data.frame(
    condition = "Distraction",
    reaction_time = rnorm(n, mean = 262, sd = 40),
    subject_id = paste0("S", 1:n)
  )

  data <- rbind(baseline, distraction)
  data$condition <- factor(
    data$condition,
    levels = c("Baseline", "Distraction")
  )

  return(data)
}

#' Create example dataset: Memory test scores
#'
#' @return Data frame with memory scores from two age groups
create_memory_data <- function() {
  set.seed(654)

  n <- 45

  # Young adults
  young <- data.frame(
    age_group = "Young (18-30)",
    memory_score = rnorm(n, mean = 85, sd = 12),
    participant_id = paste0("Y", 1:n)
  )

  # Older adults - moderate-large effect size (d ≈ 0.6)
  older <- data.frame(
    age_group = "Older (60-75)",
    memory_score = rnorm(n, mean = 78, sd = 12),
    participant_id = paste0("O", 1:n)
  )

  data <- rbind(young, older)
  data$age_group <- factor(
    data$age_group,
    levels = c("Young (18-30)", "Older (60-75)")
  )

  return(data)
}

#' Create example dataset: Job satisfaction survey
#'
#' @return Data frame with satisfaction scores from two departments
create_satisfaction_data <- function() {
  set.seed(987)

  n <- 60

  # Department A
  dept_a <- data.frame(
    department = "Department A",
    satisfaction = rnorm(n, mean = 6.5, sd = 1.5),
    employee_id = paste0("A", 1:n)
  )

  # Department B - negligible effect size (d ≈ 0.13)
  dept_b <- data.frame(
    department = "Department B",
    satisfaction = rnorm(n, mean = 6.7, sd = 1.5),
    employee_id = paste0("B", 1:n)
  )

  data <- rbind(dept_a, dept_b)
  data$department <- factor(
    data$department,
    levels = c("Department A", "Department B")
  )

  return(data)
}

#' Get all example datasets as a named list
#'
#' @return List of data frames
get_all_example_datasets <- function() {
  list(
    teaching_methods = create_teaching_methods_data(),
    drug_study = create_drug_study_data(),
    exercise = create_exercise_data(),
    sleep_study = create_sleep_study_data(),
    reaction_time = create_reaction_time_data(),
    memory = create_memory_data(),
    satisfaction = create_satisfaction_data()
  )
}

#' Get dataset descriptions
#'
#' @return Data frame with dataset names and descriptions
get_dataset_descriptions <- function() {
  data.frame(
    dataset = c(
      "teaching_methods",
      "drug_study",
      "exercise",
      "sleep_study",
      "reaction_time",
      "memory",
      "satisfaction"
    ),
    description = c(
      "Student test scores comparing traditional vs. new teaching method (medium effect)",
      "Symptom scores comparing placebo vs. treatment groups (medium effect)",
      "Resting heart rates comparing sedentary vs. active individuals (large effect)",
      "Sleep hours before and after intervention (paired data, medium effect)",
      "Reaction times with and without distraction (small effect)",
      "Memory test scores comparing young vs. older adults (medium-large effect)",
      "Job satisfaction scores from two departments (negligible effect)"
    ),
    effect_size = c(
      "d ≈ 0.5 (medium)",
      "d ≈ 0.5 (medium)",
      "d ≈ 0.8 (large)",
      "d ≈ 0.5 (medium)",
      "d ≈ 0.3 (small)",
      "d ≈ 0.6 (medium-large)",
      "d ≈ 0.13 (negligible)"
    ),
    sample_size = c(
      "n = 30 per group",
      "n = 40 per group",
      "n = 50 per group",
      "n = 25 pairs",
      "n = 35 per group",
      "n = 45 per group",
      "n = 60 per group"
    ),
    stringsAsFactors = FALSE
  )
}

# Create all datasets and make them available globally
example_datasets <- get_all_example_datasets()
dataset_info <- get_dataset_descriptions()

# Individual dataset objects for easy access
teaching_methods_data <- example_datasets$teaching_methods
drug_study_data <- example_datasets$drug_study
exercise_data <- example_datasets$exercise
sleep_study_data <- example_datasets$sleep_study
reaction_time_data <- example_datasets$reaction_time
memory_data <- example_datasets$memory
satisfaction_data <- example_datasets$satisfaction
