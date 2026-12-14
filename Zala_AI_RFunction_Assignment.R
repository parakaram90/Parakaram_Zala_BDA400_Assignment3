# AI Assistance Declaration:
# I used ChatGPT (GPT-6), on December 14, 2026, for brainstorming,
# drafting and explaining an R function and test plan.
# Prompts used are documented in Parakaram_Zala_AI_Prompts_Appendix.docx.
# I will verify the code by running the tests in RStudio/Posit Cloud,
# checking the result against boxplot.stats(), and performing self-checks.
# I am responsible for the accuracy and originality of the final submission.

# BDA400 - Assignment 3: Prompting R Functions with AI
# Student: Parakaram Zala
# Task: Identify and remove statistical outliers from a numeric vector
# using the 1.5 x IQR rule, while handling missing values safely.

# -------------------------------------------------------------------
# PART A - FIRST-DRAFT / AI-GENERATED FUNCTION
# This simple first draft is retained to show the starting point.
# It assumes numeric input and does not yet validate arguments.
# -------------------------------------------------------------------
remove_outliers_v1 <- function(x) {
  q1 <- quantile(x, 0.25)
  q3 <- quantile(x, 0.75)
  iqr_value <- q3 - q1
  lower <- q1 - 1.5 * iqr_value
  upper <- q3 + 1.5 * iqr_value
  x[x >= lower & x <= upper]
}

# -------------------------------------------------------------------
# PART B - REFINED FUNCTION
# Improvements: input validation, missing-value handling, finite-value
# handling, clear bounds, removed values, and an informative result.
# -------------------------------------------------------------------
remove_outliers_iqr <- function(x, na_action = c("omit", "keep", "error"),
                                multiplier = 1.5) {

  # Select the missing-value policy requested by the caller.
  na_action <- match.arg(na_action)

  # Reject non-numeric input because IQR outlier detection needs numbers.
  if (!is.numeric(x)) {
    stop("x must be a numeric vector.", call. = FALSE)
  }

  # Require one finite, non-negative multiplier.
  if (length(multiplier) != 1L || !is.numeric(multiplier) ||
      is.na(multiplier) || !is.finite(multiplier) || multiplier < 0) {
    stop("multiplier must be one finite, non-negative number.",
         call. = FALSE)
  }

  # Handle missing values according to the selected policy.
  if (na_action == "error" && anyNA(x)) {
    stop("x contains missing values; choose na_action = 'omit' or 'keep'.",
         call. = FALSE)
  }

  # Save the original input and remove non-finite values for calculations.
  original <- x
  calculation_values <- x[is.finite(x)]

  # Require at least two finite observations to calculate quartiles.
  if (length(calculation_values) < 2L) {
    stop("x must contain at least two finite numeric observations.",
         call. = FALSE)
  }

  # Calculate the first and third quartiles using R's default quantile method.
  quartiles <- quantile(calculation_values, probs = c(0.25, 0.75),
                        na.rm = TRUE, names = FALSE, type = 7)

  # Calculate the interquartile range.
  iqr_value <- quartiles[2] - quartiles[1]

  # Calculate the lower and upper 1.5-IQR fences.
  lower_bound <- quartiles[1] - multiplier * iqr_value
  upper_bound <- quartiles[2] + multiplier * iqr_value

  # Identify observations inside the fences.
  inside_fences <- is.finite(original) &
    original >= lower_bound & original <= upper_bound

  # Keep or omit missing values as requested.
  if (na_action == "keep") {
    keep_index <- inside_fences | is.na(original)
  } else {
    keep_index <- inside_fences
  }

  # Store retained observations and values identified as outliers.
  cleaned_values <- original[keep_index]
  removed_values <- original[is.finite(original) & !inside_fences]

  # Return a named list so the user can inspect the result and thresholds.
  return(list(
    cleaned = cleaned_values,
    removed = removed_values,
    lower_bound = lower_bound,
    upper_bound = upper_bound,
    q1 = quartiles[1],
    q3 = quartiles[2],
    iqr = iqr_value,
    na_action = na_action
  ))
}

# -------------------------------------------------------------------
# PART C - TESTS
# Run this entire script. Review the printed results in the Console.
# Do not report test success until the script finishes without errors.
# -------------------------------------------------------------------

# Synthetic sample containing one deliberately extreme value.
sample_values <- c(10, 15, 20, 25, 30, 999)

# Run the refined function on the sample.
sample_result <- remove_outliers_iqr(sample_values)

# Display the input, retained values, removed values and fences.
cat("\n--- Main sample test ---\n")
print(sample_values)
print(sample_result)

# Independent comparison with base R's boxplot.stats() outlier detection.
base_r_outliers <- boxplot.stats(sample_values)$out
cat("\n--- Independent base R comparison ---\n")
print(base_r_outliers)

# Self-check: the refined function and boxplot.stats() should identify
# the same outlier for this sample under the standard 1.5-IQR rule.
stopifnot(isTRUE(all.equal(
  as.numeric(sample_result$removed),
  as.numeric(base_r_outliers)
)))

# Test handling of NA values by omitting them.
sample_with_na <- c(10, 15, 20, NA, 25, 30, 999)
na_result <- remove_outliers_iqr(sample_with_na, na_action = "omit")
cat("\n--- Missing-value test (omit) ---\n")
print(na_result)

# Test handling of NA values by keeping them in the cleaned output.
na_keep_result <- remove_outliers_iqr(sample_with_na, na_action = "keep")
cat("\n--- Missing-value test (keep) ---\n")
print(na_keep_result)

# Test that constant values are handled without being incorrectly removed.
constant_result <- remove_outliers_iqr(c(5, 5, 5, 5))
cat("\n--- Constant-value test ---\n")
print(constant_result)

# Test that non-numeric input produces a clear error.
non_numeric_test <- tryCatch(
  remove_outliers_iqr(c("a", "b", "c")),
  error = function(e) paste("Expected validation error:", conditionMessage(e))
)
cat("\n--- Input validation test ---\n")
print(non_numeric_test)

cat("\nAll scripted checks reached the end. Review the outputs above before submission.\n")
