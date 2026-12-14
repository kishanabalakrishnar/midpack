# ------------------------------------------------------------------------------
# CHECK THAT THE FUNCTION REJECTS INPUTS THAT ARE NOT DATA FRAMES 
# ------------------------------------------------------------------------------
test_that("data must be a data frame", {
  expect_error(
    compare_missobs(c(1, 0, NA), outcome = "bmi"),
    "Data must be a data frame."
  )
})

# ------------------------------------------------------------------------------
# CHECK THAT FUNCTION PRODUCES ERROR WHEN OUTCOME DOES NOT EXIST IN DATA SET OR 
# WHEN MULTIPLE OUTCOME VARIABLES ARE SPECIFIED
# ------------------------------------------------------------------------------
test_that("outcome must be a single existing variable", {
  dat <- mice::nhanes2
  expect_error(
    compare_missobs(dat, outcome = "weight"),
    "Outcome variable does not exist in the dataset."
  )
  expect_error(
    compare_missobs(dat, outcome = c("bmi", "hyp")),
    "Outcome must be a single variable name."
  )
})

# ------------------------------------------------------------------------------
# CHECK THAT FUNCTION RETURNS ERROR MESSAGE WHEN COLUMN NAMED MISSING_Y ALREADY 
# EXISTS IN DATA SET
# ------------------------------------------------------------------------------
test_that("existing missing_y column produces an error", {
  dat <- mice::nhanes2
  dat$missing_y <- is.na(dat$bmi)
  expect_error(
    compare_missobs(dat, outcome = "bmi"),
    "A column named 'missing_y' already exists. Please rename this column before running compare_MissObs()."
  )
})

# ------------------------------------------------------------------------------
# CHECK THAT FUNCTION RETURNS ERROR IF OUTCOME AS NO MISSINGNESS
# ------------------------------------------------------------------------------
test_that("outcome without missing values produces an error", {
  expect_error(
    compare_missobs(mice::nhanes2, outcome = "age"),
    "Cannot compare a single group, both missing and observed outcomes are required."
  )
})

# ------------------------------------------------------------------------------
# CHECK THAT FUNCTION RETURNS NA WHEN THERE IS NO SUFFICIENT DATA TO CALCULATE 
# STATISTIC 
# ------------------------------------------------------------------------------
test_that("unavailable statistics are correctly reported", {
  result <- suppressWarnings(
    compare_missobs(mice::nhanes2, outcome = "hyp")
  )
  bmi_row <- result$table[
    grepl("^bmi", result$table$Variable), ]
  expect_equal(bmi_row$Missing, "NA")
  expect_equal(bmi_row$p, "NA")
  expect_equal(bmi_row$SMD, "NA")
  expect_equal(result$percent_missing, 32)
})

# ------------------------------------------------------------------------------
# CHECK THAT FUNCTION CORRECTLY CALCULATES THE PERCENTAGE OF MISSING OUTCOME 
# ------------------------------------------------------------------------------
test_that("percentage of missing outcomes is correct", {
  dat <- mice::nhanes2
  result_chl <- compare_missobs(dat, outcome = "chl", categorical = "age")
  result_hyp <- suppressWarnings(compare_missobs(dat, outcome = "hyp", categorical = "age"))
  expect_equal(result_chl$percent_missing, 40)
  expect_equal(result_hyp$percent_missing, 32)
})

# ------------------------------------------------------------------------------
# CHECK THAT NUMERIC CATEGORICAL VARIABLES WORK APPROPRIATELY
# ------------------------------------------------------------------------------
test_that("numeric categorical variables are correctly handled", {
  result <- suppressWarnings(
    compare_missobs(
      mice::nhanes,
      outcome = "hyp",
      categorical = "age"
    )
  )
  expect_true(
    any(grepl("age (%)", result$table$Variable, fixed = TRUE))
  )
  expect_false(
    any(grepl("age (mean (SD))",
              result$table$Variable,
              fixed = TRUE))
  )
})

# ------------------------------------------------------------------------------
# CHECK THAT VALUES FOR CATEGORICAL VARIABLES ARE CALCULATED CORRECTLY 
# ------------------------------------------------------------------------------
test_that("categorical frequencies and percentages are correct", {
  result <- suppressWarnings(
    compare_missobs(mice::nhanes2, outcome = "hyp")
  )
  age_rows <- result$table[
    grepl("^age", result$table$Variable), ]
  expect_equal(age_rows$Observed, "8 (47.1)")
  expect_equal(age_rows$Missing, "4 (50.0)")
})

# ------------------------------------------------------------------------------
# CHECK THAT VALUES FOR CONTINUOUS VARIABLES ARE CALCULATED CORRECTLY 
# ------------------------------------------------------------------------------
test_that("continuous variable summaries are correct", {
  dat <- mice::nhanes2
  result <- suppressWarnings(
    compare_missobs(dat, outcome = "hyp")
  )
  bmi_row <- result$table[
    grepl("^bmi", result$table$Variable), ]
  observed_bmi <- dat$bmi[!is.na(dat$hyp)]
  expected <- sprintf(
    "%.2f (%.2f)",
    mean(observed_bmi, na.rm = TRUE),
    sd(observed_bmi, na.rm = TRUE)
  )
  expect_equal(bmi_row$Observed, expected)
})