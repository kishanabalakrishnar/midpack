# ------------------------------------------------------------------------------
# MAKE SURE THE FUNCTION GENERATED TABLE ALIGNS WITH VALUES FROM THE SUMMARY OUTPUT
# ------------------------------------------------------------------------------

test_that("Values Match", {
  
  # Fitting the Regression Models using MID and MI
  mid.fit <- mid_imp(data = airquality, y = Ozone,
    formula = Ozone ~ Wind + Temp + Solar.R, model = lm,
    m = 2, maxit = 20, seed = 100)
  mice1 <- mice::mice(airquality, seed = 100, m = 2, maxit = 20, print = FALSE)
  mi.fit <- with(mice1, lm(Ozone ~ Wind + Temp + Solar.R))
  
  # Results from compare_midmi function
  results <- compare_midmi(mid.fit, mi.fit)
  results_txt <- as.character(results)
  wind_row <- grep("Wind", results_txt, value = TRUE)
  
  # Results from the summary output of the pooled models
  mid_summary <- summary(mice::pool(mid.fit), conf.int = TRUE, conf.level = 0.95)
  mi_summary <- summary(mice::pool(mi.fit), conf.int = TRUE, conf.level = 0.95)
  mid_ci <- intersect(c("conf.low", "2.5 %"), names(mid_summary))[1]
  mid_hi <- intersect(c("conf.high", "97.5 %"), names(mid_summary))[1]
  mi_ci <- intersect(c("conf.low", "2.5 %"), names(mi_summary))[1]
  mi_hi <- intersect(c("conf.high", "97.5 %"), names(mi_summary))[1]
  wind_mid_sum <- mid_summary[mid_summary$term == "Wind", ]
  wind_mi_sum <- mi_summary[mi_summary$term == "Wind", ]
  expected_mid <- sprintf("%.3f (%.3f, %.3f)", wind_mid_sum$estimate, wind_mid_sum[[mid_ci]], wind_mid_sum[[mid_hi]])
  expected_mi <- sprintf("%.3f (%.3f, %.3f)", wind_mi_sum$estimate, wind_mi_sum[[mi_ci]], wind_mi_sum[[mi_hi]])
  
  expect_true(any(grepl(expected_mid, wind_row, fixed = TRUE)))
  expect_true(any(grepl(expected_mi, wind_row, fixed = TRUE)))
})

# ------------------------------------------------------------------------------
# MAKE SURE THE FUNCTION HANDLES ERRORS WITH DIFFERENT VARIABLE NAMES
# ------------------------------------------------------------------------------

test_that("Error for Different Variable Name", {
  mid.fit <- mid_imp(data = airquality, y = Ozone,
    formula = Ozone ~ Wind + Temp + Solar.R, model = lm,
    m = 2, maxit = 20, seed = 100)
  mice1 <- mice::mice(airquality, seed = 100, m = 2, maxit = 20, print = FALSE)
  mi.fit <- with(mice1, lm(Ozone ~ Wind + Temp + Solar.R))

  expect_error(compare_midmi(mid.fit, mi.fit, var = "Sol"),
    "The following explanatory variable(s) are not found in the specified model: Sol",
    fixed = TRUE)
})

# ------------------------------------------------------------------------------
# MAKE SURE THE FUNCTION HANDLES ERRORS WHEN MODELS ARE NOT COMPATIBLE 
# ------------------------------------------------------------------------------

test_that("Error for Different Formula", {
  mid.fit <- mid_imp(data = airquality, y = Ozone,
    formula = Ozone ~ Wind + Temp + Solar.R, model = lm,
    m = 2, maxit = 20, seed = 100)
  mice1 <- mice::mice(airquality, seed = 100, m = 2, maxit = 20, print = FALSE)
  mi.fit <- with(mice1, lm(Ozone ~ Wind + Temp))

  expect_error(compare_midmi(mid.fit, mi.fit), "The MID and MI models must use the same formula.")
})
