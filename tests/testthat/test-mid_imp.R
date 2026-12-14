# ------------------------------------------------------------------------------
# MAKE SURE THE FUNCTION VALUES ALIGN WITH MANUAL REPRODUCED VALUES 
# ------------------------------------------------------------------------------
test_that("mid_imp reproduces manual analysis", {
  #manual calculations 
  dat_ycol <- airquality |> dplyr::mutate(miss_y = ifelse(is.na(Ozone), 1, 0)) 
  dat_ycol0  <- mice::mice(dat_ycol, seed = 100, m = 5, maxit = 0, print = FALSE)
  meth <- dat_ycol0$method 
  meth["miss_y"]<- "" 

  pred <- dat_ycol0$predictorMatrix 
  pred[, "miss_y"] <- 0

  mice_out <- mice::mice(dat_ycol, seed=100, m=10, maxit=20, method=meth, predictorMatrix=pred, print=FALSE) 
  mids_data <- mice::complete(mice_out, action="all", include=FALSE, print=FALSE) 
    
  filter_y <- function(d) { 
    d |> dplyr::filter(miss_y==0) |> dplyr::select(-miss_y)}
  
  subset_data <- lapply(mids_data, FUN = filter_y)
  fit_function <- function(model, formula, subset_data,...) {model(formula, data=subset_data, ...)}

  fitted <- lapply(subset_data, FUN=fit_function, mode=lm, formula = Ozone ~ Solar.R + Wind + Temp) 
  fit.mid.y <- mice::as.mira(fitted)
  manual_result<- summary(mice::pool(fit.mid.y))

#function output 
  observed_mid <- mid_imp(data = airquality, y = Ozone, formula = Ozone ~ Solar.R + Wind + Temp, model = lm)
  observed_result <- summary(mice::pool(observed_mid))

#compare manual vs observed outputs 
  manual_result <- manual_result[order(manual_result$term), ]
  observed_result <- observed_result[order(observed_result$term), ]
  expect_equal(observed_result, manual_result, tolerance = 1e-8) })

# ------------------------------------------------------------------------------
# RETURNED OBJECT CLASS
# ------------------------------------------------------------------------------

test_that("mid_imp returns a mira object", {
  out <- mid_imp(data = airquality, y = Ozone, formula = Ozone ~ Wind + Temp + Solar.R, model = lm)
  expect_s3_class(out, "mira")
})

# ------------------------------------------------------------------------------
# MODEL COMPATIBILITY 
# ------------------------------------------------------------------------------

test_that("mid_imp works with lm", {
  out <- mid_imp(data = airquality, y = Ozone, formula = Ozone ~ Wind + Temp + Solar.R, model = lm)
  expect_s3_class(out, "mira")
})

test_that("mid_imp works with gaussian glm", {
  out <- mid_imp(data = airquality, y = Ozone, formula = Ozone ~ Wind + Temp + Solar.R, model = glm, family = gaussian())
  expect_s3_class(out, "mira")
})

test_that("mid_imp works with binomial glm", {
  out <- mid_imp(data = mice::nhanes2, y = hyp, formula = hyp ~ bmi + chl, model = glm, family = binomial)
  expect_s3_class(out, "mira")
})

# ------------------------------------------------------------------------------
# HIGH MISSINGNESS 
# ------------------------------------------------------------------------------
test_that("mid_imp works with moderate missingness", {

  dat <- airquality
  set.seed(123) #so you get the same rows every test run 
  miss_rows <- sample(seq_len(nrow(dat)), 40)
  dat$Ozone[miss_rows] <- NA

  expect_no_error(mid_imp(data = dat, y = Ozone, formula = Ozone ~ Wind + Temp + Solar.R, model = lm))
})

test_that("mid_imp works with high missingness", {

  dat <- airquality
  set.seed(123)
  miss_rows <- sample(seq_len(nrow(dat)), 80)
  dat$Ozone[miss_rows] <- NA

  expect_no_error(mid_imp(data = dat, y = Ozone, formula = Ozone ~ Wind + Temp + Solar.R, model = lm))
})

# ------------------------------------------------------------------------------
# MESSAGE CHECK FOR WHEN THERE ARE NO MISSING OUTCOME VALUES 
# ------------------------------------------------------------------------------
test_that("message displayed when no outcome values are missing", {

  dat <- airquality
  dat <- dat[!is.na(dat$Ozone), ]

  expect_message(mid_imp(data = dat, y = Ozone, formula = Ozone ~ Wind + Temp + Solar.R, model = lm),
    "The outcome variable contains no missing values. MID will produce the same analysis dataset as standard multiple imputation. 
    A warning about a constant variable may be displayed and can be ignored.")

})

# ------------------------------------------------------------------------------
# CHECK ERROR MESSAGES
# ------------------------------------------------------------------------------
test_that("error if outcome is not in formula", {

  expect_error(mid_imp(data = airquality, y = Ozone, formula = Wind ~ Temp + Solar.R, model = lm),
    "The outcome specified in 'y' must match the outcome in the formula.") 
})

test_that("error if all outcome values are missing", {

  all_missing <- airquality
  all_missing$Ozone <- NA

  expect_error(mid_imp(data = all_missing, y = Ozone, formula = Ozone ~ Wind + Temp + Solar.R, model = lm),
    "The outcome variable contains only missing values. Check the dataset.")
})
