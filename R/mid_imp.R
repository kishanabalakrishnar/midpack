#' @title Multiple imputation then deletion (MID) 
#' @description a function that performs multiple imputation on a dataset, then excludes observations with missing outcome values prior to model fitting. 
#' 
#' @details
#' A missing-outcome indicator (miss_y) is created to identify observations
#' with missing outcome values. The data are imputed using mice defaults;
#' however, the derived variable is not included in the imputation process.
#' Observations with miss_y = 1 are excluded from each imputed datasets
#' before model fitting.  
#' 
#' @param data Data frame containing the original dataset.
#' @param y Outcome variable of interest. 
#' @param formula Formula for the regression model, in the following format: outcome ~ predictor1 + predictor 2 + predictor3,...
#' @param model Regression model function. Default is lm. Alternative models, such as glm, can be supplied. 
#' Additional model arguments (e.g., family = binomial() for logistic regression) can be passed through ....
#' @param m Number of imputations. Default is 10, but user can specify however many. 
#' @param maxit Number of MICE iterations. Default is 20. User can specify however many. 
#' @param seed Random seed used to ensure reproducibility of the imputation procedure. Default is 100, but user can set any seed. 
#' @param ... Additional arguments passed to the modelling function.
#' 
#' @return A mira object containing the fitted regression models from each
#' imputed dataset prior to pooling. Pooled estimates can be obtained using
#' summary(mice::pool(output_object)).
#' 
#' @note
#' The default mice imputation methods and predictor matrix are used.
#' Users requiring custom imputation methods or predictor matrices should
#' perform the imputation procedure manually using mice functions.
#' 
#' @examples linear_mid <- mid_imp(data = airquality, y = Ozone, 
#' formula = Ozone ~ Wind + Temp + Solar.R, model = lm) 
#' summary(mice::pool(linear_mid)) #to generate the pooled estimates 
#' 
#' linear_custom_mid <- mid_imp(data = airquality, y= Ozone, 
#' formula = Ozone ~ Temp + Solar.R, 
#' m = 20, maxit = 30, seed = 123) #setting custom parameters 
#' summary(mice::pool(linear_custom_mid))
#' 
#' binomial_mid <- mid_imp(data = mice::nhanes2, y = hyp, 
#' formula = hyp ~ bmi + chl, 
#' model = glm, family = binomial) 
#' summary(mice::pool(binomial_mid))
#' 
#' @references von Hippel PT. Regression with Missing Ys: An Improved Strategy for Analyzing Multiply Imputed Data. Sociological Methodology.
#' 2007 Aug 1;37(1):83–117. doi:10.1111/j.1467-9531.2007.00180.x
#' 
#' @export

mid_imp <- function(data, y, formula, model = stats::lm, m=10, maxit=20, seed=100,...) {

  #STOP MESSAGE: making sure that the formula object contains the outcome specified 
    if(all.vars(formula)[1] != deparse(substitute(y))) {
  stop("The outcome specified in 'y' must match the outcome in the formula.")
}
  
    # STOP MESSAGE: Check that outcome has at least one observed value
  if (all(is.na(dplyr::pull(data, {{y}})))) {
    stop("The outcome variable contains only missing values. Check the dataset.")
  }

  #INFORMATIONAL MESSAGE: The outcome has no missing so MID isn't doing anything 'different'. 
  if (!any(is.na(dplyr::pull(data, {{y}})))) {
  message(
    "The outcome variable contains no missing values. MID will produce the same analysis dataset as standard multiple imputation. 
    A warning about a constant variable may be displayed and can be ignored.")
    }
  
#FUNCTION STEPS 

  #first create a missing outcome variable indicator
  dat_ycol <- data |> dplyr::mutate(miss_y = ifelse(is.na({{y}}), 1, 0)) #this is saying if y is missing, code it as 1, if not it is 0. 

#next, set methods and predictors. ----------------------------------------------
  dat_ycol0  <- mice::mice(dat_ycol, seed = seed, m = 5, maxit = 0, print = FALSE)
  meth <- dat_ycol0$method
  meth["miss_y"]<- "" #set missing indicator y column to have no method 

  pred <- dat_ycol0$predictorMatrix
  pred[, "miss_y"] <- 0 #make sure this is 0 in the predictor matrix so it is not used in imputation 

#Run the imputation. ----------------------------------------------
  mice_out <- mice::mice(dat_ycol, seed=seed, m=m, maxit=maxit, method=meth, predictorMatrix=pred, print=FALSE) #maxit and m, were supplied in original arguments (can change the default)

#subset observations where outcome is NOT missing. Run regression on those.
  mids_data <- mice::complete(mice_out, action="all", include=FALSE) #First we extract the MIDS object s that its a list of multiple imputed data sets 
    
  filter_y <- function(d) { #Next, we create a function to filter to filter for observations that DO NOT have a missing outcome (via our missing indicator column)
    d |> dplyr::filter(miss_y==0) |>
      dplyr::select(-miss_y)
        #the outcome is not missing! 
  } 

    subset_data <- lapply(mids_data, FUN = filter_y) #apply this to a the list of 'multiple imputed list of data' --> the filtered list is now called 'subset_data' 
  
#run the regression on each dataframe from the subsetted list----------------------------------------------
  
  #Generate a function to fit the regression model. 
  fit_function <- function(model, formula, d,...) {
      model(formula, data=d, ...)
          } 
  
  #apply the function over the list of subsetted data, using lapply 
  fits <- lapply(subset_data, FUN=fit_function, model=model, formula = formula,...) #model, and formula, are called from the original function arguments 
  
  
#Format this list back into a way that the pool function knows how to read (wrapping it)
fit.mid.y <- mice::as.mira(fits)
  
#regression output of the MID 
  return(fit.mid.y)
}
