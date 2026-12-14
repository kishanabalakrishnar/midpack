#' @title Compare Characteristics by Outcome Missingness
#'
#' @description Compares characteristics of observations with missing and observed outcomes 
#' before multiple imputation then deletion (MID). 
#' 
#' The function creates a temporary grouping variable named missing_y.
#' If a variable with this name already exists in the input dataset, an error is returned 
#' and the user must rename the existing variable before proceeding.
#'
#' @param data A data frame containing the original data before imputation.
#' @param outcome A character string of the outcome variable name.
#' @param categorical A character vector specifying numerically coded categorical variables.
#'   Defaults to NULL.
#'
#' @details
#' Continuous variables are summarized using means and standard deviations.
#' Categorical variables are summarized using percentages.
#' Both standardized mean differences and p-values are used to assess between-group differences. P-values were 
#' calculated using one-way ANOVA for continuous variables and chi-squared tests for categorical variables.
#' The comparison is performed using the tableone package.
#' 
#' A warning is generated when a comparison variable has no non-missing observations in at least 
#' one outcome missingness group. In such cases, some descriptive statistics, p-values and 
#' standardized mean differences may be unavailable.
#'
#' @return A list containing a comparison table and the percentage of observations with missing outcome.
#'
#' @examples compare_missobs(nhanes2, outcome = "chl", categorical = "age")
#' compare_missobs(nhanes2, outcome = "hyp", categorical = "age")
#' 
#' @export


compare_missobs <- function(data, outcome, categorical = NULL) {
  
  # Check for valid inputs: make sure data is in dataframe format, 
  # outcome is a single variable string and it exist in the dataset
  
  # Check that data is a data frame
  if (!is.data.frame(data)) {
    stop("Data must be a data frame.", call. = FALSE)
  }
  
  # Check that outcome is a single variable name
  if (!is.character(outcome) || length(outcome) != 1) {
    stop("Outcome must be a single variable name.", call. = FALSE)
  }
  
  # Check that outcome exists in the dataset
  if (!outcome %in% names(data)) {
    stop("Outcome variable does not exist in the dataset.", call. = FALSE)
  }
  
  # Check if missing_y already exists. If dataset already has a column called missing_y, do not overwrite
  if ("missing_y" %in% names(data)) {
    stop("A column named 'missing_y' already exists. Please rename this column before running compare_MissObs().")
  }
  
  # Create a missingness indicator for the outcome
  data$missing_y <- factor(
    ifelse(is.na(data[[outcome]]), "Missing", "Observed"),
    levels = c("Observed", "Missing")
  )
  
  # Calculate percentage of missing outcomes
  percent_missing <- mean(data$missing_y == "Missing") * 100
  
  # Check that there is both missing and observed outcome, otherwise cannot compare with just one group
  if (percent_missing %in% c(0, 100)) {
    stop("Cannot compare a single group, both missing and observed outcomes are required.")
  }
  
  # Track warning messages related to insufficient data. Warning message to be customized.
  insufficient_data <- FALSE
  
  # Use tableone package to create comparison table for observations with missing and observed outcome
  # variables to compare does not include the outcome and missing_y variable
  # Using withCallingHandlers() to intercept and eventually customize warning messages
  # related to insufficient data
  
  table <- withCallingHandlers(
    
    tableone::CreateTableOne(
      vars = setdiff(names(data), c(outcome, "missing_y")),
      strata = "missing_y",
      data = data,
      factorVars = categorical,
      test = TRUE,
      smd = TRUE
    ),
    
    warning = function(w) {
      
      if (grepl("no non-missing arguments|Variable has only NA",
                conditionMessage(w))) {
        
        insufficient_data <<- TRUE
        
        invokeRestart("muffleWarning")
      }
    }
  )
  
  # Display a custom descriptive warning
  if (insufficient_data) {
    warning(
      paste(
        "One or more variables have no",
        "non-missing values in at least one outcome",
        "missingness group.",
        "Some descriptive statistics",
        "cannot be calculated and is replaced with NA."
      ),
      call. = FALSE
    )
  }
  
  # Format how comparison table is displayed
  table_compared <- print(
    table,
    smd = TRUE,
    test = TRUE,
    showAllLevels = TRUE,
    format = "fp",
    printToggle = FALSE,
    noSpaces = TRUE
  )
  
  table_compared[table_compared == "NaN (NA)"] <- "NA"
  
  # Convert to data frame while preserving variable names
  table_compared <- data.frame(
    Variable = rownames(table_compared),
    table_compared,
    row.names = NULL
  )
  
  # Combine variable names and categorical levels
  if ("level" %in% names(table_compared)) {
  table_compared$Variable <- trimws(
    paste(table_compared$Variable, table_compared$level)
  )
  
  # Remove unnecessary columns
  table_compared$level <- NULL
  table_compared$test <- NULL
}
  
  # Return results
  return(list(
    table = table_compared,
    percent_missing = percent_missing
  ))
}


