#' @title Comparing Regression Beta Estimates from Multiple Imputation, then Deletion (MID) and Multiple Imputation (MI)
#' @description Compares regression beta estimates and 95% confidence intervals (CIs) from MID and MI.
#' @param mid A fitted regression model from the MID model.
#' @param mi A fitted regression model from the MI model.
#' @param var Optional character string or vector of variable names to include in the table. 
#'
#' @returns A formatted table comparing regression beta estimates and 95% CIs.
#' 
#' @examples mid.fit <- midpack::mid_imp(data = airquality, y = Ozone, 
#' formula = Ozone ~ Wind + Temp + Solar.R, model = lm, m = 2, maxit = 20, seed = 100)
#' mice1 <- mice::mice(airquality, seed = 100, m = 2, maxit = 20, print = FALSE)
#' mi.fit <- with(mice1, lm(Ozone ~ Wind + Temp + Solar.R))
#' compare_midmi(mid.fit, mi.fit)
#' compare_midmi(mid.fit, mi.fit, var = "Wind")
#' compare_midmi(mid.fit, mi.fit, var = c("Wind", "Temp"))
#'  
#'
#' @export

compare_midmi <- function(mid, mi, var = NULL) {
  
  # Verifying Same Formula
  mid_formula <- stats::formula(mid$analyses[[1]])
  mi_formula <- stats::formula(mi$analyses[[1]])
  if (!isTRUE(all.equal(mid_formula, mi_formula, check.environment = FALSE))){
    stop("The MID and MI models must use the same formula.", call. = FALSE)}
  
  # Verifying Appropriate Variable Names (Only Including Variables from the Regression Model)
  if(!is.null(var)){
    mid_vars <- all.vars(stats::formula(mid$analyses[[1]])[[3]])
    mi_vars <- all.vars(stats::formula(mi$analyses[[1]])[[3]])
    available_vars <- union(mid_vars, mi_vars)
    missing_vars <- setdiff(var, available_vars)

    if (length(missing_vars) > 0){
      stop("The following explanatory variable(s) are not found in the specified model: ",
        paste(missing_vars, collapse = ", "),
        call. = FALSE)}}

  # Gathering Estimates and 95% CIs
  ## MID Results
  mid_results <- summary(mice::pool(mid), conf.int = TRUE, conf.level = 0.95)
  mid_ci <- intersect(c("conf.low", "2.5 %"), names(mid_results))[1]
  mid_hi <- intersect(c("conf.high", "97.5 %"), names(mid_results))[1]
  mid_results <- mid_results |>
    dplyr::select(term, estimate, dplyr::all_of(c(mid_ci, mid_hi))) |>
    dplyr::rename(estimate_mid = estimate, ci_lower_mid = dplyr::all_of(mid_ci),
                  ci_upper_mid = dplyr::all_of(mid_hi))

  ## MI Results
  mi_results <- summary(mice::pool(mi), conf.int = TRUE, conf.level = 0.95)
  mi_ci <- intersect(c("conf.low", "2.5 %"), names(mi_results))[1]
  mi_hi <- intersect(c("conf.high", "97.5 %"), names(mi_results))[1]
  mi_results <- mi_results |>
    dplyr::select(term, estimate, dplyr::all_of(c(mi_ci, mi_hi))) |>
    dplyr::rename(estimate_mi = estimate, ci_lower_mi = dplyr::all_of(mi_ci),
                  ci_upper_mi = dplyr::all_of(mi_hi))

  ## Combining Results in One Table
  comparison_table <- dplyr::full_join(mid_results, mi_results, by = "term")
  comparison_table <- comparison_table |> 
    dplyr::mutate(MID = sprintf("%.3f (%.3f, %.3f)", estimate_mid, ci_lower_mid, ci_upper_mid),
    MI = sprintf("%.3f (%.3f, %.3f)", estimate_mi, ci_lower_mi, ci_upper_mi)) |> 
    dplyr::select(Variable = term, MID, MI)

  # Generating Table
  if (is.null(var)){
    knitr::kable(comparison_table,
      col.names = c("Variable", "MID Beta Estimate (95% CI)",
        "MI Beta Estimate (95% CI)"))}

  else {
    comparison_table <- comparison_table |> 
      dplyr::filter(Reduce(`|`, lapply(var, \(v) grepl(v, Variable, fixed = TRUE))))
    knitr::kable(comparison_table,
      col.names = c("Variable", "MID Beta Estimate (95% CI)",
        "MI Beta Estimate (95% CI)"))}
}
