# ==============================================================================
# regression.R - OLS Regression & Spatial Regression Analysis
# ==============================================================================
# Implements:
#   1. Ordinary Least Squares (OLS) regression
#   2. Spatial diagnostic tests (Moran's I on residuals, LM tests)
#   3. Spatial Lag Model (SLM) via spdep::lagsarlm
#   4. Spatial Error Model (SEM) via spdep::errorsarlm
# ==============================================================================

#' Perform OLS regression on a vector layer's attributes
#'
#' @param sf_data     sf object with the spatial features
#' @param dep_var     Character: name of the dependent variable column
#' @param indep_vars  Character vector: names of independent variable columns
#' @return List with model results, summary, and residuals
run_ols_regression <- function(sf_data, dep_var, indep_vars) {
  # Build the formula
  formula <- as.formula(
    sprintf("%s ~ %s", dep_var, paste(indep_vars, collapse = " + "))
  )
  # Run OLS
  model <- lm(formula, data = sf_data)
  # Extract results
  s <- summary(model)
  coef_df <- as.data.frame(s$coefficients)
  coef_df$Variable <- rownames(coef_df)
  coef_df <- coef_df[, c("Variable", "Estimate", "Std. Error", "t value", "Pr(>|t|)")]
  colnames(coef_df) <- c("Variable", "Estimate", "Std.Error", "t.value", "p.value")
  rownames(coef_df) <- NULL
  coef_df[, 2:4] <- round(coef_df[, 2:4], 6)
  coef_df$p.value <- format.pval(coef_df$p.value, digits = 4, eps = 0.0001)
  # Model fit statistics
  fit_stats <- list(
    r_squared   = round(s$r.squared, 4),
    adj_r_squared = round(s$adj.r.squared, 4),
    f_statistic = round(s$fstatistic[1], 4),
    f_pvalue    = format.pval(pf(s$fstatistic[1], s$fstatistic[2], s$fstatistic[3],
                                 lower.tail = FALSE), digits = 4, eps = 0.0001),
    n           = length(residuals(model)),
    df          = s$df[1]
  )
  # Compute residuals and fitted values
  sf_result <- sf_data
  sf_result$ols_residuals <- residuals(model)
  sf_result$ols_fitted <- fitted(model)
  message(sprintf("[REGRESSION] OLS completed: R-squared = %.4f, n = %d",
                  fit_stats$r_squared, fit_stats$n))
  list(
    model      = model,
    coef_table = coef_df,
    fit        = fit_stats,
    sf_result  = sf_result,
    formula    = deparse(formula),
    type       = "OLS"
  )
}

#' Build a spatial weights matrix (queen contiguity)
#'
#' @param sf_data sf object with polygons
#' @return nb and listw objects
build_spatial_weights <- function(sf_data) {
  tryCatch({
    # Create neighbors (queen contiguity)
    nb <- spdep::poly2nb(sf_data, queen = TRUE)
    # Convert to listw with row-standardized weights
    listw <- spdep::nb2listw(nb, style = "W", zero.policy = TRUE)
    message(sprintf("[SPATIAL] Built neighbors: %d regions, %d links",
                    length(nb), sum(spdep::card(nb))))
    list(nb = nb, listw = listw)
  }, error = function(e) {
    message(sprintf("[SPATIAL] Failed to build weights: %s", e$message))
    NULL
  })
}

#' Run spatial diagnostic tests on OLS results
#'
#' Includes:
#'   - Moran's I on residuals
#'   - Lagrange Multiplier tests (LMerr, LMlag, RLMerr, RLMlag)
spatial_diagnostics <- function(model, listw, sf_data) {
  results <- list()
  # --- Moran's I on residuals ---
  tryCatch({
    moran_test <- spdep::lm.morantest(model, listw, zero.policy = TRUE)
    results$moran_i <- list(
      statistic = round(moran_test$statistic, 4),
      p_value   = format.pval(moran_test$p.value, digits = 4, eps = 0.0001),
      interpret = ifelse(moran_test$p.value < 0.05,
                         "Residuals exhibit spatial autocorrelation",
                         "No significant spatial autocorrelation in residuals")
    )
  }, error = function(e) {
    results$moran_i <- list(statistic = NA, p_value = NA, interpret = e$message)
  })
  # --- Lagrange Multiplier tests ---
  tryCatch({
    lm_tests <- spdep::lm.LMtests(model, listw, test = "all", zero.policy = TRUE)
    test_names <- c("LMerr", "LMlag", "RLMerr", "RLMlag", "SARMA")
    for (i in seq_along(lm_tests)) {
      t <- lm_tests[[i]]
      nm <- test_names[i]
      results[[nm]] <- list(
        statistic = round(t$statistic, 4),
        p_value   = format.pval(t$p.value, digits = 4, eps = 0.0001)
      )
    }
  }, error = function(e) {
    message(sprintf("[SPATIAL] LM tests failed: %s", e$message))
  })
  message(sprintf("[SPATIAL] Diagnostics complete: Moran I = %s",
                  ifelse(is.null(results$moran_i$statistic), "NA",
                         as.character(results$moran_i$statistic))))
  results
}

#' Run Spatial Lag Model (SLM)
run_slm <- function(sf_data, dep_var, indep_vars, listw) {
  formula <- as.formula(
    sprintf("%s ~ %s", dep_var, paste(indep_vars, collapse = " + "))
  )
  tryCatch({
    model <- spdep::lagsarlm(formula, data = sf_data, listw = listw, zero.policy = TRUE)
    s <- summary(model)
    # Extract coefficients
    coefs <- s$Coef
    coef_df <- data.frame(
      Variable = rownames(coefs),
      Estimate = round(coefs[, 1], 6),
      Std.Error = round(coefs[, 2], 6),
      z.value = round(coefs[, 3], 4),
      p.value = format.pval(coefs[, 4], digits = 4, eps = 0.0001),
      stringsAsFactors = FALSE
    )
    rownames(coef_df) <- NULL
    # Fit stats
    ll <- model$LL
    aic <- AIC(model)
    bic <- BIC(model)
    # Compute residuals
    sf_result <- sf_data
    sf_result$slm_residuals <- residuals(model)
    sf_result$slm_fitted <- fitted(model)
    message(sprintf("[REGRESSION] SLM completed: LL = %.2f, AIC = %.2f", ll, aic))
    list(
      model      = model,
      coef_table = coef_df,
      fit        = list(LL = round(ll, 2), AIC = round(aic, 2), BIC = round(bic, 2)),
      sf_result  = sf_result,
      formula    = deparse(formula),
      rho        = round(model$rho, 6),
      type       = "SLM"
    )
  }, error = function(e) {
    message(sprintf("[REGRESSION] SLM failed: %s", e$message))
    NULL
  })
}

#' Run Spatial Error Model (SEM)
run_sem <- function(sf_data, dep_var, indep_vars, listw) {
  formula <- as.formula(
    sprintf("%s ~ %s", dep_var, paste(indep_vars, collapse = " + "))
  )
  tryCatch({
    model <- spdep::errorsarlm(formula, data = sf_data, listw = listw, zero.policy = TRUE)
    s <- summary(model)
    coefs <- s$Coef
    coef_df <- data.frame(
      Variable = rownames(coefs),
      Estimate = round(coefs[, 1], 6),
      Std.Error = round(coefs[, 2], 6),
      z.value = round(coefs[, 3], 4),
      p.value = format.pval(coefs[, 4], digits = 4, eps = 0.0001),
      stringsAsFactors = FALSE
    )
    rownames(coef_df) <- NULL
    ll <- model$LL
    aic <- AIC(model)
    bic <- BIC(model)
    sf_result <- sf_data
    sf_result$sem_residuals <- residuals(model)
    sf_result$sem_fitted <- fitted(model)
    message(sprintf("[REGRESSION] SEM completed: LL = %.2f, AIC = %.2f", ll, aic))
    list(
      model      = model,
      coef_table = coef_df,
      fit        = list(LL = round(ll, 2), AIC = round(aic, 2), BIC = round(bic, 2)),
      sf_result  = sf_result,
      formula    = deparse(formula),
      lambda     = round(model$lambda, 6),
      type       = "SEM"
    )
  }, error = function(e) {
    message(sprintf("[REGRESSION] SEM failed: %s", e$message))
    NULL
  })
}

#' Full regression workflow: OLS diagnostics spatial models
#'
#' @param conn           Database connection
#' @param layer_id       Layer ID (vector polygon layer)
#' @param dep_var        Dependent variable column name
#' @param indep_vars     Independent variable column names
#' @param run_spatial    Whether to run SLM and SEM after OLS
#' @return Nested list with all results
full_regression_analysis <- function(conn, layer_id, dep_var, indep_vars,
                                     run_spatial = TRUE) {
  # 1. Get layer info
  layer <- layer_get(conn, layer_id)
  if (is.null(layer)) {
    return(list(success = FALSE, message = "Layer not found"))
  }
  # 2. Read vector data from PostGIS
  sf_data <- layer_read_sf(conn, layer$db_table_name)
  # 3. Validate columns exist
  all_cols <- colnames(sf_data)
  missing <- setdiff(c(dep_var, indep_vars), all_cols)
  if (length(missing) > 0) {
    return(list(success = FALSE,
                message = sprintf("Columns not found: %s", paste(missing, collapse = ", "))))
  }
  # 4. Remove rows with NA in any variable
  complete_idx <- stats::complete.cases(sf_data[, c(dep_var, indep_vars)])
  sf_data <- sf_data[complete_idx, ]
  message(sprintf("[REGRESSION] Using %d complete observations out of %d rows",
                  nrow(sf_data), sum(complete_idx)))
  if (nrow(sf_data) < 10) {
    return(list(success = FALSE, message = "Too few observations (< 10)"))
  }
  # 5. Run OLS
  ols <- run_ols_regression(sf_data, dep_var, indep_vars)
  result <- list(success = TRUE, ols = ols)
  # 6. Spatial diagnostics (if enough observations)
  if (run_spatial && nrow(sf_data) > 3) {
    weights <- build_spatial_weights(sf_data)
    if (!is.null(weights)) {
      result$weights <- weights
      result$diagnostics <- spatial_diagnostics(ols$model, weights$listw, sf_data)
      # 7. Run SLM and SEM
      result$slm <- run_slm(sf_data, dep_var, indep_vars, weights$listw)
      result$sem <- run_sem(sf_data, dep_var, indep_vars, weights$listw)
    }
  }
  # 8. Compute residual map coloring
  result$sf_ols <- ols$sf_result
  message("[REGRESSION] Analysis complete")
  result
}
