result <- function(primary, candidates, why, checks, evaluation, workflow, caution = NULL) {
  list(
    primary = primary,
    candidates = candidates,
    why = why,
    checks = checks,
    evaluation = evaluation,
    workflow = workflow,
    caution = caution
  )
}

unsupported_outcome <- function(outcome, context) {
  if (outcome == "count") {
    return(result(
      primary = "Count-data model outside the current workflow set",
      candidates = c("Poisson regression", "Negative binomial regression"),
      why = paste("The outcome is a count in a", context, "setting. A numeric outcome is not automatically suitable for OLS."),
      checks = c("Check exposure and zero frequency", "Compare the mean and variance", "Decide whether overdispersion or excess zeros are present"),
      evaluation = c("Out-of-sample deviance", "MAE", "Calibration by predicted-count range"),
      workflow = "Extend the workflow set before modeling",
      caution = "Do not force a count outcome into OLS only because it is numeric."
    ))
  }

  result(
    primary = "Nominal-outcome model outside the current workflow set",
    candidates = c("Multinomial logistic regression"),
    why = paste("The outcome contains unordered categories in a", context, "setting."),
    checks = c("Confirm categories have no natural order", "Audit rare classes", "Define a reference category"),
    evaluation = c("Confusion matrix", "Macro-averaged metrics", "Probability calibration"),
    workflow = "Extend the workflow set before modeling",
    caution = "Do not use ordered logit unless the categories have a defensible order."
  )
}

recommend_model <- function(purpose,
                            structure,
                            outcome,
                            dynamics = "ar",
                            causal_design = "none",
                            panel_strategy = character(0)) {
  if (purpose == "descriptive") {
    return(result(
      primary = "Descriptive analysis - no regression is required yet",
      candidates = c("Means and proportions", "Grouped summaries", "Distribution and trend plots"),
      why = "The question asks what happened, not what predicts or causes the outcome.",
      checks = c("Define the population and unit of observation", "Audit missing values and duplicates", "Verify the outcome definition", "Report sample size and time coverage"),
      evaluation = c("Correct definitions", "Representative summaries", "Clear and non-misleading visuals"),
      workflow = "Data audit and descriptive analysis"
    ))
  }

  if (purpose == "causal") {
    if (causal_design == "randomized") {
      return(result(
        primary = "Randomized experiment / A-B test",
        candidates = c("Difference in means", "Experimental OLS", "Covariate-adjusted experimental OLS"),
        why = "Treatment was randomly assigned, so the assignment mechanism identifies the causal effect.",
        checks = c("Confirm the randomization unit", "Audit the treatment-control ratio", "Check baseline balance", "Inspect noncompliance, attrition, and spillovers"),
        evaluation = c("Intent-to-treat estimate", "Confidence interval", "Minimum meaningful effect", "Guardrail outcomes"),
        workflow = "Randomized Experiment / A-B Test Workflow",
        caution = "Cluster standard errors at the randomization level when assignment is clustered."
      ))
    }

    if (causal_design == "did") {
      return(result(
        primary = "Difference-in-Differences (DID)",
        candidates = c("Raw 2x2 DID", "DID regression", "Event study when multiple periods are available"),
        why = "The design has treatment and comparison groups observed before and after treatment.",
        checks = c("Define treatment and control groups", "Confirm the policy date", "Plot multiple pre-treatment periods", "Check anticipation, spillovers, and simultaneous policies"),
        evaluation = c("ATT estimate", "Clustered confidence interval", "Parallel-trends evidence", "Targeted placebo and robustness checks"),
        workflow = "Difference-in-Differences Workflow",
        caution = "An interaction term alone does not create causal identification; parallel trends and design quality do."
      ))
    }

    if (causal_design == "iv") {
      return(result(
        primary = "Instrumental Variables / Two-Stage Least Squares",
        candidates = c("OLS baseline", "First stage", "Reduced form", "2SLS"),
        why = "The key explanatory variable is endogenous and a proposed instrument may isolate exogenous variation.",
        checks = c("Explain the source of endogeneity", "Defend relevance", "Defend independence and the exclusion restriction", "Check first-stage strength and instrument variation"),
        evaluation = c("2SLS estimate and robust confidence interval", "First-stage F statistic or appropriate weak-IV statistic", "Falsification checks", "LATE interpretation when applicable"),
        workflow = "IV / 2SLS Workflow",
        caution = "Instrument validity is primarily a research-design argument; it cannot be proven by significance alone."
      ))
    }

    return(result(
      primary = "No credible causal design identified yet",
      candidates = c("Reframe as association", "Find a randomized, DID, or IV design"),
      why = "A causal question requires an identification strategy, not only a regression model.",
      checks = c("Identify the treatment or exposure", "State the counterfactual", "List likely confounders", "Look for a defensible source of exogenous variation"),
      evaluation = c("Credibility of identification assumptions", "Sensitivity to alternative explanations"),
      workflow = "Return to research-design selection",
      caution = "Do not describe an ordinary regression coefficient as causal."
    ))
  }

  if (outcome %in% c("count", "nominal")) {
    return(unsupported_outcome(outcome, structure))
  }

  prediction_note <- if (purpose == "prediction") {
    c("Use a genuine hold-out set", "Select the model with out-of-sample performance, not p-values")
  } else {
    c("Report coefficients, uncertainty, and assumptions", "Do not convert association into causation")
  }

  if (structure == "cross_sectional") {
    if (outcome == "continuous") {
      return(result(
        primary = "OLS / Multiple OLS",
        candidates = c("Baseline OLS", "Multiple OLS with justified predictors", "A justified transformation or interaction"),
        why = "The data contain multiple units in one period and the outcome is continuous.",
        checks = c("Inspect missingness and outliers", "Check functional form", "Screen multicollinearity", "Inspect residuals and heteroskedasticity"),
        evaluation = if (purpose == "prediction") c("Test-set MAE", "Test-set RMSE", "Performance versus a mean baseline") else c("Coefficient estimates", "Robust standard errors", "Confidence intervals", "Economic magnitude"),
        workflow = "OLS Workflow",
        caution = paste(prediction_note, collapse = " ")
      ))
    }

    if (outcome == "binary") {
      return(result(
        primary = "Compare LPM, Logit, and Probit",
        candidates = c("Linear Probability Model", "Logit", "Probit"),
        why = "The outcome has two categories and observations are cross-sectional.",
        checks = c("Define which event equals 1", "Audit class balance", "Check LPM predictions outside [0,1]", "Choose a decision threshold only when classification is required"),
        evaluation = if (purpose == "prediction") c("Log loss or Brier score", "ROC-AUC", "Sensitivity and specificity", "Calibration") else c("Average marginal effects", "Robust standard errors", "Confidence intervals"),
        workflow = "Binary Y Workflow",
        caution = paste(prediction_note, collapse = " ")
      ))
    }

    return(result(
      primary = "Ordered Logit / Cumulative Link Model",
      candidates = c("Ordered Logit / CLM"),
      why = "The outcome categories have a meaningful order but unequal spacing should not be assumed.",
      checks = c("Encode the category order explicitly", "Audit sparse outcome levels", "Test the proportional-odds assumption", "Inspect predicted probabilities"),
      evaluation = if (purpose == "prediction") c("Ordinal accuracy", "Log loss", "Probability calibration") else c("Odds ratios or predicted probabilities", "Confidence intervals", "Proportional-odds diagnostics"),
      workflow = "Ordered Y Workflow",
      caution = paste(prediction_note, collapse = " ")
    ))
  }

  if (structure == "time_series") {
    if (outcome != "continuous") {
      return(result(
        primary = "Time-series model outside the current workflow set",
        candidates = c("Dynamic binary or ordinal models"),
        why = "The outcome is not continuous, while the current time-series workflow covers continuous outcomes.",
        checks = c("Confirm the time index and spacing", "Audit serial dependence", "Choose a model designed for the outcome distribution"),
        evaluation = c("Chronological hold-out performance", "Calibration", "Residual dependence"),
        workflow = "Extend the time-series workflow",
        caution = "Do not ignore serial dependence by applying an ordinary cross-sectional model."
      ))
    }

    ts_map <- list(
      static = list("Static time-series OLS", c("Static time-series OLS"), "The question concerns contemporaneous association without explicit lag dynamics."),
      ar = list("Autoregressive model (AR)", c("AR(p)", "Seasonal or trend benchmark when justified"), "Forecasts are based primarily on the outcome's own past values."),
      fdl = list("Finite Distributed Lag model (FDL)", c("FDL with current and lagged X"), "Current and past explanatory variables matter, but lagged Y is not included."),
      ardl = list("Autoregressive Distributed Lag model (ARDL)", c("ARDL with lagged Y and current/lagged X"), "Both outcome persistence and distributed effects of X are relevant.")
    )

    if (dynamics == "var") {
      return(result(
        primary = "Vector Autoregression (VAR)",
        candidates = c("VAR with justified lag length"),
        why = "Several continuous series may affect one another dynamically. Treat the data as a multivariate time series before fitting VAR.",
        checks = c("Confirm synchronized time indexes", "Check stationarity", "Select lag length", "Check stability and residual autocorrelation"),
        evaluation = if (purpose == "prediction") c("Chronological hold-out MAE/RMSE by variable", "Performance versus naive forecasts") else c("Impulse responses when justified", "Granger-predictive relationships", "Model stability"),
        workflow = "Time-Series Workflow - VAR branch",
        caution = "VAR can become heavily parameterized; the number of lags must be supported by the sample size."
      ))
    }

    selected <- ts_map[[dynamics]]
    if (is.null(selected)) selected <- ts_map$ar
    return(result(
      primary = selected[[1]],
      candidates = selected[[2]],
      why = selected[[3]],
      checks = c("Confirm a regular time index", "Reserve a chronological hold-out", "Plot trend and seasonality", "Check stationarity and choose lag length", "Diagnose residual autocorrelation"),
      evaluation = if (purpose == "prediction") c("Rolling or chronological hold-out", "MAE", "RMSE", "Performance versus a naive forecast") else c("Dynamic coefficients", "Short-run and long-run effects when applicable", "Robust uncertainty", "Residual diagnostics"),
      workflow = "Time-Series Workflow",
      caution = "Never use a random train/test split when the goal is forecasting future observations."
    ))
  }

  if (structure == "multivariate_ts") {
    if (outcome != "continuous") {
      return(result(
        primary = "Multivariate time-series model outside the current workflow set",
        candidates = c("Outcome-specific multivariate dynamic model"),
        why = "The current VAR workflow assumes multiple continuous time series.",
        checks = c("Confirm variable distributions", "Check stationarity", "Choose a model compatible with all outcomes"),
        evaluation = c("Chronological hold-out performance", "Residual dependence"),
        workflow = "Extend the multivariate time-series workflow"
      ))
    }
    return(result(
      primary = "Vector Autoregression (VAR)",
      candidates = c("VAR with justified lag length"),
      why = "Multiple continuous series evolve over time and may affect one another dynamically.",
      checks = c("Confirm synchronized time indexes", "Check stationarity", "Select lag length", "Check stability and residual autocorrelation"),
      evaluation = if (purpose == "prediction") c("Chronological hold-out MAE/RMSE by variable", "Performance versus naive forecasts") else c("Impulse responses when justified", "Granger-predictive relationships", "Model stability"),
      workflow = "Time-Series Workflow - VAR branch",
      caution = "VAR can become heavily parameterized; the number of lags must be supported by the sample size."
    ))
  }

  if (structure == "panel") {
    if (outcome != "continuous") {
      return(result(
        primary = "Panel-outcome model outside the current workflow set",
        candidates = c("Panel binary or ordered model", "A course-approved alternative"),
        why = "The same units are observed repeatedly, but the current panel workflow covers continuous outcomes.",
        checks = c("Confirm unit and time identifiers", "Describe panel balance", "Account for within-unit dependence"),
        evaluation = c("Model-specific fit", "Clustered uncertainty", "Out-of-sample design matched to the prediction target"),
        workflow = "Extend the Panel Data Workflow",
        caution = "Do not treat repeated observations from the same unit as independent."
      ))
    }

    primary <- "Pooled OLS, FE, RE, and FD as candidates"
    why <- "The same units are observed over multiple periods, so unobserved unit effects and within-unit dependence must be considered."
    has_correlated <- "correlated" %in% panel_strategy
    has_uncorrelated <- "uncorrelated" %in% panel_strategy
    has_time_shocks <- "time_shocks" %in% panel_strategy
    if (has_correlated && has_uncorrelated) {
      primary <- if (has_time_shocks) "Clarify unit-effect assumptions before choosing FE or RE with time effects" else "Clarify unit-effect assumptions before choosing FE or RE"
      why <- "The panel answers contain incompatible assumptions about whether unit-specific effects are correlated with X."
    } else if (has_correlated && has_time_shocks) primary <- "Two-way Fixed Effects, with FE/FD comparisons"
    else if (has_correlated) primary <- "Fixed Effects or First Differences"
    else if (has_uncorrelated) primary <- "Random Effects, compared with FE and pooled OLS"
    else if (has_time_shocks) primary <- "Two-way Fixed Effects"

    return(result(
      primary = primary,
      candidates = c("Pooled OLS baseline", "Fixed Effects", "Random Effects", "First Differences", "Two-way FE when common time shocks matter"),
      why = why,
      checks = c("Verify unique unit-time keys", "Describe balanced versus unbalanced structure", "Separate within- and between-unit variation", "Use formal model comparisons carefully", "Cluster standard errors at the unit level when appropriate"),
      evaluation = if (purpose == "prediction") c("Choose whether predicting existing or new units", "Use a split that matches that target", "Out-of-sample MAE/RMSE") else c("Within-unit coefficient interpretation", "Clustered confidence intervals", "Sensitivity across pooled, FE, RE, and FD"),
      workflow = "Panel Data Workflow",
      caution = "The FE-versus-RE choice is an assumption and design decision, not a mechanical p-value contest."
    ))
  }

  if (structure == "repeated_cs") {
    if (outcome == "continuous") {
      primary <- "Pooled cross-sectional OLS with time indicators"
      candidates <- c("Pooled cross-sectional OLS", "Time indicators", "Interactions when theoretically justified")
    } else if (outcome == "binary") {
      primary <- "Pooled LPM, Logit, or Probit with time indicators"
      candidates <- c("Pooled LPM", "Pooled Logit", "Pooled Probit", "Time indicators")
    } else {
      primary <- "Pooled Ordered Logit / CLM with time controls"
      candidates <- c("Ordered Logit / CLM", "Time indicators")
    }
    return(result(
      primary = primary,
      candidates = candidates,
      why = "Different units are sampled in multiple periods, so the data are not a panel even though time is present.",
      checks = c("Confirm that individuals are not tracked", "Audit sample-composition changes across periods", "Use time indicators", "Use weights when the sampling design requires them"),
      evaluation = if (purpose == "prediction") c("Use a hold-out design aligned with future-period prediction", "Relevant out-of-sample metrics for the outcome type") else c("Coefficients and confidence intervals", "Sensitivity to changing sample composition"),
      workflow = if (outcome == "continuous") "OLS Workflow with repeated-cross-section adjustments" else "Qualitative Outcome Workflow with repeated-cross-section adjustments",
      caution = "Repeated cross-sections become DID only when a credible treatment-control and pre-post design exists."
    ))
  }

  result(
    primary = "Clarify the data structure",
    candidates = character(0),
    why = "The current answers do not map to a supported workflow.",
    checks = c("Recheck the unit of observation", "Recheck whether the same units repeat over time"),
    evaluation = character(0),
    workflow = "Model Selection Guide"
  )
}
