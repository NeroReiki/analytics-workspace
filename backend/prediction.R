# Stat Studio Stage 5: on-demand predictions from the selected fitted model.
# No model object or worksheet content is persisted on the server.
# The same complete-case cleaning, factor encoding and formula rules as
# regression_extended.R are applied before the model is refitted.

.v5_predict <- function(d, options, inputs, threshold = 0.5) {
  method <- as.character(options$method %||% '')
  if (length(method) != 1L || !method %in% c('linear', 'logistic'))
    stop('The prediction calculator supports multiple linear and binary logistic regression only.')
  outcome <- .st6_col(d, as.character(options$x %||% ''), TRUE)
  predictors <- unique(as.character(unlist(options$predictors %||% character(), use.names = FALSE)))
  predictors <- predictors[!is.na(predictors) & nzchar(predictors)]
  if (length(predictors) < 1L || length(predictors) > 8L)
    stop('Choose 1–8 independent variables (X) for this regression.')
  if (outcome %in% predictors) stop('Dependent variable cannot also be an independent variable.')
  for (nm in predictors) .st6_col(d, nm)
  if (!is.list(inputs) || is.null(names(inputs)) ||
      !setequal(names(inputs), predictors) || anyDuplicated(names(inputs)))
    stop('Prediction inputs must contain one value for each fitted predictor, with no extra fields.')
  threshold <- suppressWarnings(as.numeric(threshold))
  if (length(threshold) != 1L || !is.finite(threshold) || threshold <= 0 || threshold >= 1)
    stop('Classification threshold must be greater than 0 and less than 1.')

  frame <- d[c(outcome, predictors)]
  for (nm in names(frame)) {
    if (is.numeric(frame[[nm]])) frame[[nm]] <- .st6_clean(frame[[nm]])
    else if (is.factor(frame[[nm]]) || is.character(frame[[nm]])) {
      vv <- trimws(as.character(frame[[nm]]))
      vv[!is.na(vv) & !nzchar(vv)] <- NA_character_
      frame[[nm]] <- vv
    } else stop('Unsupported predictor type in ', nm, '.')
  }
  frame <- frame[stats::complete.cases(frame), , drop=FALSE]
  n <- nrow(frame)
  if (n < max(12L, 3L * length(predictors) + 3L))
    stop('Not enough complete observations to fit this model.')
  if (length(unique(frame[[outcome]])) < 2L)
    stop('The dependent variable must vary in complete observations.')
  if (method == 'logistic' &&
      (!all(frame[[outcome]] %in% c(0, 1)) || length(unique(frame[[outcome]])) != 2L))
    stop('Binary logistic regression requires both numeric outcome categories 0 and 1.')

  reference_levels <- options$reference_levels %||% list()
  if (!is.list(reference_levels)) reference_levels <- list()
  for (nm in predictors) {
    vv <- frame[[nm]]
    if (length(unique(vv)) < 2L) stop('Predictor ', nm, ' must vary.')
    if (is.character(vv)) {
      lv <- sort(unique(vv))
      if (length(lv) > 15L) stop('Categorical variable ', nm, ' has more than 15 levels.')
      requested <- as.character(reference_levels[[nm]] %||% lv[1L])
      if (length(requested) != 1L || is.na(requested) || !requested %in% lv)
        stop('Reference category for ', nm, ' is not available in the model data.')
      frame[[nm]] <- stats::relevel(factor(vv, levels=lv), ref=requested)
    } else if (!is.numeric(vv)) stop('Predictor ', nm, ' must be numeric or categorical text.')
  }

  formula <- stats::reformulate(vapply(predictors, .v4_quote, character(1)),
                                response=.v4_quote(outcome))
  fit <- if (method == 'linear') stats::lm(formula, data=frame) else
    suppressWarnings(stats::glm(formula, data=frame, family=stats::binomial()))
  coefficients <- stats::coef(fit)
  if (!length(coefficients) || any(!is.finite(coefficients)))
    stop('Some model coefficients cannot be estimated reliably. Review redundant predictors or sparse category combinations before predicting.')
  if (method == 'logistic' && !isTRUE(fit$converged))
    stop('The binary logistic model did not converge. Predictions are disabled for this fitted model.')

  # Construct new data from a single existing model row, preserving factor
  # levels, numeric types and treatment contrasts used in the original fit.
  newdata <- frame[1L, predictors, drop=FALSE]
  checked <- list()
  warnings <- character()
  for (nm in predictors) {
    supplied <- inputs[[nm]]
    if (length(supplied) != 1L || is.null(supplied) || is.list(supplied) || is.na(supplied))
      stop('Enter exactly one non-missing value for ', nm, '.')
    if (is.factor(frame[[nm]])) {
      selected <- as.character(supplied)
      allowed <- levels(frame[[nm]])
      if (!selected %in% allowed)
        stop('Unknown category for ', nm, '. Choose one of: ', paste(allowed, collapse=', '), '.')
      newdata[[nm]][1L] <- selected
      checked[[nm]] <- selected
    } else {
      # Accept a typed numeric value or a numeric input string from React.
      if (!is.numeric(supplied) && !is.character(supplied))
        stop('Predictor ', nm, ' needs a numerical value.')
      text <- trimws(as.character(supplied))
      if (!nzchar(text)) stop('Enter a numerical value for ', nm, '.')
      value <- suppressWarnings(as.numeric(text))
      if (!is.finite(value)) stop('Predictor ', nm, ' requires a finite numerical value.')
      newdata[[nm]][1L] <- value
      checked[[nm]] <- value
      low <- min(frame[[nm]]); high <- max(frame[[nm]])
      if (value < low || value > high)
        warnings <- c(warnings, paste0(nm, ' = ', .v2_fmt(value),
          ' is outside the observed training range [', .v2_fmt(low), ', ', .v2_fmt(high),
          ']. This is extrapolation; the prediction may be unreliable.'))
    }
  }

  base <- list(status='ok', method=method, outcome=outcome,
    n_training=as.integer(n), inputs=checked, warnings=warnings)
  if (method == 'linear') {
    estimate <- suppressWarnings(stats::predict(fit, newdata=newdata, interval='prediction', level=0.95))
    if (!is.matrix(estimate) || nrow(estimate) != 1L ||
        !all(is.finite(estimate[1L, c('fit','lwr','upr')])))
      stop('A reliable linear prediction interval could not be calculated. Review model rank and residual variation.')
    base$estimate <- .v4_bounded(estimate[1L, 'fit'])
    base$prediction_interval <- list(lower=.v4_bounded(estimate[1L, 'lwr']),
                                     upper=.v4_bounded(estimate[1L, 'upr']), level=0.95)
    base$explanation <- paste0('Predicted ', outcome, ' = ', .v2_fmt(base$estimate),
      ' for the values entered. The 95% prediction interval describes uncertainty for one new observation, ',
      'conditional on the model assumptions. It is not a guarantee or a confidence interval for the population mean.')
  } else {
    link <- suppressWarnings(stats::predict(fit, newdata=newdata, type='link', se.fit=TRUE))
    eta <- as.numeric(link$fit[1L]); se <- as.numeric(link$se.fit[1L])
    if (length(eta) != 1L || !is.finite(eta)) stop('No finite logistic probability could be predicted.')
    probability <- as.numeric(stats::plogis(eta))
    base$probability <- .v4_bounded(probability)
    base$non_event_probability <- .v4_bounded(1 - probability)
    base$threshold <- threshold
    base$predicted_class <- as.integer(probability >= threshold)
    if (length(se) == 1L && is.finite(se)) {
      z <- stats::qnorm(0.975)
      base$probability_confidence_interval <- list(
        lower=.v4_bounded(stats::plogis(eta-z*se)),
        upper=.v4_bounded(stats::plogis(eta+z*se)), level=0.95)
    } else warnings <- c(warnings, 'An approximate confidence interval for the event probability was unavailable.')
    if (any(abs(coefficients) > 20))
      warnings <- c(warnings, 'Very large logistic coefficients suggest potential separation or unstable event probabilities.')
    base$explanation <- paste0('Estimated probability of ', outcome, ' = 1 is ',
      .v2_fmt(100*probability), '%. With threshold ', .v2_fmt(threshold), ', predicted class is ',
      base$predicted_class, '. This is an estimated probability, not a certain outcome. ',
      'The 95% confidence interval, when available, describes estimation uncertainty, not prediction coverage for a single case.')
    base$warnings <- unique(warnings)
  }
  base
}

api <- plumber::pr_post(api, '/excel/predict-v2', function(req,res) {
  tryCatch({
    body <- req$body
    if (is.character(body) && length(body)==1L) body <- charToRaw(body)
    if (!is.raw(body) || !length(body)) stop('Prediction request body must contain raw JSON.')
    if (length(body) > 40*1024^2) stop('Prediction request exceeds 40 MB.')
    payload <- jsonlite::fromJSON(rawToChar(body), simplifyVector=FALSE)
    if (!is.list(payload) || !is.list(payload$options)) stop('Missing fitted regression settings.')
    bytes <- jsonlite::base64_dec(.st6_require(payload$workbook, 'Missing workbook data.'))
    if (length(bytes) > MAX_UPLOAD_SIZE) stop('Dataset exceeds upload limit.')
    sheet <- .st6_require(payload$sheet, 'Select a worksheet.')
    frame <- .analytics_read_workbook(list(body=bytes), sheet)
    .v5_predict(frame, payload$options, payload$inputs, payload$threshold %||% 0.5)
  }, error=function(e) {
    res$status <- 422L
    list(status='error', message=substr(conditionMessage(e),1,600))
  })
}, parsers='octet', serializer=plumber::serializer_json(auto_unbox=TRUE,na='null',digits=12))
