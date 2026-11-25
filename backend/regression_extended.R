# Stat Studio Stage 4 — fitted regression and interpretable coefficients.
# This file is sourced after statistics_v2.R. No model is stored or exported.
# All calculations use complete cases from the selected, read-only dataset.

.v4_quote <- function(x) paste0('`', gsub('`', '', x, fixed=TRUE), '`')
.v4_bounded <- function(x) if(length(x)==1L && is.finite(x)) as.numeric(x) else NULL
.v4_direction <- function(x) if(x>0) 'higher' else if(x<0) 'lower' else 'unchanged'
.v4_coeff_sentence <- function(item, method, outcome, alpha) {
  if(is.null(item$estimate)) return(paste0(item$label, ': the coefficient was not estimable.'))
  est <- as.numeric(item$estimate)
  if(item$kind == 'intercept') {
    if(method=='linear') return(paste0('Intercept: the fitted ',outcome,' is ',.v2_fmt(est),
      ' when numerical predictors equal zero and categorical predictors are at their reference categories. This baseline may not be meaningful for your data.'))
    return(paste0('Intercept: the baseline log-odds for ',outcome,' = 1 is ',.v2_fmt(est),
      '; this refers to numerical predictors equal to zero and the categorical reference groups.'))
  }
  if(method=='linear') {
    body <- if(item$kind=='category') {
      paste0('Compared with ',item$reference,', category ',item$level,' has an estimated ',.v2_fmt(abs(est)),
        ' units ',.v4_direction(est),' predicted ',outcome)
    } else paste0('A one-unit increase in ',item$predictor,' is associated with ',.v2_fmt(abs(est)),
      ' units ',.v4_direction(est),' predicted ',outcome)
  } else {
    odds <- exp(est)
    body <- if(item$kind=='category') {
      paste0('Compared with ',item$reference,', category ',item$level,' has an estimated odds ratio of ',
        .v2_fmt(odds),' for ',outcome,' = 1')
    } else paste0('A one-unit increase in ',item$predictor,' is associated with an estimated odds ratio of ',
      .v2_fmt(odds),' for ',outcome,' = 1')
  }
  decision <- if(is.null(item$p)) 'The statistical evidence for this individual coefficient could not be assessed.' else
    if(item$p<alpha) paste0('Its coefficient is statistically significant (p = ',.v2_fmt_p(item$p),').') else
      paste0('Its coefficient is not statistically significant at α = ',.v2_fmt(alpha),
        ' (p = ',.v2_fmt_p(item$p),'); this does not prove there is no association.')
  paste0(body,', holding the other predictors constant. ',decision)
}

.v4_regression <- function(d,options,alpha,context='') {
  method <- as.character(options$method %||% '')
  if(!method %in% c('linear','logistic')) stop('This endpoint supports linear and logistic models only.')
  outcome <- .st6_col(d, as.character(options$x %||% ''), TRUE)
  predictors <- unique(as.character(unlist(options$predictors %||% character(),use.names=FALSE)))
  predictors <- predictors[nzchar(predictors) & !is.na(predictors)]
  if(length(predictors)<1L || length(predictors)>8L) stop('Choose 1–8 independent variables (X).')
  if(outcome %in% predictors) stop('The dependent variable (Y) cannot also be a predictor (X).')
  for(nm in predictors) .st6_col(d,nm)

  frame <- d[c(outcome,predictors)]
  for(nm in names(frame)) {
    if(is.numeric(frame[[nm]])) frame[[nm]] <- .st6_clean(frame[[nm]])
    else if(is.factor(frame[[nm]]) || is.character(frame[[nm]])) {
      vv <- trimws(as.character(frame[[nm]])); vv[!is.na(vv)&!nzchar(vv)] <- NA_character_
      frame[[nm]] <- vv
    } else stop('Unsupported predictor type in ',nm,': choose numeric or text categorical data.')
  }
  frame <- frame[stats::complete.cases(frame),,drop=FALSE]
  n <- nrow(frame)
  if(n<max(12L,3L*length(predictors)+3L)) stop('Not enough complete observations for regression.')
  if(length(unique(frame[[outcome]]))<2L) stop('The dependent variable must vary in complete observations.')
  if(method=='logistic' && (!all(frame[[outcome]] %in% c(0,1)) || length(unique(frame[[outcome]]))!=2L))
    stop('Binary logistic regression requires both numeric outcome categories 0 and 1.')

  reference_levels <- options$reference_levels %||% list()
  if(!is.list(reference_levels)) reference_levels <- list()
  actual_refs <- list(); categorical <- list()
  for(nm in predictors) {
    vv <- frame[[nm]]
    if(length(unique(vv))<2L) stop('Predictor ',nm,' must vary.')
    if(is.character(vv)) {
      lv <- sort(unique(vv))
      if(length(lv)>30L) stop('Categorical variable ',nm,' has more than 30 levels.')
      requested <- reference_levels[[nm]] %||% lv[1L]
      requested <- as.character(requested)
      if(length(requested)!=1L || !requested %in% lv) stop('Reference category for ',nm,' is not available in the complete-case data. Choose one of: ',paste(lv,collapse=', '))
      frame[[nm]] <- stats::relevel(factor(vv,levels=lv),ref=requested)
      actual_refs[[nm]] <- requested
      categorical[[nm]] <- as.character(levels(frame[[nm]]))
    } else if(!is.numeric(vv)) stop('Predictor ',nm,' must be numerical or categorical text.')
  }

  formula <- stats::reformulate(vapply(predictors,.v4_quote,character(1)),response=.v4_quote(outcome))
  fit <- if(method=='linear') stats::lm(formula,data=frame) else
    suppressWarnings(stats::glm(formula,data=frame,family=stats::binomial()))
  co_all <- stats::coef(fit)
  if(!length(co_all) || !is.finite(co_all[1])) stop('No estimable regression intercept. Review collinearity and data quality.')
  summary_fit <- summary(fit)
  cm <- summary_fit$coefficients
  mm <- stats::model.matrix(fit)
  assign <- attr(mm,'assign')
  mm_names <- colnames(mm)
  term_labels <- attr(stats::terms(fit),'term.labels')
  results <- list(); rows <- list(); warnings <- character()
  if(any(!is.finite(co_all))) warnings <- c(warnings,'Some coefficients are not estimable, possibly due to redundant predictors or empty category combinations. They are not included in the equation.')
  if(method=='logistic' && !isTRUE(fit$converged)) warnings <- c(warnings,'Logistic regression did not converge; fitted coefficients and probabilities may be unreliable.')
  if(method=='logistic' && any(abs(co_all)>20,na.rm=TRUE)) warnings <- c(warnings,'Very large logistic coefficients suggest possible complete separation or model instability.')

  for(i in seq_along(co_all)) {
    term <- names(co_all)[i]
    est <- .v4_bounded(co_all[i])
    row_index <- match(term,rownames(cm))
    se <- if(is.na(row_index))NULL else .v4_bounded(cm[row_index,2L])
    pv <- if(is.na(row_index))NULL else .v4_bounded(cm[row_index,ncol(cm)])
    idx <- match(term,mm_names)
    assignment <- if(is.na(idx)) 0L else as.integer(assign[idx])
    parent <- if(assignment>=1L && assignment<=length(term_labels)) gsub('`','',term_labels[assignment],fixed=TRUE) else ''
    if(nzchar(parent) && !parent %in% predictors) parent <- predictors[match(assignment,seq_along(predictors))]
    kind <- if(term=='(Intercept)') 'intercept' else if(nzchar(parent) && !is.null(actual_refs[[parent]])) 'category' else 'numeric'
    reference <- if(kind=='category')actual_refs[[parent]] else NULL
    level <- if(kind=='category')substr(term,nchar(parent)+1L,nchar(term)) else NULL
    if(kind=='category' && (!nzchar(level) || !level %in% categorical[[parent]])) {
      # Keep the actual model-matrix column name if its categorical contrast uses unusual naming.
      level <- term
      warnings <- c(warnings,paste0('The label for category coefficient ',term,' could not be matched to a raw category; review model coding.'))
    }
    label <- if(kind=='intercept') 'Intercept' else if(kind=='category')paste0(parent,': ',level,' vs ',reference) else parent
    item <- list(term=term,label=label,kind=kind,predictor=parent,level=level,reference=reference,
      estimate=est,std_error=se,p=pv,odds_ratio=if(method=='logistic' && !is.null(est)) .v4_bounded(exp(est)) else NULL,
      significant=if(is.null(pv))NULL else pv<alpha)
    item$interpretation <- .v4_coeff_sentence(item,method,outcome,alpha)
    results[[length(results)+1L]] <- item
    critical <- if(method=='linear') stats::qt(.975,df=fit$df.residual) else stats::qnorm(.975)
    lower <- if(!is.null(est) && !is.null(se)) .v4_bounded(est-critical*se) else NULL
    upper <- if(!is.null(est) && !is.null(se)) .v4_bounded(est+critical*se) else NULL
    rows[[length(rows)+1L]] <- .v2_row(label,est,se,pv,lower,upper,if(method=='logistic'&&!is.null(est)) .v4_bounded(exp(est)) else NULL)
  }

  terms <- vapply(results,function(item)item$term,character(1))
  coefficients <- vapply(results,function(item)if(is.null(item$estimate))NA_real_ else item$estimate,numeric(1))
  # Express all estimable fitted terms, including nonsignificant terms. Do not auto-select by p-value.
  valid <- which(is.finite(coefficients))
  intercept <- if(length(valid) && terms[valid[1]]=='(Intercept)') sprintf('%.3f',coefficients[valid[1]]) else 'not estimable'
  other <- valid[terms[valid]!='(Intercept)']
  expression <- paste0(if(method=='linear')paste0(outcome,' = ') else paste0('logit(P(',outcome,' = 1)) = '),intercept,
    paste(vapply(other,function(i)paste0(if(coefficients[i]<0)' - ' else ' + ',sprintf('%.3f',abs(coefficients[i])),'(',terms[i],')'),character(1)),collapse=''))

  if(method=='linear') {
    fstat <- summary_fit$fstatistic
    p_overall <- if(is.null(fstat))NULL else .v4_bounded(stats::pf(fstat[1],fstat[2],fstat[3],lower.tail=FALSE))
    rmse <- .v4_bounded(sqrt(mean(stats::residuals(fit)^2)))
    model_stats <- list(n=as.integer(n),p=p_overall,r_squared=.v4_bounded(summary_fit$r.squared),
      adjusted_r_squared=.v4_bounded(summary_fit$adj.r.squared),rmse_training=rmse,
      residual_df=as.integer(fit$df.residual))
    plot <- list(type='scatter',points=.st6_scatter(stats::fitted(fit),stats::residuals(fit)),x_label='Fitted values',y_label='Residuals')
    warnings <- c(warnings,'R² and training RMSE are in-sample measures, not estimates of accuracy on future unseen observations.')
  } else {
    null <- suppressWarnings(stats::glm(stats::reformulate('1',response=.v4_quote(outcome)),data=frame,family=stats::binomial()))
    ll_full <- stats::logLik(fit); ll_null <- stats::logLik(null)
    df_lr <- as.numeric(attr(ll_full,'df')-attr(ll_null,'df'))
    statistic <- 2*as.numeric(ll_full-ll_null)
    p_overall <- if(df_lr>0 && is.finite(statistic)) .v4_bounded(stats::pchisq(statistic,df_lr,lower.tail=FALSE)) else NULL
    pseudo <- if(is.finite(as.numeric(ll_null)) && as.numeric(ll_null)!=0) .v4_bounded(1-as.numeric(ll_full)/as.numeric(ll_null)) else NULL
    model_stats <- list(n=as.integer(n),p=p_overall,aic=.v4_bounded(stats::AIC(fit)),
      likelihood_ratio=.v4_bounded(statistic),lr_df=.v4_bounded(df_lr),mcfadden_pseudo_r_squared=pseudo,
      event_count=as.integer(sum(frame[[outcome]]==1)),non_event_count=as.integer(sum(frame[[outcome]]==0)))
    plot <- list(type='scatter',points=.st6_scatter(seq_len(n),stats::fitted(fit)),x_label='Observation number',y_label=paste0('P(',outcome,' = 1)'))
    warnings <- c(warnings,'Logistic coefficients are changes in log-odds; odds ratios are not probability ratios. Check class balance, calibration and separation.')
  }

  status <- if(is.null(p_overall))'Overall model test unavailable' else if(p_overall<alpha)'Overall model statistically significant' else 'Overall model not statistically significant'
  sig <- vapply(results,function(item)!is.null(item$p)&&item$p<alpha && item$kind!='intercept',logical(1))
  supported <- if(any(sig))paste(vapply(results[sig],function(item)item$label,character(1)),collapse=', ') else 'none of the individual coefficients at the selected alpha'
  simple <- paste0('The fitted ',if(method=='linear')'linear' else 'binary logistic',' model uses ',paste(predictors,collapse=', '),
    ' to examine ',outcome,'. ',status,' (overall p = ',.v2_fmt_p(p_overall),'). ',
    if(method=='linear')paste0('In-sample R² = ',.v2_fmt(model_stats$r_squared),'. ') else '',
    'Individually supported coefficient comparisons: ',supported,'. Open "Explain this model" for the direction and meaning of each coefficient.')
  detailed <- paste0('The fitted equation is ',expression,'. ',status,' (overall p = ',.v2_fmt_p(p_overall),
    ', α = ',.v2_fmt(alpha),'). ',paste(vapply(results,function(item)item$interpretation,character(1)),collapse=' '),
    ' All coefficients describe associations conditional on the specified model; neither significance nor model fit proves causation or out-of-sample predictive quality.')
  table_co <- .v2_table('Individual model coefficients',
    if(method=='logistic') c('Term / category comparison','Estimate','Std. error','p-value','95% CI lower','95% CI upper','Odds ratio (logistic)') else c('Term / category comparison','Estimate','Std. error','p-value','95% CI lower','95% CI upper'),
    if(method=='logistic') rows else lapply(rows,function(row)row[seq_len(6)]))
  tables <- list(.v2_table('Final fitted model — overall significance',
    c('Model','Dependent variable (Y)','Independent variables (X)','n','Overall p-value','Result'),
    list(.v2_row(if(method=='linear')'Multiple linear regression' else 'Binary logistic regression',
      outcome,paste(predictors,collapse=', '),n,p_overall,status))),table_co)
  if(length(actual_refs)) tables <- c(tables,list(.v2_table('Categorical reference groups',c('Independent variable','Reference category','Available categories'),
    lapply(names(actual_refs),function(nm).v2_row(nm,actual_refs[[nm]],paste(categorical[[nm]],collapse=', '))))))
  meta <- lapply(predictors,function(nm)if(is.null(actual_refs[[nm]]))list(variable=nm,kind='numeric',minimum=.v4_bounded(min(frame[[nm]])),maximum=.v4_bounded(max(frame[[nm]])))
    else list(variable=nm,kind='category',levels=as.character(categorical[[nm]]),reference=actual_refs[[nm]]))
  names(meta) <- predictors
  model_stats$model_equation <- expression
  model_stats$overall_significance <- status
  model_stats$model_terms <- results
  model_stats$reference_levels <- actual_refs
  model_stats$predictor_schema <- meta
  list(status='ok',method=method,title=if(method=='linear')'Multiple linear regression' else 'Binary logistic regression',
    alpha=alpha,stats=model_stats,plot=plot,tables=tables,
    warnings=unique(warnings),context=context,
    hypothesis=.v2_hypothesis(method,alpha),decision=.v2_decision(p_overall,alpha,method),
    significant=if(is.null(p_overall))NULL else p_overall<alpha,
    interpretations=list(simple=simple,detailed=detailed))
}
