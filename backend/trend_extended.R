# Stat Studio Stage 6 — exploratory trend summaries and consistent fitted-line visualization.
# This is a descriptive view of a row-level linear regression. It is NOT forecasting
# or a substitute for panel/time-series/survey-design models.
.v6_trend <- function(d, options, alpha, context = '') {
  measure <- .st6_col(d, as.character(options$x %||% ''), TRUE)
  time_name <- .st6_col(d, as.character(options$time %||% ''), FALSE)
  raw_time <- d[[time_name]]
  y <- .st6_clean(as.numeric(d[[measure]]))

  calendar <- inherits(raw_time, c('Date','POSIXt'))
  year_named <- grepl('^(year|tahun|fiscal[ _-]?year|reporting[ _-]?year)(?:[ _-].*)?$',
                      trimws(time_name), ignore.case=TRUE, perl=TRUE)
  if(calendar) {
    # Calendar dates are summarized by *calendar year*, with one row per year.
    times <- suppressWarnings(as.numeric(format(raw_time, '%Y')))
  } else {
    times <- suppressWarnings(as.numeric(as.character(raw_time)))
    if(any(!is.na(raw_time) & !is.finite(times)))
      stop('Choose a numerical year/period or a proper Excel date/time column.')
  }
  ok <- is.finite(times) & is.finite(y)
  yy <- y[ok]; tt <- times[ok]
  n <- length(yy)
  periods <- sort(unique(tt))
  if(n < 4L || length(periods) < 3L)
    stop('Time Trend requires at least four complete observations and three distinct time periods.')
  if(length(periods) > 240L)
    stop('More than 240 distinct periods detected. Aggregate the data to a suitable reporting frequency first.')
  if(any(periods < -1e9 | periods > 1e9))
    stop('Time values are outside a usable range. Check the selected time column.')
  annual <- isTRUE(calendar) || (isTRUE(year_named) && all(abs(periods-round(periods))<1e-8))
  unit <- if(annual) 'year' else 'time unit'
  period_name <- if(annual) 'Year' else 'Time period'
  fitted <- stats::lm(yy ~ tt)
  sm <- summary(fitted)
  if(nrow(sm$coefficients) < 2L)
    stop('The time trend slope could not be estimated from these observations.')
  slope <- .v2_num(unname(stats::coef(fitted)[2L]))
  pv <- .v2_num(sm$coefficients[2L,4L]); t_stat <- .v2_num(sm$coefficients[2L,3L])
  r2 <- .v2_num(sm$r.squared)
  groups <- lapply(periods, function(period) {
    vals <- yy[tt == period]
    list(x=.v2_num(period), y=.v2_num(mean(vals)), n=as.integer(length(vals)),
         sd=if(length(vals)>1L) .v2_num(stats::sd(vals)) else NULL,
         fit=.v2_num(unname(stats::predict(fitted, newdata=data.frame(tt=period)))[1L]),
         label=if(annual) sprintf('%d',as.integer(round(period))) else format(period,trim=TRUE,scientific=FALSE))
  })
  table_rows <- lapply(groups, function(z) .v2_row(z$label,z$n,z$y,z$sd,z$fit))
  repeated <- anyDuplicated(tt) > 0L
  warnings <- character()
  if(repeated) warnings <- c(warnings,
    'Multiple observations share the same period. Period averages are shown for readability, but the regression still uses individual rows and assumes independence; repeated households, clustering or panel data may require a different model.')
  if(length(periods)<6L) warnings <- c(warnings,
    'The trend contains fewer than six distinct periods. Interpret trend p-values cautiously.')
  if(is.null(pv)) warnings <- c(warnings,
    'The trend p-value could not be estimated reliably; inspect variability and the available time periods.')
  warnings <- c(warnings, 'Exploratory time trend only: this is not a time-series forecast and does not account for autocorrelation, seasonality, survey weights or repeated-measures design.')
  direction <- if(is.null(slope)) 'unavailable' else if(slope>0) 'increase' else if(slope<0) 'decrease' else 'no estimated change'
  amount <- if(is.null(slope)) 'unavailable' else .v2_fmt(abs(slope))
  evidence <- if(is.null(pv)) 'The statistical evidence could not be evaluated.' else if(pv<alpha)
    'This slope is statistically different from zero under the ordinary independent-observation model.' else
    'The data do not provide sufficient evidence of a nonzero linear slope under the ordinary independent-observation model.'
  simple <- paste0('Across ',length(periods),' observed ',if(annual)'years' else 'time periods',
    ', the fitted line indicates ',if(direction=='no estimated change')'no estimated change' else paste0('an estimated ',direction,' of ',amount,' units of ',measure,' per ',unit),
    '. ',evidence,' The chart shows average ',measure,' in each period and a fitted line; those averages do not remove any independence or repeated-observation concerns. This analysis is not a forecast.')
  detailed <- paste0('Outcome (Y): ',measure,'. Time variable (X): ',time_name,'. Complete records: ',n,
    '; distinct periods: ',length(periods),'. Estimated ',unit,' slope = ',.v2_fmt(slope),
    '; t = ',.v2_fmt(t_stat),'; p = ',.v2_fmt_p(pv),'; α = ',.v2_fmt(alpha),
    '; row-level R² = ',.v2_fmt(r2),'. H₀: the linear time slope equals zero. ',
    if(is.null(pv))'No statistical decision is available.' else if(pv<alpha)'Reject H₀.' else 'Fail to reject H₀.',
    ' ',evidence,' The fitted model is estimated from individual observations, while plotted points are period means.',
    ' The p-value assumes independent residuals and appropriate model conditions; repeated subjects, autocorrelation and clustering are not accounted for.')
  list(status='ok',method='trend',title=paste0('Exploratory time trend — ',measure),alpha=alpha,
    stats=list(n=as.integer(n),estimate=slope,annual_change=if(annual)slope else NULL,
               time_unit=unit,period_count=as.integer(length(periods)),p=pv,
               t_statistic=t_stat,r_squared=r2,period_summary=groups),
    tables=list(.v2_table(paste0(period_name,' summary — ',measure),
       c(period_name,'Valid n','Average','SD','Fitted trend'),table_rows)),
    plot=list(type='trend_summary',points=groups,raw_points=.st6_scatter(tt,yy,limit=250L),
              x_label=time_name,y_label=measure,annual=annual),
    warnings=unique(warnings),context=context,
    hypothesis=list(null='The linear time slope equals zero.',alternative='The linear time slope is not zero.'),
    decision=if(is.null(pv))'Statistical decision unavailable' else if(pv<alpha)'Reject H₀' else 'Fail to reject H₀',
    significant=if(is.null(pv))NULL else pv<alpha,
    interpretations=list(simple=simple,detailed=detailed))
}
