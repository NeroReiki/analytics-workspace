# Stat Studio â€” Stage 2 Statistical Readiness (read-only preflight).
# Loaded AFTER statistics_v2.R. No packages beyond those already used by Stat Studio.
# Checks can flag known risks but cannot establish sampling independence or causality.

.sr7_readiness <- function(d, options) {
  method <- as.character(options$method %||% '')
  supported <- c('describe','categorical_describe','normality','correlation_matrix','ttest','wilcoxon',
    'paired_ttest','paired_wilcoxon','anova','kruskal','chisquare','fisher',
    'linear','logistic','trend','pca','kmeans')
  issues <- list(); checked <- character(); observed <- 0L
  add <- function(severity, code, title, detail, action) {
    if(any(vapply(issues,function(z)identical(z$code,code),logical(1)))) return(invisible(NULL))
    issues[[length(issues)+1L]] <<- list(severity=severity,code=code,
      title=title,detail=detail,action=action)
    invisible(NULL)
  }
  fatal <- function(code,title,detail,action) add('block',code,title,detail,action)
  caution <- function(code,title,detail,action) add('warning',code,title,detail,action)
  note <- function(code,title,detail,action) add('info',code,title,detail,action)
  if(!method %in% supported) {
    fatal('method','Unknown statistical method','This method is not supported by the current engine.','Choose one of the available methods.')
    return(list(status='cannot_run',label='Cannot run',issues=issues,checked=checked,observations=0L))
  }
  col <- function(name, numeric=FALSE) {
    if(is.null(name)||length(name)!=1L||!is.character(name)||!nzchar(trimws(name))) {
      fatal('selection','Choose the required variables','An input variable was not selected.','Complete the variable selectors.')
      return(NULL)
    }
    if(!name %in% names(d)) {
      fatal('missing_column','Variable not found',paste('The dataset does not contain',name),'Select a column from the uploaded worksheet.')
      return(NULL)
    }
    if(numeric && (!is.numeric(d[[name]]) || inherits(d[[name]],c('Date','POSIXt')))) {
      fatal('wrong_type','Numeric variable required',paste(name,'is not a suitable numeric column.'),'Select a numerical measurement for this role.')
      return(NULL)
    }
    checked <<- unique(c(checked,name))
    z<-d[[name]]
    if(is.numeric(z)) { z[!is.finite(z)]<-NA_real_ }
    z
  }
  selected <- function(x) {
    if(is.null(x))return(character())
    y<-unique(as.character(unlist(x,use.names=FALSE)))
    y[!is.na(y)&nzchar(trimws(y))]
  }
  complete <- function(v) {
    if(is.null(v))return(logical())
    if(is.numeric(v))return(is.finite(v))
    !is.na(v)&nzchar(trimws(as.character(v)))
  }
  finite <- function(v) if(is.null(v)) numeric() else as.numeric(v[is.finite(v)])
  sufficient <- function(n,need,context) if(n<need)fatal('sample',paste('Not enough complete',context),
    paste(n,'complete observations available; at least',need,'are needed.'),'Select variables with sufficient complete observations or a different method.')
  missing_check <- function(n,total) {
    observed <<- as.integer(n)
    if(total>0&&n<total) {
      lost<-total-n
      if(lost/total>=0.2) caution('missing','Many records excluded',
        paste(lost,'of',total,'rows are excluded because one or more selected variables are missing.'),
        'Inspect missingness and consider whether complete-case analysis could bias the result.')
      else if(lost>0)note('missing_small','Some records excluded',
        paste(lost,'of',total,'rows are excluded due to missing selected values.'),
        'Check whether missing observations could affect the interpretation.')
    }
  }
  outliers <- function(v) {
    v<-finite(v);if(length(v)<8||length(unique(v))<4)return(invisible(NULL))
    q<-as.numeric(stats::quantile(v,c(.25,.75),names=FALSE));iqr<-diff(q)
    if(is.finite(iqr)&&iqr>0) {
      flagged<-sum(v<q[1]-3*iqr | v>q[2]+3*iqr)
      if(flagged>0)caution('extremes','Extreme numerical values detected',
        paste(flagged,'observations fall beyond 3 Ã— IQR from the quartiles.'),
        'Review these values, their meaning, and influential-case diagnostics; do not remove legitimate values automatically.')
    }
  }
  low_groups<-function(g, min_required=2L) {
    t<-table(g)
    if(!length(t))return(invisible(NULL))
    if(any(t<min_required))fatal('group_small','Insufficient observations in some groups',
      paste('Smallest group has',min(t),'observation(s).'),
      'Collect more observations or choose a method compatible with the group sizes.')
    else if(any(t<10))caution('group_small','Small group sample size',
      paste('Smallest group has',min(t),'observations.'),
      'Review the distributions and whether the chosen test is reliable with this sample size.')
  }
  # Every inferential method relies on assumptions not recorded in column types.
  if(method %in% c('ttest','wilcoxon','anova','kruskal','chisquare','fisher',
     'correlation_matrix','linear','logistic','trend','pca','kmeans'))
    note('design','Sampling design not automatically verified',
      'Column values alone cannot establish independence, survey weights, repeated subjects or clustering.',
      'Confirm how observations were collected. Choose a design-aware model if needed.')
  if(method=='categorical_describe') {
    v <- col(as.character(options$x %||% ''), FALSE)

    if(!is.null(v)) {
        valid <- !is.na(v) & nzchar(trimws(as.character(v)))
        n <- sum(valid)

        missing_check(n, nrow(d))
        sufficient(n, 1L, 'observations')
    }
  } else if(method %in% c('describe','normality')) {
    v<-col(as.character(options$x %||% ''),TRUE)
    if(!is.null(v)) {
      v<-finite(v);n<-length(v);missing_check(n,nrow(d))
      sufficient(n,if(method=='normality')3L else 1L,'observations')
      if(method=='normality'&&n>5000)fatal('too_many','Shapiroâ€“Wilk sample too large',
        paste(n,'nonmissing values; this implementation supports at most 5,000.'),
        'Use a suitable sample with a documented sampling strategy or graphical checks.')
      if(method=='normality'&&length(unique(v))<2)fatal('constant','No variation',
        'The selected values are all the same.','Choose a variable with variation.')
      if(method=='normality'&&n>=3&&n<=5000&&length(unique(v))>=2&&length(unique(v))<.1*n)
        caution('ties','Many identical values',
          'Shapiroâ€“Wilk assumes continuous measurements; many ties make the normality check less informative.',
          'Inspect measurement precision and the distribution plot.')
      if(method=='describe')outliers(v)
    }
  } else if(method=='correlation_matrix') {
    vars<-selected(options$variables)
    if(length(vars)<2||length(vars)>12)fatal('variables','Select 2â€“12 variables',
      'Correlation requires between 2 and 12 numerical measurements.',
      'Select an appropriate set of measurements.')
    values<-lapply(vars,function(s)col(s,TRUE)); names(values)<-vars
    if(length(values)>=2&&!any(vapply(values,is.null,logical(1)))) {
      combinations<-utils::combn(vars,2,simplify=FALSE);usable<-0L;weak<-0L
      for(pair in combinations){a<-values[[pair[1]]];b<-values[[pair[2]]];keep<-is.finite(a)&is.finite(b)
        if(sum(keep)>=4 && length(unique(a[keep]))>1 && length(unique(b[keep]))>1)usable<-usable+1L else weak<-weak+1L}
      observed<-as.integer(sum(stats::complete.cases(as.data.frame(values))))
      if(usable==0)fatal('pairs','No testable variable pairs','Every pair lacks enough complete varying observations.','Choose other numeric variables.')
      else if(weak>0)caution('pairs','Some correlations cannot be tested',paste(weak,'of',length(combinations),'pairs lack sufficient complete, varying observations.'),
        'Review the pair-specific sample sizes and missing values.')
      if(observed < nrow(d))
        caution('pairwise_missing','Missing values affect correlation sample sizes',
          paste(nrow(d)-observed,'rows do not contain values for every selected variable. Each pair uses its own complete cases.'),
          'Read the paired n for every relationship; estimates may refer to different subsets of observations.')
      if(identical(as.character(options$variant %||% 'pearson'),'pearson')) {
        for(v in values) outliers(v)
        note('linearity','Pearson measures linear association','A strong nonlinear relationship can still produce a small Pearson coefficient.',
          'Inspect scatterplots; Spearman or Kendall may suit monotonic relationships.')
      }
    }
  } else if(method=='anova') {
    typ<-as.character(options$anova_type %||% 'one_way')
    if(!typ%in%c('one_way','welch','two_way','factorial','ancova','manova'))fatal('anova_type','Unsupported ANOVA design','The selected ANOVA design is unknown.','Choose an available ANOVA method.')
    fs<-if(typ%in%c('one_way','welch'))selected(options$group)else selected(options$factors)
    ys<-selected(options$outcomes)
    cs<-if(typ=='ancova')selected(options$covariates)else character()
    needf<-if(typ%in%c('two_way','factorial'))2L else 1L
    maxf<-if(typ=='factorial')3L else if(typ%in%c('two_way','ancova','manova'))2L else 1L
    if(length(fs)<needf||length(fs)>maxf||(typ=='two_way'&&length(fs)!=2L))
      fatal('anova_factors','Choose the correct number of categorical factors',paste(typ,'requires',needf,'to',maxf,'factor(s).'),'Update the grouping-factor selection.')
    miny<-if(typ=='manova')2L else 1L
    maxy<-if(typ=='manova')6L else if(typ%in%c('one_way','welch'))8L else 1L
    if(length(ys)<miny||length(ys)>maxy)
      fatal('anova_outcomes','Choose the correct number of numeric outcomes',paste(typ,'requires',miny,'to',maxy,'outcome(s).'),'Review your dependent-variable selection.')
    if(typ=='ancova'&&(length(cs)<1L||length(cs)>3L))
      fatal('anova_covariates','Choose 1 to 3 numeric covariates','ANCOVA adjusts for numerical measurements.','Select at least one numerical covariate.')
    if(anyDuplicated(c(ys,fs,cs)))
      fatal('anova_overlap','Variables have overlapping roles','An outcome, grouping factor, and covariate must all refer to different columns.','Choose distinct variables.')
    factor_values<-lapply(fs,function(nm)col(nm,FALSE));outcome_values<-lapply(ys,function(nm)col(nm,TRUE));cov_values<-lapply(cs,function(nm)col(nm,TRUE))
    all_values<-c(factor_values,outcome_values,cov_values)
    if(length(all_values)>0L && !any(vapply(all_values,is.null,logical(1)))&&length(fs)>=1L&&length(ys)>=1L) {
      keep<-Reduce(`&`,lapply(all_values,complete));n<-sum(keep)
      missing_check(n,nrow(d));sufficient(n,6L,'ANOVA observations')
      g<-lapply(factor_values,function(v)factor(as.character(v[keep])));names(g)<-fs
      for(i in seq_along(g)) {
        nlev<-nlevels(g[[i]])
        if(nlev<2L||nlev>20L)fatal('anova_levels',paste('Invalid levels for',fs[i]),paste(nlev,'non-empty levels; 2 to 20 supported.'),'Choose a suitable grouping column.')
        if(nlev>=2L&&min(table(g[[i]]))<3L)caution('anova_small_groups',paste('Small groups in',fs[i]),'At least one group contains fewer than 3 observations.','Collect more data or use a test robust to small groups where suitable.')
      }
      if(length(g)>1L) {
        ct<-do.call(table,g)
        cells<-length(ct)
        if(cells>48L)fatal('anova_many_cells','Too many factorial combinations',paste(cells,'possible factor combinations (maximum 48).'),'Select fewer levels or a simpler design.')
        else if(any(ct==0))caution('anova_empty_cells','Missing factor combinations',paste(sum(ct==0L),'combinations have no complete observations.'),'Some model effects or adjusted contrasts may be unestimable; review the design.')
        else if(any(ct<3L))caution('anova_sparse_cells','Small factorial cells',paste(sum(ct<3L),'combinations have fewer than 3 observations.'),'Interpret interactions and variance assumptions cautiously.')
      }
      if(typ%in%c('one_way','welch')) {
        count<-table(g[[1L]])
        if(any(count<2L))fatal('anova_two_per_group','At least 2 records per group',paste('Smallest complete group has',min(count),'observation(s).'),'Choose a larger sample or a different analysis.')
        if(length(ys)>=1L&&all(count>=2L)) {
          v<-outcome_values[[1L]][keep];vars<-vapply(split(v,g[[1L]]),stats::var,numeric(1));pos<-vars[is.finite(vars)&vars>0]
          if(length(pos)>1L&&max(pos)/min(pos)>4L)
            caution('anova_heterogeneity','Unequal group variance screening',paste('Largest positive group variance is',round(max(pos)/min(pos),1),'times the smallest.'),'Consider Welch ANOVA with Gamesâ€“Howell post-hoc comparisons; inspect residual plots.')
        }
      }
      if(typ=='manova') {
        if(n<=length(ys)+max(2L,prod(vapply(g,nlevels,integer(1)))))
          fatal('manova_sample','Sample too small for MANOVA','Number of complete observations is small relative to the number of outcomes and group combinations.','Choose fewer outcomes or obtain more observations.')
        if(length(ys)>1L) {
          z<-as.data.frame(lapply(outcome_values,function(x)x[keep]))
          if(any(vapply(z,function(x)length(unique(x))<2L,logical(1))))fatal('manova_constant','Outcome without variation','At least one selected outcome is constant.','Choose outcomes that vary.')
          else if(n>=length(ys)+2L && qr(as.matrix(z))$rank < length(ys))caution('manova_collinear','Highly dependent outcomes','The outcome matrix appears rank deficient.','Remove duplicate or linearly dependent outcomes before interpreting MANOVA.')
        }
      }
      if(typ=='ancova') {
        for(i in seq_along(cov_values))if(length(unique(cov_values[[i]][keep]))<2L)
          fatal('ancova_constant','Covariate has no variation',paste(cs[i],'is constant among complete records.'),'Choose a varying numerical covariate.')
        note('ancova_slopes','Check homogeneity of regression slopes','ANCOVA assumes the covariate association is comparable across group levels unless interactions are explicitly modeled.','Inspect factor-by-covariate interactions and residual diagnostics; this is not automatically verified.')
      }
      if(typ%in%c('two_way','factorial'))note('anova_type1','Sequential sums of squares','This implementation reports Type I sums of squares. Main-effect p-values depend on factor order in unbalanced designs.','Review design balance; interpret interactions before main effects.')
      if(typ=='welch')note('welch','Unequal variances allowed','Welch uses unequal-variance group comparison and Gamesâ€“Howell pairwise contrasts.','Groups still need independent observations and reasonable sampling support.')
      if(typ=='manova')note('manova_assumptions','Multivariate assumptions','MANOVA additionally depends on covariance structure, multivariate outliers and independent observations.','Inspect these design issues before drawing conclusions.')
    }
  } else if(method %in% c('ttest','wilcoxon','kruskal')) {
    g<-col(as.character(options$group %||% ''))
    vs<-if(method=='anova')selected(options$outcomes %||% options$x) else selected(options$x)
    if(!length(vs)||length(vs)>(if(method=='anova')8 else 1)) fatal('outcome','Select valid outcomes','This method needs the required numerical outcome variable(s).','Review your outcome selection.')
    for(nm in vs) {
      v<-col(nm,TRUE)
      if(is.null(v)||is.null(g))next
      valid<-complete(v)&complete(g);yy<-v[valid];gg<-factor(as.character(g[valid]));n<-length(yy);ng<-nlevels(gg)
      missing_check(n,nrow(d));sufficient(n,if(method=='anova')5L else 4L,'observations')
      if(ng<2 || ng>35)fatal('groups','Invalid number of groups',paste(ng,'nonempty groups detected; 2â€“35 are supported.'),'Use a suitable categorical grouping variable.')
      if(method %in% c('ttest','wilcoxon')&&ng!=2)fatal('two_groups','Exactly two groups required',
        paste(ng,'groups detected.'),'Choose a categorical variable with exactly two groups.')
      if(ng>1 && n<=ng)fatal('degrees','Insufficient residual degrees of freedom','There are not enough observations relative to groups.','Increase sample size or reduce groups.')
      if(ng>=2) {
        low_groups(gg, if(method %in% c('ttest','anova'))2L else 1L)
        sv<-vapply(split(yy,gg),function(z)if(length(z)>1)stats::var(z) else NA_real_,numeric(1))
        pos<-sv[is.finite(sv) & sv>0]
        if(method=='anova'&&length(pos)>=2&&max(pos)/min(pos)>4)
          caution('hetero','Unequal within-group variances (screening)',
            'The ratio of the largest to smallest positive group variance exceeds 4. This is a heuristic, not a formal assumption test.',
            'Inspect residuals and consider Welch ANOVA; do not assume classical ANOVA is robust for this design.')
        if(method=='ttest'&&all(is.finite(sv))&&all(sv==0))
          caution('variance','No within-group variation','Both groups contain constant values; a t-test may be undefined.','Check observations and consider an appropriate exact or descriptive comparison.')
      }
      if(method %in% c('ttest','anova'))outliers(yy)
    }
  } else if(method %in% c('paired_ttest','paired_wilcoxon')) {
    a<-col(as.character(options$x %||% ''),TRUE);b<-col(as.character(options$y %||% ''),TRUE)
    if(!is.null(a)&&!is.null(b)) {
      keep<-complete(a)&complete(b);delta<-a[keep]-b[keep];n<-sum(keep)
      missing_check(n,nrow(d));sufficient(n,3L,'pairs')
      if(n>=3 && method=='paired_ttest' && stats::sd(delta)==0)
        fatal('constant_difference','Paired differences have zero variation','The paired t-statistic cannot be estimated reliably when all differences are identical.','Inspect the pairs and choose an appropriate descriptive comparison.')
      if(method=='paired_ttest'&&n<20)caution('small_paired','Small paired sample',
        paste(n,'complete matched pairs.'),'Inspect the distribution of paired differences and verify the matching design.')
      if(method=='paired_wilcoxon'&&sum(delta!=0)==0)fatal('all_zero','All paired differences are zero',
        'The signed-rank test cannot supply a meaningful test when all differences are zero.',
        'Use a descriptive paired summary or an appropriate alternative.')
      else if(method=='paired_wilcoxon'&&sum(delta!=0)<3)caution('many_zero','Few nonzero differences',
        'Almost all pairs have zero differences.','Check whether the signed-rank test is informative for these measurements.')
      note('matching','Correct pairing cannot be checked from column names','Each row must represent the same subject or a valid matched pair.',
        'Confirm the pairing and any within-subject dependence.')
    }
  } else if(method %in% c('chisquare','fisher')) {
    a<-col(as.character(options$x %||% ''));b<-col(as.character(options$y %||% ''))
    if(!is.null(a)&&!is.null(b)) {
      keep<-complete(a)&complete(b);n<-sum(keep);missing_check(n,nrow(d));sufficient(n,4L,'pairs')
      if(n>=4) {
        t<-base::table(as.character(a[keep]),as.character(b[keep]));nc<-ncol(t);nr<-nrow(t)
        if(nr<2 || nc<2)fatal('levels','Both variables need two or more categories',
          paste('Observed dimensions:',nr,'Ã—',nc),'Choose variables that vary in both dimensions.')
        if(nr*nc>100)fatal('too_many_cells','More than 100 cells','The selected contingency table exceeds 100 cells.','Merge categories only if substantively justified.')
        if(method=='fisher'&&nr*nc>16)fatal('fisher_size','Table too large for current Fisher implementation',
          paste('Table has',nr*nc,'cells; maximum is 16.'),'Choose fewer categories or use an appropriate alternate analysis.')
        if(nr>=2&&nc>=2) {
          e<-outer(rowSums(t),colSums(t))/sum(t)
          if(method=='chisquare'&&any(e<5))
            caution('expected','Sparse expected frequencies',paste(sum(e<5),'of',length(e),'expected counts fall below 5.'),
              'The Chi-square approximation may be unreliable. Consider Fisher for an eligible small table or an appropriate exact/simulation method.')
          if(method=='fisher'&&nr*nc>4)caution('fisher_computation','Fisher test on a larger table',
            paste('This is a',nr,'Ã—',nc,'table; exact computation may be expensive or fail.'),
            'If the exact algorithm cannot run, use a justified alternative and document it.')
        }
      }
    }
  } else if(method %in% c('linear','logistic')) {
    y<-col(as.character(options$x %||% ''),TRUE);preds<-selected(options$predictors)
    if(length(preds)<1||length(preds)>8)fatal('predictors','Choose 1â€“8 independent predictors',
      paste(length(preds),'predictors selected.'),'Select the appropriate explanatory variables.')
    if(as.character(options$x %||% '') %in% preds)fatal('self_predictor','Outcome selected as predictor',
      'The outcome cannot also be a predictor.','Remove the outcome from the independent-variable list.')
    xx<-lapply(preds,col);names(xx)<-preds
    if(!is.null(y)&&!any(vapply(xx,is.null,logical(1)))) {
      keep<-complete(y);for(v in xx) keep<-keep&complete(v)
      n<-sum(keep);missing_check(n,nrow(d));sufficient(n,max(12L,3L*length(preds)+3L),'observations')
      if(method=='logistic') {
        if(any(!is.na(y)& !y %in% c(0,1)))fatal('binary','Binary outcome required',
          'The logistic outcome must contain only numeric 0 and 1 (apart from missing values).','Choose or prepare a binary 0/1 outcome.')
        if(length(unique(y[keep]))!=2)fatal('two_outcomes','Both outcome classes required',
          'The complete-case data do not contain both 0 and 1.','Select a valid binary outcome and predictors with enough complete cases.')
        if(n>0&&length(unique(y[keep]))==2) {
          cnt<-table(y[keep]);if(min(cnt)<10)caution('rare_event','Few cases in one outcome class',
            paste('Only',min(cnt),'observations belong to the smaller outcome class.'),
            'Consider more data, fewer model terms, penalized methods or careful validation; coefficients may be unstable.')
          if(min(cnt)<max(5,length(preds)*3))caution('events_per_parameter','Limited outcome events for model complexity',
            paste('The smaller class has',min(cnt),'observations for',length(preds),'selected predictor columns.'),
            'Consider the number of actual fitted parameters, not just selected columns, and assess overfitting.')
        }
      }
      if(length(unique(y[keep]))<2)fatal('constant_outcome','Outcome has no variation',
        'The dependent variable is constant in the complete-case data.','Choose an outcome with variation.')
      for(nm in preds){v<-xx[[nm]][keep];distinct<-length(unique(v))
        if(distinct<2)fatal('constant_predictor','A predictor has no variation',paste(nm,'is constant after missing-value filtering.'),
          'Remove or replace that predictor.')
        if(!is.numeric(v)&&distinct>30)fatal('many_levels','Too many categorical levels',paste(nm,'has',distinct,'levels; the current model supports up to 30.'),
          'Choose a meaningful lower-cardinality predictor or encode categories appropriately.')
        if(is.numeric(v))outliers(v)
      }
      nums<-names(xx)[vapply(xx,is.numeric,logical(1))]
      if(length(nums)>1&&n>=4)for(i in seq_len(length(nums)-1L))for(j in (i+1L):length(nums)) {
        a<-as.numeric(xx[[nums[i]]][keep]);b<-as.numeric(xx[[nums[j]]][keep])
        if(stats::sd(a)>0&&stats::sd(b)>0&&abs(stats::cor(a,b))>.95)
          caution('collinearity','Highly correlated predictors',
            paste(nums[i],'and',nums[j],'have |r| > 0.95 among complete cases.'),
            'Review collinearity and interpret individual coefficients cautiously.')
      }
      if(method=='linear')note('residuals','Model diagnostics require a fitted model',
        'Residual normality, linearity, influence and constant error variance cannot be fully checked before fitting.',
        'Inspect the post-fit residual plot and diagnostics; a small p-value does not guarantee predictive accuracy.')
      else note('logistic_diagnostics','Model diagnostics require a fitted model',
        'Separation, convergence and calibration cannot be guaranteed by a preflight check.',
        'Review post-fit warnings and performance; probabilities are not automatically calibrated.')
    }
  } else if(method=='trend') {
    y<-col(as.character(options$x %||% ''),TRUE);tm<-col(as.character(options$time %||% ''))
    if(!is.null(y)&&!is.null(tm)) {
      tt<-if(inherits(tm,c('Date','POSIXt')))as.numeric(tm) else suppressWarnings(as.numeric(tm))
      if(any(complete(tm)&!is.finite(tt)))fatal('time_type','Time index cannot be interpreted',
        'Some nonmissing time values cannot be converted into a numeric year or date index.',
        'Use a valid numerical year or actual date/time column.')
      keep<-is.finite(tt)&complete(y);n<-sum(keep);missing_check(n,nrow(d));sufficient(n,4L,'observations')
      times<-tt[keep];u<-sort(unique(times));nt<-length(u)
      if(nt<3)fatal('few_periods','Not enough distinct time periods',
        paste(nt,'unique time periods found; at least 3 are needed.'),'Choose a time variable with more distinct periods.')
      else if(nt<6)caution('short_series','Very few distinct time periods',paste('Only',nt,'distinct periods observed.'),
        'Treat linear trend p-values as exploratory; more periods are usually needed for robust time-series analysis.')
      if(anyDuplicated(times))caution('repeated_times','Multiple observations share a time value',
        paste(n,'records span',nt,'distinct periods. The current simple trend treats records as independent.'),
        'Check for repeated subjects, panels or clustering. Examine aggregated yearly means, or use a suitable longitudinal model.')
      if(nt>=3&&all(abs(u-round(u))<1e-9)&&max(u)-min(u)<1000) {
        gaps<-setdiff(seq(min(u),max(u)),u)
        if(length(gaps))caution('time_gaps','Missing time periods',paste('The time index skips',length(gaps),'integer periods.'),
          'Check whether missing periods reflect the data collection design or missing records.')
      }
      if(n>0)outliers(y[keep])
      note('trend_limit','Exploratory trend is not a forecast','This method fits a simple linear relationship with time, not autocorrelation, seasonality or repeated-measures structure.',
        'Use a design-appropriate time-series or panel model for formal inference and forecasting.')
    }
  } else if(method %in% c('pca','kmeans')) {
    preds<-selected(options$predictors)
    minvars<-2L; maxvars<-if(method=='pca')15L else 12L
    if(length(preds)<minvars||length(preds)>maxvars)fatal('variable_count','Choose appropriate numerical variables',
      paste('This method requires',minvars,'to',maxvars,'numeric variables.'),'Select suitable measurements.')
    x<-lapply(preds,function(v)col(v,TRUE));names(x)<-preds
    if(length(x)>=2&&!any(vapply(x,is.null,logical(1)))) {
      keep<-Reduce(`&`,lapply(x,complete));n<-sum(keep);missing_check(n,nrow(d))
      k0<-suppressWarnings(as.integer(options$clusters %||% 3L))
      if(length(k0)!=1L || !is.finite(k0)) k0<-3L
      sufficient(n,if(method=='pca')max(5,length(preds)+1L) else max(2L,k0)*3L,'observations')
      for(nm in preds) {
        v<-x[[nm]][keep]
        if(length(v)>0&&length(unique(v))<2)fatal('constant','A selected variable is constant',paste(nm,'has no variation.'),'Choose variables with variation.')
        outliers(v)
      }
      if(method=='pca'&&n>0&&n<=length(preds))fatal('pca_rows','Insufficient observations for PCA',
        'The number of complete observations must exceed the number of variables.','Use more complete observations or fewer variables.')
      if(method=='kmeans') {
        k<-suppressWarnings(as.integer(options$clusters %||% 3L))
        if(length(k)!=1||!is.finite(k)||k<2||k>8)fatal('cluster_count','Select 2â€“8 clusters',
          'K-Means requires 2â€“8 clusters.','Choose a supported cluster count.')
        if(n>0&&length(k)==1L&&is.finite(k)&&k>=2&&k<=8&&all(vapply(x,function(z)length(unique(z[keep]))>=2,logical(1)))) {
          data<-as.data.frame(lapply(x,function(z)z[keep]))
          if(nrow(unique(data))<k)fatal('distinct_rows','Not enough distinct observations',
            'There are fewer distinct observations than requested clusters.','Reduce cluster count or choose more informative variables.')
        }
        note('kmeans_choice','Cluster quality not established by the chosen k',
          'K-Means will produce clusters even if the groups are weak or unstable.',
          'Review group profiles, stability and suitable cluster validation metrics.')
      } else {
        note('pca_scale','PCA standardizes the variables',
          'PCA captures variation patterns; principal components are not causal factors.',
          'Review explained variance and variable loadings before interpreting components.')
      }
    }
  }
  status<-if(any(vapply(issues,function(z)identical(z$severity,'block'),logical(1))))'cannot_run'
    else if(any(vapply(issues,function(z)identical(z$severity,'warning'),logical(1))))'review_required' else 'ready'
  label<-switch(status,cannot_run='Cannot run',review_required='Review required',ready='Ready')
  list(status=status,label=label,issues=issues,checked=checked,observations=as.integer(observed),
    caveat='Automated checks cannot verify sampling independence, data provenance or all model assumptions.')
}

# Wrap existing Phase 6 engine rather than modifying its calculations.
.sr7_core_analyze <- .v2_analyze
.v2_analyze <- function(d,options) {
  readiness <- .sr7_readiness(d,options)
  if(identical(readiness$status,'cannot_run')) {
    blocked<-vapply(Filter(function(z)identical(z$severity,'block'),readiness$issues),function(z)z$title,character(1))
    stop(paste('Cannot run this analysis:',paste(blocked,collapse='; ')))
  }
  out <- .sr7_core_analyze(d,options)
  out$readiness <- readiness
  caution<-vapply(Filter(function(z)identical(z$severity,'warning'),readiness$issues),function(z)paste0(z$title,': ',z$detail),character(1))
  out$warnings<-unique(c(as.character(out$warnings %||% character()),caution))
  out
}

# Returns readiness WITHOUT running the statistical analysis.
api <- plumber::pr_post(api,'/excel/statistics-readiness',function(req,res){
  tryCatch({
    body<-req$body
    if(is.character(body)&&length(body)==1L)body<-charToRaw(body)
    if(!is.raw(body)||!length(body))stop('Readiness request must contain raw JSON.')
    if(length(body)>40*1024^2)stop('Readiness request exceeds 40 MB.')
    payload<-jsonlite::fromJSON(rawToChar(body),simplifyVector=FALSE)
    if(!is.list(payload)||!is.list(payload$options))stop('Missing analysis options.')
    bytes<-jsonlite::base64_dec(.st6_require(payload$workbook,'Missing workbook data.'))
    if(length(bytes)>MAX_UPLOAD_SIZE)stop('Dataset exceeds upload limit.')
    sheet<-.st6_require(payload$sheet,'Select a worksheet.')
    frame<-.analytics_read_workbook(list(body=bytes),sheet)
    list(status='ok',readiness=.sr7_readiness(frame,payload$options))
  },error=function(e){res$status<-422L;list(status='error',message=substr(conditionMessage(e),1,600))})
},parsers='octet',serializer=plumber::serializer_json(auto_unbox=TRUE,na='null',digits=12))
