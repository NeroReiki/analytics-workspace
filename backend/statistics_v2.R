# Phase 6 Redesign — add a robust read-only statistics endpoint alongside /excel/statistics.
# Requires statistics.R (and analytics.R) to have been sourced first.
# HTTP requests are parsed as raw octets: no dependence on Plumber's JSON auto-parser.

.v2_check_names <- function(df, values, minimum=1L, maximum=12L, numeric=FALSE) {
  if (is.null(values)) values <- character()
  values <- unique(as.character(unlist(values, use.names=FALSE)))
  values <- values[nzchar(values)]
  if (length(values)<minimum || length(values)>maximum) stop(sprintf('Select %d–%d appropriate variables.', minimum, maximum))
  for (v in values) .st6_col(df, v, numeric)
  values
}
.v2_num <- function(v) if (length(v)==1 && is.finite(suppressWarnings(as.numeric(v)))) as.numeric(v) else NULL
.v2_table <- function(name, columns, rows) list(name=name, columns=columns, rows=rows)
.v2_row <- function(...) unname(list(...))
# Text is descriptive and sourced only from actual calculated sample results.
.v2_fmt <- function(value, digits=3L) {
  if(is.null(value)||length(value)!=1L||!is.finite(as.numeric(value)))return('not available')
  formatC(as.numeric(value),format='f',digits=digits,big.mark=',')
}
.v2_fmt_p <- function(p) {
  if(is.null(p)||length(p)!=1L||!is.finite(as.numeric(p)))return('not available')
  if(as.numeric(p)<0.001) '< 0.001' else sprintf('%.3f',as.numeric(p))
}
.v2_shape <- function(values) {
  values <- as.numeric(values);values<-values[is.finite(values)]
  n<-length(values)
  if(n<3L || !is.finite(stats::sd(values)) || stats::sd(values)<=0)return(list(skewness=NULL,label='not assessable'))
  z <- (values-mean(values))/sqrt(mean((values-mean(values))^2))
  skewness <- mean(z^3)
  label<-if(skewness >= 1) 'strongly right-skewed' else if(skewness >= 0.5) 'moderately right-skewed' else if(skewness <= -1) 'strongly left-skewed' else if(skewness <= -0.5) 'moderately left-skewed' else 'approximately symmetric by the skewness measure'
  list(skewness=.v2_num(skewness),label=label)
}
.v2_strength <- function(value) {
  mag<-abs(value)
  if(mag<0.2)'very weak' else if(mag<0.4)'weak' else if(mag<0.6)'moderate' else if(mag<0.8)'strong' else 'very strong'
}
.v2_pair_sentence <- function(value,alpha,variant='pearson') {
  if(is.null(value$r)||!is.finite(value$r))return(paste(value$a,'and',value$b,': correlation unavailable —',value$warning %||% 'insufficient varying observations'))
  p<-value$p_adjusted
  sign<-if(value$r>=0)'positive' else 'negative'
  decision<-if(is.null(p)||!is.finite(p))'Significance could not be determined.' else if(p<alpha)'Holm-adjusted p = TRUE; reject H₀ for zero association.' else 'Holm-adjusted p = FALSE; fail to reject H₀ for zero association.'
  decision<-sub('Holm-adjusted p = TRUE',paste0('Holm-adjusted p ',.v2_fmt_p(p)),decision,fixed=TRUE)
  decision<-sub('Holm-adjusted p = FALSE',paste0('Holm-adjusted p ',.v2_fmt_p(p)),decision,fixed=TRUE)
  paste0(value$a,' ↔ ',value$b,': ',.v2_strength(value$r),' ',sign,' ',variant,' correlation (',if(variant=='pearson')'r' else if(variant=='spearman')'ρ' else 'τ',' = ',.v2_fmt(value$r),', n = ',value$n,'). ',decision)
}
.v2_hypothesis <- function(method, alpha) {
  txt <- switch(method,
    normality=c('Observations come from a normally distributed population.', 'Observations are not normally distributed.'),
    correlation_matrix=c('Each population correlation is zero.', 'At least one tested pair has a nonzero population correlation.'),
    correlation=c('Population correlation is zero.', 'Population correlation is not zero.'),
    ttest=c('The two population group means are equal.', 'The two population group means differ.'),
    paired_ttest=c('Population mean paired difference is zero.', 'Population mean paired difference is not zero.'),
    wilcoxon=c('The two groups have the same distribution under the test null.', 'The group distributions differ.'),
    paired_wilcoxon=c('The paired differences are symmetric about zero.', 'The paired differences differ from zero.'),
    anova=c('All population group means are equal.', 'At least one population group mean differs.'),
    kruskal=c('The groups have the same distribution.', 'At least one group distribution differs.'),
    chisquare=c('The categorical variables are independent.', 'The categorical variables are associated.'),
    fisher=c('The categorical variables are independent.', 'The categorical variables are associated.'),
    linear=c('All nonintercept regression slopes are zero.', 'At least one nonintercept regression slope differs from zero.'),
    logistic=c('All predictors together do not improve the model over intercept-only.', 'At least one predictor improves model fit.'),
    trend=c('The exploratory linear time slope equals zero.', 'The exploratory linear time slope differs from zero.'),
    c('A method-specific null hypothesis applies.', 'A method-specific alternative applies.'))
  list(null=txt[1], alternative=txt[2], alpha=alpha)
}
.v2_decision <- function(p, alpha, method) {
  if(is.null(p)||!is.finite(p)) return(NULL)
  sig <- p < alpha
  if(method=='normality') return(if(sig) 'Reject normality assumption at this threshold' else 'Do not reject normality at this threshold')
  if(sig) 'Reject H0' else 'Fail to reject H0'
}
.v2_enhance <- function(out, method, alpha, context='') {
  if(is.null(out$stats)) out$stats<-list()
  p <- .v2_num(out$stats$p)
  out$hypothesis <- .v2_hypothesis(method,alpha)
  out$decision <- .v2_decision(p,alpha,method)
  out$significant <- if(is.null(p)) NULL else p < alpha
  out$alpha<-alpha
  out$tables<-out$tables %||% list()
  out$warnings<-as.character(out$warnings %||% character())
  if(is.null(out$interpretations)) out$interpretations<-list()
  if(!nzchar(as.character(out$interpretations$simple %||% ''))) out$interpretations$simple<-paste(out$title, 'used',out$stats$n %||% 'the available','observations.')
  if(!nzchar(as.character(out$interpretations$detailed %||% ''))) out$interpretations$detailed<-out$interpretations$simple
  if(!is.null(p)) {
    evidence <- if(p<alpha) 'The p-value is below the selected alpha; reject the specified null hypothesis, conditional on the test assumptions.' else 'The p-value is not below the selected alpha; fail to reject the null hypothesis. This does not prove it is true.'
    if(method=='normality') evidence<-if(p<alpha) 'Reject H₀: the distribution shows statistical evidence against normality. Inspect the Q-Q plot and histogram.' else 'Fail to reject H₀: the test found insufficient evidence against normality; this does not prove the data are normally distributed.'
    out$interpretations$simple <- evidence
    out$interpretations$detailed <- paste('Null hypothesis:',out$hypothesis$null,'Alternative:',out$hypothesis$alternative,
      sprintf('p = %.5g; alpha = %.3f.',p,alpha), evidence,
      'Statistical significance is not necessarily practical importance. Confirm sampling, independence and assumptions.')
  }
  out$interpretations$academic<-NULL  # Only Simple and Detailed are supported.
  if(nzchar(context)) out$context<-context
  out
}
.v2_analyze <- function(d, options) {
  if(!is.list(options)) stop('Missing analysis settings.')
  method <- as.character(options$method %||% '')
  alpha <- suppressWarnings(as.numeric(options$alpha %||% 0.05))
  if(length(alpha)!=1 || !is.finite(alpha) || alpha<=0 || alpha>=1) stop('Alpha must be between 0 and 1.')
  context<-substr(trimws(as.character(options$context %||% '')),1,160)
  if(method=='categorical_describe') {
    nm<-as.character(options$x %||% '')
    if(length(nm)!=1L||!nzchar(nm)||!nm %in% names(d))stop('Choose an available categorical column.')
    values<-as.character(d[[nm]])
    valid<-!is.na(d[[nm]])&nzchar(trimws(values))
    counts<-sort(table(values[valid]),decreasing=TRUE)
    if(!length(counts))stop('The selected column has no valid category values.')
    n<-sum(counts); missing<-sum(!valid)
    freqs<-as.numeric(counts); labels<-names(counts)
    rows<-lapply(seq_along(freqs),function(i).v2_row(labels[i],as.integer(freqs[i]),round(100*freqs[i]/n,2)))
    return(list(status='ok',method=method,title=paste('Categorical descriptive statistics:',nm),alpha=NULL,
      stats=list(n=as.integer(n),missing=as.integer(missing),category_count=length(counts),mode=labels[1]),
      tables=list(.v2_table('Category frequencies and percentages',c('Category','Frequency','Percentage (%)'),rows)),
      plot=list(type='groups',points=lapply(seq_along(freqs),function(i)list(name=labels[i],mean=as.numeric(freqs[i]))),x_label=nm,y_label='Frequency'),
      warnings=character(),hypothesis=NULL,
      interpretations=list(simple=paste0('The variable ',nm,' has ',n,' valid records in ',length(counts),' categories and ',missing,' missing/blank records. The most frequent category is ',labels[1],' with ',freqs[1],' records (',round(100*freqs[1]/n,1),'%). The bar chart and table show every category; this is a description, not a significance test.'),
        detailed=paste0('Categorical descriptive analysis of ',nm,'. Valid n = ',n,'; missing/blank = ',missing,'; observed categories = ',length(counts),'. The modal category is ',labels[1],' (frequency ',freqs[1],'; ',round(100*freqs[1]/n,2),'% of valid records). Percentages exclude missing or blank entries from the denominator. Different record frequencies need not represent population proportions, especially when records are repeated or survey weights are required. No hypothesis test or p-value is computed.'))))
  }
  if(method %in% c('linear','logistic')) return(.v4_regression(d,options,alpha,context))
  if(method=='anova') return(.v3_anova(d,options,alpha,context))
  if(method=='trend') return(.v6_trend(d,options,alpha,context))
  if(method=='correlation_matrix') {
    selected <- .v2_check_names(d,options$variables,2,12,TRUE)
    which_method<-as.character(options$variant %||% 'pearson')
    if(!which_method %in% c('pearson','spearman','kendall')) stop('Choose Pearson, Spearman or Kendall.')
    nms<-character(); vals<-list(); ps<-numeric()
    for(i in seq_len(length(selected)-1L)) for(j in (i+1L):length(selected)) {
      a<-selected[i];b<-selected[j];x<-.st6_clean(d[[a]]);y<-.st6_clean(d[[b]])
      ok<-is.finite(x)&is.finite(y); xv<-x[ok];yv<-y[ok];n<-length(xv)
      r<-NULL;p<-NULL;ci_low<-NULL;ci_high<-NULL;dots<-list(); message<-NULL
      if(n<4 || length(unique(xv))<2 || length(unique(yv))<2) {
        message<-'Not enough complete, varying pairs.'
      } else {
        tst<-tryCatch(suppressWarnings(cor.test(xv,yv,method=which_method,exact=FALSE)),error=function(e)NULL)
        if(is.null(tst)){message<-'Correlation test could not be computed.'} else {
          r<-.v2_num(unname(tst$estimate));p<-.v2_num(tst$p.value)
          if(!is.null(tst$conf.int)) {ci_low<-.v2_num(tst$conf.int[1]);ci_high<-.v2_num(tst$conf.int[2])}
          dots<-.st6_scatter(xv,yv,limit=120L)
        }
      }
      nms<-c(nms,paste(a,b,sep=' × '));ps<-c(ps,if(is.null(p))NA_real_ else p)
      vals[[length(vals)+1L]]<-list(a=a,b=b,r=r,p=p,n=n,ci_low=ci_low,ci_high=ci_high,points=dots,warning=message)
    }
    corrected<-rep(NA_real_,length(ps));available<-which(is.finite(ps));if(length(available)) corrected[available]<-p.adjust(ps[available],method='holm')
    for(i in seq_along(vals))vals[[i]]$p_adjusted<-.v2_num(corrected[i])
    pairs<-vals
    rows<-lapply(pairs,function(v).v2_row(v$a,v$b,v$r,v$p,v$p_adjusted,v$n,if(is.null(v$r))'Not testable' else paste(.v2_strength(v$r),if(v$r>=0)'positive' else 'negative'),if(is.null(v$p_adjusted))'Not testable' else if(v$p_adjusted<alpha)'Significant' else 'Not significant'))
    lines<-vapply(pairs,function(v).v2_pair_sentence(v,alpha,which_method),character(1))
    successful<-vapply(pairs,function(v)!is.null(v$p_adjusted)&&is.finite(v$p_adjusted),logical(1))
    significant<-sum(vapply(pairs,function(v)!is.null(v$p_adjusted)&&is.finite(v$p_adjusted)&&v$p_adjusted<alpha,logical(1)))
    out<-list(status='ok',method=method,title=paste(tools::toTitleCase(which_method),'correlation matrix'),
      stats=list(nrow=nrow(d),pairs=length(pairs),variables=selected,pair_results=pairs),
      plot=list(type='none',points=list()),warnings=c('Pairwise complete observations are used; sample size may differ between pairs.', 'Holm-adjusted p-values control family-wise error when testing all variable pairs.'),
      tables=list(.v2_table('All variable pairs',c('Variable 1','Variable 2','Correlation','Raw p-value','Holm p-value','Paired n','Relationship','Significance'),rows), .v2_table('Interpretation for every pair',c('Variable pair','Interpretation'),lapply(seq_along(pairs),function(i).v2_row(paste(pairs[[i]]$a,pairs[[i]]$b,sep=' – '),lines[i])))),
      interpretations=list(simple=paste0('Of ',sum(successful),' testable variable pairs, ',significant,' show statistical evidence of association using Holm-adjusted p-values at α = ',.v2_fmt(alpha),'. Results for every pair: ',paste(lines,collapse=' ')),
         detailed=paste0('H₀ for each pair: the population ',which_method,' correlation is zero; H₁: it is nonzero. Pairwise results (n, coefficient, Holm-adjusted p and decision): ',paste(lines,collapse=' '),' Correlation does not prove causation. Pairwise missing-data handling can produce different sample sizes. Interpret magnitudes in the study context.')))
    out$alpha<-alpha;out$hypothesis<-.v2_hypothesis(method,alpha);out$context<-context
    return(out)
  }
  if(method=='anova') {
    group <- .st6_col(d,as.character(options$group %||% ''))
    outcomes<-options$outcomes %||% options$x
    outcomes<-.v2_check_names(d,outcomes,1,8,TRUE)
    g0<-d[[group]]
    if(length(unique(stats::na.omit(g0)))<2) stop('ANOVA needs at least two groups.')
    anovas<-list(); tables<-list(); charts<-list(); pvals<-numeric()
    for(outcome in outcomes) {
      y0<-.st6_clean(d[[outcome]]);keep<-is.finite(y0)&!is.na(g0)&nzchar(trimws(as.character(g0)))
      g<-factor(as.character(g0[keep]));y<-as.numeric(y0[keep]);n<-length(y)
      if(n<5||nlevels(g)<2 || nlevels(g)>35 || n<=nlevels(g))stop('Not enough observations and groups for ANOVA on ',outcome)
      fit<-stats::aov(y~g);a<-summary(fit)[[1]]
      ss1<-as.numeric(a[1,'Sum Sq']);ss2<-as.numeric(a[2,'Sum Sq']);df1<-as.integer(a[1,'Df']);df2<-as.integer(a[2,'Df'])
      ms1<-as.numeric(a[1,'Mean Sq']);ms2<-as.numeric(a[2,'Mean Sq']);f<-as.numeric(a[1,'F value']);p<-as.numeric(a[1,'Pr(>F)'])
      pvals<-c(pvals,p)
      anovas[[length(anovas)+1L]]<-list(outcome=outcome,n=n,groups=nlevels(g),f=.v2_num(f),p=.v2_num(p),df1=df1,df2=df2,eta_squared=.v2_num(ss1/(ss1+ss2)))
      rows<-list(.v2_row('Between groups',ss1,df1,ms1,f,p),.v2_row('Within groups (Error)',ss2,df2,ms2,NULL,NULL),.v2_row('Total',ss1+ss2,df1+df2,NULL,NULL,NULL))
      tables[[length(tables)+1L]]<-.v2_table(paste(outcome,'— ANOVA'),c('Source','SS','df','MS','F','p-value'),rows)
      gr<-.st6_groups(g,y)
      tables[[length(tables)+1L]]<-.v2_table(paste(outcome,'— Group summaries'),c('Group','n','Mean','Median','SD'),lapply(gr,function(v).v2_row(v$name,v$n,v$mean,v$median,v$sd)))
      if(length(outcomes)==1L)charts<-gr
    }
    p_adj<-if(length(pvals)>1L)stats::p.adjust(pvals,'holm') else pvals
    for(i in seq_along(anovas))anovas[[i]]$p_adjusted<-.v2_num(p_adj[i])
    # Add the adjusted p-value to each full ANOVA table (between-groups test only).
    for(i in seq_along(anovas)) {
      ti<-2L*i-1L
      tables[[ti]]$columns<-c(tables[[ti]]$columns,'Holm p-value')
      tables[[ti]]$rows<-lapply(seq_along(tables[[ti]]$rows),function(j)c(tables[[ti]]$rows[[j]],list(if(j==1L) .v2_num(p_adj[i]) else NULL)))
    }
    list_rows<-lapply(anovas,function(v).v2_row(v$outcome,v$n,v$f,v$df1,v$df2,v$p,v$p_adjusted,v$eta_squared))
    tables<-c(list(.v2_table('Outcome tests',c('Outcome','n','F','df between','df error','Raw p-value','Holm p-value','Eta-squared'),list_rows)),tables)
    sig<-sum(p_adj<alpha)
    per_outcome<-vapply(anovas,function(v){
      significant<-!is.null(v$p_adjusted)&&v$p_adjusted<alpha
      paste0(v$outcome,': ',if(significant)'Reject H₀ — at least one group mean differs' else 'Fail to reject H₀ — insufficient evidence of different group means',
        ' (F(',v$df1,', ',v$df2,') = ',.v2_fmt(v$f),', raw p = ',.v2_fmt_p(v$p),', Holm-adjusted p = ',.v2_fmt_p(v$p_adjusted),', eta² = ',.v2_fmt(v$eta_squared),').')
    },character(1))
    out<-list(status='ok',method=method,title=paste('One-way ANOVA by',.st6_require(group,'group')),stats=list(n=length(g0),outcomes=anovas,group=group,p=if(length(anovas)==1L).v2_num(p_adj[1]) else NULL),
       plot=list(type=if(length(outcomes)==1)'groups' else 'none',points=charts),tables=tables,warnings=c('Each outcome is tested with a separate one-way ANOVA, NOT a multivariate MANOVA.',if(length(outcomes)>1)'Holm-adjusted p-values are provided across the selected outcomes.','Check independent observations, within-group distributions and residual variance; consider Welch ANOVA where appropriate.'),
       interpretations=list(simple=paste0('Compared the mean of each selected outcome across categories of ',group,'. ',paste(per_outcome,collapse=' '),' A significant result means that at least one group mean differs, not which groups differ.'),
          detailed=paste0('For each outcome, H₀: all population means across ',group,' groups are equal; H₁: at least one mean differs. Significance is assessed at α = ',.v2_fmt(alpha),' using ',if(length(outcomes)>1L)'Holm-adjusted p-values across outcomes' else 'the ANOVA p-value','. ',paste(per_outcome,collapse=' '),' Compare the group means and perform appropriate post-hoc tests to identify group differences. Interpret effect sizes and check independence, within-group residual patterns, and variance assumptions.')))
    out$alpha<-alpha;out$hypothesis<-.v2_hypothesis(method,alpha);out$context<-context
    return(out)
  }

# Dedicated categorical handler.  Return JSON-safe rows rather than an R matrix;
# matrix serialization and Plumber auto-unboxing caused HTTP 500 on some tables.
if (method %in% c('chisquare','fisher')) {
  vars <- .v2_check_names(d,c(options$x,options$y),2L,2L,FALSE)
  a <- vars[1L]; b <- vars[2L]
  left <- trimws(as.character(d[[a]])); right <- trimws(as.character(d[[b]]))
  valid <- !is.na(d[[a]]) & !is.na(d[[b]]) & nzchar(left) & nzchar(right)
  if (!any(valid)) stop('No complete categorical pairs are available.')
  tab <- base::table(left[valid],right[valid])
  n <- as.integer(sum(tab)); nr <- nrow(tab); nc <- ncol(tab)
  if (n<4 || nr<2 || nc<2) stop('Both selected categorical variables must contain at least two categories and four complete observations.')
  if (nr*nc>100L) stop('Too many category combinations for this analysis (maximum 100 cells).')
  if (method=='fisher' && nr*nc>16L) stop('Fisher exact test is limited to 16 table cells. Choose fewer categories or Chi-square.')
  expected <- outer(rowSums(tab),colSums(tab))/n
  chi <- tryCatch(suppressWarnings(stats::chisq.test(tab,correct=FALSE)),error=function(e)stop('Chi-square calculation failed: ',conditionMessage(e)))
  warnings <- character()
  if (any(expected<5)) warnings <- c(warnings,paste0(sum(expected<5),' of ',nr*nc,' expected cell counts are below 5. Interpret Chi-square cautiously. Fisher may be an alternative for a sufficiently small table.'))
  if (method=='fisher') {
    exact <- tryCatch(suppressWarnings(stats::fisher.test(tab,workspace=2e7)),
       error=function(e)stop('Fisher exact test could not be calculated for this table: ',conditionMessage(e),'. Try a smaller 2×2 table or consult an exact-test specialist.'))
    p <- as.numeric(exact$p.value);statistic <- NULL; df <- NULL
    title <- "Fisher's exact test of categorical association"
    warnings <- c(warnings,'Fisher is an exact association test; it does not prove causation or independence of sampled observations.')
  } else {
    p <- as.numeric(chi$p.value);statistic <- as.numeric(unname(chi$statistic));df <- as.numeric(unname(chi$parameter))
    title <- 'Chi-square test of categorical association'
  }
  association <- if(p<alpha) 'Reject H₀: evidence that the categories are associated.' else 'Fail to reject H₀: not enough evidence of an association at this threshold.'
  counts <- lapply(seq_len(nr),function(i).v2_row(rownames(tab)[i],as.list(as.integer(tab[i,]))))
  # Flatten count rows while preserving arbitrary category names.
  counts <- lapply(seq_len(nr),function(i)c(list(rownames(tab)[i]),as.list(as.integer(tab[i,]))))
  expect_rows <- lapply(seq_len(nr),function(i)c(list(rownames(tab)[i]),as.list(as.numeric(expected[i,]))))
  cramerv <- sqrt(as.numeric(unname(chi$statistic))/(n*min(nr-1L,nc-1L)))
  data_tables <- list(
    .v2_table('Observed categorical counts',c(paste(a,'by',b),colnames(tab)),counts),
    .v2_table('Association test',c('Test','n','Statistic','df','p-value'),list(.v2_row(title,n,statistic,df,p)))
  )
  if(method=='chisquare')data_tables <- c(data_tables,list(.v2_table('Expected frequencies',c(paste(a,'by',b),colnames(tab)),expect_rows)))
  simple <- paste0('Testing ',a,' and ',b,': ',association,' p = ',.v2_fmt_p(p),' compared with α = ',.v2_fmt(alpha),'.')
  detailed <- paste0('H₀: ',a,' and ',b,' are independent; H₁: they are associated. ',
    if(method=='chisquare')paste0('Pearson χ² = ',.v2_fmt(statistic),', df = ',df,', ') else "Fisher's exact test, ",
    'n = ',n,', p = ',.v2_fmt_p(p),', α = ',.v2_fmt(alpha),'. ',association,
    if(method=='chisquare')paste0(' Cramér’s V = ',.v2_fmt(cramerv),'. ') else ' ',
    'Check independent observations and sampling design. Sparse tables require particular care.')
  return(list(status='ok',method=method,title=title,alpha=alpha,
    stats=list(n=n,p=p,estimate=.v2_num(statistic),df=.v2_num(df),cramers_v=if(method=='chisquare').v2_num(cramerv) else NULL),
    plot=list(type='none',points=list()),tables=data_tables,warnings=as.character(warnings),
    hypothesis=.v2_hypothesis(method,alpha),decision=.v2_decision(p,alpha,method),
    interpretations=list(simple=simple,detailed=detailed),context=context))
}
  # Preserve and enrich the previously implemented R tests and modelling operations.
  base <- .st6_analyze(d,options)
  base <- .v2_enhance(base,method,alpha,context)
  s<-base$stats
  if(method=='describe') {
    v<-.st6_clean(d[[.st6_col(d,as.character(options$x %||% ''),TRUE)]])
    v<-v[is.finite(v)]
    shape<-.v2_shape(v)
    base$stats$skewness<-shape$skewness
    base$stats$shape<-shape$label
    shapiro_p<-NULL
    if(length(v)>=3L&&length(v)<=5000L&&stats::sd(v)>0&&length(unique(v))>1L)
      shapiro_p<-tryCatch(.v2_num(stats::shapiro.test(v)$p.value),error=function(e)NULL)
    base$stats$shapiro_p<-shapiro_p
    base$hypothesis<-NULL # Descriptive statistics are not themselves a hypothesis test.
    shape_text<-paste0('The observed ',as.character(options$x),' distribution is ',shape$label,' (sample skewness ',.v2_fmt(shape$skewness),').')
    normal_text<-if(is.null(shapiro_p)) 'A Shapiro–Wilk normality result is not available; check the histogram and Q–Q plot if appropriate.' else if(shapiro_p<alpha)paste0('The Shapiro–Wilk test gives p = ',.v2_fmt_p(shapiro_p),' < α = ',.v2_fmt(alpha),'; reject H₀ (normal distribution) for this check.') else paste0('The Shapiro–Wilk test gives p = ',.v2_fmt_p(shapiro_p),' ≥ α = ',.v2_fmt(alpha),'; fail to reject H₀. This does not prove normality.')
    base$interpretations$simple<-paste0('The average ',as.character(options$x),' is ',.v2_fmt(s$estimate),' and the median is ',.v2_fmt(s$median),'. ',shape_text,' ',normal_text)
    base$interpretations$detailed<-paste0('Valid observations n = ',length(v),'; mean = ',.v2_fmt(s$estimate),'; median = ',.v2_fmt(s$median),'; sample SD = ',.v2_fmt(s$sd),'; sample skewness = ',.v2_fmt(shape$skewness),'. ',shape_text,' These skewness labels are heuristic and are not a normality test. ',normal_text,' A fitted normal reference curve is a comparison only, not proof of normality.')
    base$warnings<-c(base$warnings,'Distribution-shape labels are descriptive estimates. Review the histogram and Q–Q plot; significance decisions depend on sampling and assumptions.')
  }
  if(method=='normality') {
    v<-.st6_clean(d[[.st6_col(d,as.character(options$x %||% ''),TRUE)]])
    shape<-.v2_shape(v)
    base$stats$skewness<-shape$skewness
    reject<-!is.null(s$p)&&s$p<alpha
    outcome<-if(reject)'Reject H₀' else 'Fail to reject H₀'
    base$interpretations$simple<-paste0(outcome,': ',if(reject)'the results provide evidence that the observed distribution departs from normality.' else 'the test does not find sufficient evidence of a departure from normality. This is NOT proof of a normal distribution.', ' Observed skewness suggests the shape is ',shape$label,'.')
    base$interpretations$detailed<-paste0('H₀: data are drawn from a normal population; H₁: they are not. Shapiro–Wilk W = ',.v2_fmt(s$statistic),', p = ',.v2_fmt_p(s$p),', α = ',.v2_fmt(alpha),'. ',outcome,'. Skewness = ',.v2_fmt(shape$skewness),' (',shape$label,'). Evaluate the Q–Q plot, sample size and independence. Failure to reject H₀ does not establish normality.')
  }
  if(method %in% c('linear','logistic') && is.list(s$coefficients)) {
    co<-s$coefficients
    rows<-lapply(co,function(v){
      test_stat<-if(!is.null(v$estimate)&&!is.null(v$std_error)&&is.finite(v$estimate)&&is.finite(v$std_error)&&v$std_error>0) v$estimate/v$std_error else NULL
      .v2_row(v$term,v$estimate,v$std_error,.v2_num(test_stat),v$p)
    })
    base$tables<-c(base$tables,list(.v2_table('Model coefficients',c('Predictor / term','Estimate','Std. error',if(method=='linear')'t-statistic' else 'z-statistic','p-value'),rows)))
    base$warnings<-c(base$warnings,'Predictor-level p-values are not the same as an overall model test; avoid automatic predictor deletion based only on p-values.')
    if(method=='linear'&&!is.null(s$r_squared))base$interpretations$simple<-paste('The fitted model accounts for',round(s$r_squared*100,1),'% of variation in the observed outcome (R-squared). This is not a measure of causal effect or predictive accuracy on new data.')
    if(method=='logistic') {
      base$interpretations$simple<-'Logistic regression estimates how predictors are associated with a 0/1 outcome. Check odds ratios, uncertainty and class balance; association does not prove causation.'
      # The full-model likelihood-ratio test is distinct from coefficient-level z-tests.
      tryCatch({
        outcome<-as.character(options$x %||% '')
        preds<-unique(as.character(unlist(options$predictors %||% character(),use.names=FALSE)))
        fr<-d[c(outcome,preds)]
        for(nm in names(fr))if(is.numeric(fr[[nm]]))fr[[nm]]<-.st6_clean(fr[[nm]])
        fr<-fr[stats::complete.cases(fr),,drop=FALSE]
        for(nm in preds)if(is.character(fr[[nm]]))fr[[nm]]<-factor(fr[[nm]])
        full<-suppressWarnings(glm(reformulate(preds,response=outcome),data=fr,family=binomial()))
        null<-suppressWarnings(glm(reformulate('1',response=outcome),data=fr,family=binomial()))
        llf<-logLik(full);ll0<-logLik(null)
        statistic<-2*as.numeric(llf-ll0)
        df_lrt<-as.numeric(attr(llf,'df')-attr(ll0,'df'))
        if(is.finite(statistic)&&df_lrt>0){
          prob<-pchisq(statistic,df_lrt,lower.tail=FALSE)
          base$stats$p<-.v2_num(prob)
          base$stats$likelihood_ratio<-.v2_num(statistic)
          base$stats$lr_df<-.v2_num(df_lrt)
          base$decision<-.v2_decision(prob,alpha,method)
          base$significant<-prob<alpha
          base$interpretations$detailed<-paste('Overall model likelihood-ratio test: χ² =',.st6_fmt(statistic),', df =',df_lrt,', p =',.st6_fmt(prob),', α =',.st6_fmt(alpha),'.',if(prob<alpha)'Reject the overall intercept-only null model.' else 'Fail to reject the overall intercept-only null model.','Coefficient-level z-tests assess separate predictors. Check separation, calibration and independent records.')
        }
      },error=function(e){base$warnings<<-c(base$warnings,'Overall logistic likelihood-ratio test was unavailable; review predictor-level results.')})
    }
  }

if(method %in% c('linear','logistic') && is.list(s$coefficients)) {
  selected_predictors<-unique(as.character(unlist(options$predictors %||% character(),use.names=FALSE)))
  outcome<-as.character(options$x %||% '')
  overall_p<-.v2_num(base$stats$p)
  model_sig<-if(is.null(overall_p))'Overall test unavailable' else if(overall_p<alpha)'Overall model significant' else 'Overall model not significant'
  co<-s$coefficients
  terms<-vapply(co,function(v)as.character(v$term %||% ''),character(1))
  values<-vapply(co,function(v)if(is.null(v$estimate))NA_real_ else as.numeric(v$estimate),numeric(1))
  valid<-is.finite(values)&nzchar(terms)
  equation<-paste0(if(method=='linear')paste0(outcome,' = ') else paste0('logit(P(',outcome,' = 1)) = '),
    paste(vapply(which(valid),function(i) {
      if(terms[i]=='(Intercept)') return(sprintf('%.3f',values[i]))
      sprintf('%+.3f × %s',values[i],terms[i])
    },character(1)),collapse=' '))
  if(!any(valid))equation<-'Some coefficients could not be estimated; no reliable equation is available.'
  summary_row<-.v2_row(if(method=='linear')'Multiple linear regression' else 'Binary logistic regression',
    outcome,paste(selected_predictors,collapse=', '),base$stats$n,overall_p,model_sig)
  base$tables<-c(list(.v2_table('Final fitted model — overall significance',
    c('Model','Dependent variable (Y)','Independent variables (X)','n','Overall p-value','Overall result'),list(summary_row))),base$tables)
  base$stats$model_equation<-equation
  base$stats$overall_significance<-model_sig
  if(method=='linear') {
    base$interpretations$simple<-paste0('The fitted model with ',length(selected_predictors),' predictor(s) explains approximately ',
      .v2_fmt(if(is.null(s$r_squared))NULL else s$r_squared*100),'% of observed variation in ',outcome,'. ',model_sig,
      '. Overall statistical significance does not mean every predictor is significant.')
    base$interpretations$detailed<-paste0('Final fitted model: ',equation,'. The overall F-test has p = ',
      .v2_fmt_p(overall_p),' at α = ',.v2_fmt(alpha),'. ',model_sig,
      '. Predictor-level t-tests appear separately; their p-values depend on the other terms included. Assess residuals, collinearity, influential observations and independence. Do not select predictors using significance alone.')
  } else {
    base$interpretations$simple<-paste0('The fitted logistic model estimates the probability of ',outcome,' = 1. ',
       model_sig,'. Inspect predictor effects and class balance; this is not a validation of prediction accuracy.')
    base$interpretations$detailed<-paste0('Final fitted model (log-odds scale): ',equation,'. Overall likelihood-ratio test p = ',
       .v2_fmt_p(overall_p),' at α = ',.v2_fmt(alpha),'. ',model_sig,
       '. Individual z-tests refer to predictors; check separation, calibration, class balance and independence. Odds ratios are exp(coefficient).')
  }
}
  if(method=='ttest') {
    g<-s$groups %||% list()
    if(length(g)==2) {
      base$tables<-c(base$tables,list(.v2_table('Two-group comparison',c('Group','n','Mean','Median','SD'),lapply(g,function(v).v2_row(v$name,v$n,v$mean,v$median,v$sd)))))
    }
    # Recompute the display-level Welch statistic to include the exact df and matching CI.
    ttest_table<-list(.v2_row('Two independent group means',s$statistic,NULL,s$p,NULL,NULL,s$n))
    tmp<-tryCatch({
      yy<-.st6_clean(d[[as.character(options$x)]]);gg<-d[[as.character(options$group)]]
      valid<-is.finite(yy)&!is.na(gg)&nzchar(trimws(as.character(gg)))
      yy<-yy[valid];gg<-factor(as.character(gg[valid]))
      if(nlevels(gg)!=2) stop('Two groups required.')
      tst<-t.test(yy~gg)
      list(mean_diff=.v2_num(unname(tst$estimate[1]-tst$estimate[2])),t=.v2_num(unname(tst$statistic)),df=.v2_num(unname(tst$parameter)),p=.v2_num(tst$p.value),low=.v2_num(tst$conf.int[1]),high=.v2_num(tst$conf.int[2]),n=length(yy))
    },error=function(e)NULL)
    if(!is.null(tmp))ttest_table<-list(.v2_row('Group 1 minus Group 2',tmp$mean_diff,tmp$t,tmp$df,tmp$p,tmp$low,tmp$high,tmp$n))
    if(is.null(tmp))base$tables<-c(base$tables,list(.v2_table('Welch t-test',c('Test','t-statistic','df','p-value','n'),list(.v2_row('Two independent group means',s$statistic,NULL,s$p,s$n)))))
    else base$tables<-c(base$tables,list(.v2_table('Welch t-test',c('Contrast','Mean difference','t-statistic','df','p-value','95% CI lower','95% CI upper','n'),ttest_table)))
    base$interpretations$simple<-if(!is.null(s$p) && s$p<alpha) 'The two group means differ statistically at the chosen significance threshold, assuming the groups are independent and the test assumptions are reasonable.' else 'The test does not provide enough evidence of a difference between the two population means at this threshold.'
    base$interpretations$detailed<-paste('Welch independent-samples t-test; H0: group means are equal. t =',.st6_fmt(s$statistic),'; p =',.st6_fmt(s$p),'; alpha =',.st6_fmt(alpha),'.',if(!is.null(s$p)&&s$p<alpha)'Reject H0.' else 'Fail to reject H0.','Check independence, sample sizes, distributions and confidence intervals. A nonsignificant result does not prove equal means.')
  }
  if(method=='chisquare'||method=='fisher') {
    base$interpretations$simple<-if(!is.null(s$p)&&s$p<alpha)'The categorical variables show statistical evidence of an association. This does not establish causality.' else 'The test does not provide enough evidence of an association between the categorical variables.'
    base$interpretations$detailed<-paste('H0: the categories are independent. p =',.st6_fmt(s$p),'; alpha =',.st6_fmt(alpha),'.',if(!is.null(s$p)&&s$p<alpha)'Reject H0.' else 'Fail to reject H0.','Check expected cell counts (chi-square), independent observations and the sample design.')
    tab<-s$contingency
    if(is.list(tab)&&!is.null(tab$counts)) {
      rn<-as.character(unlist(tab$rows));cn<-as.character(unlist(tab$columns))
      matrix_counts<-tab$counts
      base$tables<-c(base$tables,list(.v2_table('Categorical test',c('Test','Statistic','p-value'),list(.v2_row(base$title,s$estimate,s$p)))))
    }
  }
  if(method=='trend'){base$interpretations$simple<-if(!is.null(s$p)&&s$p<alpha)'There is statistical evidence of a nonzero linear trend, but dependence across time may invalidate this simple test.' else 'This basic trend test does not provide strong evidence of a nonzero linear slope; it is not a forecasting model.'}
  if(method=='pca'&&!is.null(s$loadings)) {
    base$tables<-c(base$tables,list(.v2_table('Principal component loadings',c('Variable','PC1','PC2'),lapply(s$loadings,function(v).v2_row(v$variable,v$pc1,v$pc2)))))
    ev<-as.numeric(s$explained_variance)
    base$tables<-c(base$tables,list(.v2_table('Explained variance',c('Component','Variance explained (%)','Cumulative (%)'),lapply(seq_along(ev),function(i).v2_row(paste0('PC',i),round(100*ev[i],2),round(100*sum(ev[seq_len(i)]),2))))))
    top<-function(comp) {
      loads<-vapply(s$loadings,function(v)as.numeric(v[[comp]]),numeric(1))
      names(loads)<-vapply(s$loadings,function(v)as.character(v$variable),character(1))
      o<-order(abs(loads),decreasing=TRUE)
      paste(vapply(head(o,3),function(i)paste0(names(loads)[i],' (',sprintf('%+.3f',loads[i]),')'),character(1)),collapse=', ')
    }
    base$interpretations$simple<-paste0('PCA analyzed ',s$n,' complete records using ',length(s$loadings),' standardized variables. PC1 accounts for ',round(100*ev[1],1),'% of the total standardized variation; PC2 accounts for ',round(100*ev[2],1),'%. The strongest PC1 weights are ',top('pc1'),'. For PC2 they are ',top('pc2'),'. Component scores locate each record on these new dimensions; loadings describe how the original variables contribute. PCA does not establish causes.')
    base$interpretations$detailed<-paste0('PC1 captures the most standardized variance (',round(100*ev[1],2),'%), and PC2 captures the largest remaining direction orthogonal to PC1 (',round(100*ev[2],2),'%). Together they capture ',round(100*sum(ev[1:2]),2),'%. PC1 leading loadings: ',top('pc1'),'; PC2 leading loadings: ',top('pc2'),'. A loading is a signed coefficient in a principal-component direction, not a percentage or regression effect. Each observation has a PC score computed from its standardized values. The overall sign of a component can be reversed without changing the solution. Interpret variable relationships and outliers, not causal effects. No hypothesis test was performed.')
    base$hypothesis<-NULL
  }
  if(method=='kmeans'&&!is.null(s$cluster_sizes)) {
    base$tables<-c(base$tables,list(.v2_table('Cluster counts',c('Cluster','Size','Share (%)'),lapply(seq_along(s$cluster_sizes),function(i).v2_row(paste('Cluster',i),s$cluster_sizes[i],round(100*s$cluster_sizes[i]/sum(s$cluster_sizes),1))))))
    profiles<-s$cluster_profile
    if(length(profiles)) {
      vnames<-as.character(unlist(s$selected_variables))
      base$tables<-c(base$tables,list(.v2_table('Cluster profiles — original variable units',c('Cluster','n',vnames),lapply(profiles,function(v)c(list(v$cluster,v$n),lapply(vnames,function(nm)round(as.numeric(v$means[[nm]]),3)))))))
      descriptions<-vapply(profiles,function(v)paste0(v$cluster,' (n=',v$n,'): ',paste(vapply(vnames,function(nm)paste0(nm,' = ',.v2_fmt(v$means[[nm]])),character(1)),collapse=', ')),character(1))
      base$interpretations$simple<-paste0('K-Means grouped ',s$n,' observations into ',length(profiles),' clusters using standardized variables. ',paste(descriptions,collapse='; '),'. Compare the cluster profile means to understand what distinguishes the groups; cluster numbers do not represent rankings.')
      base$interpretations$detailed<-paste0('K-Means used standardized Euclidean distances to form ',length(profiles),' groups from ',s$n,' complete observations. ',paste(descriptions,collapse='; '),'. Between-cluster sum of squares divided by total sum of squares = ',.v2_fmt(s$between_total_ratio),' (',round(100*s$between_total_ratio,1),'%); this describes sample separation, not validated cluster quality. The selected cluster count is not proven optimal. Check stability, outliers, cluster overlap, and repeated units. No p-value is calculated.')
    }
    base$hypothesis<-NULL
  }
  base
}

api <- plumber::pr_post(api,'/excel/statistics-v2',function(req,res){
  tryCatch({
    body<-req$body
    if(is.character(body)&&length(body)==1)body<-charToRaw(body)
    if(!is.raw(body)||!length(body))stop('Statistics request body must be raw JSON. Check frontend Content-Type.')
    if(length(body)>40*1024^2)stop('Statistics request exceeds 40 MB.')
    payload<-jsonlite::fromJSON(rawToChar(body),simplifyVector=FALSE)
    if(!is.list(payload)||!is.list(payload$options))stop('Missing analysis settings in request.')
    bytes<-jsonlite::base64_dec(.st6_require(payload$workbook,'Missing workbook data.'))
    if(length(bytes)>MAX_UPLOAD_SIZE)stop('Dataset exceeds upload limit.')
    sheet<-.st6_require(payload$sheet,'Please select the worksheet.')
    frame<-.analytics_read_workbook(list(body=bytes),sheet)
    .v2_analyze(frame,payload$options)
  },error=function(e){
    res$status<-422L
    message<-conditionMessage(e)
    message<-substr(message,1,600)
    list(status='error',message=message)
  })
},parsers='octet',serializer=plumber::serializer_json(auto_unbox=TRUE,na='null',digits=12))
