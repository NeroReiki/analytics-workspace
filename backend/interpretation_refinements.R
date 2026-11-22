# Final refinement layer: context-specific explanations and actionable diagnostics.
# Wraps the validated Stage 2–6 core without changing mathematical tests.
.ref_ready_original <- .sr7_readiness
.sr7_readiness <- function(d,options) {
  report<-.ref_ready_original(d,options)
  method<-as.character(options$method %||% '')
  candidates<-unique(c(as.character(options$x %||% ''),as.character(options$y %||% ''),
    as.character(options$time %||% ''),as.character(options$group %||% ''),
    as.character(unlist(options$predictors %||% character(),use.names=FALSE)),
    as.character(unlist(options$variables %||% character(),use.names=FALSE)),
    as.character(unlist(options$outcomes %||% character(),use.names=FALSE)),
    as.character(unlist(options$factors %||% character(),use.names=FALSE))))
  candidates<-candidates[nzchar(candidates)&candidates %in% names(d)]
  for(i in seq_along(report$issues)){
    issue<-report$issues[[i]]
    txt<-paste(issue$title,issue$detail,issue$code)
    involved<-candidates[vapply(candidates,function(nm)grepl(nm,txt,fixed=TRUE,ignore.case=TRUE),logical(1))]
    # If text does not identify a precise column, use only unambiguous roles.
    if(!length(involved)&&method=='trend'&&grepl('period|year|time|repeated|unique',txt,ignore.case=TRUE))
      involved<-as.character(options$time %||% '')
    if(!length(involved)&&method=='logistic'&&grepl('outcome|binary|class',txt,ignore.case=TRUE))
      involved<-as.character(options$x %||% '')
    if(!length(involved)&&method %in% c('ttest','wilcoxon','anova','kruskal')&&grepl('group|variance|factor|level',txt,ignore.case=TRUE))
      involved<-as.character(options$group %||% '')
    involved<-unique(involved[nzchar(involved)&involved %in% names(d)])
    report$issues[[i]]$variables<-involved
    report$issues[[i]]$scope<-if(length(involved))'Selected variables' else 'Dataset / study design'
  }
  if(nrow(d)>=100000L){
    report$issues[[length(report$issues)+1L]]<-list(severity='info',code='large_dataset',
      title='Large analysis dataset',detail=paste(nrow(d),'rows were loaded. Tests use complete eligible records; plots may show sampled points for responsiveness.'),
      action='Check valid N per method and RAM availability. No large-file performance benchmark has been completed for your computer.',
      variables=character(),scope='Dataset / performance')
  }
  report
}
.ref_interpret_original <- .v2_analyze
.ref_fmt <- function(v)if(length(v)!=1L||!is.numeric(v)||!is.finite(v))'unavailable' else .v2_fmt(v)
.ref_p <- function(p,alpha) {
  if(is.null(p)||length(p)!=1L||!is.finite(p))return('Statistical significance cannot be assessed for this result.')
  if(p<alpha)paste0('Because p = ',.v2_fmt_p(p),' is below ',.v2_fmt(alpha),', there is statistical evidence against the stated null hypothesis.')
  else paste0('Because p = ',.v2_fmt_p(p),' is not below ',.v2_fmt(alpha),', the results do not provide sufficient evidence against the null hypothesis. This does not prove equality or no effect.')
}
.v2_analyze <- function(d,options){
  out<-.ref_interpret_original(d,options)
  method<-as.character(options$method %||% '')
  alpha<-suppressWarnings(as.numeric(options$alpha %||% .05));if(!is.finite(alpha))alpha<-.05
  x<-as.character(options$x %||% '');y<-as.character(options$y %||% '');group<-as.character(options$group %||% '')
  stats<-out$stats %||% list();p<-stats$p %||% NULL
  old_detail<-out$interpretations$detailed %||% ''
  if(method=='ttest' && length(stats$groups)==2L){
    groups<-stats$groups
    a<-groups[[1L]];b<-groups[[2L]]
    if(!is.null(a$mean)&&!is.null(b$mean)){
      diff<-a$mean-b$mean;higher<-if(diff>=0)a$name else b$name;lower<-if(diff>=0)b$name else a$name
      sentence<-paste0('In the sample, average ',x,' is ',.v2_fmt(abs(diff)),' units higher for ',higher,
        ' than for ',lower,' (',a$name,': ',.v2_fmt(a$mean),'; ',b$name,': ',.v2_fmt(b$mean),'). ')
      evidence<-if(is.null(p))'The test p-value is unavailable.' else if(p<alpha)
        paste0('Because p = ',.v2_fmt_p(p),' is below ',.v2_fmt(alpha),', there is statistical evidence that population mean ',x,' differs between the two groups.')
      else paste0('However, p = ',.v2_fmt_p(p),' is not below ',.v2_fmt(alpha),', so there is insufficient evidence to conclude that the population mean ',x,' differs between these groups.')
      out$interpretations$simple<-paste(sentence,evidence)
      out$interpretations$detailed<-paste(out$interpretations$simple,old_detail,
        'Mean differences describe the sample; the Welch test assumes independent observations and appropriate group distributions.')
    }
  }
  if(method=='paired_ttest'){
    est<-stats$estimate
    if(!is.null(est)){
      more<-if(est>=0)paste0(x,' is on average ',.v2_fmt(abs(est)),' units higher than ',y) else paste0(y,' is on average ',.v2_fmt(abs(est)),' units higher than ',x)
      out$interpretations$simple<-paste0('Among the matched observations, ',more,'. ',
        if(!is.null(p)&&p<alpha)paste0('The paired mean difference is statistically significant (p = ',.v2_fmt_p(p),').') else paste0('There is insufficient evidence that the population mean paired difference is nonzero (p = ',.v2_fmt_p(p),').'))
      out$interpretations$detailed<-paste(out$interpretations$simple,old_detail,'Each row must represent a correctly matched unit. Review paired differences and their distribution.')
    }
  }
  if(method %in% c('wilcoxon','paired_wilcoxon','kruskal')){
    label<-if(method=='kruskal')paste('across',group,'groups') else if(method=='paired_wilcoxon')paste('between paired',x,'and',y) else paste('between',group,'groups')
    out$interpretations$simple<-paste0('The rank-based comparison of ',x,' ',label,
      if(!is.null(p)&&p<alpha)paste0(' shows statistical evidence of a distributional difference (p = ',.v2_fmt_p(p),').') else paste0(' does not show sufficient evidence of a distributional difference (p = ',.v2_fmt_p(p),').'),
      ' This is not automatically a test of the means.')
    out$interpretations$detailed<-paste(out$interpretations$simple,old_detail)
  }
  if(method=='anova'){
    s<-stats;typ<-as.character(s$anova_type %||% '')
    headlines<-character()
    if(typ %in% c('one_way','welch')&&length(s$outcomes)){
      for(q in s$outcomes){
        if(is.null(q$p))next
        adj<-q$p_adjusted %||% q$p
        headlines<-c(headlines,paste0('For ',q$outcome,', ',
          if(adj<alpha)'there is evidence that at least one group population mean differs' else 'there is insufficient evidence of a difference among the group population means',
          ' (',if(typ=='welch')'Welch' else 'ANOVA',' p = ',.v2_fmt_p(adj),').'))
      }
    }else if(typ=='manova'){
      headlines<-c(headlines,'MANOVA tests whether the selected numeric outcomes differ jointly by the tested factors. The Pillai table reports each applicable multivariate effect.')
    }else if(length(s$effects)){
      for(ef in s$effects){
        if(is.null(ef$p))next
        interaction<-grepl('×|:',ef$term)
        headlines<-c(headlines,paste0('The ',ef$term,if(interaction)' interaction' else ' effect',
          if(ef$p<alpha)' has statistical evidence in this model' else ' does not have sufficient statistical evidence in this model',
          ' (p = ',.v2_fmt_p(ef$p),').'))
      }
    }
    if(length(headlines)){
      post<-out$posthoc
      ph<-if(!is.null(post)&&isTRUE(post$available))paste0(' Follow-up comparisons: ',post$interpretation %||% 'Open Compare groups for adjusted pairwise results.') else ' No usable post-hoc comparison was calculated.'
      out$interpretations$simple<-paste(paste(headlines,collapse=' '),ph)
      out$interpretations$detailed<-paste(out$interpretations$simple,old_detail,
        'A significant main effect does not identify every differing pair. If interactions are significant, interpret the conditional contrasts before isolated main effects. Examine effect sizes and confidence intervals.')
    }
  }
  if(method %in% c('chisquare','fisher')){
    text<-paste0('The categorical variables ',x,' and ',y,
      if(!is.null(p)&&p<alpha)paste0(' show statistical evidence of an association (p = ',.v2_fmt_p(p),').') else paste0(' do not show sufficient statistical evidence of an association (p = ',.v2_fmt_p(p),').'),
      ' This does not show that one variable causes the other.')
    out$interpretations$simple<-text
    out$interpretations$detailed<-paste(text,old_detail)
  }
  if(method %in% c('linear','logistic')){
    term_list<-stats$model_terms %||% list();bad<-Filter(function(t)is.null(t$estimate),term_list)
    if(length(bad)){
      bad_names<-vapply(bad,function(t)as.character(t$label %||% t$term),character(1))
      out$warnings<-unique(c(out$warnings,paste0('Not estimable: ',paste(bad_names,collapse=', '),'. These are NOT nonsignificant coefficients. Inspect redundant predictors and sparse categorical combinations.')))
      out$stats$model_issues<-list(nonestimable=bad_names,action='Review model rank and category combinations; do not remove variables merely because p > alpha.')
    }
    if(method=='linear'&&!is.null(stats$r_squared)){
      prefix<-paste0('The model explains ',.v2_fmt(stats$r_squared*100),'% of the observed variation in ',x,
        ' (R² = ',.v2_fmt(stats$r_squared),'; adjusted R² = ',.v2_fmt(stats$adjusted_r_squared),'). Higher R² describes better in-sample fit, not necessarily better predictions.')
    }else prefix<-paste0('The fitted logistic regression models the probability that ',x,' = 1. Statistical significance does not measure classification accuracy.')
    terms<-Filter(function(t)!identical(t$kind,'intercept'),term_list)
    concise<-vapply(terms,function(t){
      label<-as.character(t$label %||% t$term)
      if(is.null(t$estimate))return(paste(label,'could not be uniquely estimated (not estimable).'))
      paste0(label,': ',if(is.null(t$p))'individual significance is unavailable' else if(t$p<alpha)'statistically supported' else 'not statistically significant',
        ' (p = ',.v2_fmt_p(t$p),').')
    },character(1))
    out$interpretations$simple<-paste(prefix,paste(concise,collapse=' '))
    out$interpretations$detailed<-paste(out$interpretations$simple,old_detail)
  }
  out
}
