# Stat Studio Stage 3 — ANOVA families and transparent post-hoc contrasts.
# Uses only base R + stats. Requires statistics.R and statistics_v2.R.
# All returned tables are JSON-safe lists, not matrices or factors.

.v3_label <- function(term, factors, covariates=character()) {
  label <- as.character(term)
  for (i in seq_along(factors)) label <- gsub(paste0('.f',i),factors[[i]],label,fixed=TRUE)
  for (i in seq_along(covariates)) label <- gsub(paste0('.c',i),covariates[[i]],label,fixed=TRUE)
  gsub(':',' × ',label,fixed=TRUE)
}
.v3_finite <- function(x) is.finite(suppressWarnings(as.numeric(x)))
.v3_num <- function(x) if(length(x)==1L&&is.finite(suppressWarnings(as.numeric(x))))as.numeric(x) else NULL
.v3_recs <- function(groups,values) {
  gr <- .st6_groups(groups,values)
  lapply(gr,function(z).v2_row(as.character(z$name),as.integer(z$n),.v3_num(z$mean),.v3_num(z$median),.v3_num(z$sd)))
}
.v3_make_frame <- function(d, outcomes, factors, covariates=character()) {
  select <- unique(c(outcomes,factors,covariates))
  if(length(select)!=length(c(outcomes,factors,covariates)))stop('An outcome, factor and covariate must be different columns.')
  if(length(factors)<1L)stop('Choose at least one categorical factor.')
  data <- as.data.frame(d[select],stringsAsFactors=FALSE)
  for(nm in outcomes) {
    .st6_col(d,nm,TRUE)
    data[[nm]] <- .st6_clean(d[[nm]])
  }
  for(nm in covariates) {
    .st6_col(d,nm,TRUE)
    data[[nm]] <- .st6_clean(d[[nm]])
  }
  for(nm in factors) {
    .st6_col(d,nm)
    if(is.numeric(d[[nm]])&&length(unique(stats::na.omit(d[[nm]])))>20L)
      stop('Factor ',nm,' has too many numeric levels. Choose a categorical grouping variable.')
    data[[nm]]<-trimws(as.character(d[[nm]]))
    data[[nm]][!is.na(data[[nm]])&!nzchar(data[[nm]])]<-NA_character_
  }
  data<-data[stats::complete.cases(data),,drop=FALSE]
  # R paste0('.c', integer(0)) can yield a stray '.c' string.
  # Build names only for nonempty variable groups.
  expected_names <- c(
    if(length(outcomes)) paste0('.y',seq_along(outcomes)) else character(),
    if(length(factors)) paste0('.f',seq_along(factors)) else character(),
    if(length(covariates)) paste0('.c',seq_along(covariates)) else character()
  )
  if(length(expected_names)!=ncol(data)) stop('ANOVA internal column mapping mismatch.')
  names(data)<-expected_names
  for(i in seq_along(factors)) {
    v<-paste0('.f',i)
    data[[v]]<-factor(data[[v]])
    if(nlevels(data[[v]])<2L)stop('Factor ',factors[i],' needs at least two non-empty categories.')
    if(nlevels(data[[v]])>20L)stop('Factor ',factors[i],' has more than 20 categories. Choose a more suitable grouping variable.')
  }
  for(i in seq_along(covariates))if(length(unique(data[[paste0('.c',i)]]))<2L)
    stop('Numerical covariate ',covariates[i],' has no variation.')
  if(nrow(data)<6L)stop('Not enough complete observations for this ANOVA model.')
  data
}
.v3_group_rows <- function(df, factor_col, outcome_col='.y1') {
  .v2_table('Group summaries',c('Group','n','Mean','Median','SD'),.v3_recs(df[[factor_col]],df[[outcome_col]]))
}
.v3_tukey <- function(fit, factor_name, outcome, alpha) {
  comparison <- tryCatch(suppressWarnings(stats::TukeyHSD(fit,which=factor_name,conf.level=1-alpha)[[factor_name]]),error=function(e)NULL)
  if(is.null(comparison)||!is.matrix(comparison)||nrow(comparison)==0L)return(NULL)
  rows<-lapply(seq_len(nrow(comparison)),function(i).v2_row(rownames(comparison)[i],.v3_num(comparison[i,'diff']),.v3_num(comparison[i,'lwr']),.v3_num(comparison[i,'upr']),.v3_num(comparison[i,'p adj']),if(is.finite(comparison[i,'p adj'])&&comparison[i,'p adj']<alpha)'Significant' else 'Not significant'))
  .v2_table(paste(outcome,'— Tukey HSD pairwise comparisons'),c('Comparison (first − second)','Mean difference','CI lower','CI upper','Tukey-adjusted p','Result'),rows)
}
.v3_games_howell <- function(group, y, outcome, alpha) {
  x <- split(y,group,drop=TRUE); k<-length(x)
  if(k<2L)return(NULL)
  n<-vapply(x,length,integer(1));s2<-vapply(x,stats::var,numeric(1));av<-vapply(x,mean,numeric(1))
  if(any(n<2L)||any(!is.finite(s2)))return(NULL)
  pairs<-utils::combn(names(x),2L,simplify=FALSE)
  rows<-list()
  for(pair in pairs) {
    a<-pair[[1]]; b<-pair[[2]]
    avar<-s2[a]/n[a];bvar<-s2[b]/n[b];se<-sqrt(avar+bvar)
    df<-(avar+bvar)^2/(avar^2/(n[a]-1)+bvar^2/(n[b]-1))
    if(!is.finite(se)||se<=0||!is.finite(df)||df<=0)next
    diff<-av[b]-av[a]
    q<-abs(diff)/sqrt((avar+bvar)/2)
    p<-stats::ptukey(q,nmeans=k,df=df,lower.tail=FALSE)
    qcrit<-stats::qtukey(1-alpha,nmeans=k,df=df)
    ci<-qcrit*sqrt((avar+bvar)/2)
    rows[[length(rows)+1L]]<-.v2_row(paste(b,'−',a),.v3_num(diff),.v3_num(diff-ci),.v3_num(diff+ci),.v3_num(df),.v3_num(p),if(is.finite(p)&&p<alpha)'Significant' else 'Not significant')
  }
  if(!length(rows))return(NULL)
  .v2_table(paste(outcome,'— Games–Howell pairwise comparisons'),c('Comparison','Mean difference','CI lower','CI upper','Welch df','Games–Howell adjusted p','Result'),rows)
}
# Estimated-marginal-mean (equal-weight) model contrasts; covariates at sample means.
# For interactions, evaluate simple contrasts at the indicated levels of other factors.
.v3_contrasts <- function(fit, frame, focus, all_factors, alpha, outcome, factor_labels, condition=list(), limit=120L) {
  coef<-stats::coef(fit)
  if(anyNA(coef)||!length(coef)||stats::df.residual(fit)<1L)return(NULL)
  vs<-stats::vcov(fit)
  others<-setdiff(all_factors,c(focus,names(condition)))
  if(length(others)) {
    lev<-lapply(others,function(z)levels(frame[[z]]));names(lev)<-others
    grid<-do.call(expand.grid,c(lev,list(KEEP.OUT.ATTRS=FALSE,stringsAsFactors=FALSE)))
  } else grid<-data.frame(.temp=1L)
  for(z in names(condition))grid[[z]]<-as.character(condition[[z]])
  for(z in setdiff(all_factors,c(focus,names(condition))))if(!z%in%names(grid))grid[[z]]<-levels(frame[[z]])[1L]
  numeric_cols<-grep('^\\.c[0-9]+$',names(frame),value=TRUE)
  for(z in numeric_cols)grid[[z]]<-mean(frame[[z]])
  make_row<-function(level) {
    g<-grid
    g[[focus]]<-level
    if('.temp'%in%names(g))g$.temp<-NULL
    for(z in all_factors)g[[z]]<-factor(as.character(g[[z]]),levels=levels(frame[[z]]))
    mm<-stats::model.matrix(stats::delete.response(stats::terms(fit)),data=g,contrasts.arg=fit$contrasts,xlev=fit$xlevels)
    colMeans(mm[,names(coef),drop=FALSE])
  }
  lv<-levels(frame[[focus]]);pairs<-utils::combn(lv,2L,simplify=FALSE)
  if(length(pairs)>limit)return(NULL)
  rows<-list(); pvals<-numeric(); temp<-list()
  for(pair in pairs) {
    aa<-make_row(pair[1]);bb<-make_row(pair[2]);contrast<-bb-aa
    diff<-unname(sum(contrast*coef)); se<-sqrt(as.numeric(t(contrast)%*%vs%*%contrast))
    if(!is.finite(se)||se<=0)next
    p<-2*stats::pt(-abs(diff/se),df=stats::df.residual(fit))
    pvals<-c(pvals,p);temp[[length(temp)+1L]]<-list(label=paste(pair[2],'−',pair[1]),diff=diff,se=se)
  }
  if(!length(temp))return(NULL)
  adjusted<-stats::p.adjust(pvals,method='holm')
  # Bonferroni familywise intervals are deliberately conservative alongside Holm p-values.
  critical<-stats::qt(1-alpha/(2*length(temp)),df=stats::df.residual(fit))
  for(i in seq_along(temp)) {
    item<-temp[[i]]
    rows[[i]]<-.v2_row(item$label,.v3_num(item$diff),.v3_num(item$diff-critical*item$se),.v3_num(item$diff+critical*item$se),.v3_num(pvals[i]),.v3_num(adjusted[i]),if(adjusted[i]<alpha)'Significant' else 'Not significant')
  }
  conditioned<-if(length(condition))paste('within',paste(vapply(names(condition),function(nm)paste(factor_labels[[nm]],'=',condition[[nm]]),character(1)),collapse=', '))else 'averaged equally over other factor levels'
  title<-paste(outcome,'—',factor_labels[[focus]],'comparisons',conditioned)
  .v2_table(title,c('Comparison','Adjusted mean difference','Bonferroni CI lower','Bonferroni CI upper','Raw p','Holm-adjusted p','Result'),rows)
}
.v3_posthoc_multifactor <- function(fit, frame, factors, labels, outcome, alpha, interactions_significant) {
  output<-list(); f_names<-paste0('.f',seq_along(factors)); names(labels)<-f_names
  for(focus in f_names) {
    other<-setdiff(f_names,focus)
    if(interactions_significant && length(other)) {
      level_groups<-lapply(other,function(nm)levels(frame[[nm]]));names(level_groups)<-other
      grid<-do.call(expand.grid,c(level_groups,list(stringsAsFactors=FALSE,KEEP.OUT.ATTRS=FALSE)))
      if(nrow(grid)>16L)next
      for(i in seq_len(nrow(grid))) {
        cond<-lapply(grid[i,,drop=FALSE],function(z)as.character(z[[1L]]));names(cond)<-other
        t<-tryCatch(.v3_contrasts(fit,frame,focus,f_names,alpha,outcome,labels,cond),error=function(e)NULL)
        if(!is.null(t))output[[length(output)+1L]]<-t
      }
    } else {
      t<-tryCatch(.v3_contrasts(fit,frame,focus,f_names,alpha,outcome,labels),error=function(e)NULL)
      if(!is.null(t))output[[length(output)+1L]]<-t
    }
  }
  output
}

.v3_posthoc_conclusion <- function(tables, alpha, type) {
  if(!length(tables))return('No automatic comparisons were estimable for this data configuration.')
  rows<-list();number_tests<-0L
  for(tab in tables) {
    if(is.null(tab$rows)||!length(tab$rows))next
    for(row in tab$rows) {
      status<-as.character(row[[length(row)]] %||% '')
      if(!status%in%c('Significant','Not significant'))next
      number_tests<-number_tests+1L
      if(status!='Significant')next
      if(type=='manova') {
        label<-paste(row[[1]],'—',row[[2]])
        p<-row[[5]]
        rows[[length(rows)+1L]]<-paste0(label,' showed a follow-up signal (Holm p = ',.v2_fmt_p(p),').')
      } else {
        label<-paste(tab$name,':',as.character(row[[1]]))
        diff<-row[[2]]
        p<-if(type=='one_way')row[[5]]else if(type=='welch')row[[6]]else row[[6]]
        rows[[length(rows)+1L]]<-paste0(label,' had an estimated difference of ',.v2_fmt(diff),
          ' outcome units (adjusted p = ',.v2_fmt_p(p),').')
      }
    }
  }
  if(!length(rows))return(paste0('None of the ',number_tests,' available follow-up comparisons reached statistical significance at alpha = ',.v2_fmt(alpha),'. This does not prove that groups are equal.'))
  paste0(length(rows),' follow-up comparison(s) showed statistical evidence. ',paste(utils::head(unlist(rows),5L),collapse=' '),if(length(rows)>5L) paste0(' ',length(rows)-5L,' additional significant comparisons are in the table.') else '')
}
.v3_anova <- function(d, options, alpha, context='') {
  type<-as.character(options$anova_type %||% 'one_way')
  allowed<-c('one_way','welch','two_way','factorial','ancova','manova')
  if(length(type)!=1L||!type%in%allowed)stop('Choose a supported ANOVA design.')
  if(type%in%c('one_way','welch')) factors<-.v2_check_names(d,options$group,1L,1L,FALSE)
  else factors<-.v2_check_names(d,options$factors,if(type%in%c('two_way','factorial'))2L else 1L,if(type=='factorial')3L else 2L,FALSE)
  if(type=='two_way'&&length(factors)!=2L)stop('Two-way ANOVA requires exactly two categorical factors.')
  if(type=='factorial'&&length(factors)<2L)stop('Factorial ANOVA requires 2 or 3 categorical factors.')
  if(type=='ancova') covariates<-.v2_check_names(d,options$covariates,1L,3L,TRUE) else covariates<-character()
  min_outcomes<-if(type=='manova')2L else 1L
  max_outcomes<-if(type=='manova')6L else if(type%in%c('one_way','welch'))8L else 1L
  outcomes<-.v2_check_names(d,options$outcomes,min_outcomes,max_outcomes,TRUE)
  if(type=='manova'&&length(factors)>2L)stop('MANOVA supports one or two grouping factors.')
  frame<-.v3_make_frame(d,outcomes,factors,covariates)
  if(length(factors)>1L&&prod(vapply(paste0('.f',seq_along(factors)),function(z)nlevels(frame[[z]]),integer(1)))>48L)
    stop('Too many factorial combinations (maximum 48). Select fewer factor levels.')
  n<-nrow(frame);alpha<-as.numeric(alpha)
  warnings<-c('Sampling independence, survey weights, repeated observations and cluster structure cannot be verified from the worksheet.')
  tables<-list();post_tables<-list();effects<-list();omnibus<-list();plot<-list(type='none',points=list());pvals<-numeric()
  explanations<-character();post_method<-'None';post_note<-''
  if(type%in%c('one_way','welch')) {
    g<-frame$.f1
    if(any(table(g)<2L))stop('Each group needs at least two complete observations for this ANOVA design.')
    for(i in seq_along(outcomes)) {
      outcome<-outcomes[i];y<-frame[[paste0('.y',i)]]
      if(n<=nlevels(g))stop('Not enough degrees of freedom for ',outcome)
      if(type=='one_way') {
        fit<-stats::aov(y~g)
        a<-summary(fit)[[1L]]
        ss1<-as.numeric(a[1L,'Sum Sq']);ss2<-as.numeric(a[2L,'Sum Sq'])
        df1<-as.numeric(a[1L,'Df']);df2<-as.numeric(a[2L,'Df'])
        ms1<-as.numeric(a[1L,'Mean Sq']);ms2<-as.numeric(a[2L,'Mean Sq'])
        f<-as.numeric(a[1L,'F value']);p<-as.numeric(a[1L,'Pr(>F)'])
        eta<-.v3_num(ss1/(ss1+ss2))
        tbl<-.v2_table(paste(outcome,'— One-way ANOVA'),c('Source','SS','df','MS','F','p-value'),list(
          .v2_row('Between groups',ss1,df1,ms1,f,p),
          .v2_row('Within groups',ss2,df2,ms2,NULL,NULL),
          .v2_row('Total',ss1+ss2,df1+df2,NULL,NULL,NULL)))
        ph<-.v3_tukey(fit,'g',outcome,alpha)
        if(!is.null(ph))post_tables[[length(post_tables)+1L]]<-ph
        post_method<-'Tukey HSD';post_note<-'Tukey confidence intervals and adjusted p-values account for all pairwise comparisons within each outcome.'
      } else {
        fit<-tryCatch(stats::oneway.test(y~g,var.equal=FALSE),error=function(e)stop('Welch ANOVA failed for ',outcome,': ',conditionMessage(e)))
        f<-unname(fit$statistic);p<-fit$p.value;df1<-unname(fit$parameter[1L]);df2<-unname(fit$parameter[2L]);eta<-NULL
        tbl<-.v2_table(paste(outcome,'— Welch ANOVA'),c('Source','F','Numerator df','Denominator df','p-value'),list(.v2_row('Group mean comparison',.v3_num(f),.v3_num(df1),.v3_num(df2),.v3_num(p))))
        ph<-.v3_games_howell(g,y,outcome,alpha)
        if(!is.null(ph))post_tables[[length(post_tables)+1L]]<-ph
        post_method<-'Games–Howell';post_note<-'Games–Howell uses unequal-variance standard errors and pair-specific degrees of freedom.'
      }
      if(!is.finite(f)||!is.finite(p))stop('ANOVA is not estimable for ',outcome,'. Check whether the outcome varies within and across groups.')
      pvals<-c(pvals,p)
      omnibus[[i]]<-list(outcome=outcome,n=n,groups=nlevels(g),f=.v3_num(f),p=.v3_num(p),df1=.v3_num(df1),df2=.v3_num(df2),eta_squared=eta)
      tables[[length(tables)+1L]]<-tbl
      tables[[length(tables)+1L]]<-.v2_table(paste(outcome,'— Group summaries'),c('Group','n','Mean','Median','SD'),.v3_recs(g,y))
      if(length(outcomes)==1L)plot<-list(type='groups',points=.st6_groups(g,y))
    }
    adjusted<-if(length(pvals)>1L)stats::p.adjust(pvals,method='holm')else pvals
    for(i in seq_along(omnibus))omnibus[[i]]$p_adjusted<-.v3_num(adjusted[i])
    tables<-c(list(.v2_table('Outcome tests',c('Outcome','N','F','df 1','df 2','Raw p','Holm p across outcomes','Eta-squared'),lapply(omnibus,function(q).v2_row(q$outcome,q$n,q$f,q$df1,q$df2,q$p,q$p_adjusted,q$eta_squared)))),tables)
    for(q in omnibus)explanations<-c(explanations,paste0(q$outcome,': ',if(q$p_adjusted<alpha)'evidence that at least one group mean differs' else 'insufficient evidence that group means differ',' (p = ',.v2_fmt_p(q$p_adjusted),', F = ',.v2_fmt(q$f),').'))
    if(length(outcomes)>1L)warnings<-c(warnings,'Multiple outcomes are fitted as separate one-way tests, not MANOVA; Holm-adjusted omnibus p-values are shown. Post-hoc adjustments are within each outcome only.')
    if(!length(post_tables))warnings<-c(warnings,'Post-hoc comparisons could not be calculated for these data; inspect group variation and sample size.')
  } else if(type=='manova') {
    response<-paste0('.y',seq_along(outcomes));factor_cols<-paste0('.f',seq_along(factors))
    model_rhs<-paste(factor_cols,collapse=' * ')
    formula<-stats::as.formula(paste0('cbind(',paste(response,collapse=','),') ~ ',model_rhs))
    if(n<=length(outcomes)+prod(vapply(factor_cols,function(z)nlevels(frame[[z]]),integer(1))))
      stop('Too few complete observations relative to outcomes and factor combinations for MANOVA.')
    fit<-tryCatch(stats::manova(formula,data=frame),error=function(e)stop('MANOVA cannot be fitted: ',conditionMessage(e)))
    s<-tryCatch(summary(fit,test='Pillai')$stats,error=function(e)stop('Pillai MANOVA test could not be computed: ',conditionMessage(e)))
    main<-list()
    for(i in seq_len(nrow(s))) {
      term<-rownames(s)[i];if(identical(term,'Residuals'))next
      p<-as.numeric(s[i,'Pr(>F)']);f<-as.numeric(s[i,'approx F'])
      if(!is.finite(p))stop('MANOVA Pillai test was not estimable for ',term,'. Review sample size and outcome covariance.')
      main[[length(main)+1L]]<-.v2_row(.v3_label(term,factors),.v3_num(s[i,'Pillai']),.v3_num(f),.v3_num(s[i,'num Df']),.v3_num(s[i,'den Df']),.v3_num(p),if(is.finite(p)&&p<alpha)'Significant' else 'Not significant')
      explanations<-c(explanations,paste0(.v3_label(term,factors),': ',if(is.finite(p)&&p<alpha)'joint evidence of differences across the outcomes' else 'insufficient joint evidence of differences across the outcomes',' (Pillai p = ',.v2_fmt_p(p),').'))
    }
    tables[[1L]]<-.v2_table('MANOVA multivariate tests (Pillai)',c('Factor or interaction','Pillai trace','Approx. F','Numerator df','Denominator df','p-value','Decision'),main)
    for(fi in seq_along(factors))for(oi in seq_along(outcomes)) {
      fn<-paste0('.f',fi);yn<-paste0('.y',oi)
      tables[[length(tables)+1L]]<-.v2_table(paste(outcomes[oi],'— Means by',factors[fi]),c('Group','n','Mean','Median','SD'),.v3_recs(frame[[fn]],frame[[yn]]))
    }
    # These are univariate follow-up screens, not a replacement for multivariate post-hoc contrasts.
    uni<-list();unips<-numeric()
    for(i in seq_along(outcomes)) {
      outcome<-outcomes[i]
      frm<-stats::as.formula(paste0('.y',i,' ~ ',model_rhs))
      lmfit<-stats::lm(frm,data=frame)
      a<-stats::anova(lmfit)
      for(j in seq_len(nrow(a))) {
        if(rownames(a)[j]=='Residuals')next
        p<-as.numeric(a[j,'Pr(>F)']);unips<-c(unips,p)
        uni[[length(uni)+1L]]<-list(outcome=outcome,term=.v3_label(rownames(a)[j],factors),f=.v3_num(a[j,'F value']),p=.v3_num(p))
      }
    }
    padj<-stats::p.adjust(unips,'holm')
    post_tables[[1L]]<-.v2_table('Exploratory univariate follow-ups — NOT multivariate post-hoc tests',c('Outcome','Factor / interaction','F','Raw p','Holm-adjusted p','Decision'),lapply(seq_along(uni),function(i).v2_row(uni[[i]]$outcome,uni[[i]]$term,uni[[i]]$f,uni[[i]]$p,.v3_num(padj[i]),if(is.finite(padj[i])&&padj[i]<alpha)'Significant' else 'Not significant')))
    post_method<-'Exploratory univariate follow-ups';post_note<-'These are separate univariate tests, not multivariate pairwise MANOVA contrasts. Holm correction covers the displayed univariate term tests.'
    warnings<-c(warnings,'MANOVA Pillai tests joint outcome differences and is not a set of separate one-way ANOVAs. Inspect covariance assumptions, multivariate outliers and independence.','Multivariate pairwise group contrasts are not automatically produced in this checkpoint; follow-ups are exploratory univariate tests.')
  } else {
    fcols<-paste0('.f',seq_along(factors));ccols<-if(length(covariates))paste0('.c',seq_along(covariates))else character()
    rhs<-if(type=='ancova')paste(c(fcols,ccols),collapse=' + ') else paste(fcols,collapse=' * ')
    formula<-stats::as.formula(paste0('.y1 ~ ',rhs))
    fit<-stats::lm(formula,data=frame)
    if(!is.finite(stats::var(frame$.y1))||stats::var(frame$.y1)<=0)stop('Outcome has no variation, so ANOVA cannot be calculated.')
    if(anyNA(stats::coef(fit)))stop('Model is rank deficient: factor combinations or covariates cannot be separately estimated. Choose a simpler design or collect observations across combinations.')
    a<-stats::anova(fit)
    if(stats::df.residual(fit)<2L)stop('Not enough residual degrees of freedom. Reduce factors or add observations.')
    effect_rows<-list(); sig_interaction<-FALSE
    residual_ss<-as.numeric(a['Residuals','Sum Sq'])
    for(i in seq_len(nrow(a))) {
      term<-rownames(a)[i];p<-if(term=='Residuals')NULL else .v3_num(a[i,'Pr(>F)'])
      if(term!='Residuals') {
        effects[[length(effects)+1L]]<-list(term=.v3_label(term,factors,covariates),p=p,f=.v3_num(a[i,'F value']))
        if(grepl(':',term,fixed=TRUE)&&!is.null(p)&&p<alpha)sig_interaction<-TRUE
        explanations<-c(explanations,paste0(.v3_label(term,factors,covariates),': ',if(!is.null(p)&&p<alpha)'statistical evidence of an effect' else 'no statistically significant evidence at this threshold',' (p = ',.v2_fmt_p(p),').'))
      }
      eta<-if(term!='Residuals'&&is.finite(residual_ss)) .v3_num(as.numeric(a[i,'Sum Sq'])/(as.numeric(a[i,'Sum Sq'])+residual_ss)) else NULL
      effect_rows[[length(effect_rows)+1L]]<-.v2_row(.v3_label(term,factors,covariates),.v3_num(a[i,'Sum Sq']),.v3_num(a[i,'Df']),.v3_num(a[i,'Mean Sq']),if(term=='Residuals')NULL else .v3_num(a[i,'F value']),p,eta,if(is.null(p))'—' else if(p<alpha)'Significant' else 'Not significant')
    }
    tables[[1L]]<-.v2_table(paste(outcomes[1], '—',switch(type,two_way='Two-way',factorial='Factorial',ancova='ANCOVA'),'ANOVA table (sequential Type I SS)'),c('Source','SS','df','MS','F','p-value','Partial eta-squared','Decision'),effect_rows)
    tables[[length(tables)+1L]]<-.v3_group_rows(frame,'.f1')
    if(type=='ancova') {
      warnings<-c(warnings,'ANCOVA assumes approximately parallel covariate slopes across factor levels. This assumption is NOT checked automatically. Adjusted means hold numeric covariates at their sample means.')
      post_method<-'Model-based adjusted pairwise comparisons'
    } else {
      warnings<-c(warnings,'Factorial ANOVA currently reports sequential (Type I) sums of squares. In unbalanced designs, factor order affects main-effect tests; consider Type II/III methods after reviewing the design.')
      post_method<-if(sig_interaction)'Conditional simple-effect contrasts' else 'Estimated marginal mean contrasts'
      if(sig_interaction)warnings<-c(warnings,'Statistically significant interaction detected. Interpret main effects cautiously; follow-up contrasts are conditioned on the other factor levels.')
    }
    post_tables<-.v3_posthoc_multifactor(fit,frame,factors,stats::setNames(as.list(factors),fcols),outcomes[1],alpha,sig_interaction)
    post_note<-'Model-based comparisons use equal weighting over other factor levels (unless conditioned). Holm adjustments and conservative Bonferroni confidence intervals apply within each displayed comparison family, not automatically across every factor or outcome. Check design balance and estimability.'
    if(!length(post_tables))warnings<-c(warnings,'Pairwise adjusted contrasts were not estimable; inspect model rank, residual variance and group coverage.')
    if(length(factors)==1L)plot<-list(type='groups',points=.st6_groups(frame$.f1,frame$.y1))
  }
  title<-switch(type,one_way='One-way ANOVA',welch='Welch ANOVA',two_way='Two-way ANOVA',factorial='Factorial ANOVA',ancova='ANCOVA',manova='MANOVA')
  summary<-paste(explanations,collapse=' ')
  out<-list(status='ok',method='anova',title=paste(title,'—',paste(outcomes,collapse=', ')),alpha=alpha,
    stats=list(n=n,anova_type=type,variables=outcomes,factors=factors,covariates=covariates,outcomes=omnibus,effects=effects,p=if(type%in%c('one_way','welch')&&length(pvals)==1L).v3_num(pvals[1L])else NULL),
    tables=tables,plot=plot,warnings=warnings,
    posthoc=list(method=post_method,tables=post_tables,summary=post_note,interpretation=.v3_posthoc_conclusion(post_tables,alpha,type),available=length(post_tables)>0L),
    hypothesis=list(null=if(type=='manova')'The group mean vectors are equal for the tested multivariate effects.' else if(type=='ancova')'The specified adjusted factor effects are zero.' else 'The tested population group means or factorial effects are equal.',alternative='At least one tested group difference or factorial effect exists.'),
    interpretations=list(simple=paste0('Compared ',paste(outcomes,collapse=', '),' using ',title,'. ',summary,' ',if(length(post_tables))'Open Compare groups to see follow-up comparisons.' else 'Post-hoc comparisons are unavailable or not appropriate for this configuration.'),
      detailed=paste0('Analysis: ',title,'; N = ',n,' complete rows; alpha = ',.v2_fmt(alpha),'. ',summary,' ',post_note,' Statistical evidence does not establish causation. Check independence, sampling design, residual assumptions and practical effect sizes.')))
  if(nzchar(context))out$context<-context
  out
}
