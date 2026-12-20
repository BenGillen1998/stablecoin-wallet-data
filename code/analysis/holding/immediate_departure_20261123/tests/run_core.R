#!/usr/bin/env Rscript
# Independent synthetic tests only. Run from any working directory.
a<-grep('^--file=',commandArgs(FALSE),value=TRUE)
HERE<-dirname(normalizePath(sub('^--file=','',a[1]),winslash='/'))
BASE<-dirname(HERE);.libPaths(c(file.path(BASE,'local-library'),.libPaths()))
MODEL<-Sys.getenv('IMMEDIATE_MODEL_DIR',file.path(BASE,'model'))
source(file.path(MODEL,'core.R'))
stopifnot(requireNamespace('jsonlite',quietly=TRUE))
checks<-character()
check<-function(name,ok){if(!isTRUE(ok))stop('FAIL: ',name);checks<<-c(checks,name);cat('PASS: ',name,'\n',sep='')}
close<-function(x,y,tol=1e-7) identical(dim(x),dim(y))&&length(x)==length(y)&&all(is.finite(x))&&all(is.finite(y))&&max(abs(x-y))<tol
reject<-function(expr)inherits(tryCatch(force(expr),error=function(e)e),'error')

# Stable objective and independent finite-difference derivatives.
X<-cbind(1,c(-2,-1,0,1,2),c(0,1,-1,2,-2));b<-c(.3,-.4,.7)
Z<-c(3,8,4,1,9);N<-c(7,2,5,9,1);o<-zi_objective(b,X,Z,N)
eta<-drop(X%*%b);p<-plogis(eta)
check('objective equals direct Bernoulli score',abs(o$value+sum(Z*log(p)+N*log1p(-p))/sum(Z+N))<1e-14)
h<-1e-5;basis<-diag(length(b))
g<-vapply(seq_along(b),function(j)(zi_objective(b+h*basis[,j],X,Z,N)$value-zi_objective(b-h*basis[,j],X,Z,N)$value)/(2*h),0)
H<-vapply(seq_along(b),function(j)(zi_objective(b+h*basis[,j],X,Z,N)$gradient-zi_objective(b-h*basis[,j],X,Z,N)$gradient)/(2*h),numeric(length(b)))
check('analytic gradient matches central differences',close(g,o$gradient,1e-9))
check('analytic Hessian matches gradient differences',close(H,o$hessian,1e-9))
check('full-rank Hessian is positive definite',min(eigen(o$hessian,symmetric=TRUE,only.values=TRUE)$values)>0)
for(scale in c(1e-9,1e9)){
  z<-zi_objective(b,X,Z*scale,N*scale)
  check(paste('objective and derivatives invariant to weight scale',scale),
    abs(z$value-o$value)<1e-14&&close(z$gradient,o$gradient,1e-14)&&close(z$hessian,o$hessian,1e-14))
}
extreme<-zi_objective(c(0,1e3,0),X,Z,N)
check('extreme predictors do not overflow score',is.finite(extreme$value)&&all(is.finite(extreme$gradient))&&all(is.finite(extreme$hessian)))

# Compare pre-fit finite-existence decisions to an independent SciPy/HiGHS LP.
fixtures<-jsonlite::fromJSON(file.path(HERE,'separation_fixtures.json'),simplifyVector=FALSE)
for(f in fixtures){
  XX<-do.call(rbind,lapply(f$x,unlist));ss<-unlist(f$s);ff<-unlist(f$f)
  if(f$expected=='rank_deficient')check(paste('LP fixture',f$name),reject(zi_separation(XX,ss,ff))) else {
    result<-zi_separation(XX,ss,ff)
    check(paste('LP fixture',f$name),identical(result$finite,f$expected=='finite'))
  }
}
# A rare separator cannot be diluted by thousands of redundant zero-margin rows.
rareX<-rbind(c(1,0,0),c(1,1,1),c(1,1,1.0001));rareZ<-c(1,1,1);rareN<-c(1,1,0)
rare<-zi_separation(rareX,rareZ,rareN)
dupX<-rbind(rareX,matrix(rep(c(1,0,0),10000),ncol=3,byrow=TRUE))
dup<-zi_separation(dupX,c(rareZ,rep(1,10000)),c(rareN,rep(0,10000)))
check('rare separator survives 10000 redundant constraints',!rare$finite&&!dup$finite&&abs(rare$objective-dup$objective)<1e-10)
scaledX<-sweep(dupX,2,c(.01,200,3),`*`)
scaledSep<-zi_separation(scaledX,c(rareZ,rep(1,10000)),c(rareN,rep(0,10000)))
check('separation certificate respects covariate-unit rescaling',!scaledSep$finite&&abs(scaledSep$objective-dup$objective)<1e-10)

# Fractional outcomes generated exactly by a known finite model.
roles<-zi_roles;tokens<-c('USDC','USDT','DAI');weeks<-0:7
wallets<-sprintf('wallet_%02d',1:12);wallet_role<-rep(roles,each=2)
sp4<-list(knots=as.numeric(quantile(weeks,c(.25,.5,.75))),boundary=range(weeks))
D<-expand.grid(wallet=wallets,symbol=tokens,week=weeks,stringsAsFactors=FALSE)
D$role<-wallet_role[match(D$wallet,wallets)]
XX<-zi_design(D,roles,tokens,sp4);truth<-seq(-.45,.65,length.out=ncol(XX));truth[1]<--.6
eta<-drop(XX%*%truth);prob<-plogis(eta)
amount<-20+match(D$wallet,wallets)^2+11*match(D$symbol,tokens)+3*D$week^2
D$zero_dollars<-amount*prob;D$nonzero_dollars<-amount*(1-prob)
m<-rep(1L,length(wallets));fit<-zi_fit(D,m,wallets,roles,tokens,sp4)
check('known finite coefficients recovered',close(unname(fit$coef),truth,1e-6))
check('unpenalized actual-category calibration',max(abs(fit$calibration$observed-fit$calibration$fitted))<1e-9)
oracle<-function(data,mul,all_tokens=tokens){
  w<-(data$zero_dollars+data$nonzero_dollars)*mul[match(data$wallet,wallets)]
  vapply(roles,function(g){q<-data;q$role<-g;pp<-rep(NA_real_,nrow(q))
    normal<-q$symbol%in%tokens;pp[normal]<-plogis(drop(zi_design(q[normal,],roles,tokens,sp4)%*%truth))
    pp[q$symbol=='PURE_ZERO']<-0;pp[q$symbol=='PURE_ONE']<-1
    sum(w*pp)/sum(w)},0)
}
check('standardization equals direct all-inflow oracle',close(unname(fit$shares),oracle(D,m),1e-8))
check('standardized shares need not equal category observed shares',max(abs(fit$shares-fit$calibration$observed[match(roles,fit$calibration$role)]))>1e-4)

# Splitting receipt masses within identical covariates and changing dollar units.
D1<-D;D2<-D;D1$zero_dollars<-D$zero_dollars*.37;D1$nonzero_dollars<-D$nonzero_dollars*.37
D2$zero_dollars<-D$zero_dollars*.63;D2$nonzero_dollars<-D$nonzero_dollars*.63
splitfit<-zi_fit(rbind(D1,D2),m,wallets,roles,tokens,sp4)
check('receipt splitting invariance',close(fit$coef,splitfit$coef,1e-6)&&close(fit$shares,splitfit$shares,1e-8))
for(scale in c(1e-9,1e9)){
  DD<-D;DD$zero_dollars<-DD$zero_dollars*scale;DD$nonzero_dollars<-DD$nonzero_dollars*scale
  ff<-zi_fit(DD,m,wallets,roles,tokens,sp4)
  check(paste('fitted dollar-unit invariance',scale),close(fit$coef,ff$coef,1e-6)&&close(fit$shares,ff$shares,1e-8))
}
mb<-rep(c(2L,0L),6);fb<-zi_fit(D,mb,wallets,roles,tokens,sp4)
check('bootstrap standardization resamples reference weights',close(unname(fb$shares),oracle(D,mb),1e-8)&&max(abs(fb$shares-fit$shares))>1e-6)

# Extended-ML pure tokens retain their amounts in the prediction population.
P0<-D[1:16,];P0$symbol<-'PURE_ZERO';P0$zero_dollars<-0;P0$nonzero_dollars<-100
P1<-D[17:32,];P1$symbol<-'PURE_ONE';P1$zero_dollars<-70;P1$nonzero_dollars<-0
DP<-rbind(D,P0,P1);tp<-c(tokens,'PURE_ZERO','PURE_ONE','ABSENT')
fp<-zi_fit(DP,m,wallets,roles,tp,sp4)
check('pure token identities and absent token preserved',identical(fp$pure_zero_tokens,'PURE_ZERO')&&identical(fp$pure_one_tokens,'PURE_ONE')&&identical(fp$absent_tokens,'ABSENT'))
check('pure-token dollars retained in standardization',close(unname(fp$shares),oracle(DP,m),1e-8)&&abs(fp$diagnostics$total_dollars-sum(DP$zero_dollars+DP$nonzero_dollars))<1e-8)
check('pure tokens preserve finite coefficient estimates',close(fp$coef,fit$coef,1e-6))
check('pure tokens retain empirical category calibration',max(abs(fp$calibration$fitted-fp$calibration$observed))<1e-9)
check('overlap diagnostics are bounded',all(as.matrix(fp$overlap[,-1])>=0&as.matrix(fp$overlap[,-1])<=1+1e-12))
DS<-D[!(D$role=='Bridge'&D$symbol=='DAI'),]
fs<-zi_fit(DS,m,wallets,roles,tokens,sp4)
check('sparse token overlap is flagged without changing target mix',
  fs$overlap$token_support[fs$overlap$role=='Bridge']<1&&
  close(unname(fs$shares),oracle(DS,m),1e-8))
DA<-D;DA$symbol<-paste0('TOKEN_',match(DA$role,roles))
check('disconnected category-token design is rejected',
  reject(zi_fit(DA,m,wallets,roles,paste0('TOKEN_',1:6),sp4)))

# Independent 500-row oracle for all 15 simultaneous category contrasts.
j<-jsonlite::fromJSON(file.path(HERE,'pairwise_fixture.json'))
out<-zi_pairwise(j$point,j$draws);ref<-j$oracle$rows
check('15-pair critical value matches independent oracle',abs(out$critical-j$oracle$critical)<1e-12)
for(key in c('estimate','lower','upper')){
  actual<-if(key=='lower')out$pairs$lower_unclipped else if(key=='upper')out$pairs$upper_unclipped else out$pairs$estimate
  check(paste('15-pair',key),max(abs(actual-100*ref[[key]]))<1e-10)
}
check('15-pair adjusted p-values and significance',identical(out$pairs$adjusted_p,ref$adjusted_p)&&identical(out$pairs$significant,ref$significant))
check('five bridge comparisons orient group minus bridge',nrow(out$bridge)==5&&all(out$bridge$category_b=='Bridge'))
check('reject incomplete bootstrap array',reject(zi_pairwise(j$point,j$draws[-1,])))
check('reject nonfinite point',reject(zi_pairwise(replace(j$point,1,NA_real_),j$draws)))
check('reject out-of-range point',reject(zi_pairwise(replace(j$point,1,1.2),j$draws)))
bad<-j$draws;bad[1,1]<--.1
check('reject out-of-range probability draw',reject(zi_pairwise(j$point,bad)))
check('reject wrong-length point',reject(zi_pairwise(j$point[-1],j$draws)))

result<-list(status='PASS',checks=checks,n_checks=length(checks),synthetic_only=TRUE,
  model_md5=zi_md5(file.path(MODEL,'core.R')),
  source_md5=zi_md5(file.path(HERE,'run_core.R')),
  R=R.version.string)
suffix<-if(basename(MODEL)=='model')'' else paste0('_',basename(MODEL))
jsonlite::write_json(result,file.path(HERE,paste0('core_validation',suffix,'.json')),pretty=TRUE,auto_unbox=TRUE)
cat('ALL ',length(checks),' INDEPENDENT CORE CHECKS PASSED\n',sep='')
