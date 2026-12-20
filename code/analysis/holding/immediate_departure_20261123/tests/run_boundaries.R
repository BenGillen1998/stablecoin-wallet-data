#!/usr/bin/env Rscript
z<-grep('^--file=',commandArgs(FALSE),value=TRUE)
HERE<-dirname(normalizePath(sub('^--file=','',z[1]),winslash='/'));BASE<-dirname(HERE)
.libPaths(c(file.path(BASE,'local-library'),.libPaths()))
MODEL<-Sys.getenv('IMMEDIATE_MODEL_DIR',file.path(BASE,'model_v2'));source(file.path(MODEL,'core.R'))
initial<-zi_md5(file.path(MODEL,c('core.R','worker.R')))
checks<-character();check<-function(n,x){if(!isTRUE(x))stop('FAIL: ',n);checks<<-c(checks,n);cat('PASS: ',n,'\n',sep='')}
reject<-function(expr,pattern=NULL){x<-tryCatch(force(expr),error=function(e)e)
  inherits(x,'error')&&(is.null(pattern)||grepl(pattern,conditionMessage(x),fixed=TRUE))}
roles<-zi_roles;tokens<-c('USDC','USDT','DAI');wallets<-sprintf('wallet_%02d',1:12)
wr<-rep(roles,each=2);sp4<-list(knots=c(1.75,3.5,5.25),boundary=c(0,7))
D<-expand.grid(wallet=wallets,symbol=tokens,week=0:7,stringsAsFactors=FALSE);D$role<-wr[match(D$wallet,wallets)]
X<-zi_design(D,roles,tokens,sp4);beta<-seq(-.3,.6,length.out=ncol(X));beta[1]<--.5
A<-20+match(D$wallet,wallets)^2+3*D$week^2+17*match(D$symbol,tokens)
p<-plogis(drop(X%*%beta));D$zero_dollars<-A*p;D$nonzero_dollars<-A*(1-p)
setpure<-function(d,g,value){i<-d$role%in%g;a<-d$zero_dollars[i]+d$nonzero_dollars[i]
  d$zero_dollars[i]<-a*value;d$nonzero_dollars[i]<-a*(1-value);d}
m<-rep(1L,12);D0<-setpure(D,'Bridge',0);f0<-zi_fit(D0,m,wallets,roles,tokens,sp4)
check('pure-zero category is retained at exact endpoint',identical(f0$pure_zero_categories,'Bridge')&&f0$shares['Bridge']==0)
check('pure-category amounts remain in common reference',abs(f0$diagnostics$total_dollars-sum(A))<1e-9&&
  abs(f0$diagnostics$pure_category_fraction-sum(A[D$role=='Bridge'])/sum(A))<1e-12)
oracle<-function(data,g,zero_roles=character(),one_roles=character(),zero_tokens=character(),one_tokens=character()){
  w<-data$zero_dollars+data$nonzero_dollars;q<-data;q$role<-g;p<-rep(NA_real_,nrow(q))
  normal<-q$symbol%in%tokens;p[normal]<-plogis(drop(zi_design(q[normal,],roles,tokens,sp4)%*%beta))
  p[q$symbol%in%zero_tokens]<-0;p[q$symbol%in%one_tokens]<-1
  if(g%in%zero_roles)p[]<-0;if(g%in%one_roles)p[]<-1
  sum(w*p)/sum(w)
}
expected<-vapply(roles,function(g)oracle(D0,g,zero_roles='Bridge'),0)
check('finite groups use full reference including pure category',max(abs(f0$shares-expected))<1e-8)
check('category empirical calibration includes pure boundary',max(abs(f0$calibration$observed-f0$calibration$fitted))<1e-9)
D01<-setpure(D0,'Market maker',1);f01<-zi_fit(D01,m,wallets,roles,tokens,sp4)
check('simultaneous zero and one category boundaries',f01$shares['Bridge']==0&&abs(f01$shares['Market maker']-1)<1e-14&&
  identical(f01$pure_one_categories,'Market maker'))
check('no infinite coefficients hidden in finite model',all(is.finite(f01$coef))&&all(f01$finite_categories%in%setdiff(roles,c('Bridge','Market maker'))))
Dref<-setpure(D,'Unidentified',0);fref<-zi_fit(Dref,m,wallets,roles,tokens,sp4)
check('pure original reference category is safely recoded',fref$shares['Unidentified']==0&&
  fref$finite_category_reference!='Unidentified'&&all(is.finite(fref$coef)))

# A token that becomes pure after removing the category is handled without
# deleting its dollars. Observed opposing intersections force category endpoint.
extra<-D0[D0$symbol=='USDC',];extra$symbol<-'NEW_TOKEN'
extra$zero_dollars<-ifelse(extra$role=='Bridge',0,100);extra$nonzero_dollars<-ifelse(extra$role=='Bridge',100,0)
opposed<-rbind(D0,extra);fo<-zi_fit(opposed,m,wallets,roles,c(tokens,'NEW_TOKEN'),sp4)
check('residual pure-one token is detected after category removal',identical(fo$pure_one_tokens,'NEW_TOKEN'))
check('observed opposing intersection retains pure category endpoint',fo$shares['Bridge']==0&&
  max(abs(fo$calibration$observed-fo$calibration$fitted))<1e-9)
expected<-vapply(roles,function(g)oracle(opposed,g,zero_roles='Bridge',one_tokens='NEW_TOKEN'),0)
check('residual pure-token amount remains in standardization',max(abs(fo$shares-expected))<1e-8)
unobserved<-opposed[!(opposed$role=='Bridge'&opposed$symbol=='NEW_TOKEN'),]
check('unobserved opposing boundary intersection fails unidentified',
  reject(zi_fit(unobserved,m,wallets,roles,c(tokens,'NEW_TOKEN'),sp4),'Unsupported opposing'))
same<-extra;same$zero_dollars<-0;same$nonzero_dollars<-100
sameD<-rbind(D0,same);fs<-zi_fit(sameD,m,wallets,roles,c(tokens,'NEW_TOKEN'),sp4)
check('same-direction category-token boundaries are coherent',fs$shares['Bridge']==0&&identical(fs$pure_zero_tokens,'NEW_TOKEN'))
only<-extra[extra$role=='Bridge',];only$symbol<-'ONLY_PURE_CATEGORY'
check('token seen only in removed category fails cross-category identification',
  reject(zi_fit(rbind(D0,only),m,wallets,roles,c(tokens,'ONLY_PURE_CATEGORY'),sp4),'only in pure categories'))

# Independent demonstration of why an unsupported opposing intersection cannot
# be silently assigned either endpoint: both paths maximize observed likelihood.
smallX<-rbind(c(1,1,0),c(1,0,0),c(1,0,1));Z<-c(0,5,10);N<-c(10,5,0)
path0<-c(0,-60,30);path1<-c(0,-30,60)
o0<-zi_objective(path0,smallX,Z,N)$value;o1<-zi_objective(path1,smallX,Z,N)$value
limit<-10*log(2)/30
check('opposing-boundary ambiguity has equal likelihood paths',abs(o0-limit)<1e-12&&abs(o1-limit)<1e-12&&
  plogis(sum(path0))<1e-12&&plogis(sum(path1))>1-1e-12)
check('boundary source stayed unchanged',identical(initial,zi_md5(file.path(MODEL,c('core.R','worker.R')))))
jsonlite::write_json(list(status='PASS',checks=checks,n_checks=length(checks),synthetic_only=TRUE,
  model_md5=setNames(as.list(initial),c('core.R','worker.R')),
  test_md5=zi_md5(file.path(HERE,'run_boundaries.R'))),file.path(HERE,'boundary_validation_model_v2.json'),pretty=TRUE,auto_unbox=TRUE)
cat('ALL ',length(checks),' BOUNDARY CHECKS PASSED\n',sep='')
