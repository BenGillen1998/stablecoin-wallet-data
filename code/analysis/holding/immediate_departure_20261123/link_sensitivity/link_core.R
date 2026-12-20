# Bernoulli link sensitivity. The accepted v2 data/boundary/inference helpers
# are sourced unchanged by the worker; no density is fitted to the binary event.
li_links <- c('logit','probit','cloglog')
li_terms <- function(eta,link) {
  zi_assert(link%in%li_links && all(is.finite(eta)),'Invalid link or linear predictor')
  if(link=='logit') {
    p<-plogis(eta);q<-plogis(-eta)
    return(list(logp=-zi_softplus(-eta),logq=-zi_softplus(eta),p=p,q=q,
      gz=-q,gn=p,hz=p*q,hn=p*q))
  }
  if(link=='probit') {
    lp<-pnorm(eta,log.p=TRUE);lq<-pnorm(eta,lower.tail=FALSE,log.p=TRUE)
    a<-exp(dnorm(eta,log=TRUE)-lp);b<-exp(dnorm(eta,log=TRUE)-lq)
    hz<-a*(eta+a);hn<-b*(b-eta)
    # Mills-ratio expansion avoids subtracting two almost equal tail terms.
    tail_curvature<-function(x){v<-1/x;delta<-v-2*v^3+10*v^5-74*v^7+706*v^9-8162*v^11
      list(r=x+delta,h=(x+delta)*delta)}
    k<-eta < -30;if(any(k)){u<-tail_curvature(-eta[k]);a[k]<-u$r;hz[k]<-u$h}
    k<-eta > 30;if(any(k)){u<-tail_curvature(eta[k]);b[k]<-u$r;hn[k]<-u$h}
    return(list(logp=lp,logq=lq,p=pnorm(eta),q=pnorm(eta,lower.tail=FALSE),gz=-a,gn=b,hz=hz,hn=hn))
  }
  t<-exp(eta);lp<-log(-expm1(-t));upper<-t>log(2)
  lp[upper]<-log1p(-exp(-t[upper]))
  q<-exp(-t);p<--expm1(-t)
  r<-t*exp(-t)/(-expm1(-t));hz<-r*(t+r-1)
  small<-t<1e-4
  if(any(small)){u<-t[small];lp[small]<-eta[small]+log1p(-u/2+u^2/6-u^3/24+u^4/120)
    r[small]<-1-u/2+u^2/12-u^4/720+u^6/30240
    hz[small]<-u/2-u^2/6+u^4/180-u^6/5040}
  large<-t>700;if(any(large)){r[large]<-0;hz[large]<-0;lp[large]<-0}
  list(logp=lp,logq=-t,p=p,q=q,gz=-r,gn=t,hz=hz,hn=t)
}
li_objective <- function(beta,X,Z,N,link) {
  z<-Z/sum(Z+N);n<-N/sum(Z+N);t<-li_terms(drop(X%*%beta),link)
  g<-h<-loss<-rep(0,length(z));i<-z>0;j<-n>0
  loss[i]<--z[i]*t$logp[i];loss[j]<-loss[j]-n[j]*t$logq[j]
  g[i]<-z[i]*t$gz[i];g[j]<-g[j]+n[j]*t$gn[j]
  h[i]<-z[i]*t$hz[i];h[j]<-h[j]+n[j]*t$hn[j]
  list(value=sum(loss),gradient=drop(crossprod(X,g)),hessian=crossprod(X,X*h))
}
li_optimize <- function(X,Z,N,start,link) {
  # Retain the accepted score/Newton/independent-start thresholds. Only the
  # exact Bernoulli link likelihood and its derivatives change.
  env<-new.env(parent=environment(zi_optimize))
  env$zi_objective<-function(beta,X,Z,N)li_objective(beta,X,Z,N,link)
  fn<-zi_optimize;environment(fn)<-env;fn(X,Z,N,start)
}
li_predict <- function(f,dd,sp4,logs=FALSE) {
  p<-rep(NA_real_,nrow(dd));lp<-lq<-p
  zero<-dd$symbol%in%f$pure_zero_tokens;one<-dd$symbol%in%f$pure_one_tokens
  zero<-zero & !dd$role%in%f$pure_one_categories;one<-one & !dd$role%in%f$pure_zero_categories
  zero<-zero|dd$role%in%f$pure_zero_categories;one<-one|dd$role%in%f$pure_one_categories
  p[zero]<-0;lp[zero]<--Inf;lq[zero]<-0
  p[one]<-1;lp[one]<-0;lq[one]<--Inf
  k<-dd$role%in%f$finite_categories & dd$symbol%in%f$mixed_tokens
  if(any(k)){X<-zi_design(dd[k,,drop=FALSE],f$finite_categories,f$mixed_tokens,sp4)
    t<-li_terms(drop(X%*%f$coef),f$link);p[k]<-t$p;lp[k]<-t$logp;lq[k]<-t$logq}
  zi_assert(all(is.finite(p)&p>=0&p<=1),'Unidentified or invalid prediction')
  if(logs)list(p=p,logp=lp,logq=lq)else p
}
li_fit <- function(D,m,wallets,roles,tokens,sp4,link) {
  zi_assert(link%in%li_links,'Unsupported Bernoulli link')
  d<-zi_cell_data(D,m,wallets);A<-d$Z+d$N
  rs<-rowsum(cbind(Z=d$Z,N=d$N),d$role,reorder=TRUE)
  zi_assert(all(roles%in%rownames(rs)),'A category has no eligible reference dollars')
  pure0roles<-rownames(rs)[rs[,'Z']==0];pure1roles<-rownames(rs)[rs[,'N']==0]
  finiteroles<-setdiff(roles,c(pure0roles,pure1roles));finitecategory<-d$role%in%finiteroles
  zi_assert(length(finiteroles)>0,'All categories pure; nuisance model unidentified')
  present<-tokens[tokens%in%d$symbol];absent<-setdiff(tokens,present)
  ts<-rowsum(cbind(Z=d$Z[finitecategory],N=d$N[finitecategory]),d$symbol[finitecategory],reorder=TRUE)
  zi_assert(all(present%in%rownames(ts)),'A reference token occurs only in pure categories; cross-category predictions unidentified')
  pure0<-rownames(ts)[ts[,'Z']==0];pure1<-rownames(ts)[ts[,'N']==0]
  opposing<-rbind(expand.grid(role=pure0roles,symbol=pure1,stringsAsFactors=FALSE),
    expand.grid(role=pure1roles,symbol=pure0,stringsAsFactors=FALSE))
  if(nrow(opposing))zi_assert(all(paste(opposing$role,opposing$symbol,sep='\r')%in%paste(d$role,d$symbol,sep='\r')),
    'Unsupported opposing pure-category/token boundaries: common-reference prediction unidentified')
  mixedtokens<-setdiff(present,c(pure0,pure1));keep<-finitecategory & d$symbol%in%mixedtokens
  zi_assert(length(mixedtokens)>0,'All tokens pure; finite category coefficients unidentified')
  X<-zi_design(d[keep,],finiteroles,mixedtokens,sp4)
  certificate<-zi_separation(X,d$Z[keep],d$N[keep]);zi_assert(certificate$finite,'Complete/quasi separation: no finite MLE')
  b0<-rep(0,ncol(X));b1<-rep(c(.2,-.2),length.out=ncol(X))
  prob<-sum(d$Z[keep])/sum(A[keep]);b1[1]<-if(link=='logit')log(sum(d$Z[keep]))-log(sum(d$N[keep]))else if(link=='probit')qnorm(prob)else log(-log1p(-prob))
  f1<-li_optimize(X,d$Z[keep],d$N[keep],b0,link);f2<-li_optimize(X,d$Z[keep],d$N[keep],b1,link)
  gap<-max(abs(f1$coef-f2$coef));og<-abs(f1$objective-f2$objective)
  zi_assert(gap<1e-5&&og<1e-10,'Independent starts disagree')
  f<-list(ok=TRUE,link=link,coef=f1$coef,fit=f1,second_start=f2,
    independent_coefficient_gap=gap,independent_objective_gap=og,separation=certificate,
    pure_zero_tokens=pure0,pure_one_tokens=pure1,absent_tokens=absent,mixed_tokens=mixedtokens,
    pure_zero_categories=pure0roles,pure_one_categories=pure1roles,finite_categories=finiteroles,
    finite_category_reference=finiteroles[1],finite_token_reference=mixedtokens[1])
  actual<-li_predict(f,d,sp4)
  cal<-do.call(rbind,lapply(c(roles,'ALL'),function(g){i<-if(g=='ALL')rep(TRUE,nrow(d))else d$role==g
    data.frame(role=g,dollars=sum(A[i]),observed=sum(d$Z[i])/sum(A[i]),fitted=sum(A[i]*actual[i])/sum(A[i]))}))
  # Exact actual-category calibration is a canonical-logit score identity only.
  if(link=='logit')zi_assert(max(abs(cal$observed-cal$fitted))<1e-6,'Logit calibration score identity failed')
  tk<-paste(d$symbol,d$week,sep='\r');u<-unique(tk);ix<-match(tk,u)
  ref<-d[match(u,tk),c('symbol','week')];ref$weight<-drop(rowsum(A,ix,reorder=TRUE))/sum(A)
  f$shares<-setNames(vapply(roles,function(g){q<-ref;q$role<-g;sum(ref$weight*li_predict(f,q,sp4))},0),roles)
  f$calibration<-cal;f$reference<-ref
  f$diagnostics<-list(cells=nrow(d),finite_cells=sum(keep),total_dollars=sum(A),zero_dollars=sum(d$Z),nonzero_dollars=sum(d$N))
  f
}
li_score <- function(Z,N,p,logp,logq) {
  A<-Z+N;loss<-rep(0,length(A));i<-Z>0;j<-N>0
  loss[i]<--Z[i]*logp[i];loss[j]<-loss[j]-N[j]*logq[j]
  list(brier=Z*(1-p)^2+N*p^2,log_loss=loss,
    infinite_loss_dollars=ifelse(!is.finite(loss),A,0),dollars=A)
}
