a<-commandArgs(TRUE);here<-if(length(a))a[1]else "code/no_epsilon_rerun_20261123/cv_extended"
source(file.path(here,"core.R"));n<-0L
ck<-function(x){stopifnot(isTRUE(x));n<<-n+1L}
for(tag in c("LN","B1","G1"))for(eta in c(-2,0,2)){
 k<-if(tag=="LN")1.2 else 2.7;y<-c(.0002,.03,.5,.93,.9998)
 direct<-switch(tag,LN=dnorm(qlogis(y),eta,k,log=TRUE)-log(y)-log1p(-y),B1=dbeta(y,plogis(eta)*k,plogis(-eta)*k,log=TRUE),G1=dgamma(y/(1-y),shape=k,rate=k/exp(eta),log=TRUE)-2*log1p(-y))
 ck(max(abs(cx_ll(tag,rep(eta,length(y)),y,0,k)[,1]-direct))<1e-10)
 total<-integrate(function(y)exp(cx_ll(tag,rep(eta,length(y)),y,0,k)[,1]),0,1,rel.tol=1e-8)$value
 ck(abs(total-1)<1e-7)
 q<-.1;v<-integrate(function(y)exp(cx_ll(tag,rep(eta,length(y)),y,0,k)[,1]),0,q,rel.tol=1e-8)$value
 ck(abs(v-cx_cdf(tag,eta,k,q))<1e-7)
}
ck(all(is.finite(cx_ll("B1",c(-45,45),c(.01,.99),c(-2,0,2),2))))
mat<-matrix(c(-1000,-1001,-1002,-1003),2);ww<-c(.3,.7)
ck(max(abs(cx_integrate(mat,ww)-c(-1000+log(.3+.7*exp(-2)),-1001+log(.3+.7*exp(-2)))))<1e-12)
# Explicit joint likelihood integrates the PRODUCT under one shared effect.
ll<-matrix(log(c(.2,.8,.7,.3)),2);joint<-cx_lse(log(ww)+colSums(ll))
ck(abs(joint-log(.3*.2*.8+.7*.7*.3))<1e-12)
ck(abs(joint-sum(cx_integrate(ll,ww)))>1e-3)
cat("PASS",n,"density/Jacobian/posterior tests; no empirical fitting\n")
