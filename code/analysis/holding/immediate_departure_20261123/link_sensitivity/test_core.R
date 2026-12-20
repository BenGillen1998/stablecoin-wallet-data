args0<-grep('^--file=',commandArgs(FALSE),value=TRUE);H<-dirname(normalizePath(sub('^--file=','',args0[1]),winslash='/'))
.libPaths(c(file.path(dirname(H),'local-library'),.libPaths()))
source(file.path(dirname(H),'model_v2/core.R'));source(file.path(H,'link_core.R'))
checks<-0L;check<-function(x,msg){if(!isTRUE(x))stop(msg);checks<<-checks+1L}
close<-function(a,b,tol=1e-7)max(abs(a-b))<tol
set.seed(93);X<-cbind(1,matrix(rnorm(120),40,3));beta<-c(.2,-.5,.3,.1);Z<-runif(40,.2,8);N<-runif(40,.1,6)
for(link in li_links){
  f<-function(b)li_objective(b,X,Z,N,link);o<-f(beta);h<-1e-5
  ng<-vapply(1:4,function(j){v<-diag(4)[,j]*h;(f(beta+v)$value-f(beta-v)$value)/(2*h)},0)
  nh<-sapply(1:4,function(j){v<-diag(4)[,j]*h;(f(beta+v)$gradient-f(beta-v)$gradient)/(2*h)})
  check(close(o$gradient,ng),paste(link,'gradient finite difference'))
  check(close(o$hessian,nh),paste(link,'Hessian finite difference'))
  check(min(eigen(o$hessian,symmetric=TRUE)$values)>0,paste(link,'convex Hessian'))
  eta<-c(-20,-5,-1,0,1,3);t<-li_terms(eta,link);official<-make.link(link)
  check(close(t$p,official$linkinv(eta),1e-12),paste(link,'official R probability oracle'))
  check(close(-t$gz*t$p,official$mu.eta(eta),1e-12),paste(link,'official R derivative oracle'))
  check(close(li_objective(beta,X,Z*1e12,N*1e12,link)$gradient,o$gradient,1e-14),paste(link,'weight scaling'))
  check(close(li_objective(beta,rbind(X,X),rep(Z/2,2),rep(N/2,2),link)$hessian,o$hessian,1e-14),paste(link,'split invariance'))
  fit<-li_optimize(X,Z,N,rep(0,4),link)
  alt<-optim(rep(.3,4),function(b)f(b)$value,function(b)f(b)$gradient,method='BFGS',control=list(reltol=1e-14,maxit=2000))
  check(close(fit$coef,alt$par,2e-5),paste(link,'independent BFGS optimum'))
  check(zi_separation(X,Z,N)$finite,paste(link,'finite existence certificate'))
}
check(close(li_objective(beta,X,Z,N,'logit')$gradient,zi_objective(beta,X,Z,N)$gradient,1e-14),'Accepted logit derivative reproduced')
t<-li_terms(c(-1000,-40,40,1000),'probit');check(all(is.finite(c(t$logp,t$logq,t$gz,t$gn,t$hz,t$hn)))&&all(t$hz>=0&t$hn>=0),'Stable probit tails')
t<-li_terms(c(-1000,-40,0,30),'cloglog');check(all(is.finite(c(t$logp,t$logq,t$gz,t$gn,t$hz,t$hn)))&&all(t$hz>=0&t$hn>=0),'Stable cloglog tails')
# Build a fully supported fixture, then a pure-category boundary.
D<-expand.grid(wallet=paste0('wallet',1:12),symbol=c('USD1','USD2'),week=0:8,stringsAsFactors=FALSE)
wallets<-paste0('wallet',1:12);roles<-c('A','B','C');D$role<-roles[(match(D$wallet,wallets)-1)%%3+1]
sp4<-list(knots=c(2,4,6),boundary=c(0,8));XD<-zi_design(D,roles,c('USD1','USD2'),sp4)
b<-seq(-.4,.4,length.out=ncol(XD));A<-seq(1,3,length.out=nrow(D));D$zero_dollars<-A*plogis(drop(XD%*%b));D$nonzero_dollars<-A-D$zero_dollars
for(link in li_links){f<-li_fit(D,rep(1,12),wallets,roles,c('USD1','USD2'),sp4,link)
  check(all(is.finite(f$shares)&f$shares>0&f$shares<1),paste(link,'standardized finite shares'))
  manual<-vapply(roles,function(g){q<-f$reference;q$role<-g;sum(q$weight*li_predict(f,q,sp4))},0)
  check(close(manual,f$shares,1e-14),paste(link,'standardization oracle'))
  pure<-D;pure$zero_dollars[pure$role=='C']<-0
  f2<-li_fit(pure,rep(1,12),wallets,roles,c('USD1','USD2'),sp4,link)
  check(f2$shares['C']==0&&'C'%in%f2$pure_zero_categories,paste(link,'pure category retained at zero'))
  check(close(sum(f2$reference$weight),1,1e-14),paste(link,'boundary dollars retained'))
  if(link=='logit'){
    orig<-zi_fit(D,rep(1,12),wallets,roles,c('USD1','USD2'),sp4)
    check(close(orig$shares,f$shares,1e-10),'Accepted logit standardization reproduced')
  }
}
s<-li_score(c(2,0,1),c(3,1,0),c(.3,0,1),c(log(.3),-Inf,0),c(log(.7),0,-Inf))
check(close(s$brier,c(2*.7^2+3*.3^2,0,0),1e-14),'Binary dollar Brier oracle')
check(all(is.finite(s$log_loss)),'Zero-times-infinity excluded mathematically')
s<-li_score(1,2,0,-Inf,0);check(is.infinite(s$log_loss)&&s$infinite_loss_dollars==3,'Wrong boundary prediction has infinite log loss')
cat('PASSED',checks,'independent link checks\n')
