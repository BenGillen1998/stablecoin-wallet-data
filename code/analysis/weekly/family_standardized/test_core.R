#!/usr/bin/env Rscript
# Synthetic prediction checks do not load fitting code or empirical data.
arg<-commandArgs(TRUE);stopifnot(length(arg)==1L);source(arg[1])
T5_GROUPS<-c("Unidentified","Bridge","Centralized exchange","DeFi protocol","Market maker","Other (labeled)")
d<-data.frame(x=rep(c(-1,1),6),role=factor(rep(T5_GROUPS,each=2),levels=T5_GROUPS))
tp_design<-function(d,events)model.matrix(~x+role,d)
role_coef<-function(b){v<-setNames(rep(0,6),T5_GROUPS);for(g in T5_GROUPS[-1])v[g]<-b[paste0("role",g)];v}
X<-tp_design(d,FALSE)
snap<-function(intercept,slope,sd,disp=1){b<-setNames(c(intercept,slope,seq(.1,.5,by=.1)),colnames(X));list(cond=b,re_sd=sd,disp=log(disp))}
endpoint<-list(Z0=snap(-1,.3,0),Z1=snap(-2,-.2,0))
interior<-list(LN=snap(.1,.4,0,1.2),B1=snap(.1,.4,0,3),G1=snap(.1,.4,0,2))
z<-fs_predict(d,endpoint,interior,direct=TRUE)
checks<-0L
for(tag in names(interior))for(g in T5_GROUPS){
 dd<-d;dd$role<-factor(g,levels=T5_GROUPS);XX<-tp_design(dd,FALSE)
 p0<-plogis(drop(XX%*%endpoint$Z0$cond));p1<-plogis(drop(XX%*%endpoint$Z1$cond));eta<-drop(XX%*%interior[[tag]]$cond)
 p<-switch(tag,LN=pnorm((qlogis(.1)-eta)/1.2),B1=pbeta(.1,plogis(eta)*3,plogis(-eta)*3),G1=pgamma(.1/.9,shape=2,rate=2*exp(-eta)))
 got<-z$probabilities$probability[z$probabilities$model==tag&z$probabilities$category==g]
 stopifnot(abs(got-mean(p0+(1-p0)*(1-p1)*p))<1e-6);checks<-checks+1L
}
endpoint$Z0$re_sd<-.7;endpoint$Z1$re_sd<-1.3
for(k in names(interior))interior[[k]]$re_sd<-.8
fine<-fs_predict(d,endpoint,interior,direct=TRUE)
coarse<-fs_predict(d,endpoint,interior,step=.05,nodes=361L)
stopifnot(max(abs(fine$probabilities$probability-coarse$probabilities$probability))<1e-5)
# Reordering the common-reference observations cannot change the predictions.
reordered<-fs_predict(d[rev(seq_len(nrow(d))),],endpoint,interior)
stopifnot(max(abs(fine$probabilities$probability-reordered$probabilities$probability))<1e-12)
cat("PASS",checks,"analytic zero-variance category checks; direct integrals, grid refinement and row-order invariance\n")
