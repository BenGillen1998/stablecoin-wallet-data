# Point-only Table 3 checks. Requires the pinned tp_lib/t05_lib/grid_glmm.
must <- function(ok, message) if (length(ok)!=1L || is.na(ok) || !isTRUE(ok)) stop(message, call.=FALSE)

macro_align <- function(H,H0) {
  out<-list()
  for(nm in c("ETHPRICE_z","T6MFF_z")) {
    byweek<-function(h) {
      z<-split(h[[nm]],h$t_num)
      must(all(vapply(z,function(x) all(is.finite(x)) && diff(range(x))<1e-9,TRUE)),paste("Macro varies within week",nm))
      vapply(z,function(x) x[1],0)
    }
    ref<-byweek(H0); old<-byweek(H); target<-ref[names(old)]
    must(!anyNA(target),"Calendar weeks absent from baseline")
    fit<-lm.fit(cbind(1,target),old)
    err<-max(abs(fit$residuals))
    must(err<1e-8*max(1,max(abs(old))),paste("Different macro series",nm))
    out[[nm]]<-data.frame(variable=nm,intercept=fit$coefficients[1],slope=fit$coefficients[2],max_affine_error=err,max_change=max(abs(old-target)))
    H[[nm]]<-unname(ref[as.character(H$t_num)])
  }
  list(panel=H,audit=do.call(rbind,out))
}

# All is a synthetic category mixture, using the SAME baseline category weights
# for all fitted main-table rows. It is not a conditional-mode calibration mean.
add_all <- function(x,weights) {
  must(setequal(x$category,names(weights)),"Category weights do not match predictions")
  must(all(is.finite(weights)) && all(weights>0),"Invalid category weights")
  p<-sum(x$probability*weights[x$category])/sum(weights)
  rbind(x,data.frame(category="All",probability=p))
}

# Population-average Pr(I<.1), integrating each independent Gaussian random
# intercept, then averaging over a common observed covariate distribution.
standardized_share <- function(d,model,parts,by_eta=.025,n_u=641L,direct=FALSE) {
  X<-tp_design(d,FALSE)
  fixed<-function(s) {
    must(identical(colnames(X),names(s$cond)),"Prediction design mismatch")
    a<-role_coef(s$cond)
    list(a=a,e=drop(X%*%s$cond)-unname(a[as.character(d$role)]))
  }
  cache<-list(); audits<-list()
  curve<-function(fun,sd,f,key) {
    used<-unlist(lapply(T5_GROUPS,function(g) f$e+f$a[[g]]),use.names=FALSE)
    lim<-8*sd+40; upper<--lim+floor(2*lim/by_eta)*by_eta
    must(min(used)>=-lim && max(used)<=upper,paste("Marginal curve extrapolation",key))
    fn<-marg_tab(fun,sd,by_eta=by_eta,n_u=n_u)
    if(direct) {
      xx<-unique(as.numeric(quantile(used,seq(0,1,length.out=17),names=FALSE)))
      yy<-vapply(xx,function(e) integrate(function(z) fun(e+sd*z)*dnorm(z),-10,10,subdivisions=1000L,rel.tol=1e-10,abs.tol=1e-11)$value,0)
      gap<-max(abs(fn(xx)-yy))
      must(is.finite(gap) && gap<1e-6,paste("Direct marginal integral failed",key,gap))
      audits[[length(audits)+1L]]<<-data.frame(part=key,eta=xx,interpolated=fn(xx),direct=yy,error=fn(xx)-yy)
    }
    fn
  }
  if(model=="OB") {
    f<-fixed(parts); fun<-function(e) ob_lt(e,parts$psi,parts$phi)
    ff<-curve(fun,parts$re_sd,f,"OB")
    rows<-lapply(T5_GROUPS,function(g) data.frame(category=g,probability=mean(ff(f$e+f$a[[g]]))))
  } else {
    f<-lapply(parts,fixed)
    p0<-curve(plogis,parts$Z0$re_sd,f$Z0,"Z0")
    p1<-curve(plogis,parts$Z1$re_sd,f$Z1,"Z1")
    disp<-exp(unname(parts$INT$disp))
    must(length(disp)==1L && is.finite(disp) && disp>0,"Invalid interior dispersion")
    ff<-if(model=="LN") function(e) pnorm((qlogis(.1)-e)/sqrt(disp^2+parts$INT$re_sd^2)) else {
      must(model=="B1","Unsupported model")
      curve(function(e) { m<-plogis(e); pbeta(.1,m*disp,(1-m)*disp) },parts$INT$re_sd,f$INT,"B1")
    }
    rows<-lapply(T5_GROUPS,function(g) {
      a<-p0(f$Z0$e+f$Z0$a[[g]]); b<-p1(f$Z1$e+f$Z1$a[[g]])
      c<-ff(f$INT$e+f$INT$a[[g]])
      data.frame(category=g,probability=mean(a+(1-a)*(1-b)*c))
    })
  }
  ans<-do.call(rbind,rows)
  must(all(is.finite(ans$probability) & ans$probability>=0 & ans$probability<=1),"Invalid standardized probability")
  list(shares=ans,audit=if(length(audits)) do.call(rbind,audits) else NULL)
}

# Diagnostic on observations' actual categories and fitted period modes.
conditional_share <- function(d,model,parts) {
  X<-tp_design(d,FALSE)
  if(model=="OB") {
    pred<-ob_lt(tp_eta(parts,X,d$wallet_episode),parts$psi,parts$phi)
  } else {
    e<-lapply(parts,function(s) tp_eta(s,X,d$wallet_episode))
    disp<-exp(unname(parts$INT$disp))
    f<-if(model=="LN") pnorm((qlogis(.1)-e$INT)/disp) else {
      m<-plogis(e$INT); pbeta(.1,m*disp,(1-m)*disp)
    }
    pred<-plogis(e$Z0)+(1-plogis(e$Z0))*(1-plogis(e$Z1))*f
  }
  must(all(is.finite(pred) & pred>=0 & pred<=1),"Invalid conditional calibration")
  do.call(rbind,lapply(c(T5_GROUPS,"All"),function(g) {
    k<-if(g=="All") rep(TRUE,nrow(d)) else as.character(d$role)==g
    data.frame(category=g,n=sum(k),observed=mean(d$value[k]<.1),fitted=mean(pred[k]))
  }))
}

support_report <- function(d,dref) do.call(rbind,lapply(c("All",T5_GROUPS),function(g) {
  fit<-if(g=="All") d else d[as.character(d$role)==g,,drop=FALSE]
  do.call(rbind,lapply(c("t_num","tenure","log_amount_c","ETHPRICE_z","T6MFF_z"),function(nm) {
    r<-range(fit[[nm]]); q<-quantile(fit[[nm]],c(.01,.5,.99),names=FALSE)
    z<-dref[[nm]]
    data.frame(category=g,variable=nm,fit_n=nrow(fit),fit_min=r[1],fit_p01=q[1],fit_median=q[2],fit_p99=q[3],fit_max=r[2],reference_n=length(z),reference_min=min(z),reference_max=max(z),reference_outside_fit_range=sum(z<r[1]|z>r[2]),reference_outside_fit_central98=sum(z<q[1]|z>q[3]))
  }))
}))
