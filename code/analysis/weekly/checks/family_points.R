# Release-only path bootstrap; statistical expressions below are unchanged.
local({
  f <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value=TRUE)[1])
  d <- dirname(normalizePath(f, winslash="/", mustWork=TRUE))
  while (!file.exists(file.path(d, "portable_paths.R"))) {
    parent <- dirname(d)
    if (identical(parent,d)) stop("Cannot locate weekly/portable_paths.R")
    d <- parent
  }
  sys.source(file.path(d,"portable_paths.R"), .GlobalEnv)
})
#!/usr/bin/env Rscript
# Raw-response point sensitivity models only. No bootstrap or event fits.
# Rscript family_points.R OUT
a<-commandArgs(TRUE);if(length(a)!=1L)stop("Use OUT")
HERE<-dirname(normalizePath(sub("^--file=","",grep("^--file=",commandArgs(),value=TRUE)[1]),winslash="/"))
source(file.path(HERE,"checks_common.R"));load_libs();OUT<-a[1];new_out(OUT)
dat<-load_raw();H<-dat$H;P<-dat$P;fr<-dat$fr;d<-fr$all;X<-tp_design(d,FALSE)
original<-Sys.getenv("NOEPS_CERTIFIED_POINT",weekly_jobs("table3_model_checks_20261112/results/no_epsilon-14056589/result.rds"))
refined<-Sys.getenv("NOEPS_CERTIFIED_OB",weekly_jobs("table3_model_checks_20261112/refine_ob_noepsilon_v1/results/noepsilon_ob-14060709/refinement.rds"))
pin(original,"52a59e8a3630e8062b9bc748e5639872");pin(refined,"11bd7258add8a05722df26a6fdb54aed")
Q<-readRDS(original);QR<-readRDS(refined)
must(identical(Q$arm,"no_epsilon"),"Wrong certified point arm")
for(k in c("keys","eps","centre","events","bases"))must(identical(P[[k]],Q[[k]]),paste("Certified metadata mismatch",k))
models<-list(LN=Q$models$LN,OB=QR$refinements[[QR$best]],B1=Q$models$B1)
must(all(vapply(models$LN[c("Z0","Z1")],function(s)isTRUE(s$converged)&&s$max_abs_grad<.001,TRUE)),"Unaccepted endpoints")
ATT<-list()
for(tag in c("G1","G2","B2")) {
  cat("FIT",tag,"\n");flush.console();f<-tp_fit(tag,fr,P$bases,FALSE);ATT[[tag]]<-f$attempts;saveRDS(ATT,file.path(OUT,"fit_attempts.rds"))
  must(!is.null(f$fit),paste("No accepted fit",tag));s<-tp_snapshot(f$fit)
  tp_check_eta(f$fit,s,fr$di,FALSE);models[[tag]]<-c(models$LN[c("Z0","Z1")],list(INT=s))
  saveRDS(s,file.path(OUT,paste0("snapshot_",tag,".rds")));rm(f);gc()
}
# Ordered beta with category-specific precision, matching the existing supplement.
for(ctrl in names(TP_CONTROLS)) {
  f<-tryCatch(fit_in_frame(paste("value ~",tp_formula_rhs(FALSE)),d,P$bases,disp_rhs="~ role",family=ordbeta(link="logit"),control=TP_CONTROLS[[ctrl]]),error=function(e)e)
  if(inherits(f,"error")){ATT[[paste0("OB2_",ctrl)]]<-list(error=conditionMessage(f));next}
  health<-fit_health(f,"OB2");ATT[[paste0("OB2_",ctrl)]]<-health
  if(fit_verdict(health)$ok)break
}
saveRDS(ATT,file.path(OUT,"fit_attempts.rds"))
must(!inherits(f,"error")&&fit_verdict(fit_health(f,"OB2"))$ok,"No accepted OB category-precision fit")
s<-ob_snapshot(f);s$disp<-fixef(f)$disp;tp_check_eta(f,s,d,FALSE);models$OB2<-s;saveRDS(s,file.path(OUT,"snapshot_OB2.rds"));rm(f)
dispersion<-function(s,dd)if(length(s$disp)==1L)rep(exp(unname(s$disp)),nrow(dd))else exp(drop(model.matrix(~role,dd)%*%s$disp))
conditional<-function(k,s) {
  if(k%in%c("OB","OB2")) {
    e<-tp_eta(s,X,d$wallet_episode);phi<-if(k=="OB")s$phi else dispersion(s,d);r<-ob_row(e,s$psi,phi)
    vals<-list(I0=r$P0,I1=r$P1,mean_I=ob_mean(e,s$psi,phi),I_lt_0.1=ob_lt(e,s$psi,phi,.1),I_lt_0.02=ob_lt(e,s$psi,phi,.02))
    Fi10<-pbeta(.1,r$mu*phi,(1-r$mu)*phi);Fi02<-pbeta(.02,r$mu*phi,(1-r$mu)*phi)
  } else {
    e<-lapply(s,function(x)tp_eta(x,X,d$wallet_episode));di<-dispersion(s$INT,d);kind<-TP_SPEC[[k]]$kind;ii<-tp_interior(kind)
    p0<-plogis(e$Z0);p1<-(1-p0)*plogis(e$Z1);pm<-(1-p0)*(1-plogis(e$Z1));Fi10<-ii$cdf(.1,e$INT,di);Fi02<-ii$cdf(.02,e$INT,di)
    vals<-list(I0=p0,I1=p1,mean_I=p1+pm*ii$mean(e$INT,di),I_lt_0.1=p0+pm*Fi10,I_lt_0.02=p0+pm*Fi02)
  }
  must(all(vapply(vals,function(v)all(is.finite(v)),TRUE)),paste("Nonfinite calibration",k))
  do.call(rbind,lapply(c(T5_GROUPS,"All"),function(g){ix<-if(g=="All")rep(TRUE,nrow(d))else as.character(d$role)==g;inter<-ix&d$value>0&d$value<1
    data.frame(model=k,category=g,weeks=sum(ix),I0=mean(vals$I0[ix]),I1=mean(vals$I1[ix]),mean_I=mean(vals$mean_I[ix]),I_lt_0.1=mean(vals$I_lt_0.1[ix]),I_lt_0.02=mean(vals$I_lt_0.02[ix]),interior_lt_0.1=mean(Fi10[inter]),interior_lt_0.02=mean(Fi02[inter]),observed_I0=mean(d$value[ix]==0),observed_I1=mean(d$value[ix]==1),observed_I_lt_0.1=mean(d$value[ix]<.1))}))
}
# Population-standardized absolute shares. Precision is fixed at the category
# assigned for the prediction; all other predictors use the same observed rows.
standardized<-function(k,s,step=.025,nodes=641L) {
  fixed<-function(ss){co<-role_coef(ss$cond);list(co=co,e=drop(X%*%ss$cond)-unname(co[as.character(d$role)]))}
  curve<-function(fun,sd,e){z<-marg_tab(fun,sd,by_eta=step,n_u=nodes);must(all(abs(e)<=8*sd+40-step),"Marginal grid extrapolation");z(e)}
  out<-lapply(T5_GROUPS,function(g){dd<-d[1,,drop=FALSE];dd$role<-factor(g,levels=levels(d$role))
    if(k%in%c("OB","OB2")){fx<-fixed(s);eta<-fx$e+fx$co[[g]];phi<-if(k=="OB")s$phi else dispersion(s,dd);pr<-curve(function(e)ob_lt(e,s$psi,phi),s$re_sd,eta)
    }else{fx<-lapply(s,fixed);eta<-lapply(fx,function(f)f$e+f$co[[g]]);p0<-curve(plogis,s$Z0$re_sd,eta$Z0);p1<-curve(plogis,s$Z1$re_sd,eta$Z1);di<-dispersion(s$INT,dd)
      z<-if(k=="LN")pnorm((qlogis(.1)-eta$INT)/sqrt(di^2+s$INT$re_sd^2))else curve(function(e)tp_interior(TP_SPEC[[k]]$kind)$cdf(.1,e,di),s$INT$re_sd,eta$INT)
      pr<-p0+(1-p0)*(1-p1)*z}
    must(all(is.finite(pr)&pr>=0&pr<=1),paste("Invalid marginal probabilities",k,g));data.frame(model=k,category=g,probability=mean(pr))})
  v<-do.call(rbind,out);w<-table(factor(as.character(d$role),levels=T5_GROUPS));rbind(v,data.frame(model=k,category="All",probability=sum(v$probability*w[v$category])/sum(w)))
}
CA<-do.call(rbind,lapply(names(models),function(k)conditional(k,models[[k]])))
SS<-do.call(rbind,lapply(names(models),function(k){a<-standardized(k,models[[k]],.05,321L);b<-standardized(k,models[[k]]);must(max(abs(a$probability-b$probability))<1e-5,paste("Marginal grid precision",k));b}))
for(k in c("LN","B1")){saved<-Q$standardized[Q$standardized$model==k&Q$standardized$reference_population=="fixed_baseline_active_observations",];got<-SS[SS$model==k,];must(max(abs(got$probability-saved$probability[match(got$category,saved$category)]))<1e-8,paste("Certified predictions not reproduced",k))}
saved<-QR$comparison[QR$comparison$method==QR$best,];got<-SS[SS$model=="OB",];must(max(abs(100*got$probability-saved$refined_pct[match(got$category,saved$category)]))<1e-6,"Refined OB predictions not reproduced")
LL<-do.call(rbind,lapply(names(models),function(k){s<-models[[k]];if(k%in%c("OB","OB2")){ll<-s$logLik;df<-s$df}else{ll<-sum(vapply(s,function(x)x$logLik,0));df<-sum(vapply(s,function(x)x$df,0));v<-fr$di$value;if(k=="LN")ll<-ll-sum(log(v)+log1p(-v));if(k%in%c("G1","G2"))ll<-ll-2*sum(log1p(-v))};data.frame(model=k,logLik=ll,parameters=df,AIC=-2*ll+2*df)}))
CO<-do.call(rbind,lapply(names(models),function(k){s<-models[[k]];parts<-if(k%in%c("OB","OB2"))list(OB=s)else s;do.call(rbind,lapply(names(parts),function(p){z<-parts[[p]];data.frame(model=k,part=p,term=names(z$cond),estimate=unname(z$cond))}))}))
write.csv(CA,file.path(OUT,"conditional_calibration.csv"),row.names=FALSE);write.csv(SS,file.path(OUT,"standardized_shares.csv"),row.names=FALSE);write.csv(LL,file.path(OUT,"family_fit.csv"),row.names=FALSE);write.csv(CO,file.path(OUT,"coefficients.csv"),row.names=FALSE)
saveRDS(list(models=models,metadata=P[c("keys","eps","centre","bases","events")],standardized=SS,calibration=CA,likelihoods=LL,input_md5=file_md5(RAW_PANEL)),file.path(OUT,"family_points.rds"))
write_provenance(OUT,c(certified_point=original,certified_ob=refined,worker=file.path(HERE,"family_points.R"),common=file.path(HERE,"checks_common.R")))
writeLines("COMPLETE: raw-response point models; no inference from these point comparisons",file.path(OUT,"COMPLETE"))
