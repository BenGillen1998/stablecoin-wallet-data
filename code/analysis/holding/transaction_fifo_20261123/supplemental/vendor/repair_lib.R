# The final optimizer here is explicitly direct normalized-likelihood Newton.
# The old survreg iteration count is initializer provenance, never a final gate.
repair_family <- function(S,bins,baseline,point,original,dist) {
  bs<-bins[!(bins$status==0&bins$cell%in%baseline$screen$drop_cells),,drop=FALSE]
  Xcell<-S$X4[,setdiff(colnames(S$X4),baseline$dropped),drop=FALSE]
  X<-Xcell[bs$cell,,drop=FALSE];wt<-bs$dollars/(sum(bs$dollars)/sum(bs$n))
  terms<-paste0('role:',STABILITY_ROLES);attempts<-list()
  mapped<-point$fits[[dist]];mapped$coef<-mapped$coef+baseline$coef-point$fits$baseline$coef
  mapped$sigma<-mapped$sigma*baseline$sigma/point$fits$baseline$sigma
  completed<-original
  if(length(completed$coef)!=ncol(S$X4))completed$coef<-mapped$coef
  missing<-!is.finite(completed$coef)
  completed$coef[missing]<-mapped$coef[missing]
  if(length(completed$sigma)!=1||!is.finite(completed$sigma)||completed$sigma<=0)completed$sigma<-mapped$sigma
  scaled_baseline<-baseline;scaled_baseline$sigma<-baseline$sigma*point$fits[[dist]]$sigma/point$fits$baseline$sigma
  starts<-list(completed_original=completed,mapped_point=mapped,scaled_baseline=scaled_baseline)
  evaluate<-function(name,start,delta) {
    initial<-c(start$coef[colnames(X)]+delta,log(start$sigma)+delta/2)
    if(any(!is.finite(initial)))return(invisible(NULL))
    t0<-proc.time();cat('START direct Newton',dist,name,format(Sys.time()),'\n');flush.console()
    pol<-tryCatch(polish_family(initial,Xcell,bs$cell,bs,dist,maxiter=100,tolerance=1e-12),error=function(e)e)
    if(inherits(pol,'error')) {
      attempts[[name]]<<-list(ok=FALSE,repair_valid=FALSE,selection_eligible=TRUE,initial_theta=initial,
        why=conditionMessage(pol),optimizer='direct normalized Newton');return(invisible(NULL))
    }
    cf<-setNames(rep(NA_real_,ncol(S$X4)),colnames(S$X4));cf[colnames(X)]<-head(pol$theta,-1)
    sig<-exp(tail(pol$theta,1));e<-family_eval_cells(pol$theta,Xcell,bs$cell,bs,dist)
    pd<-!is.null(e$information)&&all(is.finite(e$information))&&
      !inherits(tryCatch(chol(e$information),error=function(e)e),'error')
    mineig<-if(pd)min(eigen(e$information,symmetric=TRUE,only.values=TRUE)$values)else NA_real_
    score<-if(all(is.finite(e$score)))max(abs(e$score))else Inf
    full<-if(all(is.finite(cf[colnames(X)]))&&is.finite(sig)&&sig>0)
      family_score(list(coefficients=cf[colnames(X)],scale=sig),X,bs,dist)else rep(NA_real_,length(e$score))
    checks<-list(same_screen=TRUE,finite_retained=all(is.finite(cf[colnames(X)])),
      gradient_lt_1e6=is.finite(score)&&score<1e-6,positive_curvature=pd&&is.finite(mineig)&&mineig>0,
      max_gradient=score,min_information_eigenvalue=mineig,
      full_bin_score_difference=if(all(is.finite(full)))max(abs(full-e$score))else Inf)
    ok<-all(unlist(checks[c('same_screen','finite_retained','gradient_lt_1e6','positive_curvature')]))&&
      checks$full_bin_score_difference<1e-10&&is.finite(sig)&&sig>0&&is.finite(e$value)&&
      is.finite(pol$iterations)&&pol$iterations>=0&&pol$iterations<=100
    f<-list(ok=ok,why=if(ok)''else'terminal Newton score/curvature/finite-design gates failed',
      coef=cf,sigma=sig,max_grad=score,dropped=baseline$dropped,
      loglik=e$value*sum(bs$n)-sum(wt*bs$status*.02*bs$ybin),normalized_loglik=e$value,
      optimizer='direct normalized Newton',iterations=NA_integer_,newton_iterations=pol$iterations,newton_limit=100L,
      convergence_reason=if(ok)'terminal_score_curvature_gates_satisfied'else'terminal_gates_failed',
      initial_survreg_iterations=original$iterations %||% NA_integer_,
      initial_theta=initial,initialization_rule=paste(name,'delta',delta),perturbed_start=TRUE,
      selection_eligible=TRUE,repair_valid=ok,repair_checks=checks,
      polished=TRUE,polish_iterations=pol$iterations,polish_backtracks=pol$backtracks,
      initial_gradient=pol$initial_gradient,polish_likelihood_gain=pol$likelihood_gain,
      elapsed_seconds=(proc.time()-t0)[['elapsed']])
    attempts[[name]]<<-f
    cat('Newton result',name,'valid',ok,'steps',f$newton_iterations,'score',score,'seconds',f$elapsed_seconds,'\n')
    invisible(gc());invisible(f)
  }
  valid_names<-function()names(attempts)[vapply(attempts,function(f)isTRUE(f$repair_valid),TRUE)]
  for(base in names(starts)) {
    evaluate(paste0(base,'_plus'),starts[[base]],.01)
    evaluate(paste0(base,'_minus'),starts[[base]],-.01)
    if(length(valid_names())>=2L)break
  }
  valid<-valid_names()
  if(length(valid)<2)return(list(ok=FALSE,why='Fewer than two valid distinct finite Newton starts',attempts=attempts))
  first<-attempts[[valid[1]]]$initial_theta
  distinct<-any(vapply(attempts[valid[-1]],function(f)!identical(f$initial_theta,first),TRUE))
  ll<-vapply(attempts[valid],function(f)f$normalized_loglik,0.0);best<-valid[which.max(ll)]
  cmat<-sapply(attempts[valid],function(f)f$coef[colnames(X)]);spread<-apply(cmat,1,function(z)diff(range(z)))
  sigma_spread<-diff(range(vapply(attempts[valid],function(f)f$sigma,0.0)))
  checks<-attempts[[best]]$repair_checks
  checks$agreement<-distinct&&max(spread[terms])<1e-6&&sigma_spread<1e-6&&diff(range(ll))<1e-10
  checks$category_coefficient_spread<-max(spread[terms]);checks$retained_coefficient_spread<-max(spread)
  checks$sigma_spread<-sigma_spread;checks$normalized_loglik_spread<-diff(range(ll))
  checks$actual_optimizer<-'direct normalized Newton';checks$distinct_finite_starts<-distinct
  selected<-attempts[[best]];selected$retried<-TRUE;selected$first_failure<-original$why %||% 'original failed fit'
  list(ok=isTRUE(checks$agreement),why=if(checks$agreement)''else'Independent Newton solutions disagree',
    fit=selected,selected_attempt=best,attempts=attempts,checks=checks)
}
