# Paired holding-time sensitivity helpers. Source the certified aft_lib.R first.
STABILITY_ROLES <- c('Centralized exchange','Market maker','DeFi protocol','Bridge','Other (labeled)')
# Fix the five largest recipients before resampling. Include all recorded inflow.
stability_top5 <- function(S) {
  wa <- S$WA
  stopifnot(identical(wa$wallet, S$wallets), nrow(wa) >= 5L)
  inflow <- wa$eligible + wa$anomalous
  stopifnot(all(is.finite(inflow)))
  wa$wallet[order(-inflow, wa$wallet)[seq_len(5L)]]
}

check_gate <- function(name, ok, detail='') {
  cat(if (isTRUE(ok)) 'PASS' else 'FAIL', name, detail, '\n')
  if (!isTRUE(ok)) stop(name)
}

check_inputs <- function(manifest='input_manifest.csv') {
  m <- read.csv(manifest, colClasses='character')
  actual <- unname(tools::md5sum(m$path))
  check_gate('pinned input hashes', all(!is.na(actual) & actual == m$md5))
  setNames(m$path,m$name)
}

align_draw <- function(m, from, to) {
  stopifnot(length(m)==length(from),!anyDuplicated(from),!anyDuplicated(to),setequal(from,to))
  unname(m[match(to,from)])
}

prepare_bins <- function(B,S) {
  need <- c('wallet','symbol','week','status','ybin','dollars','n')
  stopifnot(all(need %in% names(B)),all(B$status %in% c(0L,1L)),all(B$dollars>0),all(B$n>0))
  B$wi <- match(tolower(B$wallet),S$wallets)
  stopifnot(!anyNA(B$wi))
  r <- S$WA$role[B$wi]
  key <- paste(r,B$symbol,B$week,sep='\r')
  cells <- paste(S$cells$role,S$cells$token,S$cells$week,sep='\r')
  B$cell <- match(key,cells)
  stopifnot(!anyNA(B$cell))
  key <- paste(B$cell,B$status,B$ybin,sep='\r')
  first <- !duplicated(key)
  ids <- match(key,key[first])
  list(wi=B$wi,group=ids,dollars=B$dollars,n=B$n,
       bins=B[first,c('cell','status','ybin'),drop=FALSE],ybin=.02)
}

weight_bins <- function(B,m) {
  # Wallet multiplicity precedes reduction to model cells. Never resample bins.
  a <- rowsum(cbind(dollars=B$dollars*m[B$wi],n=B$n*m[B$wi]),B$group,reorder=TRUE)
  keep <- a[,'dollars']>0
  a <- a[keep,,drop=FALSE]
  out <- B$bins[as.integer(rownames(a)),,drop=FALSE]
  out$dollars <- a[,'dollars'];out$n <- a[,'n'];out
}

family_score <- function(f,X,B,dist) {
  y <- B$ybin*.02;mu <- drop(X %*% coef(f));sig <- f$scale
  z <- (y-mu)/sig;d <- B$status
  if (dist=='loglogistic') {
    p <- plogis(z);a <- ifelse(d==1,2*p-1,p)
  } else if (dist=='weibull') {
    ez <- exp(z);a <- ez-d
  } else if (dist=='lognormal') {
    a <- ifelse(d==1,z,exp(dnorm(z,log=TRUE)-pnorm(z,lower.tail=FALSE,log.p=TRUE)))
  } else stop('unsupported family')
  w <- B$dollars/sum(B$dollars)
  c(drop(crossprod(X,w*a/sig)),sum(w*(-d+z*a)))
}

fit_family_bins <- function(S,B,screen_fit,dist,start=NULL,tight=FALSE) {
  dropped <- screen_fit$dropped
  B <- B[!(B$status==0 & B$cell %in% screen_fit$screen$drop_cells),,drop=FALSE]
  X <- S$X4[B$cell,setdiff(colnames(S$X4),dropped),drop=FALSE]
  w <- B$dollars/(sum(B$dollars)/sum(B$n));time <- exp(.02*B$ybin)
  init <- if(is.null(start)) NULL else c(start$coef[colnames(X)],log(start$sigma))
  if(!is.null(init) && any(!is.finite(init))) init <- NULL
  warnings <- character()
  f <- tryCatch(withCallingHandlers(
    survival::survreg(survival::Surv(time,B$status)~0+X,weights=w,dist=dist,
       init=init,control=survival::survreg.control(maxiter=if(tight)400 else 200,
          rel.tolerance=if(tight)1e-12 else 1e-10)),
    warning=function(e){warnings <<- c(warnings,conditionMessage(e));invokeRestart('muffleWarning')}),
    error=function(e)e)
  if(inherits(f,'error'))return(list(ok=FALSE,why=conditionMessage(f),dropped=dropped))
  g <- family_score(f,X,B,dist)
  pd <- !inherits(tryCatch(chol(f$var),error=function(e)e),'error')
  ok <- all(is.finite(coef(f))) && is.finite(f$scale) && f$scale>0 &&
    all(is.finite(g)) && max(abs(g))<1e-6 && pd && f$iter<if(tight)400 else 200
  cf <- setNames(rep(NA_real_,ncol(S$X4)),colnames(S$X4));cf[colnames(X)] <- unname(coef(f))
  list(ok=ok,why=if(ok)'' else paste('family convergence',paste(warnings,collapse=';'),
     'max_gradient',max(abs(g)),'positive_variance',pd,'iterations',f$iter),
     coef=cf,sigma=f$scale,loglik=tail(f$loglik,1),max_grad=max(abs(g)),
     iterations=f$iter,dropped=dropped,warnings=warnings)
}

fit_exact_retry <- function(S,m,reference=NULL) {
  T <- rep_tables(S,m)
  start <- if(is.null(reference))NULL else c(reference$coef,log(reference$sigma))
  f <- fit_rep(S,T,S$X4,start=start);f$retried <- FALSE
  if(!isTRUE(f$ok)) {
    oldwhy <- f$why;f <- fit_rep(S,T,S$X4,start=NULL)
    f$retried <- TRUE;f$first_failure <- oldwhy
  }
  f
}

paired_draw_fit <- function(S0,S1,B,m,starts=list(),families=TRUE) {
  stopifnot(length(m)==length(S0$wallets),all(m>=0))
  mi <- align_draw(m,S0$wallets,S1$wallets)
  mt <- m*as.numeric(!S0$wallets %in% stability_top5(S0))
  fits <- list(baseline=fit_exact_retry(S0,m,starts$baseline),
               imputed=fit_exact_retry(S1,mi,starts$imputed),
               exclude_top5=fit_exact_retry(S0,mt,starts$exclude_top5))
  observed <- c(baseline=descriptives(S0,m)$d_adopted['ALL','num_604800'],
                imputed=descriptives(S1,mi)$d_adopted['ALL','num_604800'],
                exclude_top5=descriptives(S0,mt)$d_adopted['ALL','num_604800'])
  if(families) {
    bins <- weight_bins(B,m)
    for(dist in c('loglogistic','weibull')) {
      if(!isTRUE(fits$baseline$ok)) {
        fits[[dist]] <- list(ok=FALSE,why='baseline screening fit failed');next
      }
      f <- fit_family_bins(S0,bins,fits$baseline,dist,starts[[dist]])
      f$retried <- FALSE
      if(!isTRUE(f$ok)) {
        why <- f$why;f <- fit_family_bins(S0,bins,fits$baseline,dist,start=NULL,tight=TRUE)
        f$retried <- TRUE;f$first_failure <- why
      }
      fits[[dist]] <- f
    }
    observed[c('loglogistic','weibull')] <- observed[['baseline']]
  }
  terms <- paste0('role:',STABILITY_ROLES)
  for(v in names(fits)) {
    f <- fits[[v]]
    if(isTRUE(f$ok) && (!all(terms %in% names(f$coef)) || any(!is.finite(f$coef[terms])))) {
      fits[[v]]$ok <- FALSE;fits[[v]]$why <- 'target category coefficient non-estimable'
    }
  }
  fitted_day <- setNames(rep(NA_real_,length(fits)),names(fits))
  for(v in names(fits))if(isTRUE(fits[[v]]$ok)) {
    sx <- if(v=='imputed')S1 else S0
    mx <- if(v=='imputed')mi else if(v=='exclude_top5')mt else m
    tt <- rep_tables(sx,mx);dd <- descriptives(sx,mx)
    dist <- if(v %in% c('loglogistic','weibull'))v else 'lognormal'
    fitted_day[v] <- implied_shares(sx,fits[[v]]$coef,fits[[v]]$sigma,tt$U,dd$pi,hours=24,dist=dist)['ALL',1]
  }
  list(fits=fits,observed=observed,fitted_day=fitted_day,ok=all(vapply(fits,function(f)isTRUE(f$ok),TRUE)))
}

draw_rows <- function(result,id,seed) {
  terms <- paste0('role:',STABILITY_ROLES)
  b <- result$fits$baseline
  do.call(rbind,lapply(names(result$fits),function(v) {
    f <- result$fits[[v]];cf <- if(isTRUE(f$ok))unname(f$coef[terms])else rep(NA_real_,5)
    bc <- if(isTRUE(b$ok))unname(b$coef[terms])else rep(NA_real_,5)
    data.frame(replicate=id,seed=seed,variant=v,target_population=if(v=='exclude_top5')'top5_excluded'else'baseline_wallets',
       metric=c(rep('holding_beta',5),'departure_7d','fitted_departure_1d'),
       category=c(STABILITY_ROLES,'ALL','ALL'),
       value=c(cf,result$observed[[v]],result$fitted_day[[v]]),
       difference=c(cf-bc,result$observed[[v]]-result$observed[['baseline']],result$fitted_day[[v]]-result$fitted_day[['baseline']]),
       fit_ok=isTRUE(f$ok),joint_ok=result$ok,retried=isTRUE(f$retried),
       max_gradient=f$max_grad %||% NA_real_,iterations=f$iterations %||% NA_integer_,
       dropped=paste(f$dropped,collapse='|'),failure=f$why %||% '',
       identity_comparison=v %in% c('loglogistic','weibull') & c(rep(FALSE,5),TRUE,FALSE),
       stringsAsFactors=FALSE)
  }))
}

# Versioned numerical polish; original holding_lib.R remains frozen.

family_eval_cells <- function(theta,X,cell,B,dist,hessian=TRUE) {
  p<-ncol(X);beta<-theta[seq_len(p)];rho<-theta[p+1L];sig<-exp(rho)
  y<-B$ybin*.02;mu<-drop(X%*%beta)[cell];z<-(y-mu)/sig;d<-B$status
  w<-B$dollars/sum(B$dollars)
  if(dist=='weibull') {
    e<-exp(z);ll<--d*rho+d*z-e;a<-e-d;b<-e
  } else if(dist=='loglogistic') {
    prob<-plogis(z);softplus<-pmax(z,0)+log1p(exp(-abs(z)))
    ll<--d*rho+d*z-(1+d)*softplus;a<-(1+d)*prob-d;b<-(1+d)*prob*(1-prob)
  } else if(dist=='lognormal') {
    logq<-pnorm(z,lower.tail=FALSE,log.p=TRUE);mills<-exp(dnorm(z,log=TRUE)-logq)
    ll<--d*rho+ifelse(d==1,dnorm(z,log=TRUE),logq)
    a<-ifelse(d==1,z,mills);b<-ifelse(d==1,1,mills*(mills-z))
  } else stop('unsupported family')
  if(!is.finite(sig)||sig<=0||any(!is.finite(ll))||any(!is.finite(a))||any(!is.finite(b)))
    return(list(value=-Inf,score=rep(NA_real_,p+1L),information=NULL))
  # The design is constant within model cells. Reduce scalar derivatives before
  # multiplying by X, avoiding an N-bins by p temporary for each Newton step.
  scalar<-cbind(g=w*a/sig,bb=w*b/sig^2,br=w*(a+z*b)/sig)
  rr<-rowsum(scalar,cell,reorder=TRUE)
  cc<-matrix(0,nrow(X),3,dimnames=list(NULL,colnames(scalar)))
  cc[as.integer(rownames(rr)),]<-rr
  score<-c(drop(crossprod(X,cc[,'g'])),sum(w*(-d+z*a)))
  info<-NULL
  if(hessian) {
    bb<-crossprod(X,X*cc[,'bb']);br<-drop(crossprod(X,cc[,'br']))
    info<-rbind(cbind(bb,br),c(br,sum(w*(z*a+z^2*b))))
  }
  list(value=sum(w*ll),score=score,information=info)
}

polish_family <- function(theta,X,cell,B,dist,maxiter=20L,tolerance=1e-9) {
  initial<-family_eval_cells(theta,X,cell,B,dist)
  now<-initial;steps<-0L;backtracks<-0L
  for(k in seq_len(maxiter)) {
    if(!all(is.finite(now$score))||is.null(now$information))break
    if(max(abs(now$score))<tolerance)break
    step<-tryCatch(solve(now$information,now$score),error=function(e)NULL)
    if(is.null(step)||any(!is.finite(step))||sum(step*now$score)<=0)break
    accepted<-FALSE
    for(half in 0:24) {
      proposal<-theta+step*2^(-half)
      candidate<-family_eval_cells(proposal,X,cell,B,dist)
      # Exact nondecrease: a step is never accepted by relaxing likelihood.
      if(is.finite(candidate$value)&&candidate$value>=now$value) {
        theta<-proposal;now<-candidate;steps<-steps+1L;backtracks<-backtracks+half
        accepted<-TRUE;break
      }
    }
    if(!accepted)break
  }
  curvature<-!is.null(now$information)&&all(is.finite(now$information))&&
    !inherits(tryCatch(chol(now$information),error=function(e)e),'error')
  list(theta=theta,value=now$value,score=now$score,curvature=curvature,
    initial_gradient=max(abs(initial$score)),iterations=steps,backtracks=backtracks,
    likelihood_gain=now$value-initial$value,
    ok=all(is.finite(theta))&&all(is.finite(now$score))&&max(abs(now$score))<1e-6&&curvature)
}

fit_family_bins <- function(S,B,screen_fit,dist,start=NULL,tight=FALSE) {
  dropped<-screen_fit$dropped
  B<-B[!(B$status==0&B$cell%in%screen_fit$screen$drop_cells),,drop=FALSE]
  Xcell<-S$X4[,setdiff(colnames(S$X4),dropped),drop=FALSE]
  X<-Xcell[B$cell,,drop=FALSE]
  w<-B$dollars/(sum(B$dollars)/sum(B$n));time<-exp(.02*B$ybin)
  init<-if(is.null(start))NULL else c(start$coef[colnames(X)],log(start$sigma))
  if(!is.null(init)&&any(!is.finite(init)))init<-NULL
  warnings<-character()
  f<-tryCatch(withCallingHandlers(
    survival::survreg(survival::Surv(time,B$status)~0+X,weights=w,dist=dist,init=init,
      control=survival::survreg.control(maxiter=if(tight)400 else 200,
        rel.tolerance=if(tight)1e-12 else 1e-10)),
    warning=function(e){warnings<<-c(warnings,conditionMessage(e));invokeRestart('muffleWarning')}),error=function(e)e)
  if(inherits(f,'error'))return(list(ok=FALSE,why=conditionMessage(f),dropped=dropped))
  theta<-c(unname(coef(f)),log(f$scale))
  pol<-polish_family(theta,Xcell,B$cell,B,dist)
  sig<-exp(tail(pol$theta,1));g<-max(abs(pol$score))
  ok<-isTRUE(pol$ok)&&is.finite(sig)&&sig>0&&f$iter<if(tight)400 else 200
  cf<-setNames(rep(NA_real_,ncol(S$X4)),colnames(S$X4));cf[colnames(X)]<-head(pol$theta,-1)
  list(ok=ok,why=if(ok)'' else paste('family convergence',paste(warnings,collapse=';'),
       'max_gradient',g,'positive_curvature',pol$curvature,'iterations',f$iter),
    coef=cf,sigma=sig,loglik=pol$value*sum(B$n)-sum(w*B$status*.02*B$ybin),
    max_grad=g,iterations=f$iter,dropped=dropped,warnings=warnings,
    polished=pol$iterations>0L,polish_iterations=pol$iterations,polish_backtracks=pol$backtracks,
    initial_gradient=pol$initial_gradient,polish_likelihood_gain=pol$likelihood_gain,
    optimizer='survreg plus normalized-likelihood Newton polish r2')
}
