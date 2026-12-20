# Dollar-weighted immediate-departure logistic model. No random effects.
zi_assert <- function(x, message) if (!isTRUE(x)) stop(message, call.=FALSE)
zi_md5 <- function(p) unname(tools::md5sum(p))
zi_softplus <- function(x) pmax(x,0)+log1p(exp(-abs(x)))
zi_roles <- c('Unidentified','Bridge','Centralized exchange','DeFi protocol','Market maker','Other (labeled)')
zi_display <- c('Centralized exchange','Market maker','DeFi/token contracts','Bridge','Other identified','Unidentified')
zi_source <- c('Centralized exchange','Market maker','DeFi protocol','Bridge','Other (labeled)','Unidentified')

zi_design <- function(d, roles, tokens, sp4) {
  zi_assert(all(d$role %in% roles) && all(d$symbol %in% tokens),'Unknown design level')
  X<-cbind('(Intercept)'=rep(1,nrow(d)))
  for(g in roles[-1]) X<-cbind(X,setNames(data.frame(as.numeric(d$role==g)),paste0('role:',g)))
  for(k in tokens[-1]) X<-cbind(X,setNames(data.frame(as.numeric(d$symbol==k)),paste0('token:',k)))
  B<-splines::ns(d$week,knots=sp4$knots,Boundary.knots=sp4$boundary)
  colnames(B)<-paste0('ns4_',seq_len(ncol(B)))
  X<-cbind(as.matrix(X),B); storage.mode(X)<-'double'; X
}

zi_objective <- function(beta,X,Z,N) {
  total<-sum(Z+N); eta<-drop(X%*%beta); p<-plogis(eta); q<-plogis(-eta)
  w<-(Z+N)/total
  list(value=sum((Z/total)*zi_softplus(-eta)+(N/total)*zi_softplus(eta)),
       gradient=drop(crossprod(X,(N/total)*p-(Z/total)*q)),
       hessian=crossprod(X,X*(w*p*q)))
}

zi_separation <- function(X,Z,N,tol=1e-8) {
  zi_assert(all(is.finite(X))&&all(Z>=0&N>=0)&&all(Z+N>0),'Invalid separation inputs')
  scale<-apply(abs(X),2,max);zi_assert(all(scale>0),'Zero design column')
  XS<-sweep(X,2,scale,'/'); rank<-qr(XS,tol=1e-10)$rank
  zi_assert(rank==ncol(XS),'Aliased finite-token design; category predictions are not identified')
  mixed<-Z>0 & N>0; mixed_rank<-if(any(mixed))qr(XS[mixed,,drop=FALSE],tol=1e-10)$rank else 0L
  if(mixed_rank==ncol(XS)) return(list(finite=TRUE,method='full-rank mixed rows',rank=rank,mixed_rank=mixed_rank,objective=0,tolerance=tol))
  zi_assert(requireNamespace('lpSolve',quietly=TRUE),'lpSolve is required for separation certification')
  pure<-!mixed; P<-unique(XS[pure,,drop=FALSE]*ifelse(Z[pure]>0,1,-1))
  E<-matrix(numeric(0),0,ncol(XS))
  if(mixed_rank){Q<-qr(t(XS[mixed,,drop=FALSE]),tol=1e-10);E<-XS[which(mixed)[Q$pivot[seq_len(mixed_rank)]],,drop=FALSE]}
  A<-rbind(cbind(P,-P),cbind(E,-E),rep(1,2*ncol(XS)))
  dirs<-c(rep('>=',nrow(P)),rep('=',nrow(E)),'<='); rhs<-c(rep(0,nrow(P)+nrow(E)),1)
  objective<-colSums(P)
  fit<-lpSolve::lp('max',c(objective,-objective),A,dirs,rhs,scale=0,compute.sens=1)
  zi_assert(fit$status==0,'Separation LP failed')
  direction<-fit$solution[seq_len(ncol(XS))]-fit$solution[ncol(XS)+seq_len(ncol(XS))]
  margins<-drop(P%*%direction); equality<-if(nrow(E))max(abs(E%*%direction)) else 0
  violation<-max(0,-min(margins),equality,sum(fit$solution)-1,-min(fit$solution))
  zi_assert(violation<1e-7,'Separation LP feasibility not verified')
  dual<-fit$duals[seq_len(nrow(A))];dual_bound<-sum(rhs*dual)
  dual_violation<-max(0,max(dual[dirs=='>=']),-min(dual[dirs=='<=']),
    max(c(objective,-objective)-drop(crossprod(A,dual))))
  zi_assert(all(is.finite(dual))&&dual_violation<1e-7&&abs(dual_bound-fit$objval)<1e-7,
    'Separation LP dual certificate not verified')
  zi_assert(!(fit$objval>1e-10&&fit$objval<=tol),'Numerically borderline separation certificate')
  list(finite=fit$objval<=tol,method='linear-program recession certificate',rank=rank,mixed_rank=mixed_rank,
       objective=fit$objval,tolerance=tol,maximum_violation=violation,dual_bound=dual_bound,
       dual_violation=dual_violation,unique_pure_rows=nrow(P),direction=direction/scale)
}

zi_optimize <- function(X,Z,N,start) {
  fn<-function(b)zi_objective(b,X,Z,N)$value
  gr<-function(b)zi_objective(b,X,Z,N)$gradient
  op<-nlminb(start,fn,gr,control=list(iter.max=1000,eval.max=3000,rel.tol=1e-12,x.tol=1e-11))
  b<-op$par; steps<-0L
  # Newton polishing resolves low-weight nuisance coefficients rather than
  # accepting a small globally normalized gradient alone.
  for(j in 1:80){
    o<-zi_objective(b,X,Z,N);R<-tryCatch(chol(o$hessian),error=function(e)NULL)
    zi_assert(!is.null(R),'Non-positive observed information')
    delta<-backsolve(R,forwardsolve(t(R),o$gradient))
    if(max(abs(delta))<1e-8) break
    rate<-1;accepted<-FALSE
    for(k in 1:45){candidate<-b-rate*delta;val<-fn(candidate)
      if(is.finite(val)&&val<=o$value+1e-14){accepted<-TRUE;break};rate<-rate/2}
    zi_assert(accepted,'Newton objective could not be improved');b<-candidate;steps<-j
  }
  o<-zi_objective(b,X,Z,N);R<-chol(o$hessian)
  delta<-backsolve(R,forwardsolve(t(R),o$gradient))
  scaled<-max(abs(o$gradient)/sqrt(diag(o$hessian)))
  zi_assert(all(is.finite(b))&&max(abs(o$gradient))<1e-8&&scaled<1e-7&&max(abs(delta))<1e-5,
            'Optimizer acceptance failed: score or Newton correction')
  list(coef=setNames(b,colnames(X)),objective=o$value,gradient=max(abs(o$gradient)),scaled_gradient=scaled,
       newton_correction=max(abs(delta)),hessian_min_eigen=min(eigen(o$hessian,symmetric=TRUE,only.values=TRUE)$values),
       hessian_rcond=rcond(o$hessian),optimizer_code=op$convergence,optimizer_message=op$message,polishing_steps=steps)
}

zi_cell_data <- function(D,m,wallets) {
  wi<-match(D$wallet,wallets);zi_assert(!anyNA(wi),'Wallet absent from frozen roster')
  key<-paste(D$role,D$symbol,D$week,sep='\r'); unique_key<-unique(key);ix<-match(key,unique_key)
  sums<-rowsum(cbind(Z=D$zero_dollars,N=D$nonzero_dollars)*m[wi],ix,reorder=TRUE)
  d<-D[match(unique_key,key),c('role','symbol','week')];d$Z<-sums[,'Z'];d$N<-sums[,'N']
  d[d$Z+d$N>0,,drop=FALSE]
}

zi_fit <- function(D,m,wallets,roles,tokens,sp4) {
  d<-zi_cell_data(D,m,wallets);A<-d$Z+d$N
  rs<-rowsum(cbind(Z=d$Z,N=d$N),d$role,reorder=TRUE)
  zi_assert(all(roles%in%rownames(rs)),'A category has no eligible reference dollars')
  pure0roles<-rownames(rs)[rs[,'Z']==0];pure1roles<-rownames(rs)[rs[,'N']==0]
  finiteroles<-setdiff(roles,c(pure0roles,pure1roles));finitecategory<-d$role%in%finiteroles
  zi_assert(length(finiteroles)>0,'All categories are pure; finite nuisance model is unidentified')
  present<-tokens[tokens%in%d$symbol]; absent<-setdiff(tokens,present)
  ts<-rowsum(cbind(Z=d$Z[finitecategory],N=d$N[finitecategory]),d$symbol[finitecategory],reorder=TRUE)
  zi_assert(all(present%in%rownames(ts)),
    'A reference token occurs only in pure categories; cross-category predictions are unidentified')
  pure0<-rownames(ts)[ts[,'Z']==0];pure1<-rownames(ts)[ts[,'N']==0]
  # An observed pure-category/token cell forces its own endpoint even when the
  # residual token boundary points the other way. An unsupported such pair has
  # an unidentified infinity-minus-infinity limit and must not be standardized.
  opposing<-rbind(expand.grid(role=pure0roles,symbol=pure1,stringsAsFactors=FALSE),
                  expand.grid(role=pure1roles,symbol=pure0,stringsAsFactors=FALSE))
  if(nrow(opposing))zi_assert(all(paste(opposing$role,opposing$symbol,sep='\r')%in%
    paste(d$role,d$symbol,sep='\r')),
    'Unsupported opposing pure-category/token boundaries: common-reference prediction is unidentified')
  mixedtokens<-setdiff(present,c(pure0,pure1));keep<-finitecategory & d$symbol%in%mixedtokens
  zi_assert(length(mixedtokens)>0,'All tokens are pure; finite category coefficients are unidentified')
  X<-zi_design(d[keep,],finiteroles,mixedtokens,sp4)
  certificate<-zi_separation(X,d$Z[keep],d$N[keep]);zi_assert(certificate$finite,'Non-token complete/quasi separation: no finite MLE')
  b0<-rep(0,ncol(X));b1<-rep(c(.2,-.2),length.out=ncol(X));b1[1]<-log(sum(d$Z[keep]))-log(sum(d$N[keep]))
  f1<-zi_optimize(X,d$Z[keep],d$N[keep],b0);f2<-zi_optimize(X,d$Z[keep],d$N[keep],b1)
  gap<-max(abs(f1$coef-f2$coef));objective_gap<-abs(f1$objective-f2$objective)
  zi_assert(gap<1e-5&&objective_gap<1e-10,'Independent starts disagree')
  prediction<-function(dd){p<-rep(NA_real_,nrow(dd));p[dd$symbol%in%pure0]<-0;p[dd$symbol%in%pure1]<-1
    p[dd$role%in%pure0roles]<-0;p[dd$role%in%pure1roles]<-1
    k<-dd$role%in%finiteroles & dd$symbol%in%mixedtokens
    if(any(k))p[k]<-plogis(drop(zi_design(dd[k,,drop=FALSE],finiteroles,mixedtokens,sp4)%*%f1$coef))
    zi_assert(all(is.finite(p)&p>=0&p<=1),'Invalid standardized prediction');p}
  actual<-prediction(d)
  cal<-do.call(rbind,lapply(c(roles,'ALL'),function(g){ix<-if(g=='ALL')rep(TRUE,nrow(d))else d$role==g
    data.frame(role=g,dollars=sum(A[ix]),observed=sum(d$Z[ix])/sum(A[ix]),fitted=sum(A[ix]*actual[ix])/sum(A[ix]),
               pure_token_weight=sum(A[ix&d$symbol%in%c(pure0,pure1)])/sum(A[ix]),
               pure_category_weight=sum(A[ix&!finitecategory])/sum(A[ix]))}))
  zi_assert(max(abs(cal$observed-cal$fitted))<1e-6,'Actual-category calibration score identity failed')
  tk<-paste(d$symbol,d$week,sep='\r');u<-unique(tk); ix<-match(tk,u)
  ref<-d[match(u,tk),c('symbol','week')];ref$weight<-drop(rowsum(A,ix,reorder=TRUE))/sum(A)
  shares<-setNames(vapply(roles,function(g){q<-ref;q$role<-g;sum(ref$weight*prediction(q))},0),roles)
  overlap<-do.call(rbind,lapply(roles,function(g){own<-d[d$role==g,];data.frame(role=g,
    exact_token_week_support=sum(ref$weight[paste(ref$symbol,ref$week,sep='\r')%in%paste(own$symbol,own$week,sep='\r')]),
    token_support=sum(ref$weight[ref$symbol%in%own$symbol]),
    week_range_support=sum(ref$weight[ref$week>=min(own$week)&ref$week<=max(own$week)]))}))
  list(ok=TRUE,coef=f1$coef,fit=f1,second_start=f2,independent_coefficient_gap=gap,independent_objective_gap=objective_gap,
       separation=certificate,pure_zero_tokens=pure0,pure_one_tokens=pure1,absent_tokens=absent,mixed_tokens=mixedtokens,
       pure_zero_categories=pure0roles,pure_one_categories=pure1roles,finite_categories=finiteroles,
       finite_category_reference=finiteroles[1],finite_token_reference=mixedtokens[1],shares=shares,calibration=cal,overlap=overlap,reference=ref,
       diagnostics=list(cells=nrow(d),finite_cells=sum(keep),pure_token_fraction=sum(A[d$symbol%in%c(pure0,pure1)])/sum(A),
         pure_category_fraction=sum(A[!finitecategory])/sum(A),
         total_dollars=sum(A),zero_dollars=sum(d$Z),nonzero_dollars=sum(d$N)))
}

zi_pairwise <- function(point,draws) {
  zi_assert(length(point)==6&&all(is.finite(point))&&all(point>=0&point<=1),'Six finite point probabilities in [0,1] required')
  zi_assert(identical(dim(draws),c(500L,6L))&&all(is.finite(draws)),'All 500 six-category predictions required')
  zi_assert(all(draws>=0&draws<=1),'Bootstrap probabilities must lie in [0,1]')
  pairs<-t(combn(seq_len(6),2));delta<-point[pairs[,1]]-point[pairs[,2]]
  D<-vapply(seq_len(15),function(j)draws[,pairs[j,1]]-draws[,pairs[j,2]],numeric(500))
  s<-apply(D,2,sd);zi_assert(all(s>0),'Degenerate pairwise bootstrap variance')
  z<-sweep(sweep(D,2,delta,'-'),2,s,'/');mx<-apply(abs(z),1,max)
  rank<-ceiling(501*.95);critical<-sort(mx)[rank];t<-abs(delta/s)
  counts<-vapply(t,function(x)sum(mx>=x),1L);p<-(1+counts)/501
  raw<-(1+colSums(sweep(abs(z),2,t,`>=`)))/501
  lower<-delta-critical*s;upper<-delta+critical*s
  sig<-lower>0|upper<0;zi_assert(identical(unname(sig),unname(p<=.05)),'Intervals and adjusted p-values disagree')
  mc<-t(vapply(counts,function(k)c(lower=(1+500*if(k==0)0 else qbeta(.025,k,501-k))/501,
    upper=(1+500*if(k==500)1 else qbeta(.975,k+1,500-k))/501),numeric(2)))
  rows<-data.frame(category_a=zi_display[pairs[,1]],category_b=zi_display[pairs[,2]],
    estimate=100*delta,lower=pmax(-100,100*lower),upper=pmin(100,100*upper),
    lower_unclipped=100*lower,upper_unclipped=100*upper,bootstrap_sd=100*s,
    adjusted_p=p,unadjusted_p=raw,stars=ifelse(p<.001,'***',ifelse(p<.01,'**',ifelse(p<.05,'*',''))),
    significant=sig,p_mc_lower=mc[,1],p_mc_upper=mc[,2],critical_value=critical,critical_order=rank,
    n_draws=500L,family_size=15L,quantity='standardized probability difference, percentage points')
  bridge<-rows[rows$category_a=='Bridge'|rows$category_b=='Bridge',]
  rev<-bridge$category_a=='Bridge'
  for(j in which(rev)){old<-bridge[j,];bridge$category_a[j]<-old$category_b;bridge$category_b[j]<-'Bridge'
    bridge$estimate[j]<--old$estimate;bridge$lower[j]<--old$upper;bridge$upper[j]<--old$lower
    bridge$lower_unclipped[j]<--old$upper_unclipped;bridge$upper_unclipped[j]<--old$lower_unclipped}
  list(pairs=rows,bridge=bridge,maximum=mx,differences=D,critical=critical)
}
