# Independently reconstruct held-out predictions and binary-dollar scores.
# Does not source fitting/scoring code or refit any model.
a<-commandArgs(TRUE);stopifnot(length(a)==2)
out<-a[1];dest<-a[2];stopifnot(!file.exists(dest))
P<-readRDS(file.path(out,'prepared.rds'))
pm<-unname(tools::md5sum(file.path(out,'prepared.rds')))
stopifnot(length(P$wallets)==642,length(P$folds)==642,P$fold_seed==20261123)
checks<-0L;max_relative_error<-0
same<-function(x,y){
  # tapply returns a one-dimensional array; compare values, not its dim attribute.
  x<-as.vector(x);y<-as.vector(y)
  stopifnot(length(x)==length(y),identical(is.infinite(x),is.infinite(y)),!anyNA(x),!anyNA(y))
  k<-is.finite(x)&is.finite(y);e<-if(any(k))max(abs(x[k]-y[k])/(1+abs(y[k])))else 0
  stopifnot(e<2e-10);checks<<-checks+length(x);max_relative_error<<-max(max_relative_error,e)
}
records<-list();j<-0L
for(rule in c('FIFO_BASE','OLDER_TX'))for(fold in 1:5)for(link in c('logit','probit','cloglog')){
  path<-file.path(out,'cv',sprintf('%s_%s_%d.rds',rule,link,fold));x<-readRDS(path);f<-x$fit
  train_wallets<-P$wallets[P$folds!=fold];test_wallets<-P$wallets[P$folds==fold]
  stopifnot(x$ok,f$ok,x$rule==rule,x$link==link,x$fold==fold,x$prepared_md5==pm,
    identical(x$code_md5,P$code_md5),identical(x$folds,P$folds),
    identical(x$train_wallets,train_wallets),identical(x$test_wallets,test_wallets),
    length(intersect(train_wallets,test_wallets))==0,
    f$fit$gradient<1e-8,f$fit$scaled_gradient<1e-7,f$fit$newton_correction<1e-5,
    f$independent_coefficient_gap<1e-5,f$independent_objective_gap<1e-10)
  D<-P$cells[P$cells$rule==rule,];train<-D[D$wallet%in%train_wallets,];test<-D[D$wallet%in%test_wallets,]
  keep<-test$symbol%in%unique(train$symbol);d<-test[keep,]
  keys<-d[,c('wallet','symbol','week')];rownames(keys)<-NULL
  stopifnot(identical(keys,x$scorable_keys),
    identical(sort(unique(test$symbol[!keep])),x$unscorable_tokens))
  p<-lp<-lq<-rep(NA_real_,nrow(d))
  zero<-(d$symbol%in%f$pure_zero_tokens&!d$role%in%f$pure_one_categories)|d$role%in%f$pure_zero_categories
  one<-(d$symbol%in%f$pure_one_tokens&!d$role%in%f$pure_zero_categories)|d$role%in%f$pure_one_categories
  p[zero]<-0;lp[zero]<--Inf;lq[zero]<-0;p[one]<-1;lp[one]<-0;lq[one]<--Inf
  k<-d$role%in%f$finite_categories&d$symbol%in%f$mixed_tokens
  q<-d[k,];design<-matrix(1,nrow(q),1)
  for(role in f$finite_categories[-1])design<-cbind(design,as.numeric(q$role==role))
  for(token in f$mixed_tokens[-1])design<-cbind(design,as.numeric(q$symbol==token))
  design<-cbind(design,splines::ns(q$week,knots=P$sp4$knots,Boundary.knots=P$sp4$boundary))
  eta<-drop(design%*%f$coef)
  if(link=='logit'){
    p[k]<-plogis(eta)
    lp[k]<- -pmax(-eta,0)-log1p(exp(-abs(eta)))
    lq[k]<- -pmax(eta,0)-log1p(exp(-abs(eta)))
  }else if(link=='probit'){
    p[k]<-pnorm(eta);lp[k]<-pnorm(eta,log.p=TRUE);lq[k]<-pnorm(eta,lower.tail=FALSE,log.p=TRUE)
  }else{
    t<-exp(eta);p[k]<- -expm1(-t);lq[k]<- -t
    logp<-log(-expm1(-t));small<-eta< -30;logp[small]<-eta[small]-t[small]/2+t[small]^2/24
    lp[k]<-logp
  }
  stopifnot(all(is.finite(p)),all(p>=0&p<=1),!anyNA(lp),!anyNA(lq))
  Z<-d$zero_dollars;N<-d$nonzero_dollars;dollars<-Z+N
  brier<-Z*(1-p)^2+N*p^2
  loss<-numeric(nrow(d));z<-Z>0;n<-N>0;loss[z]<- -Z[z]*lp[z];loss[n]<-loss[n]-N[n]*lq[n]
  infinite<-ifelse(is.finite(loss),0,dollars)
  independently<-list(brier=brier,log_loss=loss,dollars=dollars,infinite_loss_dollars=infinite)
  for(name in names(independently)){
    sums<-tapply(independently[[name]],d$wallet,sum)
    values<-unname(sums[x$wallet_scores$wallet]);values[is.na(values)]<-0
    same(x$wallet_scores[[name]],values)
  }
  all<-tapply(test$eligible_dollars,test$wallet,sum)
  same(x$wallet_scores$total_test_dollars,unname(all[x$wallet_scores$wallet]))
  same(c(x$total_test_dollars,x$scorable_dollars,x$infinite_loss_dollars,x$infinite_loss_cells),
    c(sum(test$eligible_dollars),sum(dollars),sum(infinite),sum(is.infinite(loss))))
  j<-j+1L;records[[j]]<-data.frame(rule=rule,link=link,fold=fold,fit_md5=unname(tools::md5sum(path)),
    total_dollars=sum(test$eligible_dollars),scorable_dollars=sum(dollars),brier=sum(brier)/sum(dollars),
    log_loss=sum(loss)/sum(dollars),infinite_loss_cells=sum(is.infinite(loss)),infinite_loss_dollars=sum(infinite),
    smallest_finite_eta=min(eta),largest_finite_eta=max(eta))
}
dir.create(dest,recursive=TRUE)
write.csv(do.call(rbind,records),file.path(dest,'independent_fold_scores.csv'),row.names=FALSE)
jsonlite::write_json(list(status='accepted',checks=checks,maximum_relative_error=max_relative_error,
  folds=30,prepared_md5=pm,prediction='independent design matrix and inverse links',
  scoring='binary-dollar Brier and unclipped Bernoulli log loss',
  original_wallets=642,fold_seed=20261123),file.path(dest,'verification.json'),pretty=TRUE,auto_unbox=TRUE,digits=NA)
cat('INDEPENDENT_CV_ACCEPTED',checks,max_relative_error,'\n')
