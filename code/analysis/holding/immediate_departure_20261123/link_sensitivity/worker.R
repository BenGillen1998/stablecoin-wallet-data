#!/usr/bin/env Rscript
args0<-grep('^--file=',commandArgs(FALSE),value=TRUE)
LI_HOME<-dirname(normalizePath(sub('^--file=','',args0[1]),winslash='/',mustWork=TRUE))
BASE_CORE<-file.path(dirname(LI_HOME),'model_v2','core.R')
stopifnot(unname(tools::md5sum(BASE_CORE))=='4d84ba806339966b291d36bb7cfaa731')
source(BASE_CORE);source(file.path(LI_HOME,'link_core.R'))
li_code<-function()setNames(zi_md5(c(BASE_CORE,file.path(LI_HOME,c('link_core.R','worker.R')))),c('accepted_core.R','link_core.R','worker.R'))
li_save<-function(x,path){zi_assert(!file.exists(path),paste('Refusing overwrite',path));dir.create(dirname(path),recursive=TRUE,showWarnings=FALSE)
  tmp<-paste0(path,'.tmp-',Sys.getpid());saveRDS(x,tmp,compress=FALSE);zi_assert(file.rename(tmp,path),'Atomic save failed')}
li_csv<-function(x,path)write.csv(x,path,row.names=FALSE,na='')
li_manifest<-function(out){files<-sort(setdiff(list.files(out),c('COMPLETE','output_manifest.csv')))
  li_csv(data.frame(file=files,md5=zi_md5(file.path(out,files))),file.path(out,'output_manifest.csv'))
  writeLines(c('COMPLETE',paste0('manifest_md5=',zi_md5(file.path(out,'output_manifest.csv')))),file.path(out,'COMPLETE'))}
li_prepare<-function(base,out){
  f<-file.path(base,'prepared.rds');zi_assert(zi_md5(f)=='63647b2c27f23ddbc64d3b3b3c302b30','Uncertified baseline prepared state')
  P<-readRDS(f);zi_assert(identical(P$code_md5,c(core.R='4d84ba806339966b291d36bb7cfaa731',worker.R='3201cf58e3401c333b7d2f058152934b')),'Uncertified base model')
  zi_assert(identical(zi_md5(P$inputs$path),P$inputs$md5),'Base inputs changed')
  zi_assert(length(P$wallets)==642&&identical(dim(P$multiplicities),c(642L,500L)),'Incomplete paired sample roster')
  RNGkind('Mersenne-Twister','Inversion','Rejection');set.seed(20261123)
  folds<-integer(642);for(g in split(seq_along(P$wallets),P$wallet_roles))folds[g]<-sample(rep(1:5,length.out=length(g)))
  zi_assert(all(table(P$wallet_roles,folds)>0),'Each fold must contain every category')
  P$baseline_code_md5<-P$code_md5;P$code_md5<-li_code();P$baseline_root<-normalizePath(base,winslash='/')
  P$baseline_prepared_md5<-zi_md5(f);P$folds<-folds;P$fold_seed<-20261123L
  dir.create(out,recursive=TRUE,showWarnings=FALSE);li_save(P,file.path(out,'prepared.rds'))
  li_csv(data.frame(wallet=P$wallets,role=P$wallet_roles,fold=folds),file.path(out,'folds.csv'))
  li_csv(data.frame(file='prepared.rds',md5=zi_md5(file.path(out,'prepared.rds'))),file.path(out,'prepare_manifest.csv'))
  cat('PREPARED',zi_md5(file.path(out,'prepared.rds')),'\n')
}
li_load<-function(out){M<-read.csv(file.path(out,'prepare_manifest.csv'),colClasses='character')
  zi_assert(nrow(M)==1&&M$file=='prepared.rds'&&zi_md5(file.path(out,M$file))==M$md5,'Prepared manifest mismatch')
  P<-readRDS(file.path(out,'prepared.rds'));zi_assert(identical(P$code_md5,li_code()),'Link sources changed')
  zi_assert(zi_md5(file.path(P$baseline_root,'prepared.rds'))==P$baseline_prepared_md5,'Base state changed')
  zi_assert(identical(zi_md5(P$inputs$path),P$inputs$md5),'Inputs changed');P$prepared_md5<-M$md5;P}
li_proof<-function(P,rule,link,r,m)list(rule=rule,link=link,r=as.integer(r),multiplicities=m,
  seed=if(r==0)NA_integer_ else as.integer(P$seed+r),code_md5=P$code_md5,prepared_md5=P$prepared_md5,
  baseline_prepared_md5=P$baseline_prepared_md5,input_md5=setNames(P$inputs$md5,P$inputs$name))
li_check<-function(x,P,rule,link,r){m<-if(r==0)rep(1L,642)else P$multiplicities[,r]
  proof<-li_proof(P,rule,link,r,m);zi_assert(isTRUE(x$ok)&&all(vapply(names(proof),function(n)identical(x[[n]],proof[[n]]),TRUE)),'Stale or failed link result')
  zi_assert(identical(names(x$shares),P$roles)&&all(is.finite(x$shares)&x$shares>=0&x$shares<=1),'Invalid shares')}
li_one<-function(P,out,rule,link,r){
  zi_assert(rule%in%c('FIFO_BASE','OLDER_TX')&&link%in%c('probit','cloglog')&&r%in%0:500,'Invalid run identity')
  path<-file.path(out,rule,link,if(r==0)'point.rds'else file.path('reps',sprintf('rep_%05d.rds',r)))
  if(file.exists(path)){li_check(readRDS(path),P,rule,link,r);cat('RESUMED',rule,link,r,'\n');return()}
  m<-if(r==0)rep(1L,642)else P$multiplicities[,r];proof<-li_proof(P,rule,link,r,m);start<-proc.time()[['elapsed']]
  fit<-tryCatch(li_fit(P$cells[P$cells$rule==rule,],m,P$wallets,P$roles,P$tokens,P$sp4,link),error=function(e)e)
  if(inherits(fit,'error')){li_save(c(proof,list(ok=FALSE,why=conditionMessage(fit))),paste0(path,'.failure-',Sys.getpid(),'.rds'));stop(conditionMessage(fit))}
  fit$link<-NULL;x<-c(proof,fit,list(seconds=proc.time()[['elapsed']]-start));li_check(x,P,rule,link,r);li_save(x,path)
  cat('ACCEPTED',rule,link,r,x$seconds,'\n')
}
li_base<-function(P,rule){
  root<-file.path(P$baseline_root,rule);pins<-c(FIFO_BASE='c8faa3bd84677c4f13e50c3cd3be9535',OLDER_TX='a7d0373dd3a246c2089f5a3f33c809e2')
  mf<-file.path(root,'results/output_manifest.csv');zi_assert(zi_md5(mf)==pins[[rule]],'Uncertified accepted logit output manifest')
  OM<-read.csv(mf,colClasses='character');ix<-match('source_draw_manifest.csv',OM$file)
  zi_assert(!is.na(ix)&&zi_md5(file.path(root,'results/source_draw_manifest.csv'))==OM$md5[ix],'Logit draw manifest changed')
  M<-read.csv(file.path(root,'results/source_draw_manifest.csv'),colClasses='character')
  expected<-c('point.rds',file.path('reps',sprintf('rep_%05d.rds',1:500)))
  zi_assert(identical(gsub('\\\\','/',M$file),gsub('\\\\','/',expected))&&all(zi_md5(file.path(root,M$file))==M$md5),'Accepted logit files changed')
  lapply(seq_along(expected),function(j){x<-readRDS(file.path(root,expected[j]));r<-j-1L;m<-if(r==0)rep(1L,642)else P$multiplicities[,r]
    zi_assert(isTRUE(x$ok)&&x$r==r&&x$rule==rule&&identical(x$multiplicities,m)&&
      identical(x$code_md5,P$baseline_code_md5)&&x$prepared_md5==P$baseline_prepared_md5&&
      identical(x$input_md5,setNames(P$inputs$md5,P$inputs$name)),'Logit sample/provenance mismatch');x})
}
li_band<-function(point,draws,names,kind){
  s<-apply(draws,2,sd);zi_assert(all(s>0),'Degenerate link-difference uncertainty')
  mx<-apply(abs(sweep(sweep(draws,2,point,'-'),2,s,'/')),1,max);crit<-sort(mx)[ceiling(501*.95)]
  data.frame(contrast=names,estimate=100*point,lower=100*(point-crit*s),upper=100*(point+crit*s),
    bootstrap_sd=100*s,critical=crit,family_size=length(point),draws=500,quantity=kind)
}
li_merge<-function(P,out,rule){
  RR<-list(logit=li_base(P,rule))
  for(link in c('probit','cloglog'))RR[[link]]<-lapply(0:500,function(r){p<-file.path(out,rule,link,if(r==0)'point.rds'else file.path('reps',sprintf('rep_%05d.rds',r)))
    zi_assert(file.exists(p),paste('Missing prescribed fit',p));x<-readRDS(p);li_check(x,P,rule,link,r);x})
  dest<-file.path(out,rule,'results');zi_assert(!file.exists(file.path(dest,'COMPLETE')),'Results already complete');dir.create(dest,recursive=TRUE,showWarnings=FALSE)
  matrices<-lapply(RR,function(L){M<-t(vapply(L,function(x)unname(x$shares[zi_source]),numeric(6)));colnames(M)<-zi_display;M})
  levels<-pairs<-bridges<-diagnostics<-calibration<-list()
  for(link in names(RR)){M<-matrices[[link]];p<-zi_pairwise(M[1,],M[-1,]);levels[[link]]<-data.frame(link=link,category=zi_display,estimate=100*M[1,],
      lower=100*apply(M[-1,],2,quantile,.025),upper=100*apply(M[-1,],2,quantile,.975))
    pairs[[link]]<-cbind(link=link,p$pairs);bridges[[link]]<-cbind(link=link,p$bridge)
    li_csv(data.frame(r=0:500,M,check.names=FALSE),file.path(dest,paste0(link,'_standardized.csv')))
    diagnostics[[link]]<-do.call(rbind,lapply(RR[[link]],function(x)data.frame(link=link,r=x$r,seconds=x$seconds,
      gradient=x$fit$gradient,scaled_gradient=x$fit$scaled_gradient,newton_correction=x$fit$newton_correction,
      hessian_min_eigen=x$fit$hessian_min_eigen,hessian_rcond=x$fit$hessian_rcond,
      independent_coefficient_gap=x$independent_coefficient_gap,independent_objective_gap=x$independent_objective_gap,
      pure_categories=paste(c(x$pure_zero_categories,x$pure_one_categories),collapse=';'))))
    calibration[[link]]<-cbind(link=link,RR[[link]][[1]]$calibration[,c('role','dollars','observed','fitted')])
  }
  dif<-do.call(cbind,lapply(matrices[-1],function(M)M-matrices$logit));colnames(dif)<-unlist(lapply(names(matrices)[-1],function(l)paste(l,zi_display,sep=':')))
  bi<-match('Bridge',zi_display);non<-setdiff(1:6,bi)
  bd<-do.call(cbind,lapply(matrices[-1],function(M){Q<-M-matrices$logit;sweep(Q[,non,drop=FALSE],1,Q[,bi],'-')}))
  colnames(bd)<-unlist(lapply(names(matrices)[-1],function(l)paste(l,zi_display[non],'vs Bridge',sep=':')))
  li_csv(do.call(rbind,levels),file.path(dest,'standardized_probabilities.csv'));li_csv(do.call(rbind,pairs),file.path(dest,'all_pairwise.csv'))
  li_csv(do.call(rbind,bridges),file.path(dest,'bridge_contrasts.csv'));li_csv(do.call(rbind,diagnostics),file.path(dest,'fit_diagnostics.csv'))
  li_csv(do.call(rbind,calibration),file.path(dest,'actual_calibration.csv'))
  li_csv(li_band(dif[1,],dif[-1,],colnames(dif),'alternative minus logit probability, percentage points'),file.path(dest,'paired_level_changes.csv'))
  li_csv(li_band(bd[1,],bd[-1,],colnames(bd),'alternative minus logit bridge contrast, percentage points'),file.path(dest,'paired_bridge_changes.csv'))
  sources<-do.call(rbind,lapply(names(RR),function(l){root<-if(l=='logit')file.path(P$baseline_root,rule)else file.path(out,rule,l)
    files<-file.path(root,c('point.rds',file.path('reps',sprintf('rep_%05d.rds',1:500))))
    data.frame(link=l,r=0:500,path=files,md5=zi_md5(files))}))
  li_csv(sources,file.path(dest,'source_fit_manifest.csv'))
  li_save(list(rule=rule,matrices=matrices,code_md5=P$code_md5,prepared_md5=P$prepared_md5,baseline_prepared_md5=P$baseline_prepared_md5,
    ids=0:500,source_paths=lapply(names(RR),function(l)if(l=='logit')file.path(P$baseline_root,rule)else file.path(out,rule,l))),file.path(dest,'link_comparison.rds'))
  li_manifest(dest);cat('MERGED',rule,'\n')
}
li_cv<-function(P,out,rule,link,fold){
  zi_assert(rule%in%c('FIFO_BASE','OLDER_TX')&&link%in%li_links&&fold%in%1:5,'Invalid CV identity')
  path<-file.path(out,'cv',sprintf('%s_%s_%d.rds',rule,link,fold));zi_assert(!file.exists(path),'CV output exists')
  D<-P$cells[P$cells$rule==rule,];m<-as.integer(P$folds!=fold);start<-proc.time()[['elapsed']]
  train<-D[m[match(D$wallet,P$wallets)]>0,];test<-D[m[match(D$wallet,P$wallets)]==0,]
  # Common mask depends on training support, never the link or test response.
  keep<-test$symbol%in%unique(train$symbol);scorable<-test[keep,]
  fit<-li_fit(D,m,P$wallets,P$roles,P$tokens,P$sp4,link)
  pred<-li_predict(fit,scorable,P$sp4,TRUE);score<-li_score(scorable$zero_dollars,scorable$nonzero_dollars,pred$p,pred$logp,pred$logq)
  s<-data.frame(wallet=scorable$wallet,role=scorable$role,symbol=scorable$symbol,week=scorable$week,
    Z=scorable$zero_dollars,N=scorable$nonzero_dollars,p=pred$p,logp=pred$logp,logq=pred$logq,
    brier=score$brier,log_loss=score$log_loss,dollars=score$dollars,infinite_loss_dollars=score$infinite_loss_dollars)
  wallet<-aggregate(s[c('brier','log_loss','dollars','infinite_loss_dollars')],s[c('wallet','role')],sum)
  all<-aggregate(test$eligible_dollars,list(wallet=test$wallet,role=test$role),sum);names(all)[3]<-'total_test_dollars'
  wallet<-merge(all,wallet,by=c('wallet','role'),all.x=TRUE,sort=FALSE);for(n in c('brier','log_loss','dollars','infinite_loss_dollars'))wallet[[n]][is.na(wallet[[n]])]<-0
  x<-list(ok=TRUE,rule=rule,link=link,fold=as.integer(fold),folds=P$folds,code_md5=P$code_md5,prepared_md5=P$prepared_md5,
    train_wallets=P$wallets[m==1],test_wallets=P$wallets[m==0],unscorable_tokens=sort(unique(test$symbol[!keep])),
    total_test_dollars=sum(test$eligible_dollars),scorable_dollars=sum(s$dollars),infinite_loss_cells=sum(!is.finite(s$log_loss)),
    infinite_loss_dollars=sum(s$infinite_loss_dollars),wallet_scores=wallet,fit=fit,seconds=proc.time()[['elapsed']]-start,
    mask_md5=NA_character_,scorable_keys=s[,c('wallet','symbol','week')])
  li_save(x,path);cat('CV_ACCEPTED',rule,link,fold,x$seconds,'\n')
}
li_cv_merge<-function(P,out){
  dest<-file.path(out,'cv_results');zi_assert(!file.exists(file.path(dest,'COMPLETE')),'CV merge exists');dir.create(dest,recursive=TRUE,showWarnings=FALSE)
  rows<-scores<-list();n<-0
  for(rule in c('FIFO_BASE','OLDER_TX'))for(fold in 1:5){prior<-NULL
    for(link in li_links){p<-file.path(out,'cv',sprintf('%s_%s_%d.rds',rule,link,fold));zi_assert(file.exists(p),'All30 CV fits required');x<-readRDS(p)
      zi_assert(isTRUE(x$ok)&&x$rule==rule&&x$link==link&&x$fold==fold&&identical(x$folds,P$folds)&&
        identical(x$code_md5,P$code_md5)&&x$prepared_md5==P$prepared_md5,'CV provenance mismatch')
      if(!is.null(prior))zi_assert(identical(x$scorable_keys,prior),'Scorable mask differs between links');prior<-x$scorable_keys
      n<-n+1;rows[[n]]<-data.frame(rule=rule,link=link,fold=fold,total_dollars=x$total_test_dollars,scorable_dollars=x$scorable_dollars,
        infinite_loss_cells=x$infinite_loss_cells,infinite_loss_dollars=x$infinite_loss_dollars,
        unscorable_tokens=paste(x$unscorable_tokens,collapse=';'),seconds=x$seconds)
      scores[[n]]<-cbind(rule=rule,link=link,fold=fold,x$wallet_scores)
    }}
  li_csv(do.call(rbind,rows),file.path(dest,'fold_scores.csv'));li_csv(do.call(rbind,scores),file.path(dest,'wallet_scores.csv'))
  li_csv(data.frame(wallet=P$wallets,role=P$wallet_roles,fold=P$folds),file.path(dest,'wallet_roster.csv'))
  li_save(list(code_md5=P$code_md5,prepared_md5=P$prepared_md5,fold_seed=P$fold_seed,folds=P$folds),file.path(dest,'provenance.rds'))
  li_manifest(dest);cat('CV_COMPLETE\n')
}
args<-commandArgs(TRUE);zi_assert(length(args)>=1,'Mode required');mode<-args[1]
if(mode=='prepare'){zi_assert(length(args)==3,'prepare BASE OUT');li_prepare(args[2],args[3])}else{
  zi_assert(length(args)>=2,'Output required');out<-args[2];P<-li_load(out)
  if(mode=='point'){zi_assert(length(args)==4,'point OUT RULE LINK');li_one(P,out,args[3],args[4],0L)}
  else if(mode=='bootstrap'){zi_assert(length(args)==6,'bootstrap OUT RULE LINK FIRST LAST');r<-suppressWarnings(as.numeric(args[5:6]));zi_assert(all(is.finite(r))&&all(r==floor(r))&&r[1]>=1&&r[2]<=500&&r[1]<=r[2],'Invalid draw range');for(i in seq.int(r[1],r[2]))li_one(P,out,args[3],args[4],i)}
  else if(mode=='merge'){zi_assert(length(args)==3,'merge OUT RULE');li_merge(P,out,args[3])}
  else if(mode=='cv'){zi_assert(length(args)==5,'cv OUT RULE LINK FOLD');f<-suppressWarnings(as.numeric(args[5]));zi_assert(is.finite(f)&&f==floor(f)&&f%in%1:5,'Invalid fold');li_cv(P,out,args[3],args[4],as.integer(f))}
  else if(mode=='cv_merge'){zi_assert(length(args)==2,'cv_merge OUT');li_cv_merge(P,out)}else stop('Unknown mode')
}
