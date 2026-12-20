#!/usr/bin/env Rscript
arg0<-grep('^--file=',commandArgs(FALSE),value=TRUE)
HOME_MODEL<-dirname(normalizePath(sub('^--file=','',arg0[1]),winslash='/',mustWork=TRUE))
source(file.path(HOME_MODEL,'core.R'))
zi_code<-function()setNames(zi_md5(file.path(HOME_MODEL,c('core.R','worker.R'))),c('core.R','worker.R'))
zi_csv<-function(f)read.csv(f,colClasses='character',check.names=FALSE)
zi_save<-function(x,f){zi_assert(!file.exists(f),paste('Refusing overwrite',f));dir.create(dirname(f),recursive=TRUE,showWarnings=FALSE)
  tmp<-paste0(f,'.tmp-',Sys.getpid());saveRDS(x,tmp,compress=FALSE);zi_assert(file.rename(tmp,f),'Atomic rename failed')}
zi_write_csv<-function(x,f)write.csv(x,f,row.names=FALSE,na='')
zi_manifest<-function(out,files,name='output_manifest.csv'){
  zi_write_csv(data.frame(file=files,md5=zi_md5(file.path(out,files))),file.path(out,name))}
zi_input_proof<-function(P)setNames(P$inputs$md5,P$inputs$name)
zi_draws<-function(wallets,role,seed){
  RNGkind('Mersenne-Twister','Inversion','Rejection')
  d<-vapply(1:500,function(r){set.seed(seed+r);g<-split(seq_along(wallets),role)
    ix<-unlist(lapply(g,function(i)i[sample.int(length(i),length(i),replace=TRUE)]),use.names=FALSE)
    tabulate(ix,nbins=length(wallets))},integer(length(wallets)))
  dimnames(d)<-list(wallets,as.character(1:500));d
}
zi_prepare<-function(manifest,out){
  zi_assert(!file.exists(file.path(out,'prepared.rds')),'Prepared output already exists')
  M<-zi_csv(manifest);zi_assert(all(c('name','path','md5')%in%names(M))&&!anyDuplicated(M$name),'Invalid input manifest')
  zi_assert(all(file.exists(M$path))&&identical(zi_md5(M$path),M$md5),'Input manifest hash mismatch')
  zi_assert(sum(M$name=='aggregation_prepared')==1,'Manifest requires aggregation_prepared')
  A<-readRDS(M$path[M$name=='aggregation_prepared'])
  needed<-c('cells','roles','tokens','sp4','wallets','wallet_roles','multiplicities','seed','inputs','code_md5')
  zi_assert(all(needed%in%names(A)),'Aggregation prepared schema is incomplete')
  zi_assert(identical(A$holding_prepared_md5,'4738f24d933c70bbd09e18bd625739b1'),'Holding design/sample source is not the certified prepared state')
  zi_assert(identical(as.character(A$roles),zi_roles),'Frozen category coding mismatch')
  zi_assert(length(A$wallets)==642&&!anyDuplicated(A$wallets)&&length(A$wallet_roles)==642,'Frozen 642-wallet roster invalid')
  zi_assert(identical(names(A$wallet_roles),A$wallets),'Wallet-role vector is not aligned with frozen roster')
  zi_assert(all(A$wallet_roles%in%zi_roles)&&A$seed==20260908,'Frozen bootstrap roles or seed mismatch')
  zi_assert(identical(zi_draws(A$wallets,A$wallet_roles,A$seed),A$multiplicities),'Historical 500 sample multiplicities do not reproduce')
  zi_assert(length(A$sp4$knots)==3&&length(A$sp4$boundary)==2&&all(is.finite(unlist(A$sp4))),'Frozen four-df spline invalid')
  D<-as.data.frame(A$cells,stringsAsFactors=FALSE)
  required<-c('rule','wallet','symbol','week','zero_dollars','nonzero_dollars','eligible_dollars','recorded_inflow_dollars')
  zi_assert(all(required%in%names(D)),'Cell fields incomplete')
  zi_assert(is.character(D$wallet)&&is.character(D$symbol)&&all(D$wallet%in%A$wallets)&&all(D$symbol%in%A$tokens),'Cell wallet/token coding mismatch')
  zi_assert(setequal(unique(D$rule),c('FIFO_BASE','OLDER_TX')),'Both accounting rules required')
  for(n in c('week','zero_dollars','nonzero_dollars','eligible_dollars','recorded_inflow_dollars')){
    zi_assert(is.numeric(D[[n]])&&all(is.finite(D[[n]])),paste('Invalid numeric cell field',n))}
  zi_assert(all(D$week==floor(D$week))&&all(D$zero_dollars>=0&D$nonzero_dollars>=0&D$recorded_inflow_dollars>=0),'Invalid amounts or arrival weeks')
  zi_assert(all(abs(D$eligible_dollars-D$zero_dollars-D$nonzero_dollars)<=1e-10*pmax(1,D$eligible_dollars)),'Eligible amount is not explicit Z+N')
  zi_assert(all(D$eligible_dollars>=0),'Negative eligible cell')
  zi_assert(!anyDuplicated(D[c('rule','wallet','symbol','week')]),'Duplicate wallet-token-week cells')
  D$role<-A$wallet_roles[match(D$wallet,A$wallets)]
  # Differences between rule-specific eligible populations stay visible rather than
  # forcing either accounting result into the other rule's denominator.
  audit<-aggregate(D[c('zero_dollars','nonzero_dollars','eligible_dollars','recorded_inflow_dollars')],D[c('rule','role')],sum)
  P<-list(cells=D[D$eligible_dollars>0,],zero_eligible_audit=D[D$eligible_dollars==0,],roles=A$roles,tokens=A$tokens,sp4=A$sp4,wallets=A$wallets,wallet_roles=A$wallet_roles,
    multiplicities=A$multiplicities,seed=as.integer(A$seed),inputs=M,aggregation_inputs=A$inputs,
    aggregation_code_md5=A$code_md5,aggregation_metadata=A[setdiff(names(A),c(needed))],code_md5=zi_code(),
    policy=list(response='arrival-block departure',denominator='eligible dated inflow aligned with holding-time analysis',
      standardization='resampled pooled token/arrival-week eligible-dollar distribution',
      finite_model='category + token + frozen natural cubic arrival-week spline (4 df)',
      pure_tokens='extended MLE at zero/one, all eligible dollar weights retained',
      pure_categories='extended MLE at zero/one, all eligible reference dollars retained; unsupported opposing token/category boundaries fail closed',
      separation='full-rank mixed rows or computational LP certificate; fail closed otherwise',
      interval='95% pointwise percentile category levels; separate 15-pair sup-t family per accounting rule',
      bootstrap='500 original category-stratified whole-wallet samples, no replacements or discarded draws',
      weekly_encoding='epsilon recoding does not enter this holding-time model; reuse each rule fit for both weekly versions'))
  dir.create(out,recursive=TRUE,showWarnings=FALSE);zi_save(P,file.path(out,'prepared.rds'))
  zi_manifest(out,'prepared.rds','prepare_manifest.csv');zi_write_csv(audit,file.path(out,'input_totals.csv'))
  zi_write_csv(data.frame(wallet=A$wallets,role=A$wallet_roles),file.path(out,'wallet_roster.csv'))
  writeLines(capture.output(sessionInfo()),file.path(out,'prepare_sessionInfo.txt'))
  cat('PREPARED_MD5=',zi_md5(file.path(out,'prepared.rds')),'\n',sep='')
}
zi_load<-function(out){
  F<-file.path(out,'prepared.rds');M<-zi_csv(file.path(out,'prepare_manifest.csv'))
  zi_assert(nrow(M)==1&&M$file=='prepared.rds'&&M$md5==zi_md5(F),'Prepared-state manifest mismatch')
  P<-readRDS(F);zi_assert(identical(P$code_md5,zi_code()),'Model source changed since preparation')
  zi_assert(identical(zi_md5(P$inputs$path),P$inputs$md5),'Aggregation input changed since preparation')
  P$prepared_md5<-zi_md5(F);P
}
zi_rule<-function(rule)zi_assert(length(rule)==1&&rule%in%c('FIFO_BASE','OLDER_TX'),'Unknown accounting rule')
zi_check_result<-function(x,P,rule,r){
  m<-if(r==0)rep(1L,length(P$wallets))else P$multiplicities[,r]
  zi_assert(isTRUE(x$ok)&&identical(x$r,as.integer(r))&&identical(x$rule,rule),'Wrong or unsuccessful result')
  zi_assert(identical(x$code_md5,P$code_md5)&&identical(x$input_md5,zi_input_proof(P))&&
    identical(x$prepared_md5,P$prepared_md5),'Result provenance mismatch')
  zi_assert(identical(x$multiplicities,m)&&identical(x$seed,if(r==0)NA_integer_ else as.integer(P$seed+r)),
    'Result sample identity mismatch')
  zi_assert(identical(names(x$shares),P$roles)&&all(is.finite(x$shares)&x$shares>=0&x$shares<=1),'Incomplete category predictions')
  invisible(TRUE)
}
zi_run_one<-function(P,out,rule,r){
  zi_rule(rule);zi_assert(r%in%0:500,'Invalid draw ID')
  dest<-if(r==0)file.path(out,rule,'point.rds')else file.path(out,rule,'reps',sprintf('rep_%05d.rds',r))
  if(file.exists(dest)){zi_check_result(readRDS(dest),P,rule,r);cat('RESUMED',rule,r,'\n');return(invisible(NULL))}
  m<-if(r==0)rep(1L,length(P$wallets))else P$multiplicities[,r]
  proof<-list(r=as.integer(r),rule=rule,seed=if(r==0)NA_integer_ else as.integer(P$seed+r),
    multiplicities=m,code_md5=P$code_md5,input_md5=zi_input_proof(P),prepared_md5=P$prepared_md5)
  start<-proc.time()[['elapsed']]
  fit<-tryCatch(zi_fit(P$cells[P$cells$rule==rule,],m,P$wallets,P$roles,P$tokens,P$sp4),error=function(e)e)
  if(inherits(fit,'error')){
    failure<-c(proof,list(ok=FALSE,why=conditionMessage(fit),seconds=proc.time()[['elapsed']]-start))
    failed<-paste0(dest,'.failure-',Sys.getpid(),'.rds');zi_save(failure,failed)
    stop('Fit failed ',rule,' draw ',r,': ',conditionMessage(fit),call.=FALSE)}
  x<-c(proof,fit,list(seconds=proc.time()[['elapsed']]-start));zi_check_result(x,P,rule,r);zi_save(x,dest)
  cat('ACCEPTED',rule,r,'seconds',x$seconds,'\n')
}
zi_merge<-function(P,out,rule){
  zi_rule(rule);source_dir<-file.path(out,rule);result_dir<-file.path(source_dir,'results')
  zi_assert(!file.exists(file.path(result_dir,'COMPLETE')),'Completed merge already exists')
  files<-c('point.rds',file.path('reps',sprintf('rep_%05d.rds',1:500)))
  zi_assert(all(file.exists(file.path(source_dir,files))),'All prescribed 500 draws and point required')
  fits<-lapply(seq_along(files),function(i){x<-readRDS(file.path(source_dir,files[i]));zi_check_result(x,P,rule,i-1L);x})
  point<-fits[[1]];draws<-t(vapply(fits[-1],function(x)unname(x$shares[zi_source]),numeric(6)))
  colnames(draws)<-zi_display;phat<-unname(point$shares[zi_source]);pair<-zi_pairwise(phat,draws)
  dir.create(result_dir,recursive=TRUE,showWarnings=FALSE)
  probs<-data.frame(category=zi_display,estimate=100*phat,
    lower=100*apply(draws,2,quantile,probs=.025,type=7),upper=100*apply(draws,2,quantile,probs=.975,type=7),
    quantity='common-standardized immediate-departure probability (%)',coverage='pointwise 95%',draws=500)
  zi_write_csv(probs,file.path(result_dir,'standardized_probabilities.csv'))
  zi_write_csv(data.frame(r=1:500,seed=P$seed+1:500,draws,check.names=FALSE),file.path(result_dir,'standardized_draws.csv'))
  zi_write_csv(pair$pairs,file.path(result_dir,'all_pairwise.csv'));zi_write_csv(pair$bridge,file.path(result_dir,'bridge_contrasts.csv'))
  cal<-do.call(rbind,lapply(fits,function(x)cbind(r=x$r,x$calibration)))
  overlap<-do.call(rbind,lapply(fits,function(x)cbind(r=x$r,x$overlap)))
  coeff<-do.call(rbind,lapply(fits,function(x)data.frame(r=x$r,term=names(x$coef),coefficient=unname(x$coef),
    finite_category_reference=x$finite_category_reference,finite_token_reference=x$finite_token_reference)))
  boundary<-do.call(rbind,lapply(fits,function(x)data.frame(r=x$r,pure_zero_tokens=paste(x$pure_zero_tokens,collapse=';'),
    pure_one_tokens=paste(x$pure_one_tokens,collapse=';'),absent_tokens=paste(x$absent_tokens,collapse=';'),
    pure_token_fraction=x$diagnostics$pure_token_fraction,
    pure_zero_categories=paste(x$pure_zero_categories,collapse=';'),pure_one_categories=paste(x$pure_one_categories,collapse=';'),
    pure_category_fraction=x$diagnostics$pure_category_fraction)))
  diagnostics<-do.call(rbind,lapply(fits,function(x)data.frame(r=x$r,seconds=x$seconds,
    gradient=x$fit$gradient,scaled_gradient=x$fit$scaled_gradient,newton_correction=x$fit$newton_correction,
    hessian_min_eigen=x$fit$hessian_min_eigen,hessian_rcond=x$fit$hessian_rcond,
    optimizer_code=x$fit$optimizer_code,independent_coefficient_gap=x$independent_coefficient_gap,
    independent_objective_gap=x$independent_objective_gap,separation_method=x$separation$method,
    separation_objective=x$separation$objective,max_calibration_error=max(abs(x$calibration$observed-x$calibration$fitted)),
    total_eligible_dollars=x$diagnostics$total_dollars,zero_dollars=x$diagnostics$zero_dollars,
    nonzero_dollars=x$diagnostics$nonzero_dollars)))
  zi_write_csv(cal,file.path(result_dir,'actual_category_calibration.csv'))
  zi_write_csv(overlap,file.path(result_dir,'standardization_overlap.csv'))
  zi_write_csv(coeff,file.path(result_dir,'finite_coefficients_diagnostic.csv'))
  zi_write_csv(boundary,file.path(result_dir,'boundary_token_diagnostic.csv'))
  zi_write_csv(diagnostics,file.path(result_dir,'fit_diagnostics.csv'))
  zi_write_csv(data.frame(file=files,md5=zi_md5(file.path(source_dir,files))),file.path(result_dir,'source_draw_manifest.csv'))
  zi_save(list(point=point,draws=draws,ids=1:500,source_md5=zi_md5(file.path(source_dir,files)),
    pairwise=pair,multiplicities=P$multiplicities,prepared_md5=P$prepared_md5,code_md5=P$code_md5,
    input_md5=zi_input_proof(P),rule=rule),file.path(result_dir,'immediate_boot.rds'))
  zi_assert(requireNamespace('jsonlite',quietly=TRUE),'jsonlite required for compact inference export')
  obj<-list(metric='same_block',scale='probability',categories=zi_display,ids=1:500,point=phat,draws=draws,
    estimand='common-standardized fitted immediate-departure probability',estimand_status='model fitted standardized probability',accounting_rule=rule,
    sources=list(list(path=normalizePath(file.path(out,'prepared.rds'),winslash='/'),md5=P$prepared_md5)),
    model='dollar-weighted logistic category + token + frozen 4-df arrival-week spline',
    provenance=list(prepared_md5=P$prepared_md5,input_md5=as.list(zi_input_proof(P)),code_md5=as.list(P$code_md5),seed=P$seed),
    note='This modeled zero component replaces the observed same-block shares only in explicitly updated result bundles.')
  jsonlite::write_json(obj,file.path(result_dir,'same_block_fitted.json'),pretty=TRUE,auto_unbox=TRUE,digits=NA)
  jsonlite::write_json(list(rule=rule,prepared_md5=P$prepared_md5,inputs=P$inputs,code_md5=as.list(P$code_md5),
    policy=P$policy,n_draws=500,seed=P$seed,category_order=zi_display,pairwise_critical=pair$critical,
    lpSolve_version=as.character(utils::packageVersion('lpSolve'))),file.path(result_dir,'provenance.json'),pretty=TRUE,auto_unbox=TRUE,digits=NA)
  writeLines(capture.output(sessionInfo()),file.path(result_dir,'sessionInfo.txt'))
  names_out<-sort(list.files(result_dir));zi_manifest(result_dir,names_out)
  writeLines(c('COMPLETE',paste0('manifest_md5=',zi_md5(file.path(result_dir,'output_manifest.csv')))),file.path(result_dir,'COMPLETE'))
  cat('COMPLETE',rule,'manifest',zi_md5(file.path(result_dir,'output_manifest.csv')),'\n')
}
args<-commandArgs(TRUE)
zi_assert(length(args)>=1,'Usage: worker.R prepare MANIFEST OUT | point OUT RULE | bootstrap OUT RULE START END | merge OUT RULE')
mode<-args[1]
if(mode=='prepare'){
  zi_assert(length(args)==3,'prepare requires MANIFEST OUT');zi_prepare(args[2],args[3])
}else{
  zi_assert(mode%in%c('point','bootstrap','merge'),'Unknown mode')
  zi_assert(length(args)==if(mode=='bootstrap')5L else 3L,'Wrong number of arguments')
  out<-args[2];rule<-args[3];zi_rule(rule);P<-zi_load(out)
  if(mode=='point')zi_run_one(P,out,rule,0L)
  if(mode=='bootstrap'){
    bounds<-suppressWarnings(as.numeric(args[4:5]));zi_assert(all(is.finite(bounds))&&all(bounds==floor(bounds))&&bounds[1]>=1&&bounds[2]<=500&&bounds[1]<=bounds[2],'Invalid draw range')
    lower<-as.integer(bounds[1]);upper<-as.integer(bounds[2])
    zi_check_result(readRDS(file.path(out,rule,'point.rds')),P,rule,0L)
    for(r in seq.int(lower,upper))zi_run_one(P,out,rule,r)
  }
  if(mode=='merge')zi_merge(P,out,rule)
}
