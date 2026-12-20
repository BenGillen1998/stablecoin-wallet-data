#!/usr/bin/env Rscript
z<-grep('^--file=',commandArgs(FALSE),value=TRUE)
source(file.path(dirname(normalizePath(sub('^--file=','',z[1]))),'common.R'))
a<-commandArgs(TRUE);if(length(a)!=1)stop('Usage: Rscript merge.R OUTPUT_DIRECTORY')
OUT<-normalizePath(a[1],mustWork=TRUE);P<-tf_load(OUT);S<-P$S
DEST<-file.path(OUT,'results')
if(dir.exists(DEST)&&length(list.files(DEST)))stop('Results already exist; refusing overwrite')
files<-file.path(OUT,'reps',sprintf('rep_%05d.rds',1:500))
tf_gate('all 500 prescribed results exist',all(file.exists(files)))
RR<-lapply(files,readRDS);names(RR)<-as.character(1:500)
for(i in 1:500){x<-RR[[i]]
 tf_gate(paste('accepted draw and exact provenance',i),isTRUE(x$ok)&&identical(x$r,as.integer(i))&&
   identical(x$seed,as.integer(P$ref$seed+i))&&identical(x$code_md5,P$code_md5)&&
   identical(x$input_md5,setNames(P$inputs$md5,P$inputs$name))&&
   identical(x$multiplicities,P$multiplicities[,i]))
}
dir.create(DEST,recursive=TRUE,showWarnings=FALSE)
csv<-function(x,n)write.csv(x,file.path(DEST,paste0(n,'.csv')),row.names=FALSE,na='NA')
q<-function(v){tf_gate('finite values for reported interval',length(v)==500&&all(is.finite(v)))
  unname(quantile(v,c(.025,.975),type=7))}
interval<-function(estimate,get){ci<-q(vapply(RR,get,0));c(estimate=unname(estimate),pct_lo=ci[1],pct_hi=ci[2])}
point<-P$point;D<-P$point_predictions;groups<-names(D$pi)
beta<-function(x,g)if(g==REF_ROLE)0 else unname(x[paste0('role:',g)])
coefs<-do.call(rbind,lapply(names(point$coef),function(k){v<-vapply(RR,function(x)x$coef[[k]],0)
  # Nuisance coefficients absent in a resample remain explicitly missing; no silent dropping.
  ci<-if(all(is.finite(v)))q(v)else c(NA_real_,NA_real_)
  data.frame(term=k,estimate=point$coef[[k]],pct_lo=ci[1],pct_hi=ci[2],n_estimable=sum(is.finite(v)))}))
csv(coefs,'aft_coefficients')
role<-do.call(rbind,lapply(S$roles[-1],function(g){cbind(data.frame(model='lognormal (primary)',role=g),
 as.data.frame(as.list(interval(exp(beta(point$coef,g)),function(x)exp(beta(x$coef,g))))))}))
names(role)[names(role)=='estimate']<-'time_ratio';csv(role,'aft_role_ratios')
bridge<-do.call(rbind,lapply(setdiff(S$roles,'Bridge'),function(g){
  a<-interval(exp(beta(point$coef,g)-beta(point$coef,'Bridge')),
     function(x)exp(beta(x$coef,g)-beta(x$coef,'Bridge')))
  b<-interval(100*(D$pi[g]-D$pi['Bridge']),function(x)100*(x$pi[g]-x$pi['Bridge']))
  rbind(cbind(data.frame(role=g,quantity='median positive-duration ratio to Bridge'),as.data.frame(as.list(a))),
    cbind(data.frame(role=g,quantity='same-block share difference from Bridge, percentage points'),as.data.frame(as.list(b))))
}))
csv(bridge,'category_vs_bridge_pointwise')
pi<-do.call(rbind,lapply(groups,function(g)cbind(data.frame(role=g),
 as.data.frame(as.list(interval(D$pi[g],function(x)x$pi[g]))))))
csv(pi,'same_block_shares')
curves<-do.call(rbind,lapply(groups,function(g)do.call(rbind,lapply(seq_along(H_SEC),function(j){
  ii<-interval(D$implied[g,j],function(x)x$implied[g,j]);dd<-interval(D$d_aft[g,j],function(x)x$d_aft[g,j])
  aa<-interval(D$d_adopted[g,j],function(x)x$d_adopted[g,j])
  data.frame(curve='horizon',group=g,x=H_SEC[j]/3600,x_unit='hours',
    implied=ii[1],implied_lo=ii[2],implied_hi=ii[3],descriptive=dd[1],
    descriptive_lo=dd[2],descriptive_hi=dd[3],descriptive_adopted=aa[1],
    descriptive_adopted_lo=aa[2],descriptive_adopted_hi=aa[3],week_start=NA_character_)
}))))
cal<-do.call(rbind,lapply(seq_along(P$ref$cal_weeks),function(j){
  ci<-interval(D$cal[j],function(x)x$cal[j]);wk<-P$ref$cal_weeks[j]
  data.frame(curve='calendar_reference_median_hours',group=REF_ROLE,x=wk,
    x_unit='week index from 2019-12-30',implied=ci[1],implied_lo=ci[2],implied_hi=ci[3],
    descriptive=NA,descriptive_lo=NA,descriptive_hi=NA,descriptive_adopted=NA,
    descriptive_adopted_lo=NA,descriptive_adopted_hi=NA,
    week_start=as.character(as.Date('2019-12-30')+7*wk))}))
csv(rbind(curves,cal),'aft_curve')
csv(curves[curves$x==24,],'aft_shares_24h')
headline<-rbind(
 cbind(data.frame(metric='pi_arrival_block_ALL'),as.data.frame(as.list(interval(D$pi['ALL'],function(x)x$pi['ALL'])))),
 cbind(data.frame(metric='sigma_lognormal'),as.data.frame(as.list(interval(point$sigma,function(x)x$sigma)))),
 cbind(data.frame(metric='reference_median_holding_hours'),as.data.frame(as.list(interval(D$ref_median,function(x)x$ref_median)))),
 cbind(data.frame(metric='reference_median_holding_hours_largest_token'),as.data.frame(as.list(interval(D$ref_median_alt,function(x)x$ref_median_alt)))))
for(nm in names(HEADLINE_H)){
 j<-match(HEADLINE_H[[nm]],H_SEC/3600)
 prefixes<-c(implied='implied_share_out_',d_aft='descriptive_share_out_',d_adopted='descriptive_share_out_adopted_')
 for(k in c('implied','d_aft','d_adopted'))headline<-rbind(headline,cbind(
   data.frame(metric=paste0(prefixes[[k]],nm)),as.data.frame(as.list(interval(D[[k]]['ALL',j],function(x)x[[k]]['ALL',j])))))
}
headline$note<-'pointwise 95% percentile; 500 paired wallets-within-category draws'
counts<-data.frame(metric=c('wallets_resampled','wallets_with_fit_pieces','fit_pieces','fit_dollars',
  'censored_share_of_fit_dollars','total_noninitial_inflow'),
 estimate=c(length(S$wallets),length(unique(c(S$E$wallet,S$C$wallet))),S$npieces,
   sum(S$E$W)+sum(S$C$V),sum(S$C$V)/(sum(S$E$W)+sum(S$C$V)),sum(S$WA$eligible+S$WA$anomalous)),
 pct_lo=NA_real_,pct_hi=NA_real_,note='counts')
headline<-rbind(counts,headline)
csv(headline,'aft_headline')
wy<-S$wy;wy$role<-S$WA$role[match(wy$wallet,S$wallets)];wy<-wy[!is.na(wy$role),]
wy$yr<-as.character(wy$yr)
roll<-function(d){e<-sum(d$eligible,na.rm=TRUE);data.frame(eligible=e,atomic=sum(d$atomic,na.rm=TRUE),
 same_tx=sum(d$same_tx,na.rm=TRUE),unknown=sum(d$block_unknown,na.rm=TRUE))}
py<-rbind(
 do.call(rbind,lapply(split(wy,list(wy$role,wy$yr),drop=TRUE),function(d)cbind(role=d$role[1],yr=d$yr[1],roll(d)))),
 do.call(rbind,lapply(split(wy,wy$role),function(d)cbind(role=d$role[1],yr='all',roll(d)))),
 do.call(rbind,lapply(split(wy,wy$yr),function(d)cbind(role='ALL',yr=d$yr[1],roll(d)))),
 cbind(role='ALL',yr='all',roll(wy)))
py$pi<-py$atomic/py$eligible;py$same_tx_share<-py$same_tx/py$eligible;csv(py,'aft_pi_role_year')
diagnostics<-do.call(rbind,lapply(RR,function(x)data.frame(draw_id=x$r,seed=x$seed,seconds=x$seconds,
 max_gradient=x$max_grad,attempts=length(x$attempts),dropped=paste(x$dropped,collapse=';'),
 censored_set_aside_normalized=x$screen$censored_set_aside)))
csv(diagnostics,'bootstrap_diagnostics')
# Keep the numerical scale/schema consumed by existing comparison/export tools.
boot<-c(list(results=RR,failures=list(),failed=integer(),replacements=integer(),n_ok=500L,B=500L),P$ref,
 list(full=list(main=point,int=NULL),wallets=S$wallets,wallet_roles=S$WA$role,
  multiplicities=P$multiplicities,code_md5=P$code_md5,input_md5=setNames(P$inputs$md5,P$inputs$name),
  accounting_rule='same-transaction matching, then FIFO (OLDER_TX)',
  note='Only current-paper primary model refitted; unused role-by-calendar interaction omitted.'))
tf_save(boot,file.path(DEST,'aft_boot.rds'))
writeLines(c('Same-transaction matching followed by FIFO; arrival/departure timestamps at block resolution.',
 'All 500 historical within-category whole-wallet draws retained. No replacements or omitted failures.',
 'Intervals are pointwise 95% type-7 percentile intervals; no simultaneous/p-value claims made here.',
 'Reference token USDC and reference week, spline knots, boundaries, roles, and token coding are frozen from corrected previous-primary fit.',
 'Same-block shares and implied departure probabilities use eligible inflow. Descriptive-adopted shares include excluded inflow in the denominator.',
 'Nuisance terms missing in any draw have no interval in aft_coefficients.csv; all category contrasts remain estimable.',
 'The three-part weekly model and event fits are independent of this accounting change.'),file.path(DEST,'interpretation.txt'))
fs<-list.files(DEST,full.names=TRUE)
write.csv(data.frame(file=basename(fs),md5=tf_hash(fs)),file.path(DEST,'output_manifest.csv'),row.names=FALSE)
cat('MERGE COMPLETE: all 500 prescribed draws accepted.\n')
