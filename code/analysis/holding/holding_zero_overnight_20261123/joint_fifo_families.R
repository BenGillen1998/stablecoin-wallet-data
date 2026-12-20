#!/usr/bin/env Rscript
# Release portability: locate the lane path helper; no statistical settings change.
.sc_here <- local({z <- grep("^--file=", commandArgs(FALSE), value=TRUE); if(length(z)) dirname(normalizePath(sub("^--file=", "", z[1]), winslash="/")) else getwd()})
while(!file.exists(file.path(.sc_here,"paths.R")) && dirname(.sc_here)!=.sc_here) .sc_here <- dirname(.sc_here)
source(file.path(.sc_here,"paths.R"))
# Row-level hurdle mixtures, with explicit bounds for non-estimable AFT nuisance terms.
args<-commandArgs(TRUE);stopifnot(length(args)==1);OUT<-args[1]
if(dir.exists(OUT)&&length(list.files(OUT)))stop('Refusing nonempty output')
dir.create(OUT,recursive=TRUE,showWarnings=FALSE)
M<-sc_path('data','')
J<-sc_path('code','')
hash<-function(f)unname(tools::md5sum(f))
gate<-function(x,s){if(!isTRUE(x))stop(s);cat('PASS',s,'\n')}
paths<-c(zero_prepared=paste0(M,'/immediate_departure_20261123/model_v2/prepared.rds'),
 holding_prepared=paste0(M,'/transaction_fifo_20261123/baseline/prepared.rds'),
 old_aft=paste0(M,'/reviewer_20261106/t04/gfix_ab/net/aft/aft_boot.rds'),
 new_aft=paste0(M,'/transaction_fifo_20261123/baseline/results/aft_boot.rds'),
 supplemental=paste0(M,'/corrected_update_20261107/p5/point/point_fits.rds'),
 zero_core=paste0(J,'/immediate_departure_20261123/model_v2/core.R'),
 aft_core=paste0(J,'/transaction_fifo_20261123/baseline/vendor/aft_lib.R'))
gate(hash(paths['zero_prepared'])=='63647b2c27f23ddbc64d3b3b3c302b30','zero prepared pin')
gate(hash(paths['holding_prepared'])=='4738f24d933c70bbd09e18bd625739b1','primary prepared pin')
gate(hash(paths['old_aft'])=='c44f184c94b767a144021f4400869458','original AFT pin')
gate(hash(paths['new_aft'])=='f09bfd2494af390ec33b09206a26c06b','new AFT pin')
gate(hash(paths['supplemental'])=='513b087b64c4b6b06baf313180543efb','supplemental prepared pin')
gate(hash(paths['zero_core'])=='4d84ba806339966b291d36bb7cfaa731','zero model source pin')
gate(hash(paths['aft_core'])=='38538a878629f0f190805b950da0d2c0','AFT numerical source pin')
source(paths['zero_core']);source(paths['aft_core'])
Z<-readRDS(paths['zero_prepared']);P<-readRDS(paths['holding_prepared']);Q<-readRDS(paths['supplemental'])
gate(identical(Z$multiplicities,P$multiplicities)&&identical(Z$wallets,P$S$wallets),'actual 642 by 500 multiplicities equal')
gate(identical(Z$roles,P$S$roles)&&identical(Z$tokens,P$S$tokens)&&identical(Z$sp4,P$S$sp4),'identical frozen designs')
gate(identical(Q$design$roles,Z$roles)&&identical(Q$design$tokens,Z$tokens)&&identical(Q$design$sp4,Z$sp4),'FIFO family design matches zero reference')
predict_zero<-function(f,d){p<-rep(NA_real_,nrow(d));p[d$symbol%in%f$pure_zero_tokens]<-0;p[d$symbol%in%f$pure_one_tokens]<-1
 p[d$role%in%f$pure_zero_categories]<-0;p[d$role%in%f$pure_one_categories]<-1
 k<-d$role%in%f$finite_categories & d$symbol%in%f$mixed_tokens
 if(any(k))p[k]<-plogis(drop(zi_design(d[k,,drop=FALSE],f$finite_categories,f$mixed_tokens,Z$sp4)%*%f$coef))
 gate(all(is.finite(p)&p>=0&p<=1),'zero predictions identified');p}
mix<-function(d,zf,af,hours,family){p<-predict_zero(zf,d);a<-d$Z+d$N;dd<-data.frame(role=d$role,token=d$symbol,week=d$week)
 X<-cell_design(dd,Z$roles,Z$tokens,Z$sp4);b<-af$coef
 gate(identical(colnames(X),names(b)),'positive coefficient names/order')
 missing<-!is.finite(b);unsupported<-if(any(missing))rowSums(abs(X[,missing,drop=FALSE]))>0 else rep(FALSE,nrow(d))
 bb<-b;bb[missing]<-0;lp<-drop(X%*%bb)
 out<-lapply(hours,function(h){fp<-if(h==0)rep(0,nrow(d))else cdf_family(h,lp,af$sigma,family)
   lo<-p+(1-p)*fp;hi<-lo;if(h>0){lo[unsupported]<-p[unsupported];hi[unsupported]<-1}
   do.call(rbind,lapply(c(Z$roles,'ALL'),function(g){k<-if(g=='ALL')rep(TRUE,nrow(d))else d$role==g
    den<-sum(a[k]);data.frame(group=g,hours=h,lower=sum(a[k]*lo[k])/den,upper=sum(a[k]*hi[k])/den,
      unidentifiable_nonzero_mass=sum(a[k&unsupported]*(1-p[k&unsupported]))/den,
      eligible_dollars=den,omitted_terms=paste(names(b)[missing],collapse=';'))}))})
 do.call(rbind,out)}
drawout<-list();curveout<-list();diag<-list();sources<-list();idx<-0L
for(rule in 'FIFO_BASE'){
 B<-readRDS(paths[if(rule=='FIFO_BASE')'old_aft' else 'new_aft'])
 gate(B$seed==20260908&&B$B==500&&B$n_ok==500&&length(B$failed)==0,'all original AFT draws retained')
 d0<-Z$cells[Z$cells$rule==rule,];base<-paste0(M,'/immediate_departure_20261123/model_v2/',rule)
 sm<-read.csv(file.path(base,'results/source_draw_manifest.csv'),colClasses='character')
 gate(nrow(sm)==501&&identical(hash(file.path(base,sm$file)),sm$md5),'all zero fits match accepted merge')
 for(r in 0L){m<-if(r==0)rep(1L,642)else Z$multiplicities[,r]
  zf<-readRDS(file.path(base,sm$file[r+1]));af<-if(r==0)B$full$main else B$results[[r]]
  gate(isTRUE(zf$ok)&&identical(zf$r,as.integer(r))&&identical(zf$multiplicities,m)&&
    identical(zf$code_md5,Z$code_md5)&&zf$prepared_md5==hash(paths['zero_prepared']),'zero sample identity')
  if(r>0){gate(isTRUE(af$ok)&&af$r==r,'positive draw identity')
   if(!is.null(af$multiplicities))gate(identical(af$multiplicities,m),'positive actual sample identity')
   RNGkind('Mersenne-Twister','Inversion','Rejection');check<-draw_multiplicity(P$S,r,20260908)
   gate(identical(as.integer(check),as.integer(m)),'independent historical draw regeneration')}
  d<-zi_cell_data(d0,m,Z$wallets);v<-mix(d,zf,af,c(0,1,24,168),'lognormal')
  idx<-idx+1L;drawout[[idx]]<-cbind(rule=rule,draw=r,family='lognormal',v)
  if(r==0){hs<-c(0,10^seq(-3,5,length.out=129));curveout[[rule]]<-cbind(rule=rule,family='lognormal',mix(d,zf,af,hs,'lognormal'))
   if(rule=='FIFO_BASE')for(fam in c('loglogistic','weibull')){
    ff<-Q$fits[[fam]];gate(isTRUE(ff$ok),'family point accepted')
    idx<-idx+1L;drawout[[idx]]<-cbind(rule=rule,draw=0L,family=fam,mix(d,zf,ff,c(0,1,24,168),fam))
    curveout[[paste(rule,fam)]]<-cbind(rule=rule,family=fam,mix(d,zf,ff,hs,fam))}}
 }
 sources[[rule]]<-data.frame(rule=rule,path=file.path(base,sm$file),md5=sm$md5)
}
D<-do.call(rbind,drawout);write.csv(D,file.path(OUT,'joint_departure_draws.csv'),row.names=FALSE)
C<-do.call(rbind,curveout);C$survivor_lower<-1-C$upper;C$survivor_upper<-1-C$lower
write.csv(C,file.path(OUT,'joint_survivor_points.csv'),row.names=FALSE)
points<-D[D$draw==0,];intervals<-lapply(seq_len(nrow(points)),function(i){x<-points[i,];d<-D[D$draw>0&D$rule==x$rule&D$family==x$family&D$group==x$group&D$hours==x$hours,]
 x$estimate<-if(x$lower==x$upper)x$lower else NA_real_;x$ci_lower<-if(nrow(d))quantile(d$lower,.025,type=7,names=FALSE)else NA_real_
 x$ci_upper<-if(nrow(d))quantile(d$upper,.975,type=7,names=FALSE)else NA_real_
 x$draws<-nrow(d);x$max_draw_identification_width<-if(nrow(d))max(d$upper-d$lower)else NA_real_;x})
write.csv(do.call(rbind,intervals),file.path(OUT,'joint_departure_summary.csv'),row.names=FALSE)
write.csv(do.call(rbind,sources),file.path(OUT,'zero_draw_sources.csv'),row.names=FALSE)
write.csv(data.frame(name=names(paths),path=paths,md5=hash(paths)),file.path(OUT,'input_manifest.csv'),row.names=FALSE)
writeLines(c('Row-level mixtures use actual category/token/week eligible-dollar weights.',
 'FIFO_BASE family predictions are point-only; the separate accepted joint export retains paired lognormal bootstrap inference.',
 'Missing AFT nuisance effects are not set to zero for reported predictions. Their response contribution is bounded in [0,1].',
 'Where identification width is positive, summary CI endpoints envelope the percentile endpoints over all such bounded predictions.',
 'Positive-component conditional curves retain their existing separate interpretation.'),file.path(OUT,'interpretation.txt'))
files<-list.files(OUT);write.csv(data.frame(file=files,md5=hash(file.path(OUT,files))),file.path(OUT,'output_manifest.csv'),row.names=FALSE)
writeLines('COMPLETE',file.path(OUT,'COMPLETE'))
cat('JOINT EXPORT COMPLETE\n')
