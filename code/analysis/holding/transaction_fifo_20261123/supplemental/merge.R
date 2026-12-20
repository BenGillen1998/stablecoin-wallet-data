#!/usr/bin/env Rscript
z<-grep('^--file=',commandArgs(FALSE),value=TRUE)
source(file.path(dirname(normalizePath(sub('^--file=','',z[1]))),'common.R'))
a<-commandArgs(TRUE)
if(length(a)!=4)stop('Usage: Rscript merge.R PREPARED_DIR family|deletion WORKER_ROOT NEW_OUTPUT')
Q<-su_load(a[1]);mode<-a[2];su_gate('merge mode',mode%in%c('family','deletion'));N<-if(mode=='family')2000L else 500L
Q$prepared_md5<-su_hash(file.path(a[1],'supplemental.rds'));OUT<-su_out(a[4]);terms<-paste0('role:',STABILITY_ROLES)
files<-file.path(a[3],mode,sprintf('rep_%04d.rds',seq_len(N)))
su_gate('every prescribed draw, no extra or missing IDs',all(file.exists(files))&&
  identical(sort(list.files(file.path(a[3],mode),pattern='^rep_.*[.]rds$')),sort(basename(files))))
rows<-list();draws<-list();diag<-list()
for(r in seq_len(N)){x<-readRDS(files[r]);m<-if(mode=='family')su_m(Q$P$S,r,20261104) else Q$P$multiplicities[,as.character(r)]
  su_gate(paste('provenance and multiplicity',r),x$id==r&&x$mode==mode&&x$prepared_md5==Q$prepared_md5&&
    x$primary_md5==Q$primary_md5&&identical(x$code_md5,Q$code_md5)&&identical(as.integer(x$multiplicities),as.integer(m)))
  su_gate(paste('all fits accepted',r),isTRUE(x$ok))
  if(mode=='family'){
    su_gate(paste('numerical fit gates',r),all(vapply(x$fits,su_accept,TRUE)))
    rows[[r]]<-draw_rows_cu(x,r,20261104+r)
    diag[[r]]<-data.frame(replicate=r,censored_set_aside_fraction=x$fits$baseline$screen$censored_set_aside %||% NA_real_,
      dropped=paste(x$fits$baseline$dropped,collapse='|'))
  } else {
    su_gate(paste('both deletion arms accepted',r),all(vapply(x$fits,function(z)su_accept(z$before)&&su_accept(z$after),TRUE)))
    rows[[r]]<-do.call(rbind,lapply(names(x$fits),function(n){f<-x$fits[[n]]
      data.frame(replicate=r,target=n,category=STABILITY_ROLES,before=unname(f$before$coef[terms]),
        after=unname(f$after$coef[terms]),difference=unname(f$after$coef[terms]-f$before$coef[terms]))}))
  }
}
all<-do.call(rbind,rows);write.csv(all,file.path(OUT,'draw_metrics.csv'),row.names=FALSE)
if(mode=='family'){
  write.csv(draw_rows_cu(Q$point,0,20261104),file.path(OUT,'point_metrics.csv'),row.names=FALSE)
  write.csv(do.call(rbind,diag),file.path(OUT,'screening_by_draw.csv'),row.names=FALSE)
  writeLines(c('all_draws_valid TRUE','failed_fits 0','draws 2000'),file.path(OUT,'merge_status.txt'))
} else {
  pct<-function(x)unname(quantile(x,c(.025,.975),type=7))
  tab<-do.call(rbind,lapply(names(Q$targets),function(n)do.call(rbind,lapply(seq_along(terms),function(k){
    d<-all[all$target==n&all$category==STABILITY_ROLES[k],];ci<-pct(d$after);di<-pct(d$difference)
    b<-Q$P$point$coef[terms[k]];f<-Q$deletion_points[[n]]$coef[terms[k]]
    data.frame(target=n,category=STABILITY_ROLES[k],beta=f,lower_beta=ci[1],upper_beta=ci[2],
      ratio_before=exp(b),ratio_after=exp(f),lower_ratio=exp(ci[1]),upper_ratio=exp(ci[2]),
      paired_beta_change=f-b,lower_change=di[1],upper_change=di[2],replicates=500)}))))
  write.csv(tab,file.path(OUT,'deletion_intervals.csv'),row.names=FALSE)
}
write.csv(data.frame(id=seq_len(N),path=files,md5=su_hash(files)),file.path(OUT,'source_manifest.csv'),row.names=FALSE)
saveRDS(list(mode=mode,code_md5=Q$code_md5,primary_md5=Q$primary_md5,prepared_md5=Q$prepared_md5),file.path(OUT,'provenance.rds'))
cat('STRICT MERGE COMPLETE\n')
