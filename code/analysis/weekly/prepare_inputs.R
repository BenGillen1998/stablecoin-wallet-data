#!/usr/bin/env Rscript
# Pure panel transformation, with original data kept intact.
raw_panel <- function(H) {
  for(a in c('E','S')) {
    active <- H[[paste0('H_',a)]] == 1L
    cols <- if(a=='E') c('eth_in_usd','eth_out_usd') else c('sc_in_usd','sc_out_usd')
    A <- H[[paste0('A_',a)]]
    computed <- rep(NA_real_, nrow(H))
    computed[active] <- (H[[cols[1]]][active]-H[[cols[2]]][active])/A[active]
    signed <- H[[paste0('I_',a)]]
    stopifnot(all(is.na(signed[!active])), all(is.finite(signed[active])),
              max(abs(signed[active]-computed[active])) < 1e-12)
    raw <- if(a=='S') H$M_S_raw else abs(signed)
    stopifnot(all(is.na(raw[!active])), all(is.finite(raw[active])),
              all(raw[active]>=0 & raw[active]<=1),
              max(abs(raw[active]-abs(computed[active]))) < 1e-12)
    H[[paste0('M_',a)]] <- raw
    # Direction remains unused; keep this legacy derived field internally consistent.
    D <- rep(NA_integer_,nrow(H)); k<-active & !is.na(raw) & raw>0
    D[k] <- as.integer(signed[k]>0)
    H[[paste0('D_',a)]] <- D
  }
  H$balanced_S <- as.integer(H$H_S==1L & !is.na(H$M_S) & H$M_S==0)
  attr(H,'eps') <- 0
  attr(H,'balance_rule') <- 'Raw post-$1-filter absolute net-flow / total-flow ratio; exact zero only; no recoding'
  attr(H,'balance_cells_md5') <- NULL
  attr(H,'panel_md5') <- NULL
  H
}

main <- function() {
  a<-commandArgs(TRUE); stopifnot(length(a)==2L)
  src<-a[1]; out<-a[2]
  stopifnot(unname(tools::md5sum(src))=='236ea13b4c61f2e79a12fbdc7f5b6a11')
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  dest<-file.path(out,'hier_panel.rds'); stopifnot(!file.exists(dest))
  H0<-readRDS(src); H<-raw_panel(H0)
  changed<-c('M_S','M_E','D_S','D_E','balanced_S')
  checks<-data.frame(column=setdiff(names(H0),changed),identical=vapply(setdiff(names(H0),changed),function(n) identical(H0[[n]],H[[n]]),TRUE))
  stopifnot(all(checks$identical),identical(names(H),names(H0)),nrow(H)==122511L,
            sum(H$H_S)==49617L,length(unique(H$base))==1000L,length(unique(H$wallet_episode))==1163L)
  I<-H$M_S[H$H_S==1L]
  stopifnot(sum(I==0)==4427L,sum(I==1)==4514L,sum(I>0 & I<1)==40676L,sum(I<.1)==34811L)
  write.csv(checks,file.path(out,'unchanged_columns.csv'),row.names=FALSE)
  groups<-c(levels(H$role),'All')
  sums<-do.call(rbind,lapply(c('E','S'),function(asset) do.call(rbind,lapply(groups,function(g) {
    k<-H[[paste0('H_',asset)]]==1L & (g=='All' | as.character(H$role)==g)
    x<-H[[paste0('M_',asset)]][k]; old<-H0[[paste0('M_',asset)]][k]
    data.frame(asset=asset,category=g,n=length(x),raw_zero=sum(x==0),old_zero=sum(old==0),
               raw_one=sum(x==1),old_one=sum(old==1),raw_mean=mean(x),old_mean=mean(old),
               raw_median=median(x),old_median=median(old),raw_lt05=mean(x<.05),old_lt05=mean(old<.05),
               raw_lt10=mean(x<.1),old_lt10=mean(old<.1),raw_lt20=mean(x<.2),old_lt20=mean(old<.2))
  }))))
  write.csv(sums,file.path(out,'observed_comparison.csv'),row.names=FALSE)
  attr(H,'recoding_removal_provenance')<-list(source=src,source_md5=unname(tools::md5sum(src)),changed_columns=changed,date='2026-11-23')
  saveRDS(H,dest)
  write.csv(data.frame(name=c('baseline_panel','raw_panel'),path=c(src,dest),md5=unname(tools::md5sum(c(src,dest)))),file.path(out,'input_manifest.csv'),row.names=FALSE)
  writeLines(c(paste('raw panel MD5',unname(tools::md5sum(dest))),paste('columns changed',paste(changed,collapse=', ')),'Rows, sample, predictors and all other columns unchanged.'),file.path(out,'PREFLIGHT_COMPLETE'))
  print(sums[sums$asset=='S',]); cat('PREPARE_COMPLETE\n')
}
if(sys.nframe()==0L) main()
