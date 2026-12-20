#!/usr/bin/env Rscript
# Rscript raw_aggregation.R OUT
# Reuses durable, hash-pinned sufficient aggregates. No transfer extraction.
suppressMessages(library(data.table))
a<-commandArgs(TRUE);if(length(a)!=1L)stop("Use OUT")
HERE<-dirname(normalizePath(sub("^--file=","",grep("^--file=",commandArgs(),value=TRUE)[1]),winslash="/"))
source(file.path(HERE,"../checks/checks_common.R"));load_libs();OUT<-a[1];new_out(OUT)
raw<-load_raw();H<-raw$H
TOKEN<-Sys.getenv("NOEPS_TOKEN_WEEK",file.path(M,"corrected_update_20261107/p2/t10_extract/token_week.rds"))
DAY<-Sys.getenv("NOEPS_DAY_SUMS",file.path(M,"corrected_update_20261107/p2/t01_horizon/horizon_week_measures.rds"))
pin(TOKEN,"7d7ef1f3404ee54d890901e54ab2e8e1");pin(DAY,"fbddc1095ff657bdd0a968205226ebd5")
act<-H$H_S==1L
W<-data.table(wallet=as.character(H$base[act]),week=as.Date(H$week[act]),category=as.character(H$role[act]),I_raw=H$M_S[act],F_panel=H$A_S[act],in_panel=H$sc_in_usd[act],out_panel=H$sc_out_usd[act])
must(!anyDuplicated(W[,.(wallet,week)]),"Duplicate baseline wallet-week")
K<-as.data.table(readRDS(TOKEN));K[,week:=as.Date(week)]
must(all(c("wallet","week","symbol","in_ge1","out_ge1")%in%names(K)),"Token aggregate schema")
K<-K[W[,.(wallet,week)],on=.(wallet,week),nomatch=NULL]
must(all(is.finite(K$in_ge1)&K$in_ge1>=0&is.finite(K$out_ge1)&K$out_ge1>=0),"Invalid component flows")
K<-K[in_ge1+out_ge1>0]
token_resolved<-function(groups){
  z<-copy(K);z[,group:=groups]
  g<-z[,.(inflow=sum(in_ge1),outflow=sum(out_ge1)),by=.(wallet,week,group)]
  g[,F:=inflow+outflow];g[,I_raw:=abs(inflow-outflow)/F]
  g[,.(F=sum(F),inflow=sum(inflow),outflow=sum(outflow),abs_net_sum=sum(abs(inflow-outflow)),I_resolved=sum(abs(inflow-outflow))/sum(F),components=.N),by=.(wallet,week)]
}
T4<-token_resolved(ifelse(K$symbol%in%c("USDC","USDT","DAI"),K$symbol,"OTHER"))
T19<-token_resolved(as.character(K$symbol))
DZ<-as.data.table(readRDS(DAY));DZ[,week:=as.Date(week)]
must(all(c("wallet","week","abs_nd","F_day","in_day","out_day","n_days")%in%names(DZ)),"Daily sufficient aggregate schema")
# abs_nd was summed from raw post-$1 day net flows before any recoding;
# both sides include same-address transfer legs. Never use Drec or near_day.
D<-DZ[,.(wallet,week,F=F_day,inflow=in_day,outflow=out_day,abs_net_sum=abs_nd,I_resolved=abs_nd/F_day,components=n_days)]
metrics<-list(day=D,token4=T4,token19=T19);output<-list();summary<-list();wallets<-list();gates<-list()
for(name in names(metrics)){
  V<-metrics[[name]];must(!anyDuplicated(V[,.(wallet,week)]),paste("Duplicate component week",name))
  A<-V[W,on=.(wallet,week)]
  must(nrow(A)==49617L&&!anyNA(A$F)&&all(A$F>0),paste("Missing component week",name))
  gi<-abs(A$inflow-A$in_panel);go<-abs(A$outflow-A$out_panel)
  must(all(gi<.005|gi<=1e-10*pmax(A$inflow,A$in_panel))&&all(go<.005|go<=1e-10*pmax(A$outflow,A$out_panel)),paste("Component flow conservation",name))
  fgap<-max(abs(A$F-A$F_panel)/A$F_panel);rgap<-max(abs(abs(A$inflow-A$outflow)/A$F-A$I_raw))
  must(fgap<=1e-9&&rgap<=1e-9,paste("Raw ratio conservation",name))
  must(all(is.finite(A$I_resolved))&&min(A$I_resolved)>=0&&max(A$I_resolved)<=1+1e-12&&all(A$I_resolved>=A$I_raw-1e-9),paste("Invalid resolved raw imbalance",name))
  A[,`:=`(weekly_balanced=I_raw<.1,resolved_balanced=I_resolved<.1)]
  must(sum(A$weekly_balanced)==34811L,"Raw weekly denominator differs")
  A[,method:=name];output[[name]]<-A
  summary[[name]]<-rbindlist(lapply(c("All",sort(unique(A$category))),function(g){z<-if(g=="All")A else A[category==g];den<-sum(z$weekly_balanced);num<-sum(z$weekly_balanced&z$resolved_balanced)
    data.table(method=name,category=g,active_weeks=nrow(z),weekly_balanced=den,resolved_balanced=sum(z$resolved_balanced),both_balanced=num,retention=num/den,share_all_resolved=sum(z$resolved_balanced)/nrow(z),share_all_both=num/nrow(z),mean_raw_weekly=mean(z$I_raw),mean_raw_resolved=mean(z$I_resolved))}))
  wallets[[name]]<-A[,.(active_weeks=.N,weekly_balanced=sum(weekly_balanced),resolved_balanced=sum(resolved_balanced),both_balanced=sum(weekly_balanced&resolved_balanced)),by=.(wallet,category,method)]
  gates[[name]]<-data.frame(method=name,rows=nrow(A),max_relative_total_flow_gap=fgap,max_weekly_raw_ratio_gap=rgap,weekly_threshold_nearby=sum(abs(A$I_raw-.1)<1e-12),resolved_threshold_nearby=sum(abs(A$I_resolved-.1)<1e-12),component_balanced_but_weekly_not=sum(A$resolved_balanced&!A$weekly_balanced))
}
must(all(output$token19$I_resolved>=output$token4$I_resolved-1e-9),"19-token resolution falls below four-group resolution")
fwrite(rbindlist(summary),file.path(OUT,"aggregation_summary_raw.csv"))
fwrite(rbindlist(wallets),file.path(OUT,"aggregation_wallet_counts_raw.csv"))
fwrite(rbindlist(output),file.path(OUT,"aggregation_week_measures_raw.csv"))
write.csv(do.call(rbind,gates),file.path(OUT,"conservation_checks.csv"),row.names=FALSE)
write_provenance(OUT,c(token_week=TOKEN,day_sufficient_aggregates=DAY,worker=file.path(HERE,"raw_aggregation.R"),common=file.path(HERE,"../checks/checks_common.R")))
writeLines(c("COMPLETE: raw day/token imbalance, unchanged $1 filter and baseline weeks","No epsilon recoding or floating-point snapping; all denominators use raw weekly I < 0.1","No models fitted, transfers re-extracted, or uncertainty intervals claimed"),file.path(OUT,"COMPLETE"))
print(rbindlist(summary)[category=="All"])
