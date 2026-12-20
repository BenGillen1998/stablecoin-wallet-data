#!/usr/bin/env Rscript
# Independent base-R reconstruction of the fixed finite-500 inference.
a<-commandArgs(TRUE);stopifnot(length(a)==1L);root<-normalizePath(a[1],winslash="/")
base<-file.path(root,"reports/no-epsilon-rerun-20261123")
src<-read.csv(file.path(base,"cluster/family_standardized_merged/standardized_probabilities.csv"))
out<-file.path(base,"family_standardized")
pairs<-read.csv(file.path(out,"pairwise_comparisons.csv"));pwise<-read.csv(file.path(out,"pointwise_probabilities.csv"))
groups<-c("Centralized exchange","Market maker","DeFi/token contracts","Bridge","Other identified","Unidentified")
src$category[src$category=="DeFi protocol"]<-"DeFi/token contracts"
src$category[src$category=="Other (labeled)"]<-"Other identified"
ids<-c(setdiff(1:500,c(26,99,179,210,319,352,371,400,433,442)),501:510)
checks<-list();check<-function(name,x,y){delta<-max(abs(x-y));stopifnot(is.finite(delta),delta<1e-9);checks[[length(checks)+1L]]<<-data.frame(check=name,cells=length(x),max_abs_error=delta)}
for(model in c("LN","B1","G1")){
 d<-src[src$model==model,];hat<-setNames(d$probability[d$rep_id==0],d$category[d$rep_id==0])
 B<-sapply(groups,function(g){x<-d[d$category==g&d$rep_id>0,];x$probability[match(ids,x$rep_id)]})
 stopifnot(all(is.finite(B)),identical(dim(B),c(500L,6L)))
 pairs_idx<-combn(1:6,2);delta<-apply(pairs_idx,2,function(k)hat[groups[k[1]]]-hat[groups[k[2]]])
 D<-apply(pairs_idx,2,function(k)B[,k[1]]-B[,k[2]])
 sd<-apply(D,2,stats::sd);M<-apply(abs(sweep(sweep(D,2,delta),2,sd,"/")),1,max)
 critical<-sort(M)[476L];lo<-delta-critical*sd;hi<-delta+critical*sd
 p<-vapply(seq_along(delta),function(j)(1+sum(M>=abs(delta[j]/sd[j])))/501,0)
 z<-pairs[pairs$model==model,];stopifnot(nrow(z)==15L)
 expected_key<-apply(pairs_idx,2,function(k)paste(groups[k[1]],groups[k[2]],sep="::"))
 z<-z[match(expected_key,paste(z$category_a,z$category_b,sep="::")),]
 check(paste(model,"all15 estimates"),z$estimate,100*delta)
 check(paste(model,"all15 lower"),z$lower,100*pmax(-1,lo))
 check(paste(model,"all15 upper"),z$upper,100*pmin(1,hi))
 check(paste(model,"all15 adjusted p"),z$adjusted_p,p)
 check(paste(model,"critical"),z$critical_value,rep(critical,15))
 for(g in c(groups,"All")){
   x<-d[d$category==g&d$rep_id>0,];v<-x$probability[match(ids,x$rep_id)];z<-pwise[pwise$model==model&pwise$category==g,]
   stopifnot(nrow(z)==1L);check(paste(model,g,"pointwise"),c(z$estimate_pct,z$lower_pct,z$upper_pct),100*c(hat[g],quantile(v,c(.025,.975),names=FALSE)))
 }
}
result<-do.call(rbind,checks);write.csv(result,file.path(out,"independent_verification.csv"),row.names=FALSE)
cat("PASS",sum(result$cells),"independent cells across all45 simultaneous contrasts and21 pointwise category rows\n")
