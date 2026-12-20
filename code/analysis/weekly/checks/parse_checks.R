args<-commandArgs(TRUE);stopifnot(length(args)==1L)
files<-list.files(args[1],pattern="\\.R$",full.names=TRUE)
for(f in files){parse(f);cat("PARSE_OK",basename(f),"\n")}
repo<-normalizePath(file.path(args[1],"../../.."),winslash="/")
p<-readRDS(file.path(repo,"code/table3_model_checks_20261112/results/no_epsilon-14056589/result.rds"))
stopifnot(identical(p$arm,"no_epsilon"),all(c("LN","OB","B1")%in%names(p$models)),all(c("probability","model","reference_population")%in%names(p$standardized)))
q<-readRDS(file.path(repo,"code/table3_model_checks_20261112/refine_ob_noepsilon_v1/results/noepsilon_ob-14060709/refinement.rds"))
stopifnot(q$best%in%names(q$refinements),all(c("method","refined_pct","category")%in%names(q$comparison)))
cat("CERTIFIED_SNAPSHOT_SCHEMA_OK\n")
for(k in c("LN","B1"))for(part in names(p$models[[k]])){
  s<-p$models[[k]][[part]];stopifnot(length(s$df)==1L,is.finite(s$df),length(s$logLik)==1L,is.finite(s$logLik),length(s$ranef)>0L)
}
cat("CERTIFIED_LIKELIHOOD_AND_MODE_FIELDS_OK\n")
