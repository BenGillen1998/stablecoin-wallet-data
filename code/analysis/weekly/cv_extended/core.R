# Additional interior distributions with the original period-posterior CV score.
cx_ll <- function(tag, eta, y, u, dispersion) {
  M <- outer(eta,u,"+"); Y <- matrix(y,nrow(M),ncol(M)); k <- dispersion
  if(tag=="LN") return(dnorm(qlogis(Y),M,k,log=TRUE)-log(Y)-log1p(-Y))
  if(tag=="B1") {
    a<-plogis(M)*k;b<-plogis(-M)*k
    return(lgamma(k)-lgamma(a)-lgamma(b)+(a-1)*log(Y)+(b-1)*log1p(-Y))
  }
  if(tag=="G1") {
    ly<-log(Y)-log1p(-Y)
    return(k*log(k)-lgamma(k)+(k-1)*ly-k*M-k*exp(ly-M)-2*log1p(-Y))
  }
  stop("Unknown family")
}
cx_cdf <- function(tag, eta, dispersion, q=.1) {
  if(tag=="LN")return(pnorm((qlogis(q)-eta)/dispersion))
  if(tag=="B1")return(pbeta(q,plogis(eta)*dispersion,plogis(-eta)*dispersion))
  if(tag=="G1")return(pgamma(q/(1-q),shape=dispersion,rate=dispersion*exp(-eta)))
  stop("Unknown family")
}
cx_lse <- function(x) { m<-max(x);if(!is.finite(m))return(m);m+log(sum(exp(x-m))) }
cx_integrate <- function(ll,w)apply(ll,1,function(z)cx_lse(log(w)+z))
cx_score <- function(d,heldout,fits,tag,step=.02) {
  stopifnot(tag%in%c("LN","B1","G1"),length(heldout)==nrow(d),any(heldout))
  X<-tp_design(d,FALSE); ss<-list(Z0=fits$Z0,Z1=fits$Z1,INT=fits[[tag]])
  stopifnot(all(vapply(ss,function(s)identical(colnames(X),names(s$cond)),TRUE)))
  fx<-lapply(ss,function(s)drop(X%*%s$cond));v<-d$value;ep<-as.character(d$wallet_episode)
  G<-list(Z0=t5_grid(ss$Z0$re_sd,.05),Z1=t5_grid(ss$Z1$re_sd,.05),INT=t5_grid(ss$INT$re_sd,step))
  disp<-exp(unname(ss$INT$disp));stopifnot(length(disp)==1,disp>0,is.finite(disp))
  rows<-d[heldout,c("rid","base","role","t_num","value"),drop=FALSE];rows$period<-ep[heldout]
  rows$lt<-rows$P0<-rows$P1<-rows$lpd<-NA_real_;pos<-rep(NA_integer_,nrow(d));pos[heldout]<-seq_len(sum(heldout))
  periods<-list();gridll<-c(Z0=0,Z1=0,INT=0)
  for(pn in unique(ep)) {
    ii<-which(ep==pn);tr<-ii[!heldout[ii]];te<-ii[heldout[ii]]
    nz<-function(z)z[v[z]>0];ins<-function(z)z[v[z]>0&v[z]<1]
    l0<-if(length(tr))ll_bin(fx$Z0[tr],as.integer(v[tr]==0),G$Z0$u)else NULL
    t1<-nz(tr);li<-ins(tr)
    l1<-if(length(t1))ll_bin(fx$Z1[t1],as.integer(v[t1]==1),G$Z1$u)else NULL
    lI<-if(length(li))cx_ll(tag,fx$INT[li],v[li],G$INT$u,disp)else NULL
    p0<-t5_posterior(l0,G$Z0);p1<-t5_posterior(l1,G$Z1);pI<-t5_posterior(lI,G$INT)
    gridll<-gridll+c(if(length(tr))p0$marg else 0,if(length(t1))p1$marg else 0,if(length(li))pI$marg else 0)
    if(!length(te))next
    pr0<-drop(plogis(outer(fx$Z0[te],G$Z0$u,"+"))%*%p0$W)
    pr1<-drop(plogis(outer(fx$Z1[te],G$Z1$u,"+"))%*%p1$W)
    MI<-outer(fx$INT[te],G$INT$u,"+");prI<-drop(cx_cdf(tag,MI,disp)%*%pI$W)
    jj<-pos[te];rows$P0[jj]<-pr0;rows$P1[jj]<-(1-pr0)*pr1;rows$lt[jj]<-pr0+(1-pr0)*(1-pr1)*prI
    z0<-ll_bin(fx$Z0[te],as.integer(v[te]==0),G$Z0$u)
    lr<-cx_integrate(z0,p0$W);lp<-cx_lse(log(p0$W)+colSums(z0))
    j1<-nz(te);jI<-ins(te)
    if(length(j1)){z<-ll_bin(fx$Z1[j1],as.integer(v[j1]==1),G$Z1$u);lr[match(j1,te)]<-lr[match(j1,te)]+cx_integrate(z,p1$W);lp<-lp+cx_lse(log(p1$W)+colSums(z))}
    if(length(jI)){z<-cx_ll(tag,fx$INT[jI],v[jI],G$INT$u,disp);lr[match(jI,te)]<-lr[match(jI,te)]+cx_integrate(z,pI$W);lp<-lp+cx_lse(log(pI$W)+colSums(z))}
    rows$lpd[jj]<-lr;periods[[pn]]<-data.frame(period=pn,base=d$base[te[1]],role=as.character(d$role[te[1]]),n_te=length(te),n_tr=length(tr),lpd=lp)
  }
  stopifnot(all(is.finite(rows$lpd)),all(is.finite(rows$lt)),all(rows$lt>=0&rows$lt<=1))
  pp<-do.call(rbind,periods);stopifnot(all(is.finite(pp$lpd)),sum(pp$n_te)==nrow(rows))
  list(rows=rows,periods=pp,grid_loglik=gridll)
}
