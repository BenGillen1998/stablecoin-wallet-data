# Prediction only. Each draw uses its own accepted endpoint/interior snapshots.
fs_predict <- function(d, endpoint, interiors, step=.025, nodes=721L, direct=FALSE) {
  X <- tp_design(d,FALSE); audit <- list(); roles <- T5_GROUPS
  fixed <- function(s) {
    stopifnot(identical(colnames(X),names(s$cond)))
    a <- role_coef(s$cond); f <- drop(X %*% s$cond)-unname(a[as.character(d$role)])
    list(a=a,f=f,used=unlist(lapply(roles,function(g) f+a[[g]]),use.names=FALSE))
  }
  curve <- function(fun,sd,fx,tag) {
    stopifnot(length(sd)==1L,is.finite(sd),sd>=0)
    z <- seq(-9,9,length.out=nodes); w <- dnorm(z); w <- w/sum(w)
    rg <- range(fx$used); grid <- seq(floor(rg[1])-1,ceiling(rg[2])+1,by=step)
    val <- vapply(grid,function(e) sum(w*fun(e+sd*z)),0)
    stopifnot(all(is.finite(val)),all(val>=0&val<=1),min(fx$used)>=min(grid),max(fx$used)<=max(grid))
    fn <- splinefun(grid,val,method="monoH.FC")
    if(direct) {
      eta <- unique(as.numeric(quantile(fx$used,seq(0,1,length.out=17),names=FALSE)))
      truth <- vapply(eta,function(e) integrate(function(z) fun(e+sd*z)*dnorm(z),-10,10,subdivisions=1000,rel.tol=1e-10,abs.tol=1e-11)$value,0)
      err <- max(abs(fn(eta)-truth));stopifnot(is.finite(err),err<1e-6)
      audit[[tag]] <<- data.frame(part=tag,max_direct_error=err,grid_points=length(grid),normal_nodes=nodes)
    }
    fn
  }
  fx0 <- fixed(endpoint$Z0);fx1 <- fixed(endpoint$Z1)
  p0 <- curve(plogis,endpoint$Z0$re_sd,fx0,"Z0")
  p1 <- curve(plogis,endpoint$Z1$re_sd,fx1,"Z1")
  # Endpoint arrays are invariant to the selected interior family, but not to draws.
  e0 <- sapply(roles,function(g) p0(fx0$f+fx0$a[[g]]))
  e1 <- sapply(roles,function(g) p1(fx1$f+fx1$a[[g]]))
  ans <- lapply(names(interiors),function(tag) {
    s <- interiors[[tag]]; fx <- fixed(s);disp <- exp(unname(s$disp))
    stopifnot(length(disp)==1L,is.finite(disp),disp>0)
    if(tag=="LN") {
      fn <- function(e) pnorm((qlogis(.1)-e)/sqrt(disp^2+s$re_sd^2))
    } else {
      stopifnot(tag%in%c("B1","G1"))
      cdf <- if(tag=="B1") function(e) pbeta(.1,plogis(e)*disp,plogis(-e)*disp) else function(e) pgamma(.1/.9,shape=disp,rate=disp*exp(-e))
      fn <- curve(cdf,s$re_sd,fx,tag)
    }
    q <- vapply(seq_along(roles),function(j) {
      g <- roles[j]; pr <- e0[,j]+(1-e0[,j])*(1-e1[,j])*fn(fx$f+fx$a[[g]])
      stopifnot(all(is.finite(pr)),all(pr>=0&pr<=1));mean(pr)
    },0)
    weights <- as.numeric(table(factor(as.character(d$role),levels=roles)))
    data.frame(model=tag,category=c(roles,"All"),probability=c(q,sum(q*weights)/sum(weights)))
  })
  list(probabilities=do.call(rbind,ans),audit=if(length(audit)) do.call(rbind,audit) else NULL)
}
