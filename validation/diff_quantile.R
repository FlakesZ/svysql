# Compares svysql_diff() and svysql_quantile() with the survey package on random designs.
# Usage: Rscript diff_quantile.R [seed] [number of designs]. Not run by R CMD check.
# Differences are compared pair by pair, with a survey object that has only the two
# groups: with replicate weights, survey drops a replicate that is empty in any group.
suppressMessages({library(svysql); library(survey); library(DBI)})
skipped<-0;ones<-0;noq<-0
con<-dbConnect(duckdb::duckdb(shared_home=FALSE)); set.seed(as.integer(commandArgs(TRUE)[1])); N<-as.integer(commandArgs(TRUE)[2])
W<-c();K<-c(); cmp<-function(k,a,b,unit,i){a[!is.finite(a)]<-NA;b[!is.finite(b)]<-NA
 if(length(a)!=length(b))stop(i,k,"len"); if(any(is.na(a)!=is.na(b))){print(cbind(a,b));stop(i," ",k," NA")}
 ok<-!is.na(a);z<-abs(a)<1e-7*unit&abs(b)<1e-7*unit;d<-ifelse(z,0,abs(a-b)/pmax(abs(b),1e-300))[ok];m<-max(0,d);if(m>1e-6){cat(i,k,m,"\n");print(cbind(a,b))}
 W[k]<<-max(W[k],m,na.rm=TRUE);K[k]<<-sum(K[k],length(d),na.rm=TRUE)}
for(i in 1:N){H<-sample(1:8,1);clu<-runif(1)<.7;lon<-sample(c("fail","remove","certainty","adjust","average"),1);nh<-sample(2:6,H,TRUE);if(!clu)nh<-nh+4
 if(lon!="fail"&&H>1)nh[sample(H,1)]<-1
 p<-data.frame(h=rep(1:H,nh),c=unlist(lapply(nh,seq_len)));p$e<-rnorm(nrow(p));d<-if(clu)p[rep(1:nrow(p),sample(3:15,nrow(p),TRUE)),] else p
 n<-nrow(d);d$w<-round(exp(rnorm(n,3,.7)),3);if(runif(1)<.3)d$w[sample(n,ceiling(n/12))]<-0
 d$y<-sample(c(0,1e6),1)+10*d$e+rnorm(n,0,5);if(runif(1)<.5)d$y<-round(d$y);d$x<-rexp(n)+.1
 d$g<-sample(c("B","a","c")[1:sample(2:3,1)],n,TRUE);d$b<-sample(1:2,n,TRUE);d$keep<-runif(n)<.8
 if(runif(1)<.5)d$y[runif(n)<.08]<-NA
 d$N<-(nh+sample(0:30,H,TRUE))[d$h];fp<-runif(1)<.5; if(all(d$N==1))fp<-FALSE
 dbWriteTable(con,"d",d,overwrite=TRUE);options(survey.lonely.psu=lon)
 a<-svysql_design(con,"d","w",if(clu)"c","h",if(fp)"N",nest=TRUE,lonely_psu=lon)
 s<-svydesign(if(clu)~c else ~1,strata=~h,weights=~w,fpc=if(fp)~N,data=d,nest=TRUE)
 reps<-lon=="fail"&&min(nh)>1&&!fp&&runif(1)<.5
 designs<-list(list(a,s))
 if(reps){j<-as.svrepdesign(s,type="bootstrap",replicates=20,mse=runif(1)<.5);rw<-as.data.frame(as.matrix(weights(j,"analysis")));names(rw)<-paste0("r",1:20);dbWriteTable(con,"dr",cbind(d,rw),overwrite=TRUE)
  designs<-c(designs,list(list(svysql_repdesign(con,"dr","w",names(rw),"other",scale=j$scale,rscales=j$rscales,mse=j$mse,df=degf(j)),j)))}
 for(D in designs){a<-D[[1]];s<-D[[2]];tag<-if(inherits(a,"svysql_repdesign"))"rep" else "tay"
  full<-s; dom<-subset(s,keep & !is.na(y)); sy<-diff(range(d$y,na.rm=TRUE))
  # differences by hand from the influence of both groups: contrast through covmat
  for(st in c("mean","total","ratio")){
   r<-svysql_diff(a,"y",between="g",stat=st,den=if(st=="ratio")"x",pairs="all",where="keep",na_rm=TRUE)
   tot<-with(d[d$keep&!is.na(d$y),],tapply(w,g,sum)); if(any(tot==0))next
   u<-NULL
   for(k in seq_len(nrow(r))){two<-c(r$group[k],r$reference[k]);dd<-dom[which(dom$variables$g%in%two),]
    m<-switch(st,mean=svyby(~y,~g,dd,svymean,covmat=TRUE),total=svyby(~y,~g,dd,svytotal,covmat=TRUE),ratio=svyby(~y,~g,dd,svyratio,denominator=~x,covmat=TRUE))
    cf<-coef(m);V<-tryCatch(vcov(m),error=function(e)NULL);if(is.null(V)){skipped<-skipped+1;next};nm<-as.character(m$g);A<-match(two[1],nm);B<-match(two[2],nm);u<-if(st=="mean")sy else max(abs(cf))
    cmp(paste(tag,st,"dif"),r$estimate[k],unname(cf[A]-cf[B]),u,i);se<-sqrt(max(0,V[A,A]+V[B,B]-2*V[A,B]))
    if(abs(r$se[k]-se)>1e-6*u)cat(i,lon,clu,"H",H,"strata in pair",length(unique(dd$variables$h)),"\n")
    cmp(paste(tag,st,"se"),r$se[k],se,u*10,i)}}
  pr<-c(.1,.5,.77);r<-svysql_quantile(a,"y",pr,by="b",where="keep",na_rm=TRUE)
  for(bb in unique(r$b)){sb<-subset(dom,b==bb);if(sum(weights(sb,"sampling")>0)<8)next
   q<-tryCatch(svyquantile(~y,sb,pr,df=degf(full),na.rm=TRUE)$y,error=function(e)NULL);if(is.null(q)){noq<-noq+1;next}
   v<-sb$variables$y;w<-weights(sb,"sampling");o<-order(v);first<-0
   a<-D[[1]];rr<-r[r$b==bb,];use<-pr>first&!is.na(q[,2])&!is.na(q[,3])
   sh<-vapply(q[,1],function(z)sum(w[v<=z])/sum(w),0);one<-sh>1-1e-12;ones<-ones+sum(one);if(!all(is.na(rr$se[one])&is.na(rr$ci_low[one])&!is.na(rr$estimate[one])))stop('p=1');q[one,2:4]<-NA
   cmp(paste(tag,"q est"),rr$estimate[pr>first],unname(q[pr>first,1]),sy,i)
   low_ok<-is.na(q[,2])|q[,2]>min(v[w>0])+0 
   cmp(paste(tag,"q hi"),rr$ci_high[pr>first],unname(q[pr>first,3]),sy,i)
   low<-abs(rr$ci_low-q[,2])>1e-6*pmax(1,abs(q[,2]));low[is.na(low)]<-is.na(rr$ci_low[is.na(low)])!=is.na(q[is.na(low),2])
   if(any(low&pr>first)){srt<-sort(unique(v[w>0]));k<-which(low&pr>first);for(z in k)if(!isTRUE(rr$ci_low[z]==srt[1])){cat(i,"low differs beyond first value\n");print(rr[z,]);print(q[z,])};W["lower limit differs (rounding tie)"]<-sum(W["lower limit differs (rounding tie)"],length(k),na.rm=TRUE)}
   kk<-pr>first&!low;cmp(paste(tag,"q se"),rr$se[kk],unname(q[kk,4]),sy,i)
  }}}
cat("quantiles survey could not do:",noq,"\n");cat('pairs survey could not do:',skipped,' quantiles with nobody above:',ones,'\n');print(packageVersion('survey'));print(cbind(worst=W,n=K[names(W)]))
