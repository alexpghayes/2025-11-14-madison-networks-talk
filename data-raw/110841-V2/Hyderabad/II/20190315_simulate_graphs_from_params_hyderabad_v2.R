library(readstata13)
library(igraph)
library(expm)
library(edfun)
library(movMF)

totalsize=read.dta13("data/SlumSize_Census.dta")

hdata=read.csv("data/ARD_all.csv")


#################now load here, generated from MCMC#########################
load("data/latent.pos.allsamples_fix3.RData")
#latent.pos.allsamples
#lapply(latent.pos.allsamples,attributes)
load("data/est.gi.all_fix3.RData")
#est.gi.all
load("data/est.eta_fix3.RData")
#est.eta
load("data/est.degrees.list.all_fix3.RData")
#est.degrees.list.all

#102 slums 
#take out slum 25 and 61
##also remove vlg 62 bc there are only 4 ARD nodes
vlg.indices=c((1:24),(26:60),(63:104))
vv=as.numeric(Sys.getenv('SLURM_ARRAY_TASK_ID'))
vlg=vlg.indices[vv]


totalsize=totalsize[totalsize$slumid!=25 & totalsize$slumid!=61, ]


vlgid=vlg
pple.tmp=totalsize[totalsize$slumid==vlgid,2]
z.out=list()
g.out=list()
eta.out=list()
d.out=list()
#############################################
for (j in 1:N.sim.param){
  if(round(j/100)==j/100){print(paste(j,date()))}
  param_ind=sample(1:450,size=1)
  #load the parameters for the observed nodes
  #z=matrix(z.all[[vlg]][param_ind,],byrow=F,ncol=3)
  z.ARD=matrix(latent.pos.allsamples[[vlg]][param_ind,],byrow=F,ncol=3)
  z.movMF.try <- try(lapply(1:4, function(K) movMF(z.ARD, k = K, control= list(nruns = 8))))
  if(class(z.movMF.try)!="try-error"){
    z.movMF.test <- z.movMF.try
    z.BIC=which.min(sapply(z.movMF.test,BIC))
    z.movMF=z.movMF.test[[z.BIC]]
    z.sample=rmovMF(c(pple.tmp-nrow(z.ARD)),z.movMF$theta,z.movMF$alpha)
  }
  #
  if(class(z.movMF.try)=="try-error"){
    z.sample=matrix(NA,nrow=c(pple.tmp-nrow(z.ARD)),ncol=3)
    print(paste("converge error vlg ",vv," iter ",j,sep=""))
  }
  z.out.tmp=rbind(z.ARD,z.sample)
  #
  eta.out.tmp=est.eta[[vlg]][param_ind]       
  #
  d.ARD=est.degrees.list.all[[vlg]][param_ind,]
  d.sample=edfun(d.ARD)$rfun(c(pple.tmp-length(d.ARD)))
  d.out.tmp=c(d.ARD,d.sample)
  #
  g.ARD=est.gi.all[[vlg]][param_ind,]
  #gi=gi.all[[vlg]][param_ind,]
  #now simulate for unobserved nodes using the distribution from the observed
  g.sample=edfun(g.ARD)$rfun(c(pple.tmp-length(g.ARD)))
  g.out.tmp=c(g.ARD,g.sample)
  ###these will be village specific, each list has 1k sets of parameters
  z.out=c(z.out,list(z.out.tmp))
  eta.out=c(eta.out,list(eta.out.tmp))
  d.out=c(d.out,list(d.out.tmp))
  g.out=c(g.out,list(g.out.tmp))      
}



simulate.graph.ARDmean=function(z,g,eta,logd,N,n.ARD){
  #this function uses a normalization via average degree of the ARD nodes
  #logd is degree ON LOG SCALE
  #z is latent postion
  #g is gregariousness
  #eta is scale on latent postiion
  n=length(g)
  adjexp=matrix(NA,nrow=n.ARD,ncol=n.ARD)
  diag(adjexp)=0
  for(i in 1:(n.ARD-1)){
    for (j in (i+1):n.ARD){
      adjexp[i,j]=adjexp[j,i]=min(exp(g[i]+g[j]+eta*sum(z[i,]*z[j,])),2)
    }
  }
  const=mean(exp(logd[1:n.ARD]),na.rm=T)*n.ARD^2/N/sum(adjexp)
  adj=matrix(NA,nrow=n,ncol=n)
  diag(adj)=0
  for(i in 1:(n-1)){
    for (j in (i+1):n){
      #p.ij=1/(1+exp(-g[i]-g[j]-eta*sum(z[i,]*z[j,])))
      p.ij=exp(g[i]+g[j]+eta*sum(z[i,]*z[j,]))*const
      #if(p.ij>1){p.ij=1;print('error')}
      edge=rbinom(n=1,size=1,prob=min(p.ij,1))
      adj[i,j]=adj[j,i]=edge
    }
  }
  return(adj)
}


cp.fcn<-function(kap,p=3){
  top<-kap^((p/2)-1)
  bot<-((2*pi)^(p/2))*besselI(kap,((p/2)-1))
  out<-top/bot
  return(out)
}

proximity.fcn=function(graph){
  graphi=graph.adjacency(graph)
  dist.table=as.matrix(distances(graphi))
  return(mean(1/dist.table[upper.tri(dist.table, diag = FALSE)]))}

support.fcn=function(graph){    
  support.t=NULL
  for (ind in 1:dim(graph)[1]){
    nb=which(graph[ind,]==1)
    if(length(nb)>=2){support.t=c(support.t,length(which(rowSums(graph[nb,nb])>0)))}
    else{support.t=c(support.t,0)}}
  return(support.t)}

##compute the statistics of interest for every village and post sample

nsims=1000

########################################
proximity.tmp2=rep(NA,nsims)
support.tmp2=matrix(NA,nrow=totalsize[totalsize$slumid==vlg,2],ncol=nsims)
graphdeg.tmp2=matrix(NA,nrow=totalsize[totalsize$slumid==vlg,2],ncol=nsims)
########################################
for (rr in 1:nsims){	
  print(rr)
  simulate.graph.tmp2=simulate.graph.ARDmean(z.out[[rr]],g.out[[rr]],eta.out[[rr]],d.out[[rr]],totalsize[totalsize$slumid==vlg,2],sum(hdata$slumid==vlg))
  #compute proximity
  proximity.tmp2[rr]=proximity.fcn(simulate.graph.tmp2)
  support.tmp2[,rr]=support.fcn(simulate.graph.tmp2)
  graphdeg.tmp2[,rr]=rowSums(simulate.graph.tmp2)	
}

save.image(paste("support_vlg",vlg,".RData",sep=''))	


