source(paste0(directory,'I/lmc8_diffuseprior_urban.R'))
thresh=c(5,10,10,10,5,10,5,5,5)
K=9
p=3

out.list=list()
for(vlg in 1:102){
  print(vlg)
  y=ARD.data.list[[vlg]]
  for (k in 1:K){
    y[,k]=ifelse(y[,k]<=thresh[k],y[,k],thresh[k])
  }
  y[which(y<0,arr.ind=T)]=NA
  if(dim(y)[1]==1){next}
  r.tmp<-read.csv(paste0(directory,'data/resp_pos11.csv'))
  r.tmp<-r.tmp[,-1]
  r.pos<-array(dim=c(nrow(r.tmp),3))
  r.pos[,1]<-sin(r.tmp[,1])*cos(r.tmp[,2])
  r.pos[,2]<-sin(r.tmp[,1])*sin(r.tmp[,2])
  r.pos[,3]<-cos(r.tmp[,2])
  sel<-sample(1:nrow(r.pos),dim(y)[1])
  z.pos=r.pos[sel,]
  muk.fix<-matrix(NA,4,3)
  muk.fix[1,]<-c(0.18286461,0.6000253,-0.7788005)
  muk.fix[2,]<-c(-0.08311739,-0.3074632,0.9479229)
  muk.fix[3,]<-c(-0.20414847,0.63981971,0.7409144)
  muk.fix[4,]<-c(.02739145,.10710622,-.9938702)
  phi=pi/2
  theta=-pi/2.3
  muk.fix[4,2]<-cos(theta)*cos(phi)
  muk.fix[4,1]<-cos(theta)*sin(phi)
  muk.fix[4,3]<-sin(theta)
  phi=-.8
  theta=.65
  muk.fix[3,2]<-cos(theta)*cos(phi)
  muk.fix[3,1]<-cos(theta)*sin(phi)
  muk.fix[3,3]<-sin(theta)
  muk.fix=rbind(muk.fix[2,],muk.fix[4,],c(-0.19410548,0.57733111,-0.08680705))
  trait=as.matrix(char.data.list[[vlg]]==1)
  out=f.metro(y,total.prop=total.prop[vlg],trait=trait)
  out.list=c(out.list,list(out))
  save(out.list,file=paste0(directory,"data/out.list_urban_fix3.RData"))
}

n.iter=3000
n.thin=10
m.iter=3
est.degrees.list.all=list()
for (vlg in 1:102){
  est.degrees=NULL
  for(n.ind in (n.iter/n.thin/2+1):(n.iter/n.thin)){
    for (m.ind in 1:m.iter){
      est.degrees=rbind(est.degrees,out.list[[vlg]]$sims[n.ind,m.ind,1:length(degrees.list[[vlg]])])
    }
  }
  est.degrees.list.all=c(est.degrees.list.all,list( est.degrees))
}
save(est.degrees.list.all, file=paste0(directory,"data/est.degrees.list.all_fix3.RData"))



est.eta=list()
for (vlg in 1:102){
  eta=NULL
  for(n.ind in (n.iter/n.thin/2+1):(n.iter/n.thin)){
    for (m.ind in 1:m.iter){
      eta=c(eta,c(out.list[[vlg]]$sims[n.ind,m.ind,][length(out.list[[vlg]]$sims[n.ind,m.ind,])]))
    }
  }
  est.eta=c(est.eta,list(eta))
}
save(est.eta, file=paste0(directory,"data/est.eta_fix3.RData"))


latent.pos.allsamples=list()
for (vlg in 1:102){
  latent.pos=NULL
  for(n.ind in (n.iter/n.thin/2+1):(n.iter/n.thin)){
    for (m.ind in 1:m.iter){
      latent.pos=rbind(latent.pos,c(out.list[[vlg]]$sims.latent[n.ind,m.ind,1:length(degrees.list[[vlg]]),]))
    }
  }
  latent.pos.allsamples=c(latent.pos.allsamples,list(latent.pos))
}
save(latent.pos.allsamples, file=paste0(directory,"data/latent.pos.allsamples_fix3.RData"))


cp.fcn<-function(kap,p=3){
  top<-kap^((p/2)-1)
  bot<-((2*pi)^(p/2))*besselI(kap,((p/2)-1))
  out<-top/bot
  return(out)
}

est.gi.all=list()
for (vlg in 1:102){
  gi.m=NULL
  for (ind in 1:(n.iter/n.thin/2*m.iter)){
    nexp.gi=sqrt(sum(exp(est.degrees.list.all[[vlg]][ind,])) * cp.fcn(est.eta[[vlg]][ind])/cp.fcn(.000001))
    gi=exp(est.degrees.list.all[[vlg]][ind,])/nexp.gi* cp.fcn(est.eta[[vlg]][ind])/cp.fcn(.000001)
    gi.m=rbind(gi.m,gi)
  }
  est.gi.all=c(est.gi.all,list(log(gi.m)))
}
save(est.gi.all,file=paste0(directory,"data/est.gi.all_fix3.RData"))

simulate.graph=function(z,g,eta,d,N){
  n=length(g)
  adjexp=matrix(NA,nrow=n,ncol=n)
  diag(adjexp)=0
  for(i in 1:(n-1)){
    for (j in (i+1):n){
      adjexp[i,j]=adjexp[j,i]=min(exp(g[i]+g[j]+eta*sum(z[i,]*z[j,])),2)
    }
  }
  const=mean(d,na.rm=T)*n^2/N/sum(adjexp)
  adj=matrix(NA,nrow=n,ncol=n)
  diag(adj)=0
  for(i in 1:(n-1)){
    for (j in (i+1):n){
      p.ij=exp(g[i]+g[j]+eta*sum(z[i,]*z[j,]))*const
      edge=rbinom(n=1,size=1,prob=min(p.ij,1))
      adj[i,j]=adj[j,i]=edge
    }
  }
  return(adj)
}

g.sims1=list()
for (vlg in 1:102){
  print(vlg)
  n=length(degrees.list[[vlg]])
  g.sims1.i=list()
  for (ind in 1:450){
    g=est.gi.all[[vlg]][ind,]
    eta=est.eta[[vlg]][ind]
    z=matrix(latent.pos.allsamples[[vlg]][ind,],byrow=F,nrow=n,ncol=p)
    d1=degrees.list[[vlg]]
    N=N.list[vlg]
    adj1=simulate.graph(z,g,eta,d1,N)
    g.sims1.i=c(g.sims1.i,list(adj1))
  }
  g.sims1=c(g.sims1,list(g.sims1.i))
  save(g.sims1, file=paste0(directory,"data/g.sims1_450iters_fix3.RData"))
}

