##Note: As described in the readme file you must run example.R first and have the objects
#in out.list_Karnataka.RData in memory and the directory defined (done in example.R)

library(R.matlab)
library(MASS)


data.use=read.csv(paste0(directory,'data/datause.csv'))
data.char=read.csv(paste0(directory,'data/datachar.csv'))
savings.sub=read.csv(paste0(directory,'data/savingssub.csv'))
data.use.constructARD=read.csv(paste0(directory,'data/constructARD.csv'))


keys=readMat(paste0(directory,'data/key_new.mat'))

data_logsavings=read.csv(paste0(directory,'data/data_logsavings.csv'),header=T)
data_logsavings$SE_logsavingbal_saver[data_logsavings$monitorhhid==32132]=mean(data_logsavings$SE_logsavingbal_saver[data_logsavings$monitorhhid==32132])
data_logsavings=data_logsavings[-156,]



load(paste0(directory,'data/centrality.RData'))


monitor_df=NULL
for (vlg in 1:75){
  vlg2=c(1:12,14:21,23:77)[vlg]
  if (vlg2 %in% data_logsavings$village){
    monitor_network_id=sapply(data_logsavings$monitorhhid[data_logsavings$village==vlg2]%%1000,function(x){keys[[1]][[vlg2]][[1]][,1][keys[[1]][[vlg2]][[1]][,2]==as.integer(x)]})
    monitor_centrality=centrality.list[[vlg]][monitor_network_id]
    saver_network_id=sapply(data_logsavings$saverhhid[data_logsavings$village==vlg2]%%1000,function(x){keys[[1]][[vlg2]][[1]][,1][keys[[1]][[vlg2]][[1]][,2]==as.integer(x)]})
    saver_centrality=centrality.list[[vlg]][saver_network_id]
    SE_logsavingbal_saver=data_logsavings$SE_logsavingbal_saver[data_logsavings$village==vlg2]
    monitor_df=rbind(monitor_df,cbind(vlg,monitor_network_id,monitor_centrality,SE_logsavingbal_saver,saver_network_id,saver_centrality))
  }
}
names(monitor_df)=c('vlg','monitor_network_id','monitor_centrality','SE_logsavingbal_saver','saver_network_id','saver_centrality')
monitor_df=as.data.frame(monitor_df)


n.iter=3000
n.thin=10
m.iter=3
latent.pos.allsamples=list()
latent.pos.muk=list()
est.etak.list=list()
for (vlg in 1:75){
  latent.pos=NULL
  latent.pos.8=NULL
  est.etak=NULL
  for(n.ind in (n.iter/n.thin/2+1):(n.iter/n.thin)){
    for (m.ind in 1:m.iter){
      latent.pos=rbind(latent.pos,c(out.list[[vlg]]$sims.latent[n.ind,m.ind,1:out.list[[vlg]]$data.n,]))
      latent.pos.8=rbind(latent.pos.8,c(out.list[[vlg]]$sims.latent[n.ind,m.ind,(out.list[[vlg]]$data.n+1):(out.list[[vlg]]$data.n+8) ,]))
      est.etak=rbind(est.etak,out.list[[vlg]]$sims[n.ind,m.ind,(length(out.list[[vlg]]$sims[1,1,])-8):(length(out.list[[vlg]]$sims[1,1,])-1)])
    }
  }
  latent.pos.allsamples=c(latent.pos.allsamples,list(latent.pos))
  latent.pos.muk=c(latent.pos.muk,list(latent.pos.8))
  est.etak.list=c(est.etak.list,list( est.etak))
}

theta.fcn<-function(m){
  x<-m[1]
  y<-m[2]
  z<-m[3]
  theta<-asin(z/sqrt(x^2+y^2+z^2))
  phi<-atan2(x,y)
  return(list(theta=theta,phi=phi))
}

rotateY=function(theta,muk.est){
  muk.est.rot=muk.est
  muk.est.rot[,1]=muk.est[,1]*cos(theta)+muk.est[,3]*sin(theta)
  muk.est.rot[,2]=muk.est[,2]
  muk.est.rot[,3]=-muk.est[,1]*sin(theta)+muk.est[,3]*cos(theta)
  muk.est=muk.est.rot
  return(muk.est)
}

rotateZ=function(theta,muk.est){
  muk.est.rot=muk.est
  muk.est.rot[,1]=cos(theta)*muk.est[,1]-sin(theta)*muk.est[,2]
  muk.est.rot[,2]=sin(theta)*muk.est[,1]+cos(theta)*muk.est[,2]
  muk.est.rot[,3]=muk.est[,3]
  muk.est=muk.est.rot
  return(muk.est)
}

rotateX=function(theta,muk.est){
  muk.est.rot=muk.est
  muk.est.rot[,1]=muk.est[,1]
  muk.est.rot[,2]=cos(theta)*muk.est[,2]-sin(theta)*muk.est[,3]
  muk.est.rot[,3]=sin(theta)*muk.est[,2]+cos(theta)*muk.est[,3]
  muk.est=muk.est.rot
  return(muk.est)
}



color.bar <- function(lut, min, max=-min, nticks=11, ticks=seq(min, max, len=nticks), title='') {
  scale = (length(lut)-1)/(max-min)
  plot(c(0,10), c(min,max), type='n', bty='n', xaxt='n', xlab='', yaxt='n', ylab='')
  title(title,cex.main=0.9)
  axis(4, ticks, las=1)
  for (i in 1:(length(lut)-1)) {
    y = (i-1)/scale + min
    rect(0,y,10,y+1/scale, col=lut[i], border=NA)
  }
}

for (vlg in c(13,25,54,55)){
  print(vlg)
  theta=-pi/8
  if(vlg==22){theta=-pi*2/8}
  if(vlg==54){theta=-pi*1/16}
  if(vlg==13){theta=-pi*4/8}
  pdf(height=4.8,width=6.4,file=paste0(directory,'III/latent_pics/latent_pos_monitor_', vlg,'.pdf'))
  par(mfrow=c(1,1))
  layout(t(1:2), widths=c(5,1))
  par(mar=rep(1, 4), oma=rep(3, 4), las=1)
  
  plot(1,1,xlim=c(-pi,pi),ylim=c(-pi/2,pi/2),type='n',axes=F,xlab='',ylab='',main='')
  axis(side=1,at=c(-(.25+pi),-(.1+(pi/2)),0,(pi/2),pi),labels=c(0,expression(pi/2),expression(pi),expression(3*pi/2),expression(2*pi)),cex.axis=1.5,las=1)
  axis(side=2,at=c(-(.12+pi/2),(-.05+(-pi/4)),0,pi/4,pi/2),labels=c(0,expression(pi/4),expression(pi/2),expression(3*pi/4),expression(pi)),cex.axis=1.5,las=1)
  s.sim=matrix(apply(round(latent.pos.allsamples[[vlg]],4),2,FUN=mean),byrow=F,ncol=3)
  s.sim=rotateY(theta,s.sim)
  theta2=-pi*5/8
  if(vlg==25){s.sim=rotateZ(theta2,s.sim)}
  if(vlg==22){s.sim=rotateZ(-pi*8/8,s.sim)}
  if(vlg==54){s.sim=rotateZ(-pi*2/8,s.sim)}
  if(vlg==51){s.sim=rotateZ(-pi*3/8,s.sim)}
  if(vlg==55){s.sim=rotateX(-pi*1/8,s.sim);s.sim=rotateZ(pi*1/8,s.sim)}
  if(vlg==13){s.sim=rotateX(pi*2/8,s.sim);s.sim=rotateZ(pi*8/8,s.sim)}
  s.sim.theta_monitor<-NULL
  s.sim.theta_saver<-NULL
  monitor_ind=monitor_df$monitor_network_id[monitor_df$vlg==vlg]
  saver_ind=monitor_df$saver_network_id[monitor_df$vlg==vlg]
  ARD.ind=data.use.constructARD[which(data.use.constructARD$village.id==vlg),]$hh.ind
  savings=NULL
  monitor_centrality=NULL
  saver_centrality=NULL
  for (i in 1:length(monitor_ind)){
    if(monitor_ind[i] %in% ARD.ind){ 
    t.t.tmp_monitor<-theta.fcn(as.numeric(s.sim[which(ARD.ind==monitor_ind[i]),]))
    s.sim.theta_monitor=rbind(s.sim.theta_monitor,c(as.numeric(t.t.tmp_monitor[1]),as.numeric(t.t.tmp_monitor[2])))
    t.t.tmp_saver<-theta.fcn(as.numeric(s.sim[which(ARD.ind==saver_ind[i]),]))
    s.sim.theta_saver=rbind(s.sim.theta_saver,c(as.numeric(t.t.tmp_saver[1]),as.numeric(t.t.tmp_saver[2])))
    savings=c(savings,monitor_df$SE_logsavingbal_saver[monitor_df$vlg==vlg & monitor_df$monitor_network_id==monitor_ind[i]])
    monitor_centrality=c(monitor_centrality,monitor_df$monitor_centrality[monitor_df$vlg==vlg & monitor_df$monitor_network_id==monitor_ind[i]])
    saver_centrality=c(saver_centrality,monitor_df$saver_centrality[monitor_df$vlg==vlg & monitor_df$saver_network_id==saver_ind[i]])
    }
  }
  if(length(savings)!=0){
  rbPal <- colorRampPalette(c('lightblue','darkblue'))
  points(y=s.sim.theta_monitor[,1],x=s.sim.theta_monitor[,2],pch='O',col=rbPal(10)[as.numeric(cut(savings,breaks = 10))],cex=sqrt(monitor_centrality)*3,lwd=10)
  names=c('secondary ed.','higher ed.','car','tractor','accident','disease','polygamy','leader')
  muk.est=matrix(apply(round(latent.pos.muk[[vlg]],4),2,FUN=mean),byrow=F,ncol=3)
  muk.est=rotateY(theta,muk.est)
  if(vlg==25){muk.est=rotateZ(theta2,muk.est)}
  if(vlg==22){muk.est=rotateZ(-pi*8/8,muk.est)}#;muk.est=rotateX(pi/2,muk.est)}
  if(vlg==54){muk.est=rotateZ(-pi*2/8,muk.est)}
  if(vlg==51){muk.est=rotateZ(-pi*3/8,muk.est)}
  if(vlg==55){muk.est=rotateX(-pi*1/8,muk.est);muk.est=rotateZ(pi*1/8,muk.est)}
  if(vlg==13){muk.est=rotateX(pi*2/8,muk.est);muk.est=rotateZ(pi*8/8,muk.est)}
  est.etak=apply(est.etak.list[[vlg]],2,FUN=mean)
  for (gp in 1:8){
    s.sim=rvmf(n=1000,mu=muk.est[gp,],k=est.etak[gp])
    s.sim.theta<-array(dim=c(nrow(s.sim),2))
    for(i in 1:nrow(s.sim)){
      t.t.tmp<-theta.fcn(s.sim[i,])
      s.sim.theta[i,1]<-as.numeric(t.t.tmp[2])
      s.sim.theta[i,2]<-as.numeric(t.t.tmp[1])}
    kd.tmp<-kde2d(x=s.sim.theta[,1],y=s.sim.theta[,2],n=50)
    contour(kd.tmp,add=T,lty=2,col='lightgray')
    if(gp==5 & vlg==54){    text(y=as.numeric(theta.fcn(muk.est[gp,]))[1],x=as.numeric(theta.fcn(muk.est[gp,]))[2]+0.5,col=1,labels=names[gp],cex=1.2)}
    else if(gp %in% c(1,2) & vlg==13){   text(y=as.numeric(theta.fcn(muk.est[gp,]))[1],x=as.numeric(theta.fcn(muk.est[gp,]))[2]-0.2,col=1,labels=names[gp],cex=1.2)  }
    else if(gp %in% c(5) & vlg==25){   text(y=as.numeric(theta.fcn(muk.est[gp,]))[1]-0.2,x=as.numeric(theta.fcn(muk.est[gp,]))[2],col=1,labels=names[gp],cex=1.2)  }
   else{text(y=as.numeric(theta.fcn(muk.est[gp,]))[1],x=as.numeric(theta.fcn(muk.est[gp,]))[2],col=1,labels=names[gp],cex=1.2)}
  }
  color.bar(colorRampPalette(c('lightblue','darkblue'))(10),min=round(min(savings),1),max=round(max(savings),1),title='log savings')
  }
  dev.off()
}

