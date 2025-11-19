

n.iter=3000
n.thin=10
m.iter=3
latent.pos.muk=list()
for (vlg in 1:102){
  latent.pos=NULL
  for(n.ind in (n.iter/n.thin/2+1):(n.iter/n.thin)){
    for (m.ind in 1:m.iter){
      latent.pos=rbind(latent.pos,c(out.list[[vlg]]$sims.latent[n.ind,m.ind,(length(degrees.list[[vlg]])+1):(length(degrees.list[[vlg]])+9) ,]))
    }
  }
  latent.pos.muk=c(latent.pos.muk,list(latent.pos))
}

est.etak.list=list()
for (vlg in 1:102){
  est.etak=NULL
  for(n.ind in (n.iter/n.thin/2+1):(n.iter/n.thin)){
    for (m.ind in 1:m.iter){
      est.etak=rbind(est.etak,out.list[[vlg]]$sims[n.ind,m.ind,(length(out.list[[vlg]]$sims[1,1,])-9):(length(out.list[[vlg]]$sims[1,1,])-1)])
    }
  }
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

vlg=87
pdf(height=4.8,width=6.4,file=paste0(directory,'III/latent_plot_', vlg,'.pdf'))
par(mfrow=c(1,1))
plot(1,1,xlim=c(-pi,pi),ylim=c(-pi/2,pi/2),type='n',axes=F,xlab='',ylab='',main='')
axis(side=1,at=c(-(.25+pi),-(.1+(pi/2)),0,(pi/2),pi),labels=c(0,expression(pi/2),expression(pi),expression(3*pi/2),expression(2*pi)),cex.axis=1.5,las=1)
axis(side=2,at=c(-(.12+pi/2),(-.05+(-pi/4)),0,pi/4,pi/2),labels=c(0,expression(pi/4),expression(pi/2),expression(3*pi/4),expression(pi)),cex.axis=1.5,las=1)
s.sim=matrix(apply(round(latent.pos.allsamples[[vlg]],4),2,FUN=mean),byrow=F,ncol=3)
s.sim.theta<-array(dim=c(nrow(s.sim),2))
for(i in 1:nrow(s.sim)){
  t.t.tmp<-theta.fcn(as.numeric(s.sim[i,]))
  s.sim.theta[i,1]<-as.numeric(t.t.tmp[1])
  s.sim.theta[i,2]<-as.numeric(t.t.tmp[2])}
names=c('twins','govtempl','arrest','abroad','remarry','polygamy')
muk.est=matrix(apply(round(latent.pos.muk[[vlg]],4),2,FUN=mean),byrow=F,ncol=3)
theta=-pi/8
muk.est.rot=muk.est
muk.est.rot[,1]=muk.est[,1]*cos(theta)+muk.est[,3]*sin(theta)
muk.est.rot[,2]=muk.est[,2]
muk.est.rot[,3]=-muk.est[,1]*sin(theta)+muk.est[,3]*cos(theta)
muk.est=muk.est.rot

est.etak=apply(est.etak.list[[vlg]],2,FUN=mean)

#twins
s.sim=rvmf(n=1000,mu=muk.est[1,],k=est.etak[1])
s.sim.theta<-array(dim=c(nrow(s.sim),2))
for(i in 1:nrow(s.sim)){
  t.t.tmp<-theta.fcn(s.sim[i,])
  s.sim.theta[i,1]<-as.numeric(t.t.tmp[2])
  s.sim.theta[i,2]<-as.numeric(t.t.tmp[1])}
kd.tmp<-kde2d(x=s.sim.theta[,1],y=s.sim.theta[,2],n=50)
contour(kd.tmp,add=T,nlevels=5,lty=2,labcex = 1,vfont = c("serif symbol", "bold"))
text(y=as.numeric(theta.fcn(muk.est[1,]))[1]-0.4,x=as.numeric(theta.fcn(muk.est[1,]))[2]+0.8,col=1,labels=names[1],cex=1.2)

#govtempl
s.sim=rvmf(n=1000,mu=muk.est[2,],k=est.etak[2])
s.sim.theta<-array(dim=c(nrow(s.sim),2))
for(i in 1:nrow(s.sim)){
  t.t.tmp<-theta.fcn(s.sim[i,])
  s.sim.theta[i,1]<-as.numeric(t.t.tmp[2])
  s.sim.theta[i,2]<-as.numeric(t.t.tmp[1])}
kd.tmp<-kde2d(x=s.sim.theta[,1],y=s.sim.theta[,2],n=50)
contour(kd.tmp,add=T,col="skyblue4",nlevels=5,lty=2,labcex = 1,vfont = c("serif symbol", "bold"))
text(y=as.numeric(theta.fcn(muk.est[2,]))[1]+0.6,x=as.numeric(theta.fcn(muk.est[2,]))[2],labels=names[2],cex=1.2,col="skyblue4")

#arrest
s.sim=rvmf(n=1000,mu=muk.est[6,],k=est.etak[6])
s.sim.theta<-array(dim=c(nrow(s.sim),2))
for(i in 1:nrow(s.sim)){
  t.t.tmp<-theta.fcn(s.sim[i,])
  s.sim.theta[i,1]<-as.numeric(t.t.tmp[2])
  s.sim.theta[i,2]<-as.numeric(t.t.tmp[1])}
kd.tmp<-kde2d(x=s.sim.theta[,1],y=s.sim.theta[,2],n=50)
contour(kd.tmp,add=T,col="indianred3",nlevels=5,lty=2,labcex = 1,vfont = c("serif symbol", "bold"))
text(y=as.numeric(theta.fcn(muk.est[6,]))[1]+0.5,x=as.numeric(theta.fcn(muk.est[6,]))[2]+0.5,col="indianred3",labels=names[3],cex=1.2)

#abroad
s.sim=rvmf(n=1000,mu=muk.est[7,],k=est.etak[7])
s.sim.theta<-array(dim=c(nrow(s.sim),2))
for(i in 1:nrow(s.sim)){
  t.t.tmp<-theta.fcn(s.sim[i,])
  s.sim.theta[i,1]<-as.numeric(t.t.tmp[2])
  s.sim.theta[i,2]<-as.numeric(t.t.tmp[1])}
kd.tmp<-kde2d(x=s.sim.theta[,1],y=s.sim.theta[,2],n=50)
contour(kd.tmp,add=T,col=3,nlevels=5,lty=2,labcex = 1,vfont = c("serif symbol", "bold"))
text(y=as.numeric(theta.fcn(muk.est[7,]))[1]-0.6,x=as.numeric(theta.fcn(muk.est[7,]))[2]+0.2,col=3,labels=names[4],cex=1.2)

#remarry
s.sim=rvmf(n=1000,mu=muk.est[8,],k=est.etak[8])
s.sim.theta<-array(dim=c(nrow(s.sim),2))
for(i in 1:nrow(s.sim)){
  t.t.tmp<-theta.fcn(s.sim[i,])
  s.sim.theta[i,1]<-as.numeric(t.t.tmp[2])
  s.sim.theta[i,2]<-as.numeric(t.t.tmp[1])}
kd.tmp<-kde2d(x=s.sim.theta[,1],y=s.sim.theta[,2],n=50)
contour(kd.tmp,add=T,col=4,nlevels=5,lty=2,labcex = 1,vfont = c("serif symbol", "bold"))
text(y=as.numeric(theta.fcn(muk.est[8,]))[1]-0.8,x=as.numeric(theta.fcn(muk.est[8,]))[2],col=4,labels=names[5],cex=1.2)

#polygamy
s.sim=rvmf(n=1000,mu=muk.est[9,],k=est.etak[9])
s.sim.theta<-array(dim=c(nrow(s.sim),2))
for(i in 1:nrow(s.sim)){
  t.t.tmp<-theta.fcn(s.sim[i,])
  s.sim.theta[i,1]<-as.numeric(t.t.tmp[2])
  s.sim.theta[i,2]<-as.numeric(t.t.tmp[1])}
kd.tmp<-kde2d(x=s.sim.theta[,1],y=s.sim.theta[,2],n=50)
contour(kd.tmp,add=T,col="mediumvioletred",nlevels=5,lty=2,labcex = 1,vfont = c("serif symbol", "bold"))
text(y=as.numeric(theta.fcn(muk.est[9,]))[1]+0.5,x=as.numeric(theta.fcn(muk.est[9,])[2]),col="mediumvioletred",labels=names[6],cex=1.2)
dev.off()