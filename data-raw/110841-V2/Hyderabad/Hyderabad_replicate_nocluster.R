#This file replicates the results using the Hyderabad data from
#E. Breza, A. Chandrasekhar, T. McCormick, and M. Pan
#``Using aggregated relational data to feasibly identify network structure without network data.”

#This file utilizes three different directories
#I Runs the MCMC algorithm to estimate network statistics
#II Takes estimated network statistics from the MCMC and includes them in regression models, replicates Table 3
#III Replicates Figure 1 (plot of latent positions)

#Note that I and II involve substantial computation.  I requires fitting a Bayesian model with 
# MCMC for 102 villages.  II requires drawing multiple graphs given posterior estimates 
# of the formation model parameters.  II was performed using a parallel computing cluster.
# We have included flags to skip this heavy computation and included relevant intermediate files.

# This file is designed to utilize intermediate files instead of using a cluster.  The 
# user can still decide whether or not to run the MCMC.

#all packages required
library(Rfast)
library(MASS)
library(readstata13)
library(igraph)

#Computing options
#MCMC If true this step runs the MCMC in the Hyderabad/I directory.  
#This will likely take serveral hours or even a day or more on most machines.
run.MCMC=FALSE

#specify reference directory
directory="/Users/tylermccormick/Dropbox/ZombiesPrediction/AER/Data Revision v3/Hyderabad/"

data=read.csv(paste0(directory,'data/ARD_all.csv'))
totalsize=read.dta13("data/SlumSize_Census.dta")

ARD.data.list=list()
char.data.list=list()
total.prop=NULL
degrees.list=list()
trt=NULL
N.list=NULL
for (vlg in c((1:24),(26:60),(62:104))){
  data.villagei=data[which(data$slumid==vlg),]
  ARD.data.list=c(ARD.data.list,list(data.villagei[,c(7,9,11,13,15,17,19,21,23)+2]))
  char.data.list=c(char.data.list,list(data.villagei[,c(7,9,11,13,15,17,19,21,23)+1]))
  total.prop=c(total.prop,length(which(data.villagei[,c(7,9,11,13,15,17,19,21,23)+1]==1))/dim(data.villagei)[1])
  degrees.list=c(degrees.list,list(data.villagei$degree))
  trt=c(trt,data.villagei$assignment[1])
  N.list=c(N.list,data.villagei$N[1])
}


if(run.MCMC==TRUE){
  source(paste0(directory,'I/urban_sample_cluster.R'))
# this generates three intermediate files which are required
# to generate graph statistics in the next step.
  #data/est.degrees.list.all_fix3.RData
  #data/est.eta_fix3.RData
  #data/est.gi.all_fix3.RData
  #data/latent.pos.allsamples_fix3.RData
  #data/out.list_urban_fix3.RData
  
#Replicate figure 1 using the output just created
  source(paste0(directory,'III/latent_plot.R'))
  #output figure is in the III directory
}

if(run.MCMC==FALSE){
  #Replicate figure 1 using the intermediate files
  load(paste0(directory,'data/out.list_urban_fix3.RData'))
  load(paste0(directory,'data/latent.pos.allsamples_fix3.RData'))
  source(paste0(directory,'III/latent_plot.R'))
  #output figure is in the III directory
}


source(paste0(directory,'II/regression.R'))



###################
####output for Table 3#########
###################


###############
#SD on the intercepts, in order of appearance L to R in the table
Intsd<-c(round(sd(psupb0),4),
round(sd(b0sout2),4),
round(sd(pout2b0),4))

###############
#SD on slopes, in order of appearance L to R in the table
Slopesd<-c(round(sd(psubp1),4),
round(sd(b1sout2),4),
round(sd(pout2b1),4))

###############
###############coefficients
#Intercepts, in order of appearance, L to R in table
Intercepts<-c(round(lm(formula = psup ~ as.factor(asgn) + as.factor(strt))$coefficients[1],4),
round(lm(formula = sout2 ~ as.factor(asgn) + as.factor(strt))$coefficients[1],4),
round(lm(pout2~as.factor(avil))$coefficients[1],4))

#Slopes, in order of appearance, L to R in table
Slopes<-c(round(lm(formula = psup ~ as.factor(asgn) + as.factor(strt))$coefficients[2],4),
round(lm(formula = sout2 ~ as.factor(asgn) + as.factor(strt))$coefficients[2],4),
round(lm(pout2~as.factor(avil))$coefficients[2],4))

##sample sizes
SS<-c(length(lm(formula = psup ~ as.factor(asgn) + as.factor(strt))$residuals),
length(lm(formula = sout2 ~ as.factor(asgn) + as.factor(strt))$residuals),
length(lm(pout2~as.factor(avil))$residuals))

###mean of response variable
#summary(sout2[-c(which(is.na(psup)==T))])
Response<-c(summary(psup)[4],summary(sout2)[4],
summary(pout2)[4])

outmat=rbind(Intercepts,Intsd,Slopes,Slopesd, SS, Response)
colnames(outmat)<-c("data","est","graph")
write.csv(outmat, file=paste0(directory,'table3.csv'))

