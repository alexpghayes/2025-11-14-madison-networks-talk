#This file replicates the results using the Hyderabad data from
#E. Breza, A. Chandrasekhar, T. McCormick, and M. Pan
#``Using aggregated relational data to feasibly identify network structure without network data.”

#There are three different directories required to replicate the results
#I Runs the MCMC algorithm to estimate network statistics
#II Takes estimated network statistics from the MCMC and includes them in regression models, replicates Table 3
#III Replicates Figure 1 (plot of latent positions)

#This file runs the MCMC sampler to get posterior parameter estimates.  It produces output .RData
#files required to simulate graphs.  It also replicates the figure.

#all packages required
library(Rfast)
library(MASS)
library(readstata13)
library(igraph)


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

