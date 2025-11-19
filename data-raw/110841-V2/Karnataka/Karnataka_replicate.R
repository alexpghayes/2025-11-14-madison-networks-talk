#This file replicates the results using the Karnataka data from
#E. Breza, A. Chandrasekhar, T. McCormick, and M. Pan
#``Using aggregated relational data to feasibly identify network structure without network data.”

#This file utilizes three different directories
#I Runs the MCMC algorithm to estimate network statistics
#II Takes estimated network statistics from the MCMC and includes them in regression models, replicates Tables 1+2
#III Replicates Figure 3 (plot of latent positions)

#Note that I and II involve substantial computation.  I requires fitting a Bayesian model with
# MCMC for 102 villages.  II requires drawing multiple graphs given posterior estimates
# of the formation model parameters.
# We have included flags to skip this heavy computation and included relevant intermediate files.

#all packages required
library(Rfast)
library(igraph)
library(readstata13)
library(expm)
library(R.matlab)
library(MASS)

#Computing options
#MCMC If true this step runs the MCMC in the Karnataka/I directory.
#This will likely take serveral hours or even a day or more on most machines.
run.MCMC = FALSE

#Regression simulations
#Take draws of graphs with the formation parameters listed in Karnataka/I.  This could
#also take several hours or a day.
run.regsim = FALSE

#specify reference directory
directory = here::here("data-raw", "110841-V2", "Karnataka/")


load(paste0(directory, 'data/distance.all_2.RData'))
load(paste0(directory, 'data/true_graph_statistics.RData'))
data.char = read.csv(paste0(directory, 'data/datachar.csv'))
data.use.constructARD = read.csv(paste0(directory, 'data/constructARD.csv'))


# extract ARD dataset to use in further replication attempts
# i think this data is for table 2
y = data.use.constructARD[, c(4:10, 12) + 4]
y[which(y < 0, arr.ind = T)] = NA
y = as.matrix(y)
trait = as.matrix(
  data.char[, c(4:10, 12) + 4] == 1
)
data.char

# y is 4799 x 8, trait is 4799 by 8

#run the MCMC on each village and store relvant output
if (run.MCMC == T) {
  #load functions to do the MCMC and generate graphs
  source(paste0(directory, 'I/main.R'))
  #this will likely take several days to run on a high end laptop
  output = list()
  out.list = list()
  for (vlg in 1:75) {
    y = data.use.constructARD[
      data.use.constructARD$village.id == vlg,
      c(4:10, 12) + 4
    ]
    y[which(y < 0, arr.ind = T)] = NA
    y = as.matrix(y)
    trait = as.matrix(
      data.char[data.char$village.id == vlg, c(4:10, 12) + 4] == 1
    )
    muk.fix.ind = c(1, 2, 4, 6)
    muk.fix <- matrix(NA, 4, 3)
    muk.fix[1, ] <- c(-0.5710756, 0.5546369, 0.6051864)
    muk.fix[2, ] <- c(0.1828646, 0.6000253, -0.7788005)
    muk.fix[3, ] <- c(0.203456, 1.245809e-17, -0.9790841)
    muk.fix[4, ] <- c(-0.08311739, -0.3074632, 0.9479229)

    ARD.ind = data.use.constructARD[
      which(data.use.constructARD$village.id == vlg),
    ]$hh.ind
    result = main(
      y = y,
      total.prop = total.prop[vlg],
      muk.fix = muk.fix,
      trait = trait,
      ARD.ind = ARD.ind,
      n.iter = 3000,
      m.iter = 3,
      n.thin = 10,
      is.sample = TRUE,
      distance.matrix = distance.all[[vlg]],
      Knn.K = 5
    )
    output = c(output, list(result))
    save(output, file = paste0(directory, 'output_2.RData'))
    out.list = c(out.list, list(result$out))
    save(out.list, file = paste0(directory, "out.list_Karnataka.RData"))
  }
}

if (run.regsim == TRUE) {
  #simulate graph statistics for each village
  #Note this takes the output from the complete MCMC,
  #so running regsim==T requires run.MCMC==T
  #Will likely take several hours to a couple of days depending on setup
  source(paste0(directory, 'II/simulate_statistics_allvillages.R'))
}


if (run.regsim == FALSE) {
  load(paste0(directory, 'data/20190314_simulate_statistics_nostd.RData'))
}

source(paste0(directory, 'II/run_regressions_allvillages.R'))

##Results for Table 1
##Signaling value of monitor, full graph
mean(betas.qTRUE)
sd(betas.qTRUE)

#Signaling value of monitor, predicted
mean(betas.qARD)
sd(betas.qARD)

t1mat <- rbind(
  c(mean(betas.qTRUE), mean(betas.qARD)),
  c(sd(betas.qTRUE), sd(betas.qARD))
)
rownames(t1mat) <- c("est", "sd")
colnames(t1mat) <- c("full graph", "estimated")
write.csv(t1mat, file = paste0(directory, 'table1.csv'))


##Results for table 2
#Predicted monitor centrality with ARD, Standardized
mean(betas.t)
sd(betas.t)

##Monitor centrality with full network data, Standardized
mean(betas.ARD)
sd(betas.ARD)

t2mat <- rbind(c(mean(betas.t), mean(betas.ARD)), c(sd(betas.t), sd(betas.ARD)))
rownames(t2mat) <- c("est", "sd")
colnames(t2mat) <- c("full graph", "estimated")
write.csv(t2mat, file = paste0(directory, 'table2.csv'))


#Figure 3
if (run.MCMC == FALSE) {
  load(paste0(directory, 'data/out.list_Karnataka.RData'))
}
source(paste0(directory, 'III/savings_monitors_latent_plot.R'))
##pdf files are in III/latent_pics/
