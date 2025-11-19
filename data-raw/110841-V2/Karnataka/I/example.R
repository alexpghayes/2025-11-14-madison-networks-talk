library(igraph)
library(Rfast)
directory = here::here("data-raw", "110841-V2", "Karnataka/")


load(paste0(directory, 'data/distance.all_2.RData'))
load(paste0(directory, 'data/true_graph_statistics.RData'))
data.char = read.csv(paste0(directory, 'data/datachar.csv'))
data.use.constructARD = read.csv(paste0(directory, 'data/constructARD.csv'))


total.prop = NULL
x.axis = NULL
for (vlg in 1:75) {
  villagei = data.char[which(data.char$village.id == vlg), ]
  villagei[which(villagei < 0, arr.ind = T)] = NA
  n = dim(villagei)[1]
  temp = sum(x.axis)
  for (k in c(4:10, 12)) {
    x.axis = c(
      x.axis,
      sum(as.numeric(villagei[, k + 4] == 1), na.rm = T) /
        length(!is.na(villagei[, k + 4]))
    )
  }
  total.prop = c(total.prop, sum(x.axis) - temp)
}

source(paste0(directory, 'I/main.R'))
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
