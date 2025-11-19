####This file generates a workspace that has draws from the posterior for each village for the statistics used in the savings monitors experiments.  These can then be used in a errors in variables or regression model

#################now load here#########################
load(paste0(directory, 'data/distance.all_2.RData'))
load(paste0(directory, 'data/true_graph_statistics.RData'))
data.char = read.csv(paste0(directory, 'data/datachar.csv'))
savings.sub = read.csv(paste0(directory, 'data/savingssub.csv'))
#################now load here#########################

simulate.graph = function(z, g, eta, d.ARD, z.ARD, g.ARD) {
  n.ARD = length(g.ARD)
  adjexp = matrix(NA, nrow = n.ARD, ncol = n.ARD)
  diag(adjexp) = 0
  for (i in 1:(n.ARD - 1)) {
    for (j in (i + 1):n.ARD) {
      adjexp[i, j] = adjexp[j, i] = min(
        exp(g.ARD[i] + g.ARD[j] + eta * sum(z.ARD[i, ] * z.ARD[j, ])),
        2
      )
    }
  }
  const = sum(exp(d.ARD)) / sum(adjexp)
  n = length(g)
  adj = matrix(NA, nrow = n, ncol = n)
  diag(adj) = 0
  for (i in 1:(n - 1)) {
    for (j in (i + 1):n) {
      p.ij = exp(g[i] + g[j] + eta * sum(z[i, ] * z[j, ])) * const
      edge = rbinom(n = 1, size = 1, prob = min(p.ij, 1))
      adj[i, j] = adj[j, i] = edge
    }
  }
  return(adj)
}

getQ = function(g, i.vec, j.vec, n) {
  graphi = graph.adjacency(g, mode = "undirected")
  theta = 1 / evcent(graphi, scale = F)$value
  pMatrix = matrix(0, nrow = n, ncol = n)
  for (i in 1:6) {
    pMatrix = pMatrix + (theta * g) %^% i
  }
  Z = pMatrix %*% pMatrix
  ans = rep(NA, length(i.vec))
  for (i in 1:length(i.vec)) {
    ans[i] = Z[i.vec[i], j.vec[i]]
  }
  return(ans)
}

getQcent = function(g) {
  graphi = graph.adjacency(g, mode = "undirected")
  ans = evcent(graphi, scale = F)$vector
  return(ans)
}

#N.sim.vlg=100
N.sim.param = 1000
#N.sim.g=15
vlg.indices = unique(savings.sub$vlg)
num.vlgs = length(vlg.indices)
qstatARD = list()
#list of villages with each village having t(#savers*nsims) matrices
mcentARD = list()
#list of villages with each village having t(#pple in vlg*nsims) matrices

for (i in 1:length(vlg.indices)) {
  print(i)
  vlg = vlg.indices[i]
  n = length(degrees.list[[vlg]])
  df.vlg = savings.sub[which(savings.sub$vlg == vlg), ]
  qstatARD.tmp = matrix(nrow = N.sim.param, ncol = length(df.vlg$saver.id))
  mcentARD.tmp = matrix(nrow = N.sim.param, ncol = n)
  #############################################
  for (j in 1:N.sim.param) {
    param_ind = sample(1:450, size = 1)
    z = matrix(
      output[[vlg]]$est.latent.pos.all[param_ind, ],
      byrow = F,
      ncol = 3
    )
    z.ARD = matrix(
      output[[vlg]]$est.latent.pos.ARD[param_ind, ],
      byrow = F,
      ncol = 3
    )
    eta = output[[vlg]]$est.eta.ARD[param_ind]
    d.ARD = output[[vlg]]$est.degrees.ARD[param_ind, ]
    g.ARD = output[[vlg]]$est.gi.ARD[param_ind, ]
    gi = output[[vlg]]$est.gi.all[param_ind, ]
    sampled_g = simulate.graph(z, gi, eta, d.ARD, z.ARD, g.ARD)
    #compute statistics we care about
    q_ij = getQ(sampled_g, df.vlg$saver.id, df.vlg$monitor.id, n)
    qstatARD.tmp[j, ] = q_ij
    cent = getQcent(sampled_g)
    mcentARD.tmp[j, ] = cent
  }
  qstatARD = c(qstatARD, list(qstatARD.tmp))
  mcentARD = c(mcentARD, list(mcentARD.tmp))
}
save.image(
  file = paste0(directory, 'data/20190314_simulate_statistics_nostd.RData')
)
