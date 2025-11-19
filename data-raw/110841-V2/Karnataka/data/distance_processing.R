directory = here::here("data-raw", "110841-V2", "Karnataka/")
load(paste0(directory, 'data/zdata.RData'))
load(paste0(directory, 'data/znets.RData'))
load(paste0(directory, 'data/hh.features.new.RData'))

dist.m.caste = matrix(NA, nrow = 5, ncol = 5)
diag(dist.m.caste) = 0
dist.m.caste[1, 2] = dist.m.caste[2, 1] = 1
dist.m.caste[1, 3] = dist.m.caste[3, 1] = 2
dist.m.caste[1, 4] = dist.m.caste[4, 1] = 3
dist.m.caste[1, 5] = dist.m.caste[5, 1] = 3
dist.m.caste[2, 3] = dist.m.caste[3, 2] = 3
dist.m.caste[2, 4] = dist.m.caste[4, 2] = 4
dist.m.caste[2, 5] = dist.m.caste[5, 2] = 4
dist.m.caste[3, 4] = dist.m.caste[4, 3] = 2
dist.m.caste[3, 5] = dist.m.caste[5, 3] = 2
dist.m.caste[4, 5] = dist.m.caste[5, 4] = 1

dist.m.rooms = matrix(1, nrow = 3, ncol = 3)
diag(dist.m.rooms) = 0

dist.m.elec = matrix(NA, nrow = 3, ncol = 3)
diag(dist.m.elec) = 0
dist.m.elec[1, 2] = dist.m.elec[2, 1] = 2
dist.m.elec[1, 3] = dist.m.elec[3, 1] = 3
dist.m.elec[2, 3] = dist.m.elec[3, 2] = 1

dist.m.house = matrix(NA, nrow = 5, ncol = 5)
diag(dist.m.house) = 0
dist.m.house[1, 2] = dist.m.house[2, 1] = 1
dist.m.house[1, 3] = dist.m.house[3, 1] = 2
dist.m.house[1, 4] = dist.m.house[4, 1] = 2
dist.m.house[1, 5] = dist.m.house[5, 1] = 3
dist.m.house[2, 3] = dist.m.house[3, 2] = 2
dist.m.house[2, 4] = dist.m.house[4, 2] = 2
dist.m.house[2, 5] = dist.m.house[5, 2] = 3
dist.m.house[3, 4] = dist.m.house[4, 3] = 1
dist.m.house[3, 5] = dist.m.house[5, 3] = 2
dist.m.house[4, 5] = dist.m.house[5, 4] = 2


dist.m.roof = matrix(NA, nrow = 5, ncol = 5)
diag(dist.m.roof) = 0
dist.m.roof[1, 2] = dist.m.roof[2, 1] = 2
dist.m.roof[1, 3] = dist.m.roof[3, 1] = 2
dist.m.roof[1, 4] = dist.m.roof[4, 1] = 2
dist.m.roof[1, 5] = dist.m.roof[5, 1] = 4
dist.m.roof[2, 3] = dist.m.roof[3, 2] = 1
dist.m.roof[2, 4] = dist.m.roof[4, 2] = 1
dist.m.roof[2, 5] = dist.m.roof[5, 2] = 2
dist.m.roof[3, 4] = dist.m.roof[4, 3] = 1
dist.m.roof[3, 5] = dist.m.roof[5, 3] = 3
dist.m.roof[4, 5] = dist.m.roof[5, 4] = 3

dist.m.occu = matrix(1, nrow = 14, ncol = 14)
diag(dist.m.occu) = 0
occu.g1 = c(1, 4, 7, 12, 13)
occu.g2 = c(2, 5, 8, 10)
occu.g3 = c(3, 6, 9, 11, 14)
for (i in 1:13) {
  for (j in (i + 1):14) {
    if (
      !((i %in% occu.g1 & j %in% occu.g1) |
        (i %in% occu.g2 & j %in% occu.g2) |
        (i %in% occu.g3 & j %in% occu.g3))
    ) {
      dist.m.occu[i, j] = dist.m.occu[j, i] = 2
    }
  }
}

alpha = exp(1)
calc.distance = function(f.i, f.j) {
  dist = 0
  if (!is.na(f.i$hhcaste2_0)) {
    ratio = alpha^dist.m.caste[f.i$hhcaste2_0, f.j$hhcaste2_0]
  } else {
    ratio = 1
  }
  dist = (f.i$longitude - f.j$longitude)^2 + (f.i$latitude - f.j$latitude)^2
  if (!is.na(f.i$hhroom4_2)) {
    dist = dist + dist.m.rooms[f.i$hhroom4_2, f.j$hhroom4_2]
  }
  if (!is.na(f.i$hhelec4_3)) {
    dist = dist + dist.m.elec[f.i$hhelec4_3, f.j$hhelec4_3]
  }
  if (!is.na(f.i$hhoccu3_0)) {
    dist = dist + dist.m.occu[f.i$hhoccu3_0, f.j$hhoccu3_0]
  }
  if (!is.na(f.i$hhroof)) {
    dist = dist + dist.m.roof[f.i$hhroof, f.j$hhroof]
  }
  dist = dist * ratio
  return(as.numeric(dist))
}


network.list = list()
degrees.list = list()
centrality.list = list()
closeness.list = list()
betweenness.list = list()
count.triangle.list = list()
support.list = list()
max.eigenvalue.list = NULL
average.path.length.list = NULL
diameter.list = NULL
fraction.giant.component = NULL
num.components.list = NULL
for (i in c(1:12, 14:21, 23:77)) {
  reluse = 1
  villagei.adj = as.matrix(znets[[1]][[i]][[1]][[reluse]][[1]])
  for (reluse in c(2:11, 13)) {
    villagei.adj = pmax(
      villagei.adj,
      as.matrix(znets[[1]][[i]][[1]][[reluse]][[1]]),
      na.rm = T
    )
  }
  n = dim(villagei.adj)[1]
  network.list = c(network.list, list(villagei.adj))
  graphi = graph.adjacency(villagei.adj, mode = 'undirected')
  degrees.list = c(degrees.list, list(rowSums(villagei.adj)))
  centrality = evcent(graphi, scale = F)$vector
  centrality.list = c(centrality.list, list(centrality))
  closeness.list = c(closeness.list, list(closeness(graphi)))
  betweenness.list = c(betweenness.list, list(betweenness(graphi)))
  count.triangle.list = c(count.triangle.list, list(count_triangles(graphi)))
  max.eigenvalue.list = c(max.eigenvalue.list, evcent(graphi, scale = F)$value)
  average.path.length.list = c(average.path.length.list, mean_distance(graphi))
  diameter.list = c(diameter.list, diameter(graphi))
  fraction.giant.component = c(
    fraction.giant.component,
    max(components(graphi)$csize) / n
  )
  num.components.list = c(num.components.list, count_components(graphi))
  support.t = NULL
  for (ind in 1:n) {
    nb = which(graphi[ind, ] == 1)
    if (length(nb) >= 2) {
      support.t = c(support.t, length(which(rowSums(graphi[nb, nb]) > 0)))
    } else {
      support.t = c(support.t, 0)
    }
  }
  support.list = c(support.list, list(support.t))
}

zdata.one = zdata[!duplicated(zdata$calc_hh_id), ]
zdata.one$village.id = as.numeric(c(
  substr(zdata.one$calc_hh_id[1:529], 1, 1),
  substr(zdata.one$calc_hh_id[530:dim(zdata.one)[1]], 1, 2)
))
for (i in 1:length(zdata.one$village.id)) {
  if (zdata.one$village.id[i] > 22) {
    zdata.one$village.id[i] = zdata.one$village.id[i] - 2
  } else if (zdata.one$village.id[i] > 13) {
    zdata.one$village.id[i] = zdata.one$village.id[i] - 1
  }
}

zdata.hh.id = NULL
for (vlg in 1:75) {
  village = zdata.one[which(zdata.one$village.id == vlg), ]
  village$hh.id = rep(NA, dim(village)[1])
  for (i in 1:dim(village)[1]) {
    village$hh.id[i] = which(
      hh.features.list[[vlg]]$newhhid == village$calc_hh_id[i]
    )
  }
  zdata.hh.id = c(zdata.hh.id, village$hh.id)
}
zdata.one$hh.ind = zdata.hh.id

data.use = subset(
  zdata.one,
  select = c(
    village.id,
    hh.ind,
    calc_hh_id,
    calc_gender,
    s2_2_num_twin_birth,
    s2_4_num_kas,
    s2_6_num_child_blw18,
    s2_8_num_10th,
    s2_10_num_ug_vlg,
    s2_12_num_4whelr_vlg,
    s2_14_vlg_tractor,
    s2_16_vlg_vhcle,
    s2_18_vlg_disease,
    s2_20_greatr_1wife_vlg,
    s2_22vlg_widow,
    s2_24vlg_leader
  )
)
data.use = data.use[-which(is.na(data.use), arr.ind = T)[, 1], ]
data.char = subset(
  zdata.one,
  select = c(
    village.id,
    hh.ind,
    calc_hh_id,
    calc_gender,
    s2_1_twin_birth,
    s2_3_kas,
    s2_5_child_blw18,
    s2_7_10th,
    s2_9_hh_ug,
    s2_11_hh_4whelr,
    s2_13_hh_tractor,
    s2_15_hh_vhcle,
    s2_17_hh_disease,
    s2_19_greatr_1wife_hh,
    s2_21hh_widow,
    s2_23hh_leader
  )
)
data.char = data.char[-which(is.na(data.char), arr.ind = T)[, 1], ]

network.list.subset = list()
degrees.list.subset = list()
centrality.list.subset = list()
closeness.list.subset = list()
betweenness.list.subset = list()
max.eigenvalue.list.subset = NULL
avg.dist.list.subset = list()
for (i in 1:75) {
  network.list.subset = c(
    network.list.subset,
    list(network.list[[i]][
      data.use[which(data.use$village.id == i), ]$hh.ind,
      data.use[which(data.use$village.id == i), ]$hh.ind
    ])
  )
  graphi = graph.adjacency(network.list.subset[[i]], mode = 'undirected')
  degrees.list.subset = c(
    degrees.list.subset,
    list(rowSums(network.list.subset[[i]]))
  )
  centrality = evcent(graphi, scale = F)$vector
  centrality.list.subset = c(centrality.list.subset, list(centrality))
  max.eigenvalue.list.subset = c(
    max.eigenvalue.list.subset,
    evcent(graphi, scale = F)$value
  )
  closeness.list.subset = c(closeness.list.subset, list(closeness(graphi)))
  betweenness.list.subset = c(
    betweenness.list.subset,
    list(betweenness(graphi))
  )
  dist.table = as.matrix(distances(graphi))
  avg.dist = mean(1 / dist.table[upper.tri(dist.table, diag = FALSE)])
  avg.dist.list.subset = c(avg.dist.list.subset, avg.dist)
}

data.use.constructARD = data.use
for (i in 1:75) {
  data.char.vlg = data.char[which(data.char$village.id == i), ]
  for (k in 1:12) {
    if (length(which(data.char.vlg[, (k + 4)] == 1)) > 1) {
      data.use.constructARD[
        which(data.use.constructARD$village.id == i),
        k + 4
      ] = rowSums(network.list.subset[[i]][, which(
        data.char.vlg[, (k + 4)] == 1
      )])
    } else if (length(which(data.char.vlg[, (k + 4)] == 1)) == 1) {
      data.use.constructARD[
        which(data.use.constructARD$village.id == i),
        k + 4
      ] = (network.list.subset[[i]][, which(data.char.vlg[, (k + 4)] == 1)])
    } else {
      data.use.constructARD[
        which(data.use.constructARD$village.id == i),
        k + 4
      ] = numeric(length(which(data.use.constructARD$village.id == i)))
    }
  }
}

distance.all = list()
for (vlg in 1:75) {
  print(vlg)
  hh.features.i = hh.features.list[[vlg]]
  n = dim(hh.features.i)[1]
  n.ARD = dim(data.use.constructARD[
    which(data.use.constructARD$village.id == vlg),
  ])[1]
  n.nonARD = n - n.ARD
  ARD.ind = data.use.constructARD[
    which(data.use.constructARD$village.id == vlg),
  ]$hh.ind
  non.ARD.ind = c(1:n)[!(c(1:n) %in% ARD.ind)]
  dis.matrix = matrix(NA, nrow = n.nonARD, ncol = n.ARD)
  for (i in 1:n.nonARD) {
    for (j in 1:n.ARD) {
      dis.matrix[i, j] = calc.distance(
        hh.features.i[non.ARD.ind[i], ],
        hh.features.i[ARD.ind[j], ]
      )
    }
  }
  distance.all = c(distance.all, list(dis.matrix))
}
