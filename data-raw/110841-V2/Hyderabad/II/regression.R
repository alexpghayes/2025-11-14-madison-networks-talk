##This file runs the regressions and computes the bootstrap SEs

hdata = read_csv(here(
  "data-raw",
  "110841-V2",
  "Hyderabad",
  "data",
  "ARD_all.csv"
))
na.fcn = function(x) {
  sum(is.na(x))
}

#take the mean across the statistics
#14, 18, 21, 22, 25,27, 32
vlg.indices = c((1:24), (26:60), (62:104))
pout2 = NULL
sout2 = NULL
asgn = strt = psup = NULL
avil = NULL
vout = NULL
avout = NULL

ns = NULL
N.list = NULL
for (vv in 1:length(vlg.indices)) {
  ns = c(ns, sum(sum(hdata$slumid == vlg.indices[vv])))
  N.list = c(N.list, unique(hdata[hdata$slumid == vlg.indices[vv], "N"]))
}
N.list <- as.numeric(N.list)
#remove 60 b/c of data quality issues, results are robust
exclude = c(vlg.indices[which(ns / N.list < .2)])
use = NULL
for (mmm in 1:length(vlg.indices)) {
  vlg = vlg.indices[mmm]
  if (sum(vlg == exclude) == 0) {
    use = c(use, vlg)
    load(paste0(directory, "data/support_vlg", vlg, ".RData", sep = ''))
    #load(paste0("/Users/tylermccormick/Dropbox/tzombies/032019_Hyderabad/support_vlg",vlg,".RData",sep=''))
    #####here######
    pout2 = c(pout2, mean(proximity.tmp2, na.rm = T))
    #####here######

    na.tmp = which(unlist(lapply(z.out, na.fcn)) > 0)
    if (length(na.tmp) > 0) {
      #	print(vlg)
      sout2 = c(
        sout2,
        rowMeans(
          support.tmp2[, -c(na.tmp)] / (graphdeg.tmp2[, -c(na.tmp)] + .00001)
        )[1:sum(hdata$slumid == vlg)]
      )
    }
    if (length(na.tmp) == 0) {
      sout2 = c(
        sout2,
        rowMeans(support.tmp2 / (graphdeg.tmp2 + .00001))[
          1:sum(hdata$slumid == vlg)
        ]
      )
    }
    vout = c(vout, hdata[hdata$slumid == vlg, 'slumid'])
    avil = c(avil, unique(hdata[hdata$slumid == vlg, 'assignment']))
    avout = c(avout, unique(hdata[hdata$slumid == vlg, 'slumid']))
    asgn = c(asgn, hdata[hdata$slumid == vlg, 'assignment'])
    strt = c(strt, hdata[hdata$slumid == vlg, 'stratum'])
    psup.tmp = hdata[hdata$slumid == vlg, 'shared_degree'] /
      hdata[hdata$slumid == vlg, 'degree']
    psup = c(psup, psup.tmp)
  }
}


lm(formula = psup ~ as.factor(asgn) + as.factor(strt))
lm(formula = sout2 ~ as.factor(asgn) + as.factor(strt))
lm(pout2 ~ as.factor(avil))


nvsamp = 5000
b1sout2 = b0sout2 = NULL
psupb0 = psubp1 = NULL
pout2b0 = pout2b1 = NULL


dat.all = cbind(sout2, psup, strt, asgn, vout)
colnames(dat.all) = c("sout2", "psup", "strt", "asgn", "vout")
dat.prox = cbind(pout2, avil, avout)
colnames(dat.prox) = c("pout2", "avil", "avout")

vlg.use = vlg.indices[which(is.na(match(vlg.indices, exclude)))]
for (vv in 1:nvsamp) {
  vsamp = sample(vlg.use, length(vlg.use), replace = T)
  data.tmp = NULL
  vildat = NULL
  for (vvv in 1:length(vsamp)) {
    tmpdata = dat.all[which(dat.all[, 'vout'] == vsamp[vvv]), ]
    data.tmp = rbind(data.tmp, tmpdata)
    tmpvildata = dat.prox[which(dat.prox[, 'avout'] == vsamp[vvv]), ]
    vildat = rbind(vildat, tmpvildata)
  }
  pr.tmp2 = lm(pout2 ~ as.factor(avil), data = data.frame(vildat))
  #
  s2.tmp = lm(
    sout2 ~ as.factor(asgn) + as.factor(strt),
    data = data.frame(data.tmp)
  )
  ps.tmp = lm(
    psup ~ as.factor(asgn) + as.factor(strt),
    data = data.frame(data.tmp)
  )
  b0sout2 = c(b0sout2, coef(s2.tmp)[1])
  b1sout2 = c(b1sout2, coef(s2.tmp)[2])
  psupb0 = c(psupb0, coef(ps.tmp)[1])
  psubp1 = c(psubp1, coef(ps.tmp)[2])
  pout2b0 = c(pout2b0, coef(pr.tmp2)[1])
  pout2b1 = c(pout2b1, coef(pr.tmp2)[2])
  if (vv %% 100 == 0) {
    print(vv)
  }
}
