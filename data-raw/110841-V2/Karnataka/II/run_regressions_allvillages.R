#true statistics

load(paste0(directory, 'data/qTRUE.RData'))
load(paste0(directory, 'data/mcent.RData'))

#reputation data
reputation.sub = read.csv(paste0(directory, '/data/reputationsub.csv'))

getlm_repu = function(df) {
	mod = lm(responsible ~ q, data = df)
	return(mod$coefficients[2])
}

##Take the mean across the statistics
qout = NULL
cout = NULL
for (m in 1:length(vlg.indices)) {
	#using q
	v.tmp = vlg.indices[m]
	df.vlg.q = savings.sub[which(savings.sub$vlg == v.tmp), ]
	#original regression
	q.tmp.est = colMeans((qstatARD[[m]]))
	q.tmp.var = apply(qstatARD[[m]], 2, var)
	q.tmp.true = qstatTRUE[[m]] #qstatTRUE$qTRUE[qstatTRUE$vlg==v.tmp]
	df.vlg.q$qARD = q.tmp.est
	df.vlg.q$varARD = q.tmp.var
	df.vlg.q$qTRUE = t(q.tmp.true)
	qout = rbind(qout, df.vlg.q)

	#using centrality
	df.vlg.c = reputation.sub[which(reputation.sub$vlg == v.tmp), ]
	c.tmp.est = apply((mcentARD[[m]]), 2, mean)
	c.tmp.err = apply(
		(mcentARD[[m]] - mcentTRUE[[m]][1, ])[, df.vlg.c$monitor.id],
		2,
		mean
	)
	c.tmp.var = apply(mcentARD[[m]], 2, var)
	c.tmp.true = mcentTRUE[[m]]
	df.vlg.c$centARD = c.tmp.est[df.vlg.c$monitor.id]
	df.vlg.c$varARD = c.tmp.var[df.vlg.c$monitor.id]
	df.vlg.c$centTRUE = c.tmp.true[df.vlg.c$monitor.id]
	df.vlg.c$centERR = c.tmp.err
	cout = rbind(cout, df.vlg.c)
}

lm.res = function(cent, respons, mon) {
	mod = lm(respons ~ cent + as.factor(mon))
	return(mod$coefficients[2])
}

# cout
nvsamp = 1000
betas.ARD = NULL
betas.fe = NULL
betas.t = NULL
for (vv in 1:nvsamp) {
	vsamp = sample(vlg.indices, length(vlg.indices), replace = T)
	data.tmp = NULL
	c.tmp = NULL
	for (vvv in 1:length(vsamp)) {
		tmpdata = cout[which(cout$vlg == vsamp[vvv]), ]
		data.tmp = rbind(data.tmp, tmpdata)
	}
	cs = data.tmp$centARD / sd(data.tmp$centARD)
	ct = data.tmp$centTRUE / sd(data.tmp$centTRUE)
	lmtmp_ARD = lm(responsible ~ cs, data = data.tmp)
	lmtmp_true = lm(responsible ~ ct, data = data.tmp)
	lmtmp_fe = lm(
		responsible ~ centARD + factor(vlg) + factor(monitor.id),
		data = data.tmp
	)
	betas.ARD = c(betas.ARD, coef(lmtmp_ARD)[2])
	betas.fe = c(betas.fe, coef(lmtmp_fe)[2])
	betas.t = c(betas.t, coef(lmtmp_true)[2])
	if (vv %% 100 == 0) {
		print(vv)
	}
}
###################################################################
###################################################################
###################################################################
####################q statistic	   #################################
###################################################################
###################################################################
###################################################################
nvsamp = 1000
betas.qARD = NULL
betas.qTRUE = NULL
for (vv in 1:nvsamp) {
	vsamp = sample(vlg.indices, length(vlg.indices), replace = T)
	data.tmp = NULL
	c.tmp = NULL
	for (vvv in 1:length(vsamp)) {
		tmpdata = qout[which(qout$vlg == vsamp[vvv]), ]
		data.tmp = rbind(data.tmp, tmpdata)
	}
	qtmpARD = (data.tmp$qARD - mean(data.tmp$qARD)) / sd(data.tmp$qARD)
	qtmpTRUE = (data.tmp$qTRUE - mean(data.tmp$qTRUE)) / sd(data.tmp$qTRUE)
	###
	lmtmpARD = lm(
		SE_logsavingbal_saver ~
			qtmpARD +
				log_saving_goal +
				has_bank_PO +
				wants_bank_PO +
				age_saver +
				female_saver +
				married_saver +
				numchild_saver +
				widowed_saver +
				highcaste_saver +
				leader_saver +
				electric_saver +
				numrooms_saver +
				age_monitor +
				female_monitor +
				married_monitor +
				numchild_monitor +
				widowed_monitor +
				highcaste_monitor +
				leader_monitor +
				electric_monitor +
				numrooms_monitor +
				geo_dist_SM +
				as.factor(vlg),
		data = data.tmp
	)
	###
	lmtmpTRUE = lm(
		SE_logsavingbal_saver ~
			qtmpTRUE +
				log_saving_goal +
				has_bank_PO +
				wants_bank_PO +
				age_saver +
				female_saver +
				married_saver +
				numchild_saver +
				widowed_saver +
				highcaste_saver +
				leader_saver +
				electric_saver +
				numrooms_saver +
				age_monitor +
				female_monitor +
				married_monitor +
				numchild_monitor +
				widowed_monitor +
				highcaste_monitor +
				leader_monitor +
				electric_monitor +
				numrooms_monitor +
				geo_dist_SM +
				as.factor(vlg),
		data = data.tmp
	)

	betas.qARD = c(betas.qARD, coef(lmtmpARD)[2])
	betas.qTRUE = c(betas.qTRUE, coef(lmtmpTRUE)[2])
	if (vv %% 100 == 0) {
		print(vv)
	}
}
###################################################################
