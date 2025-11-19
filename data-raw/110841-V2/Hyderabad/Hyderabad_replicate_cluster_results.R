#This file replicates the results using the Hyderabad data from
#E. Breza, A. Chandrasekhar, T. McCormick, and M. Pan
#``Using aggregated relational data to feasibly identify network structure without network data.”

#This file should be run to generate the results for table 3 after running 20190315_simulate_graphs_from_params_hyderabad_v2.R.

#specify reference directory
directory="/Users/tylermccormick/Dropbox/ZombiesPrediction/AER/Data Revision v3/Hyderabad/"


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
Response<-c(summary(sout2)[4],
            summary(psup)[4],
            summary(pout2)[4])

outmat=rbind(Intercepts,Intsd,Slopes,Slopesd, SS, Response)
colnames(outmat)<-c("data","est","graph proximity")
write.csv(outmat, file=paste0(directory,'table3.csv'))

