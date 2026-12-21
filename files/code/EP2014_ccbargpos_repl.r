###################################################################################
## R commands to replicate figures in Genovese, 2014, "States' interests at      ##
## international climate negotiations: new measures of bargaining positions",    ##
## Environmental Politics 23:4 (by F. Genovese, created 02/18/14).               ##
###################################################################################
#
# Note to users (03/06/15)
# Code was fixed in the 3 ways listed here. Fixes alter the visualization of some published figures, but not their substantive meaning/inferences.
# 1. Fig 5: Data for some ordinal issues (especially for period 2) was not properly scaled: it is now re-standardized between 0-1.
# 2. Fig 6: Figure (a) should be replaced with the one below (note that this alters Figure 9.a).
# 3. Fig 8: Figure (a) can be plotted with 7 additional NCs (note that this also alters Figure 9.a).
#

getwd() # Adjust directory 
# Load packages:
library(foreign)
library(calibrate)
require(stats)
library(Hmisc)
library(MCMCpack)
library(ggplot2)
install.packages("austin", repos="http://r-forge.r-project.org", type="source")
library(austin)

################################################
# Descriptive stats & data summaries: Fig. 3-5 #
################################################

# Figure 3 (a)
barglist1 <- read.csv("/Users/genovesefederica/Dropbox/UNFCCC NEG DATABASE/Replication/Figures/Listcountries1.csv", header=T)
plot(barglist1$barg1, barglist1$countryn, cex = .35, xlab="years", ylab="countries", xlim=c(2001,2004.5),  axes=F)
axis(1, 2001:2004,  labels=c(2001, 2002, 2003, 2004))
box()
textxy(barglist1$barg1, barglist1$countryn,  barglist1$Country, cx=.55)

# Figure 3 (b)
barglist2 <- read.csv("/Users/genovesefederica/Dropbox/UNFCCC NEG DATABASE/Replication/Figures/Listcountries2.csv", header=T)
plot(barglist2$barg2, barglist2$countryn, cex = .35, xlim = c(2009, 2011.3), xlab="years", ylab="countries",  axes=F)
axis(1, 2009:2011, LETTERS[2009:2011],  labels=c(2009, 2010, 2011))
box()
textxy(barglist2$barg2, barglist2$countryn,  barglist2$Country, cx=.55)
#dev.copy(pdf,'Submissions.pdf')
#dev.off()

# Figure 4 (a)
totcodedunits <- read.csv("/Users/genovesefederica/Dropbox/UNFCCC NEG DATABASE/Replication/Figures/Codedunits_tot.csv", header=T)
boxplot(issuecomplexity~Period,data=totcodedunits,main="", ylab="Total coded units", col=(c("blue","red")))

# Figure 4 (b)
codedunits <- read.csv("/Users/genovesefederica/Dropbox/UNFCCC NEG DATABASE/Replication/Figures/Codedunits_issues.csv", header=T)
attach(codedunits)
g_range <- range(0, issuecomplexity1, issuecomplexity2)
plot(issuecomplexity1, type="o", col="blue", ylim=g_range, 
axes=FALSE, ann=FALSE)
axis(1, at=1:17)
axis(2)
box()
lines(issuecomplexity2, type="o", pch=22, lty=1, col="red")
title(ylab="Total coded units")
legend(6, g_range[2], c("period 1","period 2"), cex=0.8, col=c("blue","red"), pch=21:22, lty=1:2);

# Figure 5

# Figure 5 (a): 
outcomes <-  read.csv("/Users/genovesefederica/Dropbox/UNFCCC NEG DATABASE/Replication/Figures/Issueoutcomes1_add.csv", header=T)
dotchart(outcomes$rev_standoutcome,cex=.7,labels=c(22:1),xlab="Outcome", xlim=c(0, 1))

# Figure 5 (b): 
outcomes <-  read.csv("/Users/genovesefederica/Dropbox/UNFCCC NEG DATABASE/Replication/Figures/Issueoutcomes2_add.csv", header=T)
dotchart(outcomes$rev_standoutcome,cex=.7,labels=c(23:1),xlab="Outcome", xlim=c(0, 1))

############################################
# Dimensionality & factor analysis: Fig. 6 #
############################################

### Figure 6.a (Period 1)

barg1_fa <- read.csv("/Users/genovesefederica/Dropbox/UNFCCC NEG DATABASE/Replication/Figures/FA_period1.csv", header=T)
attach(barg1_fa)

# 1. Principal component factor analysis - can be run with different factors (R computes the p-value of the assumption on the # of factors)

fa1.1 <- factanal(~cdmjiengage_p+emissioncredits_p+legaction_p+diffresp_p+eligibilitylulucf_p+emissionstrade_p+intlaccountability_p+binding_p+lulucfaccounting_p+lulucfprojection_p+nuclear_p+oda_p+reductiontarget_p+systemobsstandards_p+supplementarity_p+uncertainty_p+industryproportionalimpact_p+offsetprojects_p+fundingapproach_p+regulatoryvsvoluntarypractice_p+techtransfer_p+adaptation_p, factors = 1, rotation = "varimax", scores= c("regression"), data = barg1_fa) # 2 factors here 
fa1.1 # H0 of 2 factors is rejected

fa1.2 <- factanal(~cdmjiengage_p+emissioncredits_p+legaction_p+diffresp_p+eligibilitylulucf_p+emissionstrade_p+intlaccountability_p+binding_p+lulucfaccounting_p+lulucfprojection_p+nuclear_p+oda_p+reductiontarget_p+systemobsstandards_p+supplementarity_p+uncertainty_p+industryproportionalimpact_p+offsetprojects_p+fundingapproach_p+regulatoryvsvoluntarypractice_p+techtransfer_p+adaptation_p, factors = 2, rotation = "varimax", scores= c("regression"), data = barg1_fa) # 2 factors here 
fa1.2 # H0 of 2 factors is rejected (at 95% level)

fa1.3 <- factanal(~cdmjiengage_p+emissioncredits_p+legaction_p+diffresp_p+eligibilitylulucf_p+emissionstrade_p+intlaccountability_p+binding_p+lulucfaccounting_p+lulucfprojection_p+nuclear_p+oda_p+reductiontarget_p+systemobsstandards_p+supplementarity_p+uncertainty_p+industryproportionalimpact_p+offsetprojects_p+fundingapproach_p+regulatoryvsvoluntarypractice_p+techtransfer_p+adaptation_p, factors = 3, rotation = "varimax", scores= c("regression"), data = barg1_fa) # 3 factors here 
fa1.3 # H0 of 3 factors fails to be rejected

# 2. Quinn's mixed factor analysis (2004) - Bayesian estimator is run on positions with high number of iterations (for stationarity), lambda constraints, and option of 'store scores' for country-specific loadings.

mixedfa1.2 <- MCMCmixfactanal(~cdmjiengage_p+emissioncredits_p+legaction_p+diffresp_p+eligibilitylulucf_p+emissionstrade_p+intlaccountability_p+binding_p+lulucfaccounting_p+lulucfprojection_p+nuclear_p+oda_p+reductiontarget_p+systemobsstandards_p+supplementarity_p+uncertainty_p+industryproportionalimpact_p+offsetprojects_p+fundingapproach_p+regulatoryvsvoluntarypractice_p+techtransfer_p+adaptation_p,data=barg1_fa, factors = 2, burnin = 1000, mcmc = 50000, thin = 100, verbose = 0, seed = NA, lambda.start = NA, tune=3, l0 = 0, L0 = 0.25,  a0 = 0.001, b0 = 0.001, lambda.constraints=list(intlaccountability_p=list(1,0), systemobsstandards_p=c(1,0), regulatoryvsvoluntarypractice_p=list(1,0), legaction_p=c(1,0), lulucfaccounting_p=c(2,0), lulucfprojection_p=list(2,0), adaptation_p=c(2,0)), store.scores = TRUE, std.var = TRUE) # 2 factors

mixedfa1.3 <- MCMCmixfactanal(~cdmjiengage_p+emissioncredits_p+legaction_p+diffresp_p+eligibilitylulucf_p+emissionstrade_p+intlaccountability_p+binding_p+lulucfaccounting_p+lulucfprojection_p+nuclear_p+oda_p+reductiontarget_p+systemobsstandards_p+supplementarity_p+uncertainty_p+industryproportionalimpact_p+offsetprojects_p+fundingapproach_p+regulatoryvsvoluntarypractice_p+techtransfer_p+adaptation_p,data=barg1_fa, factors = 3, burnin = 1000, mcmc = 50000, thin = 100, verbose = 0, seed = NA, lambda.start = NA, tune=3, l0 = 0, L0 = 0.25,  a0 = 0.001, b0 = 0.001, lambda.constraints=list(intlaccountability_p=list(1,0), systemobsstandards_p=c(1,0), regulatoryvsvoluntarypractice_p=list(1,0), legaction_p=c(1,0), lulucfaccounting_p=c(2,0), lulucfprojection_p=list(2,0), adaptation_p=c(2,0)), store.scores = TRUE, std.var = TRUE) # 3 factors

# Test the null hypothesis  that the sampled values come from a stationary distribution => heidel.diag(mixedfa.plot) 
summary(mixedfa1.2)
summary(mixedfa1.3)  

# 3. Assess the significance of factors to determine which one is stronger

loadings.issues1 <- summary(mixedfa1.2)$statistics[1:42]
ci.loadings.issues1 <- summary(mixedfa1.2)$quantiles[1:42,c(2,4)] # use quartiles because the sample size is small
ci.loadings.issues1

loadings.issues1 <- summary(mixedfa1.3)$statistics[1:62]
ci.loadings.issues1 <- summary(mixedfa1.3)$quantiles[1:62,c(2,4)] # use quartiles because the sample size is small
ci.loadings.issues1
 
# Pick factor where coded issues more prominently cluster.

# 4. Plots

# Extract elements of the output for plots
loadings1 <- summary(mixedfa1.2)$statistics[42:219]
loadings1 
maindim.item.loadings1 <- loadings1[c(2,4,6,8,10,12,14,16,18,20,22,24,26,28,30,32,34,36,38,40,42,44,46,48,50,52,54,56,58,60,62,64,66,68,70,72,74,76,78,80,82,84,86,88,90,92,94,96,98,100,102,104,106,108,110,112,114,116,118,120,122,124,126,128,130,132,134,136,138,140,142,144,146,148,150,152,154,156,158,160,162,164,166,168,170,172,174,176,178)]
maindim.item.loadings1
# replace with odd values if your goal is to plot the other dimension 

ci.loadings.up1 <- summary(mixedfa1.2)$quantiles[42:219,4]
ci.loadings.up1 
maindim.ci.loadings.up1 <- ci.loadings.up1[c(2,4,6,8,10,12,14,16,18,20,22,24,26,28,30,32,34,36,38,40,42,44,46,48,50,52,54,56,58,60,62,64,66,68,70,72,74,76,78,80,82,84,86,88,90,92,94,96,98,100,102,104,106,108,110,112,114,116,118,120,122,124,126,128,130,132,134,136,138,140,142,144,146,148,150,152,154,156,158,160,162,164,166,168,170,172,174,176,178)]
maindim.ci.loadings.up1

ci.loadings.low1 <- summary(mixedfa1.2)$quantiles[42:219,2]
ci.loadings.low1
maindim.ci.loadings.low1 <- ci.loadings.low1[c(2,4,6,8,10,12,14,16,18,20,22,24,26,28,30,32,34,36,38,40,42,44,46,48,50,52,54,56,58,60,62,64,66,68,70,72,74,76,78,80,82,84,86,88,90,92,94,96,98,100,102,104,106,108,110,112,114,116,118,120,122,124,126,128,130,132,134,136,138,140,142,144,146,148,150,152,154,156,158,160,162,164,166,168,170,172,174,176,178)]
maindim.ci.loadings.low1        

dotplot(reorder(country,maindim.item.loadings1) ~ Cbind(maindim.item.loadings1, maindim.ci.loadings.up1, maindim.ci.loadings.low1), data=barg1_fa, xlim=c(-2,2), panel=panel.Dotplot, xlab="Empirical means", ylab="Countries", cex=.6, axes=FALSE, scales = list(x = list(at = -1:1, labels = round((-1:1), 3)), y=list(cex=0.59)))

### Figure 6.b (Period 2)

barg2_fa <- read.csv("/Users/genovesefederica/Dropbox/UNFCCC NEG DATABASE/Replication/Figures/FA_period2.csv", header=T)
attach(barg2_fa)

# 1. Principal component factor analysis - can be run with different factors (R computes the p-value of the assumption on the # of factors)

fa2.1 <- factanal(~cdmjiengage_p+emissioncredits_p+legaction_p+diffresp_p+reddeligibility_p+temperaturerise_p+emissionstrade_p+intlaccountability_p+binding_p+lulucfrecord_p+nuclear_p+oda_p+reductiontarget_p+systemobsstandards_p+supplementarity_p+ccs_p+KPalternative_p+offsetprojects_p+bunkers_p+fundingapproach_p+regulatoryvsvoluntarypractice_p+techtransfer_p+adaptation_p, factors = 1, rotation = "varimax", scores= c("regression"), data = barg2_fa) # 2 factors here 
fa2.1 # H0 of 2 factors is rejected 

fa2.2 <- factanal(~cdmjiengage_p+emissioncredits_p+legaction_p+diffresp_p+reddeligibility_p+temperaturerise_p+emissionstrade_p+intlaccountability_p+binding_p+lulucfrecord_p+nuclear_p+oda_p+reductiontarget_p+systemobsstandards_p+supplementarity_p+ccs_p+KPalternative_p+offsetprojects_p+bunkers_p+fundingapproach_p+regulatoryvsvoluntarypractice_p+techtransfer_p+adaptation_p, factors = 2, rotation = "varimax", scores= c("regression"), data = barg2_fa) # 2 factors here 
fa2.2 # H0 of 2 factors fails to be rejected 

fa2.3 <- factanal(~cdmjiengage_p+emissioncredits_p+legaction_p+diffresp_p+reddeligibility_p+temperaturerise_p+emissionstrade_p+intlaccountability_p+binding_p+lulucfrecord_p+nuclear_p+oda_p+reductiontarget_p+systemobsstandards_p+supplementarity_p+ccs_p+KPalternative_p+offsetprojects_p+bunkers_p+fundingapproach_p+regulatoryvsvoluntarypractice_p+techtransfer_p+adaptation_p, factors = 3, rotation = "varimax", scores= c("regression"), data = barg2_fa) # 3 factors here 
fa2.3 # H0 of 3 factors fails to be rejected

# 2. Quinn's mixed factor analysis (2004) - Bayesian estimator is run on positions with high number of iterations (for stationarity), lambda constraints, and option of 'store scores' for country-specific loadings.

mixedfa2.1 <- MCMCmixfactanal(~cdmjiengage_p+emissioncredits_p+legaction_p+diffresp_p+reddeligibility_p+temperaturerise_p+emissionstrade_p+intlaccountability_p+binding_p+lulucfrecord_p+nuclear_p+oda_p+reductiontarget_p+systemobsstandards_p+supplementarity_p+ccs_p+KPalternative_p+offsetprojects_p+bunkers_p+fundingapproach_p+regulatoryvsvoluntarypractice_p+techtransfer_p+adaptation_p,data=barg2_fa, factors = 1, burnin = 1000, mcmc = 50000, thin = 100, verbose = 0, seed = NA, lambda.start = NA, tune=3, l0 = 0, L0 = 0.25,  a0 = 0.001, b0 = 0.001, lambda.constraints=list(legaction_p=c(2,0)), store.scores = TRUE, std.var = TRUE) # 1 factor

mixedfa2.2 <- MCMCmixfactanal(~cdmjiengage_p+emissioncredits_p+legaction_p+diffresp_p+reddeligibility_p+temperaturerise_p+emissionstrade_p+intlaccountability_p+binding_p+lulucfrecord_p+nuclear_p+oda_p+reductiontarget_p+systemobsstandards_p+supplementarity_p+ccs_p+KPalternative_p+offsetprojects_p+bunkers_p+fundingapproach_p+regulatoryvsvoluntarypractice_p+techtransfer_p+adaptation_p,data=barg2_fa, factors = 2, burnin = 1000, mcmc = 50000, thin = 100, verbose = 0, seed = NA, lambda.start = NA, tune=3, l0 = 0, L0 = 0.25,  a0 = 0.001, b0 = 0.001, store.scores = TRUE, std.var = TRUE) # 2 factors

# Test the null hypothesis  that the sampled values come from a stationary distribution => heidel.diag(mixedfa.plot) 

summary(mixedfa2.1) 
summary(mixedfa2.2)  

# 3. Assess the significance of factors to determine which one is stronger

loadings.issues2 <- summary(mixedfa2.1)$statistics[1:22]
ci.loadings.issues2 <- summary(mixedfa2.1)$quantiles[1:22,c(1,5)] # use percentiles 
ci.loadings.issues2

loadings.issues2 <- summary(mixedfa2.2)$statistics[1:45]
ci.loadings.issues2 <- summary(mixedfa2.2)$quantiles[1:45,c(2,4)] # use quartiles 
ci.loadings.issues2

# Pick factor where coded issues more prominently cluster.

# 4. Plots

# Extract elements of the output for plots 

maindim.item.loadings2 <- summary(mixedfa2.1)$statistics[23:106]
maindim.item.loadings2 

maindim.ci.loadings.up2 <- summary(mixedfa2.1)$quantiles[23:106,4]
maindim.ci.loadings.up2 

maindim.ci.loadings.low2 <- summary(mixedfa2.1)$quantiles[23:106,2]
maindim.ci.loadings.low2  

dotplot(reorder(country,-maindim.item.loadings2) ~ Cbind(maindim.item.loadings2, maindim.ci.loadings.up2, maindim.ci.loadings.low2), data=barg2_fa, xlim=c(2,-2),  panel=panel.Dotplot, xlab="Empirical means", ylab="Countries", cex=.6, axes=FALSE, scales = list(x = list(at = 1:-1, labels = round((-1:1), 3)), y=list(cex=0.59)))

################################
# Wordfish analysis: Fig. 7-8  #
################################

# Load the matrices of words from all the National Communications. Each matrix was generated with Jfreq (http://conjugateprior.org/software/jfreq/) 

### Period 1 (estimations with 7 additional NCs can be run using the file "Wordfish_Period1_add.csv")

NCman1 <- read.csv("/Users/genovesefederica/Dropbox/UNFCCC NEG DATABASE/Replication/Figures/Wordfish_period1.csv",  row.names=1) 
#NCman1 <- read.csv("/Users/genovesefederica/Dropbox/UNFCCC NEG DATABASE/Replication/Figures/Wordfish_period1_add.csv",  row.names=1) 
dim(NCman1) 
# Identify the matrix as a weighted feedback matrix
NC.p1 <- wfm(NCman1)
head(NC.p1)

# Run Wordfish command from Will Lowe's Austin R package. The option "dir" indicates the documents used for global identification, which here are the Belgium NC (5) and Russia NC (13). Nothing changes substituting, e.g., Russia with Belize (1)
 NCwordfish1 <- wordfish(NC.p1, dir=c(13, 5), verbose=TRUE)

# Figure 7.a

plot(NCwordfish1$beta, NCwordfish1$psi, type="n", xlab="Word weights",ylab="Wordfish FE", xlim = c(-5, 10), ylim=c(-15,10))
cbind(NCwordfish1$words, NCwordfish1$beta)
coef(NCwordfish1)
text(NCwordfish1$beta, NCwordfish1$psi, NCwordfish1$words, col="black")
identify(NCwordfish1$beta, NCwordfish1$psi, labels=NCwordfish1$words) 
#dev.copy(pdf,'wordweights_p2.pdf')
#dev.off()

# Figure 8.a

summary(NCwordfish1)
plot(NCwordfish1, cex=.6, xlab="Latent dimension")
title(main="Wordfish position estimates")
#dev.copy(pdf,'positionestimates_p2.pdf')
#dev.off()

### Period 2

NCman2 <- read.csv("/Users/genovesefederica/Dropbox/UNFCCC NEG DATABASE/Replication/Figures/Wordfish_period2.csv",  row.names=1)
dim(NCman2) 
# Identify the matrix as a weighted feedback matrix
NC.p2 <- wfm(NCman2)
head(NC.p2)

# Run Wordfish command from Austin. Option "dir" indicates the documents used for global identification, which here are the German NC (10) and the Saudi NC (42). The scaling does not really change by substituting anchors.
NCwordfish2 <- wordfish(NC.p2, dir=c(42,20), verbose=TRUE)

# Figure 7.b

plot(NCwordfish2$beta, NCwordfish2$psi, type="n", xlab="Word weights",ylab="Wordfish FE", xlim = c(-5, 10), ylim=c(-15,10))
cbind(NCwordfish2$words, NCwordfish2$beta)
coef(NCwordfish2)
text(NCwordfish2$beta, NCwordfish2$psi, NCwordfish2$words, col="black")
identify(NCwordfish2$beta, NCwordfish2$psi, labels=NCwordfish2$words) 
#dev.copy(pdf,'wordweights_p2.pdf')
#dev.off()

# Figure 8.b

summary(NCwordfish2)
plot(NCwordfish2, cex=.6, xlab="Latent dimension")
title(main="Wordfish position estimates")
#dev.copy(pdf,'positionestimates_p2.pdf')
#dev.off()

################################
# Correlation analysis: Fig. 9 #
################################

# Period 1

maindim.loading.fa1 <- maindim.item.loadings1 # recalls output from factor analysis (in Figure 6.a)
maindim.loading.fa1
country1 <- barg1_fa$country
data.1a <- cbind(country1, maindim.loading.fa1)  # prepare for merge with Wordfish

coeff.wf1 <- summary(NCwordfish1)$scores # recals output from Wordfish (in Figure 8.a)
coeff.wf1 <- coeff.wf1[,1:2] 
coeff.wf1  <- coeff.wf1[sort(rownames(coeff.wf1)),] #sort alphabetically to prepare for merge with factorized data
coeff.wf1

country1 <- c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 12, 14, 15, 16, 19, 21, 24, 20, 25, 26, 28, 29, 30, 31, 32, 33, 34, 35, 38, 39,  41, 40, 42, 43, 44, 45, 46, 47,  48, 49, 50,  52, 53, 55, 56, 57, 58, 59, 60, 61, 62, 63, 66, 67, 68, 69, 70, 71, 72, 73, 74, 87) # manually identify English-speaking countries that have scores both in factorized data and Wordfish data 

#  If Wordfish is run on larger Wordfish dataset, run:
# country1 <- c(1, 2, 3, 4, 5, 6, 7, 8, 9, 11, 10, 12, 14, 15, 16, 19, 20, 21, 24, 25, 26, 28, 29, 30, 31, 33, 34, 35, 36, 38, 39, 40, 41, 42, 43, 44, 46, 45, 47, 48, 49, 50, 51, 52, 53, 56, 57, 55, 58, 59, 60, 61, 64, 62, 63, 65, 68, 69, 70, 74, 71, 72, 73, 76, 78, 79, 81, 85, 87, 88) 

data.1b <- cbind(country1, coeff.wf1) 
mydata1 <- merge(data.1a, data.1b, by=c("country1"))  # merge
mydata1
attach(mydata1)

plot(mydata1$maindim.loading.fa, mydata1$Estimate,xlab="Factor Analysis score",ylab="Wordfish estimate",main="Comparison Factor Analysis scores and Wordfish estimates")
abline(lm(mydata1$Estimate ~ mydata1$maindim.loading.fa))
# cor(mydata1$maindim.loading.fa, mydata1$Estimate)

# Period 2

maindim.loading.fa2 <- -(maindim.item.loadings2) # recalls output from factor analysis (in Figure 6.b) reversed to produce positive correlations
maindim.loading.fa2
country2 <- barg2_fa$country
data.2a <- cbind(country2, maindim.loading.fa2)  # prepare for merge with Wordfish

coeff.wf2 <- summary(NCwordfish2)$scores # recals output from Wordfish (in Figure 8.b)
coeff.wf2 <- coeff.wf2[,1:2] 
coeff.wf2  <- coeff.wf2[sort(rownames(coeff.wf2)),] #sort alphabetically to prepare for merge with factorized data
coeff.wf2

country2 <- c(1, 3, 4, 5, 6, 7, 8, 9, 10, 16, 12, 13, 15, 18, 19, 21, 25, 26, 27, 30, 31, 32, 35, 36, 37, 38, 39, 40, 41, 42, 43, 44, 45, 47, 46,48, 49, 50, 52, 51, 54, 55, 57, 59, 58, 61, 60, 63, 64, 65, 66, 67, 70, 73, 69, 72, 75, 76, 77, 80, 81, 83, 84) # manually identify English-speaking countries that have scores both in factorized data and Wordfish data 

data.2b <- cbind(country2, coeff.wf2) 
mydata2 <- merge(data.2a, data.2b, by=c("country2"))  # merge
mydata2
attach(mydata2)

plot(mydata2$maindim.loading.fa, mydata2$Estimate,xlab="Factor Analysis score",ylab="Wordfish estimate",main="Comparison Factor Analysis scores and Wordfish estimates")
abline(lm(mydata2$Estimate ~ mydata2$maindim.loading.fa))
# cor(mydata2$maindim.loading.fa, mydata2$Estimate)

