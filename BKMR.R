##BKMR for diabetes prevalence

library(gmm)

library(bkmr)

library(ggplot2)

library(parallel)

df <- read.csv("databkmr.csv")
mixture_name <- c("uZn_log","sSe_log","sSr_log","sRb_log","sTi_log","sCu_log","sMo_log","uV_log","uNa_log","uCa_log","sCr_log")
covariates_name <- c("Gender","Age","BMI","Region","Hypertension","Dyslipidemia")
df <- df[, c(mixture_name, covariates_name, "Diabetes")]
mixture <- as.matrix(df[, mixture_name])
mixture.sacle<- scale(mixture)
covariates <- as.matrix(df[, covariates_name])

y <- as.numeric(df$Diabetes)

set.seed(10)
temp <- kmbayes(y = y, Z = mixture.sacle, X = covariates, iter = 35000, verbose = FALSE, varsel = TRUE, family = "binomial", est.h = TRUE)
PIP <- ExtractPIPs(temp)
write.csv(PIP, "PIP-DM.csv")
pred.resp.univar <- PredictorResponseUnivar(fit = temp, q.fixed = 0.5)
psingel <- ggplot(pred.resp.univar, aes(z, est, ymin = est - 1.96*se, ymax = est + 1.96*se)) + geom_smooth(stat = "identity") + facet_wrap(~variable, ncol = 4) +theme_bw()+ xlab("Exposures") +ylab("h(exposures)")
ggsave("plotsingel-DM.pdf",psingel,width=8,height=4,dpi=300)
expos.pairs <- subset(data.frame(expand.grid(expos1 = c(1,2,3,4,5,6,7,8,9,10,11), expos2 =  c(1,2,3,4,5,6,7,8,9,10,11))), expos1 < expos2)

pred.resp.bivar <- PredictorResponseBivar(fit = temp, min.plot.dist = 0.5, z.pairs = expos.pairs)
00
pred.resp.bivar.levels <- PredictorResponseBivarLevels(pred.resp.bivar, mixture, qs = c(0.25, 0.5, 0.75))

pBivariate <- ggplot(pred.resp.bivar.levels, aes(z1, est)) + 
  
  geom_smooth(aes(col = quantile), stat = "identity") + 
  
  facet_grid(variable2 ~ variable1) +
  theme_bw()+
  
  ggtitle("h(expos1 | quantiles of expos2)") +
  
  xlab("expos1")
ggsave("Bivariate-DM.pdf",pBivariate,width=10,height=10,dpi=300)
risks.overall <- OverallRiskSummaries(fit = temp, qs = seq(0.25, 0.75, by = 0.05), q.fixed = 0.5)
poverrall <- ggplot(risks.overall,aes(quantile,est,ymin=est-1.96*sd,ymax=est+1.96*sd))+
  geom_hline(yintercept = 0,lty=2,col='brown')+ theme_bw()+
  geom_pointrange()
ggsave("poverrall-DM.pdf",width=8,height=8,dpi=300)
risks.singvar <- SingVarRiskSummaries(fit = temp, qs.diff = c(0.25, 0.5), q.fixed = c(0.25, 0.5, 0.75))
psingvarrisk <- ggplot(risks.singvar, aes(variable, est, ymin = est - 1.96*sd, ymax = est + 1.96*sd, col = q.fixed)) +  theme_bw()+geom_pointrange(position = position_dodge(width = 0.75)) + coord_flip()
ggsave("psingvarrisk-DM.pdf",psingvarrisk,width=6,height=10,dpi=300)


##BKMR for hyperlipidemia prevalence

library(gmm)

library(bkmr)

library(ggplot2)

library(parallel)

df <- read.csv("databkmr.csv")
mixture_name <- c("sSe_log","sCu_log","sPb_log","uNa_log")
covariates_name <- c("Gender","Age","BMI","Region","Hypertension","Diabetes")
df <- df[, c(mixture_name, covariates_name, "Hyperlipidemia")]
mixture <- as.matrix(df[, mixture_name])
mixture.sacle<- scale(mixture)
covariates <- as.matrix(df[, covariates_name])

y <- as.numeric(df$Hyperlipidemia)

set.seed(10)
temp <- kmbayes(y = y, Z = mixture.sacle, X = covariates, iter = 25000, verbose = FALSE, varsel = TRUE, family = "binomial", est.h = TRUE)
PIP <- ExtractPIPs(temp)
write.csv(PIP, "PIP-Hyperlipidemia.csv")
pred.resp.univar <- PredictorResponseUnivar(fit = temp, q.fixed = 0.5)
psingel <- ggplot(pred.resp.univar, aes(z, est, ymin = est - 1.96*se, ymax = est + 1.96*se)) + geom_smooth(stat = "identity") + facet_wrap(~variable, ncol = 4) +theme_bw()+ xlab("Exposures") +ylab("h(exposures)")
ggsave("plotsingel-Hyperlipidemia.pdf",psingel,width=6,height=2,dpi=300)
expos.pairs <- subset(data.frame(expand.grid(expos1 = c(1,2,3,4), expos2 =  c(1,2,3,4))), expos1 < expos2)

pred.resp.bivar <- PredictorResponseBivar(fit = temp, min.plot.dist = 0.5, z.pairs = expos.pairs)

pred.resp.bivar.levels <- PredictorResponseBivarLevels(pred.resp.bivar, mixture, qs = c(0.25, 0.5, 0.75))

pBivariate <- ggplot(pred.resp.bivar.levels, aes(z1, est)) + 
  
  geom_smooth(aes(col = quantile), stat = "identity") + 
  
  facet_grid(variable2 ~ variable1) +
  theme_bw()+
  
  ggtitle("h(expos1 | quantiles of expos2)") +
  
  xlab("expos1")
ggsave("Bivariate-Hyperlipidemia.pdf",pBivariate,width=8,height=8,dpi=300)
risks.overall <- OverallRiskSummaries(fit = temp, qs = seq(0.25, 0.75, by = 0.05), q.fixed = 0.5)
poverrall <- ggplot(risks.overall,aes(quantile,est,ymin=est-1.96*sd,ymax=est+1.96*sd))+
  geom_hline(yintercept = 0,lty=2,col='brown')+ theme_bw()+
  geom_pointrange()
ggsave("poverrall-Hyperlipidemia.pdf",width=8,height=8,dpi=300)
risks.singvar <- SingVarRiskSummaries(fit = temp, qs.diff = c(0.25, 0.5), q.fixed = c(0.25, 0.5, 0.75))
psingvarrisk <- ggplot(risks.singvar, aes(variable, est, ymin = est - 1.96*sd, ymax = est + 1.96*sd, col = q.fixed)) +  theme_bw()+geom_pointrange(position = position_dodge(width = 0.75)) + coord_flip()
ggsave("psingvarrisk-Hyperlipidemia.pdf",psingvarrisk,width=6,height=10,dpi=300)



####BKMR for hypertension prevalence
library(gmm)

library(bkmr)

library(ggplot2)

library(parallel)

df <- read.csv("databkmr.csv")
mixture_name <- c("sRb_log","uCr_log","uMo_log","uLi_log","uB_log","uP_log","uSe_log","uK_log")
covariates_name <- c("Gender","Age","BMI","Region","Diabetes","Dyslipidemia")
df <- df[, c(mixture_name, covariates_name, "Hypertension")]
mixture <- as.matrix(df[, mixture_name])
mixture.sacle<- scale(mixture)
covariates <- as.matrix(df[, covariates_name])

y <- as.numeric(df$Hypertension)

set.seed(10)
temp <- kmbayes(y = y, Z = mixture.sacle, X = covariates, iter = 35000, verbose = FALSE, varsel = TRUE, family = "binomial", est.h = TRUE)
PIP <- ExtractPIPs(temp)
write.csv(PIP, "PIP-hypertension.csv")
pred.resp.univar <- PredictorResponseUnivar(fit = temp, q.fixed = 0.5)
psingel <- ggplot(pred.resp.univar, aes(z, est, ymin = est - 1.96*se, ymax = est + 1.96*se)) + geom_smooth(stat = "identity") + facet_wrap(~variable, ncol = 4) +theme_bw()+ xlab("Exposures") +ylab("h(exposures)")
ggsave("plotsingel-hypertension.pdf",psingel,width=8,height=4,dpi=300)
expos.pairs <- subset(data.frame(expand.grid(expos1 = c(1,2,3,4,5,6,7,8), expos2 =  c(1,2,3,4,5,6,7,8))), expos1 < expos2)

pred.resp.bivar <- PredictorResponseBivar(fit = temp, min.plot.dist = 0.5, z.pairs = expos.pairs)

pred.resp.bivar.levels <- PredictorResponseBivarLevels(pred.resp.bivar, mixture, qs = c(0.25, 0.5, 0.75))

pBivariate <- ggplot(pred.resp.bivar.levels, aes(z1, est)) + 
  
  geom_smooth(aes(col = quantile), stat = "identity") + 
  
  facet_grid(variable2 ~ variable1) +
  theme_bw()+
  
  ggtitle("h(expos1 | quantiles of expos2)") +
  
  xlab("expos1")
ggsave("Bivariate-hypertension.pdf",pBivariate,width=10,height=10,dpi=300)
risks.overall <- OverallRiskSummaries(fit = temp, qs = seq(0.25, 0.75, by = 0.05), q.fixed = 0.5)
poverrall <- ggplot(risks.overall,aes(quantile,est,ymin=est-1.96*sd,ymax=est+1.96*sd))+
  geom_hline(yintercept = 0,lty=2,col='brown')+ theme_bw()+
  geom_pointrange()
ggsave("poverrall-hypertension.pdf",width=8,height=8,dpi=300)
risks.singvar <- SingVarRiskSummaries(fit = temp, qs.diff = c(0.25, 0.5), q.fixed = c(0.25, 0.5, 0.75))
psingvarrisk <- ggplot(risks.singvar, aes(variable, est, ymin = est - 1.96*sd, ymax = est + 1.96*sd, col = q.fixed)) +  theme_bw()+geom_pointrange(position = position_dodge(width = 0.75)) + coord_flip()
ggsave("psingvarrisk-hypertension.pdf",psingvarrisk,width=6,height=10,dpi=300)





