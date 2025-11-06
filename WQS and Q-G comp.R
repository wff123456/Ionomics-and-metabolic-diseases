############################################WQS and Q-G comp for diabetes
library(gWQS)
library(ggplot2)
library(epiDisplay)
library(MASS)
library(dplyr)

install.packages("gWQS")


###diabetes
variable_names <- c("sCr_log","sMo_log","sTi_log","sSr_log","sCu_log","sSe_log","sRb_log","uZn_log","uNa_log","uCa_log","uV_log")
data[variable_names] <- scale(data[variable_names])

results1 <- gwqs(DM2020 ~ wqs + Gender+Age+Region+BMI.cat+Education2+Occupation + Family.year.income2+Smoking +Drinking +Regularexercise +eGFR.cat+Hypertension+Dyslipidemia, 
                 mix_name = variable_names, data = data, q = 4,validation = 0.6,b = 1000, b1_pos = TRUE, b_constr = FALSE, family = "binomial", seed =1003)

results2 <- gwqs(DM2020 ~ wqs + Gender+Age+Region+BMI.cat+Education2+Occupation + Family.year.income2+Smoking +Drinking +Regularexercise +eGFR.cat+Hypertension+Dyslipidemia, 
                 mix_name = variable_names, data = data, q = 4,validation = 0.6,b = 1000, b1_pos = FALSE, b_constr = TRUE, family = "binomial", seed =1003)


summary(results2)


Ppositive <-gwqs_barplot(results1)

Negetive <-gwqs_barplot(results2)

ggsave(file="WQS-Diabetes-Neg-0108.pdf", Negetive, width=3,height=4,dpi=300)

####################Q-G comp
mixture_name <- c("sCr_log","sMo_log","sTi_log","sSr_log","sCu_log","sSe_log","sRb_log","uZn_log","uNa_log","uCa_log","uV_log")

covariates_name <- c("Gender", "Age", "Region","BMI.cat", "Education2", "Occupation",  "Family.year.income2", "Smoking", "Drinking", "Regularexercise", "eGFR.cat", "Dyslipidemia","Hypertension")

y <- c("DM2020")

mydata <- data[, c(mixture_name, covariates_name, y)]

qc.fit.DM <- qgcomp.noboot(DM2020~.,
                           dat=mydata,
                           expnms=mixture_name,
                           family=binomial(),
                           q=4)

summary(qc.fit.DM)
plot(qc.fit.DM)
single_effects <- qc.fit.DM$fit$coefficients  
print(single_effects)


data2 <- read.csv("qc.fit-Diabetes.csv", header = T)
View(data2)

data2$Variable <- factor(data2$Variable,levels = c("uZn","sSe","sSr","sRb","sTi","sCu","sCr","uNa","uCa","uV","sMo"))

data2$Variable <- factor(data2$Variable, levels=rev(levels(data2$Variable)))##因子顺序反置


barplot <- ggplot(data2, aes(Effect, Variable, fill = Type, color = Type)) +
  geom_bar(stat = "identity",width = 0.4)+
  theme(axis.text = element_text(size = 12,color="black"),
        axis.title = element_text(size = 12),
        panel.grid=element_blank(),
        panel.border = element_rect(fill=NA,color="black",linewidth = 1),
        panel.background = element_rect(fill = NA),
        axis.text.x = element_text(hjust = 0.5,size = 12), 
        axis.text.y = element_text(hjust = 0.5,size = 12),
        axis.title.y = element_text(size = 12), 
        axis.title.x = element_text(size = 12),
        axis.ticks = element_line(linewidth = 1), 
        legend.position = "None")+
  geom_vline(xintercept = 0, color = "black", linewidth = 1) + 
  scale_x_continuous(limits = c(-0.2, 0.25), expand = c(0, 0))+
  scale_color_manual(values = c("#68BF69","#D4242a"))+
  scale_fill_manual(values = c("#68BF69","#D4242a"))

ggsave("barplot-QG Diabetes.pdf",barplot,width=3,height=4,dpi=300)  




##############################WQS for hypertension
variable_names <- c("sRb_log","uCr_log","uMo_log","uLi_log","uB_log","uP_log","uSe_log","uK_log")
data[variable_names] <- scale(data[variable_names])

results5 <- gwqs(Hypertension ~ wqs + Gender+Age+Region+BMI.cat+Education2+Occupation + Family.year.income2+Smoking +Drinking +Regularexercise +eGFR.cat+
                   DM2020+Dyslipidemia, 
                 mix_name = variable_names, data = data, q = 4,validation = 0.6,b = 1000, b1_pos = TRUE, b_constr = FALSE, family = "binomial", seed =1003)

results6 <- gwqs(Hypertension ~ wqs + Gender+Age+Region+BMI.cat+Education2+Occupation + Family.year.income2+Smoking +Drinking +Regularexercise +eGFR.cat+
                   DM2020+Dyslipidemia, 
                 mix_name = variable_names, data = data, q = 4,validation = 0.6,b = 1000, b1_pos = FALSE, b_constr = TRUE, family = "binomial", seed =1003)

summary(results6)

barplot(results5$wqs_weights, names.arg = variable_names, las = 2, col = "blue", main = "WQS Weights")
print(results5$wqs_weights)


Ppositive <-gwqs_barplot(results5)

Negetive <-gwqs_barplot(results6)
ggsave(file="WQS-HBP-Neg-0108.pdf", Negetive, width=3,height=4,dpi=300)




######################Q-G comp for hypertension
library("qgcomp")
library("knitr")
library("ggplot2")


mixture_name <- c("sRb_log","uCr_log","uMo_log","uLi_log","uB_log","uP_log","uSe_log","uK_log")

covariates_name <- c("Gender", "Age", "Region","BMI.cat", "Education2", "Occupation",  "Family.year.income2", "Smoking", "Drinking", "Regularexercise", "eGFR.cat", "Dyslipidemia","DM2020")

y <- c("Hypertension")

mydata <- data[, c(mixture_name, covariates_name, y)]

qc.fit.HBP <- qgcomp.noboot(Hypertension~.,
                            dat=mydata,
                            expnms=mixture_name,
                            family=binomial(),
                            q=4)

summary(qc.fit.HBP)
plot(qc.fit.HBP)
single_effects <- qc.fit.HBP$fit$coefficients  
print(single_effects)


data2 <- read.csv("qc.fit-Hyperlipidemia.csv", header = T)
View(data2)

data2$Variable <- factor(data2$Variable,levels = c("sSe", "sCu", "sPb", "uNa"))

data2$Variable <- factor(data2$Variable, levels=rev(levels(data2$Variable)))##

barplot <- ggplot(data2, aes(Effect, Variable, fill = Type, color = Type)) +
  geom_bar(stat = "identity",width = 0.4)+
  theme(axis.text = element_text(size = 12,color="black"),
        axis.title = element_text(size = 12),
        panel.grid=element_blank(),
        panel.border = element_rect(fill=NA,color="black",linewidth = 1),
        panel.background = element_rect(fill = NA),
        axis.text.x = element_text(hjust = 0.5,size = 12), 
        axis.text.y = element_text(hjust = 0.5,size = 12),
        axis.title.y = element_text(size = 12), 
        axis.title.x = element_text(size = 12),
        axis.ticks = element_line(linewidth = 1), 
        legend.position = "None")+
  geom_vline(xintercept = 0, color = "black", linewidth = 1) + 
  scale_x_continuous(limits = c(-0.2, 0.20), expand = c(0, 0))+
  scale_color_manual(values = c("#68BF69","#D4242a"))+
  scale_fill_manual(values = c("#68BF69","#D4242a"))

ggsave("barplot-QG Hyperlipidemia.pdf",barplot,width=3,height=4,dpi=300)  


##############################WQS for hyperlipidemia
variable_names <- c("sSe_log","sFe_log","sZn_log","uAs_log","uV_log","uNa_log")
data[variable_names] <- scale(data[variable_names])

variable_names <- c("sSe_log","sCu_log","sPb_log","uNa_log")

results7 <- gwqs(Hyperlipidemia ~ wqs + Gender+Age+Region+BMI.cat+Education2+Occupation + Family.year.income2+Smoking +Drinking +Regularexercise +eGFR.cat+
                   DM2020+Hypertension, 
                 mix_name = variable_names, data = data, q = 4,validation = 0.6,b = 1000, b1_pos = TRUE, b_constr = FALSE, family = "binomial", seed =1003)

results8 <- gwqs(Dyslipidemia ~ wqs + Gender+Age+Region+BMI.cat+Education2+Occupation + Family.year.income2+Smoking +Drinking +Regularexercise +eGFR.cat+
                   DM2020+Hypertension, 
                 mix_name = variable_names, data = data, q = 4,validation = 0.6,b = 1000, b1_pos = FALSE, b_constr = TRUE, family = "binomial", seed =1003)

summary(results7)

Ppositive <-gwqs_barplot(results7)

Negetive <-gwqs_barplot(results8)

ggsave(file="WQS-hyperlipidemia-pos-0121.pdf", Ppositive, width=3,height=4,dpi=300)


glm1 <- glm(Hyperlipidemia ~ sSe_log + sCu_log+sPb_log+uNa_log + Gender+Age+Region+BMI.cat+Education2+Occupation + Family.year.income2+Smoking +Drinking +Regularexercise +eGFR.cat+
              DM2020+Hypertension, family = binomial, data = data)


library(car)
summary(glm1)
vif(glm1)
exp(coef(glm1))
round(exp(confint(glm1))[2:4,1:2],2)



##############Q-G comp for hyperlipidemia

data <- data %>% 
  mutate(High.TC= factor(High.TC), 
         High.TC = relevel(High.TC, ref = "0"),
         High.TG= factor(High.TG), 
         High.TG = relevel(High.TG, ref = "0"),
         Mix.hyperlipid= factor(Mix.hyperlipid), 
         Mix.hyperlipid = relevel(Mix.hyperlipid, ref = "0"),
         Low.HDL= factor(Low.HDL), 
         Low.HDL = relevel(Low.HDL, ref = "0"),)




mixture_name <- c("sSe_log","sCu_log","sPb_log","uNa_log")

covariates_name <- c("Gender", "Age", "Region","BMI.cat", "Education2", "Occupation",  "Family.year.income2", "Smoking", "Drinking", "Regularexercise", "eGFR.cat", "Hypertension","DM2020")

y <- c("Hyperlipidemia")

mydata <- data[, c(mixture_name, covariates_name, y)]

qc.fit.HYS <- qgcomp.noboot(Hyperlipidemia ~.,
                            dat=mydata,
                            expnms=mixture_name,
                            family=binomial(),
                            q=4)

summary(qc.fit.HYS)
plot(qc.fit.HYS)
single_effects <- qc.fit.HYS$fit$coefficients  
print(single_effects)




