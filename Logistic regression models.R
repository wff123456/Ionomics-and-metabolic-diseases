############################################Cross- sectional analysis
##diabetes，full model adjust socio, lifestyle, and diseases history 
library(MASS)
library(dplyr)
library(epiDisplay)
library(dplyr)
library(ISwR)
data <- read.csv("data-cross.csv")
data <- data %>% 
  mutate(DM2020= factor(DM2020), 
         DM2020 = relevel(DM2020, ref = "0"),
         Hypertension = factor(Hypertension),
         Hypertension = relevel(Hypertension, ref = "0"),
         Dyslipidemia = factor(Dyslipidemia),
         Dyslipidemia = relevel(Dyslipidemia, ref = "0"),
         Hyperlipidemia = factor(Hyperlipidemia),
         Hyperlipidemia = relevel(Hyperlipidemia, ref = "0"),
         Region = factor(Region),
         Region = relevel(Region, ref = "East"),
         Gender = factor(Gender),
         Gender = relevel(Gender, ref = "0"),
         BMI.cat = factor(BMI.cat),
         BMI.cat = relevel(BMI.cat, ref = "0"),
         Occupation = factor(Occupation),
         Occupation = relevel(Occupation, ref = "Farmer"),
         Family.year.income2 = factor(Family.year.income2),
         Family.year.income2 = relevel(Family.year.income2, ref = "<10,000"),
         Education2 = factor(Education2),
         Education2 = relevel(Education2, ref = "Elementary school and below"),
         Smoking = factor(Smoking),
         Smoking = relevel(Smoking, ref = "Never smoking"),
         Drinking = factor(Drinking),
         Drinking = relevel(Drinking, ref = "Never drinking"),
         Regularexercise = factor(Regularexercise),
         Regularexercise = relevel(Regularexercise, ref = "0"),
         eGFR.cat = factor(eGFR.cat),
         eGFR.cat = relevel(eGFR.cat, ref = "0"))

num_vars <- 165 - 128 + 1
result1 <- matrix(nrow = num_vars, ncol = 13)
colnames(result1) <- c("Variable", "OR_Q2", "CI_lower_Q2", "CI_upper_Q2", 
                       "OR_Q3", "CI_lower_Q3", "CI_upper_Q3", 
                       "OR_Q4", "CI_lower_Q4", "CI_upper_Q4",
                       "P_value_Q2", "P_value_Q3", "P_value_Q4")
# cycle for ionomics quartiles
for (i in 128:165) {
  glm1 <- glm(DM2020 ~ data[, i] + Gender+Age+Region+BMI.cat+Education2+Occupation + Family.year.income2+Smoking +Drinking +Regularexercise +eGFR.cat+Hypertension+Dyslipidemia, family = binomial, data = data)
  
  # coef, confint, P value
  coefs <- exp(coef(glm1))[2:4]
  conf_int <- exp(suppressWarnings(confint(glm1)))[2:4, ]
  p_values <- coef(summary(glm1))[2:4, "Pr(>|z|)"]
  
  # results 
  result1[i - 127, ] <- c(colnames(data)[i], 
                          round(coefs[1], 2), round(conf_int[1, 1], 2), round(conf_int[1, 2], 2), 
                          round(coefs[2], 2), round(conf_int[2, 1], 2), round(conf_int[2, 2], 2), 
                          round(coefs[3], 2), round(conf_int[3, 1], 2), round(conf_int[3, 2], 2),
                          round(p_values[1], 3), round(p_values[2], 3), round(p_values[3], 3))
}

result1_df <- as.data.frame(result1, stringsAsFactors = FALSE)
View(result1_df)

#####################continues variables for ionomics

num_vars <- 127 - 90 + 1  
result2 <- matrix(nrow = num_vars, ncol = 5)
colnames(result2) <- c("Variable", "OR", "CI_lower", "CI_upper", "P_value")

# cycle for continues ionomics 
for (i in 90:127) {
  glm2 <- glm(DM2020 ~ data[[i]]+ Gender+Age+Region+BMI.cat+Education2+Family.year.income2+Smoking +Drinking +Regularexercise +eGFR.cat+Hypertension+Dyslipidemia, family = binomial, data = data)
  
  # coef, confint, P value
  coefs <- exp(coef(glm2))[2]  # OR
  conf_int <- exp(suppressWarnings(confint(glm2)))[2, ]  
  p_values <- coef(summary(glm2))[2, "Pr(>|z|)"] 
  
  # results
  result2[i - 90 + 1, ] <- c(colnames(data)[i], 
                             round(coefs, 2), round(conf_int[1], 2), round(conf_int[2], 2), 
                             round(p_values, 3))
}


result2_df <- as.data.frame(result2, stringsAsFactors = FALSE)
View(result2_df)

##############################Trend analysis
num_vars <- 203 - 166 + 1
result3 <- matrix(nrow = num_vars, ncol = 2)
colnames(result3) <- c("Variable", "P_value")

# cycle 
for (i in 166:203) {
  glm3 <- glm(DM2020 ~ data[[i]]+ Gender+Age+Region+BMI.cat+Education2+Family.year.income2+Smoking +Drinking +Regularexercise +eGFR.cat+Hypertension+Dyslipidemia, family = binomial, data = data)
  
 
  p_values <- coef(summary(glm3))[2, "Pr(>|z|)"]
  
 
  result3[i - 165, ] <- c(colnames(data)[i],round(p_values, 3))
}


result3_df <- as.data.frame(result3, stringsAsFactors = FALSE)
View(result3_df)


datadiabetes <- cbind(result1_df,result2_df,result3_df)
write.csv(datadiabetes,"diabetes-2.csv")




##############################################hypertension，full model adjust socio, lifestyle, and diseases history 
num_vars <- 165 - 128 + 1
result1 <- matrix(nrow = num_vars, ncol = 13)
colnames(result1) <- c("Variable", "OR_Q2", "CI_lower_Q2", "CI_upper_Q2", 
                       "OR_Q3", "CI_lower_Q3", "CI_upper_Q3", 
                       "OR_Q4", "CI_lower_Q4", "CI_upper_Q4",
                       "P_value_Q2", "P_value_Q3", "P_value_Q4")

for (i in 128:165) {
  glm1 <- glm(Hypertension ~ data[, i] + Gender+Age+Region+BMI.cat+Education2+Family.year.income2+Smoking +Drinking +Regularexercise +eGFR.cat+DM2020+Dyslipidemia, family = binomial, data = data)
  
  
  coefs <- exp(coef(glm1))[2:4]
  conf_int <- exp(suppressWarnings(confint(glm1)))[2:4, ]
  p_values <- coef(summary(glm1))[2:4, "Pr(>|z|)"]
  
  
  result1[i - 127, ] <- c(colnames(data)[i], 
                          round(coefs[1], 2), round(conf_int[1, 1], 2), round(conf_int[1, 2], 2), 
                          round(coefs[2], 2), round(conf_int[2, 1], 2), round(conf_int[2, 2], 2), 
                          round(coefs[3], 2), round(conf_int[3, 1], 2), round(conf_int[3, 2], 2),
                          round(p_values[1], 3), round(p_values[2], 3), round(p_values[3], 3))
}


result1_df <- as.data.frame(result1, stringsAsFactors = FALSE)
View(result1_df)

#####################continues variables for ionomics

num_vars <- 127 - 90 + 1  
result2 <- matrix(nrow = num_vars, ncol = 5)
colnames(result2) <- c("Variable", "OR", "CI_lower", "CI_upper", "P_value")


for (i in 90:127) {
  glm2 <- glm(Hypertension ~ data[, i] + Gender+Age+Region+BMI.cat+Education2+Family.year.income2+Smoking +Drinking +Regularexercise +eGFR.cat+DM2020+Dyslipidemia, family = binomial, data = data)
  
  
  coefs <- exp(coef(glm2))[2]  # OR
  conf_int <- exp(suppressWarnings(confint(glm2)))[2, ]  
  p_values <- coef(summary(glm2))[2, "Pr(>|z|)"]  
  
  #
  result2[i - 90 + 1, ] <- c(colnames(data)[i], 
                             round(coefs, 2), round(conf_int[1], 2), round(conf_int[2], 2), 
                             round(p_values, 3))
}

result2_df <- as.data.frame(result2, stringsAsFactors = FALSE)
View(result2_df)

##############################Trend analysis
num_vars <- 203 - 166 + 1
result3 <- matrix(nrow = num_vars, ncol = 2)
colnames(result3) <- c("Variable", "P_value")


for (i in 166:203) {
  glm3 <- glm(Hypertension ~ data[, i] + Gender+Age+Region+BMI.cat+Education2+Family.year.income2+Smoking +Drinking +Regularexercise +eGFR.cat+DM2020+Dyslipidemia, family = binomial, data = data)
  
  
  p_values <- coef(summary(glm3))[2, "Pr(>|z|)"]
  
  
  result3[i - 165, ] <- c(colnames(data)[i],round(p_values, 3))
}


result3_df <- as.data.frame(result3, stringsAsFactors = FALSE)
View(result3_df)


dataHBP <- cbind(result1_df,result2_df,result3_df)
write.csv(dataHBP,"hypertension-2.csv")



############################################hyperlipidemia，full model adjust socio, lifestyle, and diseases history 
num_vars <- 165 - 128 + 1
result1 <- matrix(nrow = num_vars, ncol = 13)
colnames(result1) <- c("Variable", "OR_Q2", "CI_lower_Q2", "CI_upper_Q2", 
                       "OR_Q3", "CI_lower_Q3", "CI_upper_Q3", 
                       "OR_Q4", "CI_lower_Q4", "CI_upper_Q4",
                       "P_value_Q2", "P_value_Q3", "P_value_Q4")

for (i in 128:165) {
  glm1 <- glm(Hyperlipidemia ~ data[, i] + Gender+Age+Region+BMI.cat+Education2+Family.year.income2+Smoking +Drinking +Regularexercise +eGFR.cat+DM2020+Hypertension, family = binomial, data = data)
  
  
  coefs <- exp(coef(glm1))[2:4]
  conf_int <- exp(suppressWarnings(confint(glm1)))[2:4, ]
  p_values <- coef(summary(glm1))[2:4, "Pr(>|z|)"]
  
  
  result1[i - 127, ] <- c(colnames(data)[i], 
                          round(coefs[1], 2), round(conf_int[1, 1], 2), round(conf_int[1, 2], 2), 
                          round(coefs[2], 2), round(conf_int[2, 1], 2), round(conf_int[2, 2], 2), 
                          round(coefs[3], 2), round(conf_int[3, 1], 2), round(conf_int[3, 2], 2),
                          round(p_values[1], 3), round(p_values[2], 3), round(p_values[3], 3))
}


result1_df <- as.data.frame(result1, stringsAsFactors = FALSE)
View(result1_df)

#####################Trend analysis

num_vars <- 127 - 90 + 1  # 
result2 <- matrix(nrow = num_vars, ncol = 5)
colnames(result2) <- c("Variable", "OR", "CI_lower", "CI_upper", "P_value")


for (i in 90:127) {
  glm2 <- glm(Hyperlipidemia ~ data[, i] + Gender+Age+Region+BMI.cat+Education2+Family.year.income2+Smoking +Drinking +Regularexercise +eGFR.cat+DM2020+Hypertension, family = binomial, data = data)
  
  
  coefs <- exp(coef(glm2))[2]  # OR
  conf_int <- exp(suppressWarnings(confint(glm2)))[2, ]  # 
  p_values <- coef(summary(glm2))[2, "Pr(>|z|)"]  # P
  
  
  result2[i - 90 + 1, ] <- c(colnames(data)[i], 
                             round(coefs, 2), round(conf_int[1], 2), round(conf_int[2], 2), 
                             round(p_values, 3))
}


result2_df <- as.data.frame(result2, stringsAsFactors = FALSE)
View(result2_df)


##############################Trend analysis
num_vars <- 203 - 166 + 1
result3 <- matrix(nrow = num_vars, ncol = 2)
colnames(result3) <- c("Variable", "P_value")


for (i in 166:203) {
  glm3 <- glm(Hyperlipidemia ~ data[, i] + Gender+Age+Region+BMI.cat+Education2+Family.year.income2+Smoking +Drinking +Regularexercise +eGFR.cat+DM2020+Hypertension, family = binomial, data = data)
  
  
  p_values <- coef(summary(glm3))[2, "Pr(>|z|)"]
  
  
  result3[i - 165, ] <- c(colnames(data)[i],round(p_values, 3))
}


result3_df <- as.data.frame(result3, stringsAsFactors = FALSE)
View(result3_df)


datadyslipidemia <- cbind(result1_df,result2_df,result3_df)
write.csv(datadyslipidemia,"Hyperlipidemia-2.csv")

