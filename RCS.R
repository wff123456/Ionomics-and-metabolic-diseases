#############################################RCS
library(rcssci)

data_diabetes <- data[data$hypoglycemic.drugs == 0,]

rcssci_logistic(data=data, 
                y = "Diabetes",x = "sSe",3,covs=c("Gender", "Age", "Region","BMI.cat", "Education2", "Occupation","Family.year.income2", "Smoking", "Drinking", "Regularexercise",  
                                                "eGFR.cat", "Dyslipidemia","Hypertension"), prob=0.1,filepath= "F:/data")

rcssci_linear(data=data_diabetes, 
              y = "FPG",x = "sSe",covs=c("Gender", "Age", "Region","BMI.cat", "Education2", "Occupation","Family.year.income2", "Smoking", "Drinking", "Regularexercise",  
                                         "eGFR.cat", "Dyslipidemia","Hypertension"), prob=0.1,filepath= "F:/data")

rcssci_linear(data=data_diabetes, 
              y = "2hPG",x = "sSe",covs=c("Gender", "Age", "Region","BMI.cat", "Education2", "Occupation","Family.year.income2", "Smoking", "Drinking", "Regularexercise",  
                                         "eGFR.cat", "Dyslipidemia","Hypertension"), prob=0.1,filepath= "F:/data")
rcssci_linear(data=data_diabetes, 
              y = "HbA1c",x = "sSe",covs=c("Gender", "Age", "Region","BMI.cat", "Education2", "Occupation","Family.year.income2", "Smoking", "Drinking", "Regularexercise",  
                                         "eGFR.cat", "Dyslipidemia","Hypertension"), prob=0.1,filepath= "F:/data")
rcssci_linear(data=data_diabetes, 
              y = "TyG",x = "sSe",covs=c("Gender", "Age", "Region","BMI.cat", "Education2", "Occupation","Family.year.income2", "Smoking", "Drinking", "Regularexercise",  
                                         "eGFR.cat", "Dyslipidemia","Hypertension"), prob=0.1,filepath= "F:/data")


rcssci_logistic(data=data, y = "Hyperlipidemia",x = "sSe",3,covs=c("Gender","Age", "Region", "BMI.cat","Education2","Family.year.income2","Smoking","Drinking","Regularexercise",
                                                                   "eGFR.cat", "Hypertension","DM2020"), prob=0.1,filepath= "F:/data")

rcssci_logistic(data=data, y = "Hypertension",x = "sSe",3,covs=c("Gender","Age", "Region", "BMI.cat","Education2","Family.year.income2","Smoking","Drinking","Regularexercise",
                                                                   "eGFR.cat", "Hyperlipidemia","DM2020"), prob=0.1,filepath= "F:/data")
