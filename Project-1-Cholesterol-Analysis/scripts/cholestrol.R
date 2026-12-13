library(data.table)
library(ggplot2)
library(dplyr)
library(broom)


##Task 1 - read in the data, and give some relevant information as to what it contains

patient_data=read.csv("./sample_data.csv",header = TRUE) #read input data file, has 6 columns
total_observation_in_file=nrow(patient_data) #300 observations
str(patient_data) #check data type of all columns : has categorical and numeric
overall_missingness=mean(is.na(patient_data)) *100 #mean missingness is 3.2% in data set
by_col_missingness=colMeans(is.na(patient_data))*100 # 13.6%LDL and 5.6% HDL are missing


##Task 2 - Draw histograms of LDL and HDL levels, marking the mean value of each
patient_data_no_na_LDL <- patient_data[!is.na(patient_data$LDL), ] #remove observations where LDL is NA
print(typeof(patient_data_no_na_LDL$LDL)) #check data type for sanity check before generating histogram
patient_data_no_na_HDL <- patient_data[!is.na(patient_data$HDL), ] #remove observations where HDL is NA
print(typeof(patient_data_no_na_HDL$HDL)) #check data type for sanity check before generating histogram

#create histogram of LHDL levels
pdf("LDL_histogram.pdf",width = 6, height = 6)
ggplot(patient_data_no_na_LDL,aes(x=LDL)) +
  geom_histogram(fill="lightgreen",bins=12,  color="black", linewidth = 0.3) +
  geom_vline(aes(xintercept = mean(LDL)),colour = "brown", linewidth = 0.8)+ #for mean line
  labs(title="Histogram of LDL levels",x="LDL level", y="Frequency")+  #for  labels
  theme_classic() # to have clean background
dev.off()


#create histogram of HDL levels
pdf("HDL_histogram.pdf",width = 6, height = 6) 
ggplot(patient_data_no_na_HDL,aes(x=HDL)) +
  geom_histogram(fill="lightgreen",bins=12, color="black", linewidth = 0.3) +
  geom_vline(aes(xintercept = mean(HDL)),colour = "brown", linewidth = 0.8)+ #for mean line
  labs(title="Histogram of HDL levels",x="HDL level", y="Frequency")+  #for labels
  theme_classic() # to have clean background
dev.off()


##Task 3 - Do LDL or HDL levels differ with sex? In which direction? Is this statistically significant?
# first check for normality then decide wilcoxon rank-sum or t-test.


#LDL: first check normality
#shapiro.test(patient_data_no_na_LDL$LDL[patient_data_no_na_LDL$Sex == "M"]) #no strong evidence of non-normal, p value is >0.05
#shapiro.test(patient_data_no_na_LDL$LDL[patient_data_no_na_LDL$Sex == "F"]) #strong evidence of non-normal, p value is <0.05
wilcox.test(LDL ~ Sex , patient_data_no_na_LDL) # p=0.27 no statistically significant difference in the levels of LDL M vs F
aggregate(LDL ~ Sex , patient_data_no_na_LDL, FUN=median) # M has slightly higher levels of LDL

#HDL
#shapiro.test(patient_data_no_na_HDL$HDL[patient_data_no_na_HDL$Sex == "M"])#no strong evidence of non-normal, p value is >0.05
#shapiro.test(patient_data_no_na_HDL$HDL[patient_data_no_na_HDL$Sex == "F"])#no strong evidence of non-normal, p value is >0.05
t.test(HDL ~ Sex , patient_data_no_na_HDL)# p=0.001, statistically significant difference in the levels of HDL M vs F (F 50.24778, M 42.15383)


#TASK 4:
chisq.test(table(patient_data$Irumodic_Syndrome,patient_data$Sex)) # #association with sex

#LDL
patient_data_no_na_LDL$Irumodic_Syndrome=as.factor(patient_data_no_na_LDL$Irumodic_Syndrome)
LDL_regression_model=glm(Irumodic_Syndrome ~ LDL, data=patient_data_no_na_LDL,family=binomial)#association of Irumodic_Syndrome with LDL
summary(LDL_regression_model)
tidy(LDL_regression_model,conf.int=TRUE,exponentiate=TRUE)#get OR,CI, P-value

LDL_sex_regression_model=glm(Irumodic_Syndrome ~ LDL + Sex, data=patient_data_no_na_LDL,family=binomial)#association of Irumodic_Syndrome with LDL +sex
summary(LDL_sex_regression_model)
tidy(LDL_sex_regression_model,conf.int=TRUE,exponentiate=TRUE)

#HDL
patient_data_no_na_HDL$Irumodic_Syndrome=as.factor(patient_data_no_na_HDL$Irumodic_Syndrome)
HDL_regression_model=glm(Irumodic_Syndrome ~ HDL, data=patient_data_no_na_HDL,family=binomial)#association of Irumodic_Syndrome with HDL
summary(HDL_regression_model)
tidy(HDL_regression_model,conf.int=TRUE,exponentiate=TRUE) 


HDL_sex_regression_model=glm(Irumodic_Syndrome ~ HDL + Sex, data=patient_data_no_na_HDL,family=binomial)#association of Irumodic_Syndrome with HDL +sex
summary(HDL_sex_regression_model)
tidy(HDL_sex_regression_model,conf.int=TRUE,exponentiate=TRUE)


#TASK 5: 
patient_data_LDL_replaced <- patient_data #create a copy of the data, rather making changes in the original df
table(patient_data_LDL_replaced$cholesterol_taken,is.na(patient_data_LDL_replaced$LDL)) # Check whether cholsterol was taken (Y/N) and/or LDL is missing.24 observations with cholesterol_taken=Y & LDL=NA (below detetion level),
# 17 observations with cholestrol_taken=N and LDL=NA(LDL not measured),

patient_data_LDL_replaced$Irumodic_Syndrome=as.factor(patient_data_LDL_replaced$Irumodic_Syndrome)
patient_data_LDL_replaced$LDL_replaced <- as.numeric(patient_data_LDL_replaced$LDL) #create new column

#replace NA with 50 in LDL: previosuly created LDL_replaced column
patient_data_LDL_replaced$LDL_replaced[patient_data_LDL_replaced$cholesterol_taken == "Y" & is.na(patient_data_LDL_replaced$LDL_replaced)] <- 50 #24 observations

table(is.na(patient_data_LDL_replaced$LDL_replaced)) #17 still remain NA
LDL_replaced_model <- glm(Irumodic_Syndrome ~ LDL_replaced,data = patient_data_LDL_replaced,family = binomial) #for association with LDL after replacing NA with 50 ldl value
summary(LDL_replaced_model)
tidy(LDL_replaced_model,conf.int=TRUE,exponentiate=TRUE)

LDL_replaced_sex_model <- glm(Irumodic_Syndrome ~ LDL_replaced + Sex,data = patient_data_LDL_replaced,family = binomial)#after adding sex in the modle
summary(LDL_replaced_sex_model)
tidy(LDL_replaced_sex_model,conf.int=TRUE,exponentiate=TRUE)


#TASK 6: print patient info
patient_info <- function(PatientID) {
  patient <- patient_data[patient_data$PatientID == PatientID, ]
  print(patient[, c("Sex","Irumodic_Syndrome","cholesterol_taken", "LDL", "HDL")])
}
# for example patient_info("ID1") it will pull out information







