#Final Project (TFR)

#EDA
data=import('/Users/kushagrgrover/Desktop/NFHS_5_Factsheets_Data.xls')
data=subset(data, Area != "Urban")
data=subset(data, Area != "Total")
new=data[,c(1,31,27)]
plot(data$`Infant mortality rate (per 1000 live births)`, data$`Total Fertility Rate (number of children per woman)`)
new=na.omit(new)
new$`Infant mortality rate (per 1000 live births)`= as.numeric(new$`Infant mortality rate (per 1000 live births)`)
new$`Total Fertility Rate (number of children per woman)`= as.numeric(new$`Total Fertility Rate (number of children per woman)`)
x=new$`Infant mortality rate (per 1000 live births)`
y=new$`Total Fertility Rate (number of children per woman)`
plot(x,y,
     xlab='Infant Mortality Rate',
     ylab='Total Fertility Rate',
     pch=19,
     cex=0.5,
     col='blue')
model=lm(y~x, data=new)
abline(model,
       lwd=2,
       col='red')
cor(x,y,use='complete.obs')
summary(model)
attributes(model)
model$residuals
par(mfrow=c(1,2))
hist(model$residuals,probability=TRUE, col='yellow', main='Distribution of Residuals', xlab='Residuals')
lines(density(model$residuals),lwd=2,col='brown')
curve(dnorm(x,mean=mean(model$residuals), sd=sd(model$residuals)), add=TRUE, lwd=2)
plot(x,y,
     xlab='Infant Mortality Rate',
     ylab='Total Fertility Rate',
     main='IMR and TFR',
     pch=19,
     cex=0.5,
     col='blue')
abline(model,lwd=2, )
mean(model$residuals)
sd(model$residuals)
skewness(model$residuals)
kurtosis(model$residuals)

par(mfrow=c(1,1))
hist(new$`Infant mortality rate (per 1000 live births)`, probability = TRUE)
lines(density(na.omit(new$`Infant mortality rate (per 1000 live births)`)), lwd=2,)
mean(na.omit(new$`Infant mortality rate (per 1000 live births)`))

hist(new$`Total Fertility Rate (number of children per woman)`, probability = TRUE)
lines(density(na.omit(new$`Total Fertility Rate (number of children per woman)`)), lwd=2)
mean(na.omit)
hist(model$residuals, probability = TRUE)
lines(density(model$residuals),lwd=2)
kurtosis(model$residuals)
skewness(model$residuals)

#Data Cleaning
#treating negative entries of IMR as N/A and neglecting aggregate statistics
new$`Infant mortality rate (per 1000 live births)`[new$`Infant mortality rate (per 1000 live births)`< 0]= NA
new=new[new$`States/UTs` != 'India', ]

#Descriptive Statistics
summary(new$`Infant mortality rate (per 1000 live births)`)
summary(new$`Total Fertility Rate (number of children per woman)`)
sd(na.omit(new$`Infant mortality rate (per 1000 live births)`))
sd(na.omit(new$`Total Fertility Rate (number of children per woman)`))
summary(new3$`Number of Women age 15-49 years interviewed`)
summary(new3$`Sex ratio at birth for children born in the last five years (females per 1,000 males)`)
summary(new3$`Women (age 15-49) who are literate4 (%)`)
summary(new3$`Women age 20-24 years married before age 18 years (%)`)
summary(new3$`Neonatal mortality rate (per 1000 live births)`)
summary(new3$`Current Use of Family Planning Methods (Currently Married Women Age 15-49  years) - Any method6 (%)`)
summary(new3$`Women age 15-24 years who use hygienic methods of protection during their menstrual period26 (%)`)
sd(na.omit(new3$`Number of Women age 15-49 years interviewed`))
sd(na.omit(new3$`Sex ratio at birth for children born in the last five years (females per 1,000 males)`))
sd(na.omit(new3$`Women (age 15-49) who are literate4 (%)`))
sd(na.omit(new3$`Women age 20-24 years married before age 18 years (%)`))
sd(na.omit(new3$`Neonatal mortality rate (per 1000 live births)`))
sd(na.omit(new3$`Current Use of Family Planning Methods (Currently Married Women Age 15-49  years) - Any method6 (%)`))
sd(na.omit(new3$`Women age 15-24 years who use hygienic methods of protection during their menstrual period26 (%)`))

#Probability Distributions
par(mfrow=c(1,1))
hist(new$`Infant mortality rate (per 1000 live births)`,
     col='yellow',
     probability = TRUE,
     main='Distribution of IMR',
     xlab='Infant Mortality Rate')
lines(density(na.omit(new$`Infant mortality rate (per 1000 live births)`)), lwd=2)
kurtosis(na.omit(new$`Infant mortality rate (per 1000 live births)`))
skewness(na.omit(new$`Infant mortality rate (per 1000 live births)`))

hist(new$`Total Fertility Rate (number of children per woman)`,
     col='cyan',
     probability = TRUE,
     main='Distribution of TFR',
     xlab='Total Fertility Rate')
lines(density(na.omit(new$`Total Fertility Rate (number of children per woman)`)), lwd=2)
kurtosis(na.omit(new$`Total Fertility Rate (number of children per woman)`))
skewness(na.omit(new$`Total Fertility Rate (number of children per woman)`))


log_TFR=log(new$`Total Fertility Rate (number of children per woman)`)
new=cbind(new,log_TFR)
model2=lm(new$log_TFR~new$`Infant mortality rate (per 1000 live births)`, data=new)
summary(model2)
hist(model2$residuals, probability = TRUE)
lines(density(model2$residuals))
kurtosis(model2$residuals)
skewness(model2$residuals)

#Probability Distributions

#TFR
hist(new$`Total Fertility Rate (number of children per woman)`,
     col='cyan',
     probability = TRUE,
     main='Distribution of TFR',
     xlab='Total Fertility Rate')
lines(density(na.omit(new$`Total Fertility Rate (number of children per woman)`)), lwd=2)
kurtosis(na.omit(new$`Total Fertility Rate (number of children per woman)`))
skewness(na.omit(new$`Total Fertility Rate (number of children per woman)`))

#IMR
hist(new$`Infant mortality rate (per 1000 live births)`,
     col='yellow',
     probability = TRUE,
     main='Distribution of IMR',
     xlab='Infant Mortality Rate')
lines(density(na.omit(new$`Infant mortality rate (per 1000 live births)`)), lwd=2)
kurtosis(na.omit(new$`Infant mortality rate (per 1000 live births)`))
skewness(na.omit(new$`Infant mortality rate (per 1000 live births)`))

#No. of Women
hist(new3$`Number of Women age 15-49 years interviewed`,
     col='#2CA02C',
     probability = TRUE,
     main='Distribution of No. of Women Surveyed',
     xlab='No. of women surved ( aged 15-49)')
lines(density(na.omit(new3$`Number of Women age 15-49 years interviewed`)), lwd=2)
kurtosis(na.omit(new3$`Number of Women age 15-49 years interviewed`))
skewness(na.omit(new3$`Number of Women age 15-49 years interviewed`))

#Sex Ratio
hist(new3$`Sex ratio at birth for children born in the last five years (females per 1,000 males)`,
     col='#D62728',
     probability = TRUE,
     main='Distribution of Sex ratio at birth for children born in the last five years ',
     xlab='Sex ratio at birth for children born in the last five years')
lines(density(na.omit(new3$`Sex ratio at birth for children born in the last five years (females per 1,000 males)`)), lwd=2)
kurtosis(na.omit(new3$`Sex ratio at birth for children born in the last five years (females per 1,000 males)`))
skewness(na.omit(new3$`Sex ratio at birth for children born in the last five years (females per 1,000 males)`))

#Litearte
hist(new3$`Women (age 15-49) who are literate4 (%)`,
     col='#9467BD',
     probability = TRUE,
     main='Distribution of Women (age 15-49) who are literate  ',
     xlab='Women (age 15-49) who are literate')
lines(density(na.omit(new3$`Women (age 15-49) who are literate4 (%)`)), lwd=2)
kurtosis(na.omit(new3$`Women (age 15-49) who are literate4 (%)`))
skewness(na.omit(new3$`Women (age 15-49) who are literate4 (%)`))

#Married before 18
hist(new3$`Women age 20-24 years married before age 18 years (%)`,
     col='#8C564B',
     probability = TRUE,
     main='Distribution of Women age 20-24 years married before age 18 years  ',
     xlab='Women age 20-24 years married before age 18 years')
lines(density(na.omit(new3$`Women age 20-24 years married before age 18 years (%)`)), lwd=2)
kurtosis(na.omit(new3$`Women age 20-24 years married before age 18 years (%)`))
skewness(na.omit(new3$`Women age 20-24 years married before age 18 years (%)`))

#NMR
hist(new3$`Neonatal mortality rate (per 1000 live births)`,
     col='#E377C2',
     probability = TRUE,
     main='Distribution of NMR  ',
     xlab='Neonatal mortality rate')
lines(density(na.omit(new3$`Neonatal mortality rate (per 1000 live births)`)), lwd=2)
kurtosis(na.omit(new3$`Neonatal mortality rate (per 1000 live births)`))
skewness(na.omit(new3$`Neonatal mortality rate (per 1000 live births)`))

#Family Planning Methods
hist(new3$`Current Use of Family Planning Methods (Currently Married Women Age 15-49  years) - Any method6 (%)`,
     col='#1F77B4',
     probability = TRUE,
     main='Distribution of Current Use of Family Planning Methods  ',
     xlab='Current Use of Family Planning Methods (Currently Married Women Age 15-49  years) - Any method (%)')
lines(density(na.omit(new3$`Current Use of Family Planning Methods (Currently Married Women Age 15-49  years) - Any method6 (%)`)), lwd=2)
kurtosis(na.omit(new3$`Current Use of Family Planning Methods (Currently Married Women Age 15-49  years) - Any method6 (%)`))
skewness(na.omit(new3$`Current Use of Family Planning Methods (Currently Married Women Age 15-49  years) - Any method6 (%)`))

#Menstrual
hist(new3$`Women age 15-24 years who use hygienic methods of protection during their menstrual period26 (%)`,
     col='#FF7F0E',
     probability = TRUE,
     main='Distribution of Women age 15-24 years who use hygienic menstrual prod',
     xlab='Women age 15-24 years who use hygienic methods of protection during their menstrual period')
lines(density(na.omit(new3$`Women age 15-24 years who use hygienic methods of protection during their menstrual period26 (%)`)), lwd=2)
kurtosis(na.omit(new3$`Women age 15-24 years who use hygienic methods of protection during their menstrual period26 (%)`))
skewness(na.omit(new3$`Women age 15-24 years who use hygienic methods of protection during their menstrual period26 (%)`))

#Multiple Linear Regression

#Data Cleaning
new3=data[,c(1,27,31,4,9,19,25,30,33,129)]
new3$`Total Fertility Rate (number of children per woman)`=as.numeric(new3$`Total Fertility Rate (number of children per woman)`)
new3$`Infant mortality rate (per 1000 live births)`=as.numeric(new3$`Infant mortality rate (per 1000 live births)`)
new3$`Sex ratio at birth for children born in the last five years (females per 1,000 males)`=as.numeric(new3$`Sex ratio at birth for children born in the last five years (females per 1,000 males)`)
new3$`Women age 20-24 years married before age 18 years (%)`=as.numeric(new3$`Women age 20-24 years married before age 18 years (%)`)
new3$`Neonatal mortality rate (per 1000 live births)`=as.numeric(new3$`Neonatal mortality rate (per 1000 live births)`)
new3$`Current Use of Family Planning Methods (Currently Married Women Age 15-49  years) - Any method6 (%)`=as.numeric(new3$`Current Use of Family Planning Methods (Currently Married Women Age 15-49  years) - Any method6 (%)`)
new3$`Women age 15-24 years who use hygienic methods of protection during their menstrual period26 (%)`=as.numeric(new3$`Women age 15-24 years who use hygienic methods of protection during their menstrual period26 (%)`)
new3$`Infant mortality rate (per 1000 live births)`[new3$`Infant mortality rate (per 1000 live births)` < 0]= NA
new3$`Sex ratio at birth for children born in the last five years (females per 1,000 males)`[new3$`Sex ratio at birth for children born in the last five years (females per 1,000 males)` < 0]=NA
new3$`Women (age 15-49) who are literate4 (%)`[new3$`Women (age 15-49) who are literate4 (%)`<0]=NA
new3$`Women age 20-24 years married before age 18 years (%)`[new3$`Women age 20-24 years married before age 18 years (%)`<0]=NA
new3$`Neonatal mortality rate (per 1000 live births)`[new3$`Neonatal mortality rate (per 1000 live births)`<0]=NA
new3=subset(new3,new3$`States/UTs`!= 'India')

#LM
mlrm=lm(new3$`Total Fertility Rate (number of children per woman)`~new3$`Infant mortality rate (per 1000 live births)`+new3$`Number of Women age 15-49 years interviewed`+new3$`Sex ratio at birth for children born in the last five years (females per 1,000 males)`+new3$`Women (age 15-49) who are literate4 (%)`+new3$`Women age 20-24 years married before age 18 years (%)`+new3$`Neonatal mortality rate (per 1000 live births)`+new3$`Current Use of Family Planning Methods (Currently Married Women Age 15-49  years) - Any method6 (%)`+new3$`Women age 15-24 years who use hygienic methods of protection during their menstrual period26 (%)`, data=new3)
options(scipen = 999)   # turns off scientific notation globally
summary(mlrm)
hist(mlrm$residuals)
qqline(residuals(mlrm), col="red")
summary(mlrm$residuals)
sd(mlrm$residuals)
skewness(mlrm$residuals)
kurtosis(mlrm$residuals)
mlrm$coefficients

#Step Wise Regression
step_model= stepAIC(mlrm, direction = "both")
summary(step_model)
hist(step_model$residuals, probability = TRUE)
lines(density(step_model$residuals, col='blue', lwd=2))
qqline(residuals(step_model), col="red")
summary(step_model$residuals)
sd(step_model$residuals)
skewness(step_model$residuals)
kurtosis(step_model$residuals)

#Checking Efficiency
prediction=predict(mlrm)
clean_new3=na.omit(new3)
values=cbind.data.frame(clean_new3$`States/UTs`,clean_new3$`Total Fertility Rate (number of children per woman)`, prediction)
cor(values$`Model 1`,values$`Total Fertility Rate`)

prediction2=predict(step_model)
values=cbind(values,prediction2)
cor(values$`Model 2`,values$`Total Fertility Rate`)
names(values)=c('States/UTs','Total Fertility Rate', 'Model 1', 'Model 2')

write_xlsx(values, "cleaned_data.xlsx") #Package: writexl


plot(values$`Model 1`,values$`Total Fertility Rate`,
     pch=19,
     cex=1,
     col='green',
     main='Predicted v/s Actual TFR',
     xlab='Predicted Values',
     ylab='Actual Values')
plot(values$`Model 2`,values$`Total Fertility Rate`,
     pch=19,
     cex=1,
     col='red',
     main='Step Predicted v/s Actual TFR',
     xlab='Predicted Values',
     ylab='Actual Values')


#Diagnostic Checks

#Normality
hist(step_model$residuals, probability=TRUE, col='orange',
     main='Distribution of Residuals',
     xlab='Residuals')
lines(density(model$residuals),lwd=2)
qqline(step_model$residuals,lwd=2, col='blue')
kurtosis(step_model$residuals)
skewness(step_model$residuals) 

#Residuals vs Fitted
plot(fitted(step_model), residuals(step_model),
     main="Residuals vs Fitted",
     xlab="Fitted Values",
     ylab="Residuals",
     pch=19, col="green")
abline(h=0, col="red", lwd=2)

#3. Independence
dwtest(step_model)

#4. Multicollinearity
vif(step_model) # use package: car, values should be less than 5

