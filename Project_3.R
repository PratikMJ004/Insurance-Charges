require(Hmisc)
require(lmtest)
require(skedastic)
require(olsrr)
require(tidyverse)
require(car)
require(ggridges)
require(ggthemes)
library(leaps)
require(caret)
require(dplyr)
require(predtools)
require(probably)


dat=read.csv("C:/Users/User/OneDrive/Desktop/Public Health Datasets/insurance.csv",header=T,sep=",")
View(dat)
attach(dat)
ndat=dat%>%select(age,bmi,children,charges)
#EDA
summary(dat)
table(sex)
table(smoker)
table(region)

bmi_c=ifelse(bmi<18.5,"UW",
	ifelse(bmi>=18.5 & bmi<=25,"N",
	ifelse(bmi>=25 & bmi<=30,"OW",
	ifelse(bmi>30,"OB",NA))))
bmi_c=as.factor(bmi_c)
tb=table(bmi_c)
round(100*prop.table(tb),digits=2)

hist.data.frame(ndat)
pairs(~age+bmi+charges)
Smoke=factor(smoker)
ggplot(dat,aes(factor(sex),(charges),fill=Smoke))+
	geom_boxplot()+
	xlab("")+
	ylab("Charges of Insurance")+
	ggtitle("Charges of Insurance between Sex being either smoker or non-smoker")

leveneTest(charges~sex)
leveneTest(charges~smoker)
leveneTest(charges~region)

Region=factor(region)
ggplot(dat,aes(charges,Region,fill=Region))+
	ggtitle("Charge of Insurance across Regions")+
	geom_density_ridges(jittered_points=TRUE,
				  position=position_points_jitter(height=0),
				  point_shape="|",point_size=3,
				  point_alpha=1,alpha=0.7)+
	xlab("Charge of Insurance")+
	ylab("Different Regions")

Charge=ifelse(charges<=20000,"0-20,000",
	ifelse(charges>20000 & charges<=40000,"20,000-40,000",
	ifelse(charges>40000 & charges<=60000,"40,000-60,000",
	ifelse(charges>60000,"60,000 & Above",NA))))
Charge=as.factor(Charge)
ggplot(data=dat,aes(bmi,age))+
	xlab("BMI")+
	ylab("Age of Patients")+
	ggtitle("Charge of Insurance across Age and BMI of patients")+
	geom_point(aes(size=Smoke,col=Charge))+
	theme_economist()

ggplot(dat,aes(age))+
	geom_density(aes(fill=Region))+
	facet_wrap(.~region)

Sex=factor(sex)
ggplot(dat,aes(children,charges,col=Sex))+
	geom_point(size=3)+
	xlab("No. of Children undertaking")+
	ylab("Insurance Charges")+
	ggtitle("Relationship between having Children and Insurance charges by Parents being Smoker or Non-smoker")+
	facet_grid(.~smoker)
	
#Associations
chisq.test(sex,smoker)
chisq.test(region,smoker)

t1=table(Region=region,Smokers=smoker)
round(100*prop.table(t1,margin=1),digits=2)

chisq.test(smoker,children)
wilcox.test(children,as.numeric(Smoke),alternative="less")
t2=table(Children=children,Smokers=smoker,Sex=sex)
round(100*prop.table(t2,margin=1),digits=2)


d1=dat[1:937,] #Train
d2=dat[938:1338,]  #test
summary(regsubsets(charges~.,data=d1,method="forward"))$which
summary(regsubsets(charges~.,data=d1,method="forward"))$cp
summary(regsubsets(charges~.,data=d1,method="forward"))$adjr2

mod1=lm(charges~age+sex+bmi+children+smoker+region,data=d1)
summary(mod1)

mod2=lm(charges~age+bmi+children+smoker+region,data=d1)
summary(mod2)

mod3=lm(charges~age+bmi+smoker,data=d1)
summary(mod3)

pred1=predict(mod1,newdata=d2)
pred2=predict(mod2,newdata=d2)
pred3=predict(mod3,newdata=d2)

print("Test of Heteroscedasticity for model 1")
gqtest(mod1)

anova(mod5,mod4,mod3,test="Chisq")


p1=postResample(pred = pred1, obs = d2$charges)
p2=postResample(pred = pred2, obs = d2$charges)
p3=postResample(pred = pred3, obs = d2$charges)

# Combine into one data frame in long format
data_long <- data.frame(
  observed = rep(d2$charges, 3),
  predicted = c(pred1, pred2,pred3),
  model = factor(rep(c("Model 1", "Model 2","Model 3"), each = 1))
)

# Create a calibration plot of Observed vs Predicted with a 45-degree reference line
ggplot(data_long, aes(x = predicted, y = observed, color = model)) +
  geom_point(alpha = 0.6) +
  geom_smooth(method = "loess", se = FALSE) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "black") +
  labs(
    title = "Calibration Plot with Multiple Prediction Models",
    x = "Predicted Value",
    y = "Observed Value",
    color = "Prediction Model"
  ) 

