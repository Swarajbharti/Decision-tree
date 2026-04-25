#import
admitdata<-read.csv("C:/Users/RVIM/Desktop/Purchase Order Revised/Loan.csv")
admitdata
View(admitdata)
str(admitdata)

#null values
sum(is.na(admitdata))

#data split
set.seed(123)
admitdatasplit<-sample(2,nrow(admitdata),replace = TRUE,prob = c(0.75,0.25))
trainadmitdata<-admitdata[admitdatasplit==1,]
testadmitdata<-admitdata[admitdatasplit==2,]
str(trainadmitdata)
str(testadmitdata)

#install the package
installed.packages('rpart')
library(rpart)
install.packages('rpart.plot')
library(rpart.plot)
install.packages('partykit')
library(partykit)

#model generation
names(admitdata)
myformula<-Price~AssetClass+Gender+Periodofholding+NoofAssets+Purchase
admitmodel<-ctree(myformula,data=trainadmitdata)
plot(admitmodel)
print(admitmodel)

#alternate model 
admitmodel1<-rpart(myformula,data=trainadmitdata,method = 'class')
rpart.plot(admitmodel1)


#efficiency
predictadmit<-predict(admitmodel)
head(predictadmit)
newpredictadmit<-ifelse(predictadmit>0.75,1,0)
head(newpredictadmit)
confmatadmit<-table(predicted=newpredictadmit,actual=trainadmitdata$AdmitProb)
confmatadmit
errortraindata<-1-sum(diag(confmatadmit))/sum(confmatadmit)
errortraindata

#test
predictadmit1<-predict(admitmodel,newdata = testadmitdata)
head(predictadmit1)
newpredictadmit1<-ifelse(predictadmit1>0.75,1,0)
head(newpredictadmit1)
confmatadmit1<-table(predicted=newpredictadmit1,actual=testadmitdata$AdmitProb)
confmatadmit1
errortestdata<-1-sum(diag(confmatadmit1))/sum(confmatadmit1)
errortestdata

#new info
newadmitrecord<-data.frame('GREScore'=320,'TOEFLScore'=108,'UniversityRating'=2,'SOP'=3,'LOR'=3,'Gender'=1)
predictnewadmitrecord<-predict(admitmodel,newdata = newadmitrecord)  
predictnewadmitrecord
predictnewadmitrecord<-ifelse(predictnewadmitrecord>0.75,1,0)
predictnewadmitrecor
