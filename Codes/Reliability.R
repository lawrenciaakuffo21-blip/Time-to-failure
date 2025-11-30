library(dplyr)
library(MASS)
library(caret)
library(car)
library(pROC)
library(readr)
library(dplyr)
library(tidyr)
Reliability_Data2 <- read.csv("C:/Users/lawre/OneDrive/Desktop/Reliability Data2.csv")
#View(Reliability_Data)

attach(Reliability_Data2)
which(is.na(Reliability_Data$Total_Precipitation)) #Check the number of missing observations in the data
data.new2<-na.omit(Reliability_Data) #REMOve row with missing observations and rename the data


install.packages("car")
install.packages("nnet")

library(nnet)
library(car)

data(Reliability_Data)
head(Reliability_Data)

set.seed(123)
split.percent<- sample(c(TRUE,FALSE), nrow(Reliability_Data), replace = TRUE, prob = c(0.7,0.3))
train.data <-Reliability_Data[split.percent,]
test.data <-Reliability_Data[!split.percent,]


Reliability_Data$Bridge.Condition<-as.factor(Reliability_Data$Bridge.Condition)
Model<-multinom(Bridge.Condition~Average.Daily.Traffic+
                   factor(Main.Span.Material)+Number.of.Spans.in.Main.Unit+Skew.Angle..degrees.+Structure.Length..ft..+
                   Bridge.Age+Deck.Area..sq..ft..+Average.Daily.Truck.Traffic..Volume.+Skew.Angle..degrees.+Length.of.Maximum.Span..ft..+Average.Daily.Truck.Traffic..Percent.ADT.+
                   Number.of.Freeze.Thaw.Cycles+Total.Precipitation,data = train.data, family = "multinomial")





Model<-multinom(Bridge.Condition~Average.Daily.Traffic+
                  factor(Main.Span.Material)+Number.of.Spans.in.Main.Unit+Skew.Angle..degrees.+Total.Precipitation,data = train.data)
