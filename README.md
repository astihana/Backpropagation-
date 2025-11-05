# Backpropagation-
Menjalankan Sourcecode Backpropagation
#KAPITA SELEKTA STATISTIKA

#BACKPROPAGATION

getwd()
setwd("C:/Users/MyBook Hype AMD/Documents/KAPITA SELEKTA STATISTIKA")

#LIBRARY YANG DIBUTUHKAN
library(caret)
library(mice)
library(neuralnet)
library(knitr)
library(rmarkdown)

#INPUT DATA
water_potability<-read.csv("water_potability.csv", sep = ",", header = TRUE)
paged_table<-as.data.frame(water_potability)

#CEK MISSING VALUE
sum(is.na(water_potability)==TRUE)
paged_table<-(as.data.frame(md.pattern(water_potability),caption= "Tabel 2. *Missing Values*"))

#PENANGANAN MISSING VALUE
Data_M.V <- water_potability
Data_M.V$Trihalomethanes[is.na(Data_M.V$Trihalomethanes)] <- mean(Data_M.V$Trihalomethanes, na.rm = TRUE)
Data_M.V$ph[is.na(Data_M.V$ph)] <- mean(Data_M.V$ph, na.rm = TRUE)
Data_M.V$Sulfate[is.na(Data_M.V$Sulfate)] <- mean(Data_M.V$Sulfate, na.rm = TRUE)
paged_table(as.data.frame(md.pattern(Data_M.V), caption = "Tabel 3. Penanganan *Missing Value*"))

#NORMALISASI DATA
potability <- as.factor(Data_M.V$Potability)
Variabel_Prediktor <- Data_M.V[2:10]
process <- preProcess(as.data.frame(Variabel_Prediktor), method=c("range"))
Normalisasi <- predict(process, as.data.frame(Variabel_Prediktor))
Data_norm <- data.frame(potability,Normalisasi)
str(Data_norm)

#SPLITING DATA TRAIN DAN DATA TEST
set.seed(500)
index <- sample(1:nrow(Data_norm), round(0.75*nrow(Data_norm)))
train_ <- Data_norm[index,]
test_ <- Data_norm[-index,]
str(train_)

#TRAINING
nn <- neuralnet(potability~.,
                data = train_, hidden = 14, learningrate = 0.09, 
                algorithm = "backprop", 
                act.fct="tanh", err.fct = 'sse', linear.output=FALSE , 
                stepmax=1e7)
plot(nn)

#TESTING
pred <- predict(nn, test_)
prediksi <- as.vector(apply(pred, 1 , which.max))
confusionMatrix(as.factor(prediksi), as.factor(as.numeric(test_$potability)))

