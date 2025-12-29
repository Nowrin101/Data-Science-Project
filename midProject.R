dsp<-read.csv("G:/Data Science/Dataset_midterm_Section(A).csv")
print(dsp)




summary(dsp)
str(dsp)
head(dsp)

















install.packages('naniar')
str(dsp)
library(dplyr)
library(ggplot2)
library(tidyverse)
library(DescTools)
library(naniar)


mdsp<-read.csv("G:/Data Science/Dataset_midterm_Section(A).csv",header = TRUE,sep = ",")
mdsp
View(mdsp)




missingValue<- colSums(is.na(dsp))
missingValue
empty<-colSums(dsp == "" | dsp == " ")
empty










remove<- na.omit(mdsp)
remove
View(remove)
summary(remove)
str(remove)




colSums(is.na(remove))










colSums(is.na(mdsp))
empty






cd<-read.csv("G:/Data Science/Dataset_midterm_Section(A).csv")
cd$Age[is.na(cd$Age)] <- mean(cd$Age, na.rm = TRUE)
cd












cd$'Caesarian'[is.na(cd$'Caesarian')] <- median(cd$'Caesarian', na.rm = TRUE)

cd <-cd %>%
  mutate(Caesarian = ifelse( Caesarian== 0, "No", "Yes"))
cd










cd <-cd %>%
  mutate(Heart = ifelse( Heart== 0, "No", "Yes"))
cd





which(is.na(cd$Age))






mean<-mean(cd$Age,na.rm = TRUE)
print(paste("Mean Age:", round(mean, 2)))
median<-median(cd$Age, na.rm = TRUE)
print(paste("Median Age:", round(median, 2)))
mode<-Mode(cd$Age,na.rm = TRUE)
print(paste("Mode:", round(mode, 2)))









boxplot(cd$Age, main = "Age Distribution", ylab = "Age")
text(.2, mean, "Mean", pos = 4, col = "blue")
text(.2, median, "Median", pos = 2, col = "green")
text(.2, mode, "Mode", pos = 3, col = "red")














cd$Age <- ifelse(cd$Age < 0 | cd$Age > 120, NA, cd$Age)
as.integer(cd$Age)
median<-Median(cd$Age,na.rm = TRUE)
cd$Age[is.na(cd$Age)] <- median
as.integer(cd$Age)
View(cd)


table(cd$Gender)
valid <- c("Male", "Female")
cd$Gender <- ifelse(cd$Gender %in% valid, cd$Gender, Mode(cd$Gender))
cd$Gender





normalized_data <- scale(norm$Age)
normalized_data 


gg_miss_var(dsp)



