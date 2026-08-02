install.packages('tidyverse')
installed.packages('Amelia')
install.packages('readxl')
install.packages("corrplot")
library(tidyverse)
library(Amelia)
library(readxl)
library(corrplot)

df <- read_excel("C:/Users/User/Desktop/data analytics/Customer Churn Prediction/dataset.xlsx")
head(df)

colnames(df)
