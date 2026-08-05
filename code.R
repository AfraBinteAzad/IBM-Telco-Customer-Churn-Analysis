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
colSums(is.na(df))
round(colMeans(is.na(df))*100,2)
total_missingness <- sum(is.na(df))/(nrow(df)*ncol(df))*100
total_missingness

missing_df <- data.frame(
  Variable = names(df),
  MissingPercent = round(colMeans(is.na(df)) * 100, 2)
)

ggplot(missing_df, aes(x = reorder(Variable, -MissingPercent), 
                       y = MissingPercent)) +
  geom_col(fill = "steelblue") +
  labs(title = "Percentage of Missing Values per Variable",
       x = "Variable",
       y = "Missing (%)")+
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5)
  )


missmap(df,main="Missing Map",col=c('yellow','black'),Legend=TRUE)
