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
str(df)
colnames(df)

variable_type_summary <- data.frame(
  Variable_Type = c("Categorical", "Continuous"),
  Count = c(
    sum(sapply(df, function(x) is.character(x) || is.factor(x))),
    sum(sapply(df, is.numeric))
  )
)

variable_type_summary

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

churn_reason <- df %>%
  filter(`Churn Label` == "Yes") %>%
  count(`Churn Reason`)

churn_reason <- churn_reason %>%
  mutate(
    percentage = round(n / sum(n) * 100, 1),
    label = paste0(percentage, "%")
  )

churn_reason

ggplot(churn_reason, 
       aes(x = percentage, y = reorder(`Churn Reason`, percentage),fill=`Churn Reason`)) +
  geom_col() +
  labs(
    title = "Reasons for Customer Churn",
    x = "Percentage of Churned Customers",
    y = "Churn Reason"
  ) +
  theme(legend.position = "none")

charge <- df %>% filter(is.na(`Total Charges`)) %>% select(`Tenure Months`, `Monthly Charges`, `Total Charges`)
charge

df <- df %>%
  mutate(`Total Charges` = ifelse(is.na(`Total Charges`) & `Tenure Months` == 0, 
                                  0, `Total Charges`))

sum(is.na(df$`Total Charges`))
df <- df %>% select(-'Churn Value')
colnames(df)

df <- df %>%
  mutate(
    `Churn Reason` = ifelse(
      `Churn Label` == "No",
      "Not Applicable",
      `Churn Reason`
    )
  )
sum(is.na(df$`Churn Reason`))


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

