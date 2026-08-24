install.packages('tidyverse')
installed.packages('Amelia')
install.packages('readxl')
install.packages("corrplot")
install.packages("leaflet")
library(tidyverse)
library(Amelia)
library(readxl)
library(corrplot)
library(leaflet)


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
df <- df %>% select(-'Churn Value',-'CustomerID',-'Count',-'Lat Long')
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

#EDA
top_cities <- df %>%
  count(City, sort = TRUE) %>%
  slice_head(n = 30) %>%
  pull(City)

df %>%
  filter(City %in% top_cities) %>%
  ggplot(aes(x = reorder(City, -table(City)[City]), fill = `Churn Label`)) +
  geom_bar() +
  labs(
    title = "Customer Churn Distribution by City",
    x = "City",
    y = "Number of Customers",
    fill = "Churn Status"
  ) +
  scale_fill_manual(
    values = c(
      "Yes" = "blue",
      "No" = "violet"
    )
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1)
  )



gender_churn <- df %>% group_by(Gender) %>% summarise(
  Customers=n(),
  Churned = sum(`Churn Label` == "Yes"),
  Churn_Rate = round(mean(`Churn Label` == "Yes") * 100, 2)
)
gender_churn

ggplot(gender_churn, 
       aes(x = Gender, y = Churn_Rate, fill = Gender)) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = paste0(round(Churn_Rate, 1), "%")),
    vjust = -0.5,
    size = 5
  ) +
  scale_fill_manual(
    values = c(
      "Male" = "#8E44AD",      # Purple
      "Female" = "#E91E63"     # Pink
    )
  ) +
  labs(
    title = "Customer Churn Rate by Gender",
    x = "Gender",
    y = "Churn Rate (%)",
    fill = "Gender"
  ) +
  scale_y_continuous(
    limits = c(0, max(gender_churn$Churn_Rate) + 5)
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "right"
  )
gender_city <- df %>%
  group_by(City, Gender) %>%
  summarise(
    n = n(),
    .groups = "drop"
  )

ggplot(
  gender_city,
  aes(
    x = reorder(City, n),
    y = n,
    fill = Gender
  )
) +
  geom_col(position = "dodge") +
  scale_fill_manual(
    values = c(
      "Male" = "#8E44AD",
      "Female" = "#E91E63"
    )
  ) +
  labs(
    title = "Customer Distribution by City and Gender",
    x = "City",
    y = "Number of Customers",
    fill = "Gender"
  ) +
  coord_flip() +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold")
  )
gender_partner_churn <- df %>%
  group_by(Gender, Partner) %>%
  summarise(
    Customers = n(),
    Churned = sum(`Churn Label` == "Yes"),
    Churn_Rate = round(mean(`Churn Label` == "Yes") * 100, 2),
    .groups = "drop"
  )

gender_partner_churn

ggplot(gender_partner_churn,
       aes(x = Gender, y = Churn_Rate, fill = Partner)) +
  geom_col(position = "dodge") +
  geom_text(
    aes(label = paste0(Churn_Rate, "%")),
    position = position_dodge(width = 0.9),
    vjust = -0.3
  ) +scale_fill_manual(
    values = c(
      "Yes" = "#8E44AD",
      "No" = "#E91E63"
    )
  ) +
  labs(
    title = "Churn Rate by Gender and Partner Status",
    x = "Gender",
    y = "Churn Rate (%)",
    fill = "Partner"
  ) +
  theme_minimal()

gender_dependents_churn <- df %>%
  group_by(Gender, Dependents) %>%
  summarise(
    Customers = n(),
    Churned = sum(`Churn Label` == "Yes"),
    Churn_Rate = round(mean(`Churn Label` == "Yes") * 100, 2),
    .groups = "drop"
  )

gender_dependents_churn

ggplot(gender_dependents_churn,
       aes(x = Gender, y = Churn_Rate, fill = Dependents)) +
  geom_col(position = "dodge") +
  geom_text(
    aes(label = paste0(Churn_Rate, "%")),
    position = position_dodge(width = 0.9),
    vjust = -0.3
  ) +scale_fill_manual(
    values = c(
      "Yes" = "#8E44AD",
      "No" = "#E91E63"
    )
  ) +
  labs(
    title = "Churn Rate by Gender and Dependent Status",
    x = "Gender",
    y = "Churn Rate (%)",
    fill = "Dependents"
  ) +
  theme_minimal()

gender_senior_churn <- df %>%
  group_by(Gender, `Senior Citizen`) %>%
  summarise(
    Customers = n(),
    Churned = sum(`Churn Label` == "Yes"),
    Churn_Rate = round(mean(`Churn Label` == "Yes") * 100, 2),
    .groups = "drop"
  )

gender_senior_churn

ggplot(gender_senior_churn,
       aes(x = Gender, y = Churn_Rate, fill = `Senior Citizen`)) +
  geom_col(position = "dodge") +
  geom_text(
    aes(label = paste0(Churn_Rate, "%")),
    position = position_dodge(width = 0.9),
    vjust = -0.3
  ) +scale_fill_manual(
    values = c(
      "Yes" = "#8E44AD",
      "No" = "#E91E63"
    )
  ) +
  labs(
    title = "Churn Rate by Gender and Senior Citizen Status",
    x = "Gender",
    y = "Churn Rate (%)",
    fill = "Senior Citizen"
  ) +
  theme_minimal()

ggplot(df, aes(
  x = `Tenure Months`,
  fill = `Churn Label`
)) +
  geom_histogram(
    bins = 30,
    position = "identity",
    alpha = 0.6
  ) +
  labs(
    title = "Customer Tenure Distribution by Churn Status",
    x = "Tenure (Months)",
    y = "Number of Customers",
    fill = "Churn"
  ) +
  theme_minimal()


# Reusable function: churn rate by any categorical variable
plot_churn_rate <- function(data, var) {
  summary_df <- data %>%
    group_by(.data[[var]]) %>%
    summarise(
      Customers = n(),
      Churned = sum(`Churn Label` == "Yes"),
      Churn_Rate = round(mean(`Churn Label` == "Yes") * 100, 2),
      .groups = "drop"
    )
  
  print(summary_df)
  
  ggplot(summary_df, aes(x = reorder(.data[[var]], -Churn_Rate), y = Churn_Rate, fill = .data[[var]])) +
    geom_col(width = 0.6) +
    geom_text(aes(label = paste0(Churn_Rate, "%")), vjust = -0.5, size = 4) +
    labs(
      title = paste("Churn Rate by", var),
      x = var,
      y = "Churn Rate (%)"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(face = "bold"),
      legend.position = "none",
      axis.text.x = element_text(angle = 0, hjust = 1)
    )
}

# Apply to all service + account categorical columns
service_vars <- c("Phone Service", "Multiple Lines", "Internet Service",
                  "Online Security", "Online Backup", "Device Protection",
                  "Tech Support", "Streaming TV", "Streaming Movies",
                  "Contract", "Paperless Billing", "Payment Method")

for (v in service_vars) {
  print(plot_churn_rate(df, v))
}

continuous_vars <- c("Monthly Charges", "Total Charges", "Churn Score", "CLTV")

# Boxplots by churn status
for (v in continuous_vars) {
  p <- ggplot(df, aes(x = `Churn Label`, y = .data[[v]], fill = `Churn Label`)) +
    geom_boxplot() +
    scale_fill_manual(values = c("Yes" = "#8E44AD", "No" = "#E91E63")) +
    labs(title = paste(v, "by Churn Status"), x = "Churn Label", y = v) +
    theme_minimal() +
    theme(legend.position = "none")
  print(p)
}

# Density plots (shape of distribution, split by churn)
for (v in continuous_vars) {
  p <- ggplot(df, aes(x = .data[[v]], fill = `Churn Label`)) +
    geom_density(alpha = 0.5) +
    scale_fill_manual(values = c("Yes" = "#8E44AD", "No" = "#E91E63")) +
    labs(title = paste("Distribution of", v, "by Churn"), x = v, y = "Density") +
    theme_minimal()
  print(p)
}


cor_data <- df %>%
  select(all_of(continuous_vars), `Tenure Months`) %>%
  mutate(across(everything(), as.numeric))

cor_matrix <- cor(cor_data, use = "complete.obs")

corrplot(cor_matrix, method = "color", type = "upper",
         addCoef.col = "black", tl.col = "black", tl.srt = 45,
         title = "Correlation Between Continuous Variables", mar = c(0,0,2,0))


colnames(df)

hist(
  df$`Churn Score`,
  breaks = 20,
  main = "Distribution of Churn Score",
  xlab = "Churn Score"
)

df %>%
  group_by(`Churn Label`) %>%
  summarise(
    Count = n(),
    Mean = mean(`Churn Score`, na.rm = TRUE),
    Median = median(`Churn Score`, na.rm = TRUE),
    SD = sd(`Churn Score`, na.rm = TRUE),
    Min = min(`Churn Score`, na.rm = TRUE),
    Max = max(`Churn Score`, na.rm = TRUE)
  )

ggplot(df, aes(x = `Churn Label`,
               y = `Churn Score`,
               fill = `Churn Label`)) +
  geom_boxplot() +
  labs(
    title = "Churn Score by Churn Status",
    x = "Churn Status",
    y = "Churn Score"
  ) +
  theme_minimal() 

df %>%
  group_by(`Churn Label`) %>%
  summarise(
    Mean_Churn_Score = mean(`Churn Score`, na.rm = TRUE),
    Median_Churn_Score = median(`Churn Score`, na.rm = TRUE)
  )

updated_df <- df %>% select(City,
                            Gender,
                            Partner,
                            `Senior Citizen`,
                            Dependents,
                            `Online Security`,
                            `Online Backup`,
                            `Internet Service`,
                            `Device Protection`,
                            `Tech Support`,
                            `Payment Method`,
                            `Monthly Charges`,
                            'Churn Score',
                            CLTV,
                            `Churn Label`)

colnames(updated_df)

cat_val <- c("City","Gender","Partner","Senior Citizen","Dependents","Online Security","Online Backup",
             "Internet Service","Device Protection","Tech Support","Payment Method","Churn Label")
cont_val <- c("Monthly Charges","Churn Score","CLTV")