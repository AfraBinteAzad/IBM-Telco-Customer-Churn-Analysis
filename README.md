The IBM Telco Customer Churn dataset contains **7,043 customer records** and **33 variables**, including customer demographics, service subscriptions, billing information, contract details, and churn outcomes. The analysis was conducted using **R** to assess data quality, perform exploratory data analysis (EDA), and prepare the dataset for predictive modelling and business intelligence reporting.

## Missing Data Analysis

An initial assessment was performed to examine the dataset structure, data types, duplicate records, and missing values.

| Metric              |    Result |
| ------------------- | --------: |
| Total Records       |     7,043 |
| Total Variables     |        33 |
| Duplicate Records   |         0 |
| Overall Missingness | **2.23%** |

### Missing Values

Only two variables contained missing values:

| Variable          | Missing Values | Missing (%) | Treatment                                                                                           |
| ----------------- | -------------: | ----------: | --------------------------------------------------------------------------------------------------- |
| Total Charges |             11 |       0.16% | Missing values correspond to customers with zero tenure and were handled during data preprocessing. |
| Churn Reason |          5,174 |      73.46% | Identified as structural missingness and excluded from predictive modelling.                    |

### Structural Missingness

The high percentage of missing values in Churn Reason was determined to be structural missingness, meaning the missing values are expected rather than resulting from incomplete or poor-quality data. In this dataset, a churn reason is recorded only for customers who have cancelled their service. Customers who remain with the company do not have a churn reason, so the missing values represent **"not applicable"** rather than unknown information.

Because Churn Reason is only known after a customer has churned, it would not be available when predicting future customer churn. Including this variable in a predictive model would introduce data leakage, allowing the model to learn from information that would not exist at prediction time. Therefore, **Churn Reason** was excluded from the machine learning models but retained for descriptive analysis and Tableau visualisations to understand why customers left the company.

## Exploratory Data Analysis (EDA)


## Data Preparation

Prior to model development, the dataset was prepared by:



## Outcome

