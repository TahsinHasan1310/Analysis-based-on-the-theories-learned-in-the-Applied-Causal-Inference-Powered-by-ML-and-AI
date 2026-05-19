##Chapter 4##
#FWL Method Exercise

#Loading data. This data is on customer churn for a telecom company
library(readr)
Telecom_Data <- read_csv("C:/Users/tahsi/OneDrive/Maven Datasets/Telecom+Customer+Churn/telecom_customer_churn.csv", show_col_types = FALSE)
dim(Telecom_Data)

#I want to check the variable type and save as a table
Var_type <- data.frame(
  Variable = names(Telecom_Data),
  Type = sapply(Telecom_Data, class)
)
View(Var_type)

##A good way to change Chr variable to factor is to use dplyr mutate() function
library(dplyr)
Telecom_Data <- Telecom_Data %>% 
  mutate(across(c(Gender, Married, Offer, Phone_Service, Multiple_Lines, Internet_Service, Internet_Type,
                Online_Security, Online_Backup, Device_Protection_Plan, Premium_Tech_Support, Streaming_TV,
                Streaming_Movies, Streaming_Music, Unlimited_Data, Contract, Paperless_Billing, Payment_Method,
                Customer_Status, Churn_Category, Churn_Reason), as.factor))

##I will create dummy variables from some of the factor variables
##Before that, I need to check the categories within each categorical variables
#So, first, find the frequency table for each categorical variables
Factor_Vars <- c("Gender", "Married", "Offer", "Phone_Service", "Multiple_Lines", "Internet_Service", "Internet_Type",
                  "Online_Security", "Online_Backup", "Device_Protection_Plan", "Premium_Tech_Support", "Streaming_TV",
                  "Streaming_Movies", "Streaming_Music", "Unlimited_Data", "Contract", "Paperless_Billing", "Payment_Method",
                  "Customer_Status", "Churn_Category", "Churn_Reason")
                
Freq_Dist_Factor <- lapply(Telecom_Data[Factor_Vars], table)
Freq_Dist_Factor

##I want to check whether the variables has missing observations
Missing_table <- data.frame(
  Variable = names(Telecom_Data),
  Missing_Count = colSums(is.na(Telecom_Data)),
  Missing_Percent = round(colSums(is.na(Telecom_Data)) / nrow(Telecom_Data) * 100, 2)
)
Missing_table <- Missing_table[order(-Missing_table$Missing_Count), ]

View(Missing_table)

##After checking for missing observations, I find multiple variables has missing ness
##So, I will do imputation methods replace those missing observations. 

Cat_Vars <- Var_type$Variable[Var_type$Type == "factor"]
Num_Vars <- Var_type$Variable[Var_type$Type == "numeric"]

##Using the following code, I will impute missing values for the categorical variables
##First create the function for the categorical varaibls

impute_categorical_equal <- function(x) {
  
  # Find missing rows
  missing_index <- is.na(x)
  n_missing <- sum(missing_index)
  
  # If no missing values, return original variable
  if (n_missing == 0) {
    return(x)
  }
  
  # Get existing categories
  categories <- unique(x[!is.na(x)])
  
  # Create equal category replacements
  replacements <- rep(categories, length.out = n_missing)
  
  # Randomize the order
  replacements <- sample(replacements)
  
  # Replace missing values
  x[missing_index] <- replacements
  
  return(as.factor(x))
}

##Function to impute the numeric variable
impute_numeric_mean <- function(x) {
  x[is.na(x)] <- mean(x, na.rm = TRUE)
  return(x)
}


##The data has missing values and when there is missing values for categorical variavles or there is only one category remians 
#after the missing value removal, the lm() shows an error. 
#That is why I am creating a new data frame that will contain no missing values
##For this exercise, our outcome variable is the "Total_Revenue"
##The treatment variable is the "Offer" whether the customer was offered any promotional packages

##We want to predict the customer status based on the treatment variable and other covariates
##I will use FWL method first, this is the building block.

##Apply both functions to my data set
set.seed(123)

Telecom_Data_Imputed <- Telecom_Data

Telecom_Data_Imputed[Cat_Vars] <- lapply(
  Telecom_Data_Imputed[Cat_Vars],
  impute_categorical_equal
)

Telecom_Data_Imputed[Num_Vars] <- lapply(
  Telecom_Data_Imputed[Num_Vars],
  impute_numeric_mean
)

##Let's check if there is any missing in the imputed data
##I want to check whether the variables has missing observations
Missing_table_imputed <- data.frame(
  Variable = names(Telecom_Data_Imputed),
  Missing_Count = colSums(is.na(Telecom_Data_Imputed)),
  Missing_Percent = round(colSums(is.na(Telecom_Data_Imputed))/nrow(Telecom_Data_Imputed) * 100, 2)
)
Missing_table_imputed <- Missing_table_imputed[order(-Missing_table_imputed$Missing_Count), ]

View(Missing_table_imputed)


#First regress Total_Revenue with other covariates. 
Model_1 <- lm(Total_Revenue ~ Gender+ Age + Married + Number_of_Dependents +Number_of_Referrals+ Tenure_in_Months+ Phone_Service+Multiple_Lines+Avg_Monthly_Long_Distance_Charges + + Internet_Service+ Internet_Type+
                Avg_Monthly_GB_Download+ Online_Security+ Online_Backup+ Device_Protection_Plan+ Premium_Tech_Support+
                Streaming_TV+ Streaming_Movies+ Streaming_Music+ Unlimited_Data+ Contract+ Paperless_Billing+ Payment_Method+
                Monthly_Charge+ Total_Charges+ Total_Refunds+ Total_Extra_Data_Charges+ Total_Long_Distance_Charges+Latitude+ Longitude+ factor(City)
                ,data = Telecom_Data_Imputed)
summary(Model_1)

Telecom_Data_Imputed$Total_Revenue_hat <-fitted(Model_1)
Telecom_Data_Imputed$Total_Revenue_hat

Telecom_Data_Imputed$Y_tilda <- Telecom_Data_Imputed$Total_Revenue - Telecom_Data_Imputed$Total_Revenue_hat

#Second, regress the variable of interest "Offer" against all other covariates
#Before setting up the model, we need to create Offer dummies because our Offer variable has 6 categories
Telecom_Data_Imputed <- Telecom_Data_Imputed %>%
  mutate(
    Offer_A = ifelse(Offer == "Offer A", 1, 0),
    Offer_B = ifelse(Offer == "Offer B", 1, 0),
    Offer_C = ifelse(Offer == "Offer C", 1, 0),
    Offer_D = ifelse(Offer == "Offer D", 1, 0),
    Offer_E = ifelse(Offer == "Offer E", 1, 0)
  )

#For each dummy we need to have a model. 
Model_2 <- lm(Offer ~ Gender+ Age + Married + Number_of_Dependents +Number_of_Referrals+ Tenure_in_Months+ Phone_Service+Multiple_Lines+Avg_Monthly_Long_Distance_Charges + + Internet_Service+ Internet_Type+
                Avg_Monthly_GB_Download+ Online_Security+ Online_Backup+ Device_Protection_Plan+ Premium_Tech_Support+
                Streaming_TV+ Streaming_Movies+ Streaming_Music+ Unlimited_Data+ Contract+ Paperless_Billing+ Payment_Method+
                Monthly_Charge+ Total_Charges+ Total_Refunds+ Total_Extra_Data_Charges+ Total_Long_Distance_Charges+Latitude+ Longitude+ factor(City)
              ,data = Telecom_Data_Imputed)
summary(Model_2)
