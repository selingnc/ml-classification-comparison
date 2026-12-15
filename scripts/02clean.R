setwd("C:/Users/guncs/OneDrive/Documents/ml-classification-comparison")
telco <- read.csv("data/WA_Fn-UseC_-Telco-Customer-Churn.csv", stringsAsFactors = FALSE)
telco$TotalCharges <- as.numeric(trimws(telco$TotalCharges))
telco_clean <- telco[!is.na(telco$TotalCharges), ]
telco_clean$customerID <- NULL
telco_clean$Churn <- factor(telco_clean$Churn, levels = c("No", "Yes"))
char_cols <- sapply(telco_clean, is.character)
telco_clean[char_cols] <- lapply(telco_clean[char_cols], factor)
dim(telco_clean)
