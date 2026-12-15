telco <- read.csv("data/WA_Fn-UseC_-Telco-Customer-Churn.csv", stringsAsFactors = FALSE)

dim(telco)
names(telco)
table(telco$Churn)
colSums(is.na(telco))
colSums(telco == "" | telco == " ", na.rm = TRUE)

telco[is.na(as.numeric(telco$TotalCharges)), c("customerID", "tenure", "MonthlyCharges", "TotalCharges", "Churn")]