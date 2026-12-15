setwd("C:/Users/guncs/OneDrive/Documents/ml-classification-comparison")
source("scripts/02clean.R")
#plot1
png("outputs/churn_by_contract.png", width = 800, height = 500)
barplot( 
  prop.table(table(telco_clean$Churn, telco_clean$Contract), margin = 2),
  beside = TRUE,
  col =c ("#4C72B0", "#DD8452"),
  legend.text = c("No Churn", "Churn"),
  args.legend = list(x = "topright"),
  main = "Churn Proportion by Contract Type",
  ylab = "Proportion of Customers")
dev.off ()
#plot2
png("outputs/tenure_by_churn.png", width = 800, height = 500)
boxplot(
  tenure ~ Churn,
  data = telco_clean,
  col = c("#4C72B0", "#DD8452"),
  main = "Customer Tenure (Months) by Churn Status",
  xlab = "Churn",
  ylab = "Tenure (Months)"
)
dev.off()