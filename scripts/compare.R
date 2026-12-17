library(randomForest)
library(nnet)
library(ggplot2)
setwd("C:/Users/guncs/OneDrive/Documents/ml-classification-comparison")
telco <- read.csv("data/WA_Fn-UseC_-Telco-Customer-Churn.csv", stringsAsFactors = FALSE)
telco$TotalCharges <- as.numeric(trimws(telco$TotalCharges))
telco_clean <- telco[!is.na(telco$TotalCharges), ]
telco_clean$customerID <- NULL
telco_clean$Churn <- factor(telco_clean$Churn, levels = c("No", "Yes"))
char_cols <- sapply(telco_clean, is.character)
telco_clean[char_cols] <- lapply(telco_clean[char_cols], factor)
telco_clean$Churn <- factor(telco_clean$Churn, levels = c("No", "Yes"))


set.seed(123)
train_idx <- sample(1:nrow(telco_clean), size = floor(0.8 * nrow(telco_clean)))
train_data <- telco_clean[train_idx, ]
test_data <- telco_clean[-train_idx, ]

#glm
glm_model <- glm(Churn ~ ., data = train_data, family = binomial)
glm_probs <- predict(glm_model, newdata = test_data, type = "response")
glm_pred <- factor(ifelse(glm_probs >= 0.5, "Yes", "No"), levels = c("No", "Yes"))
glm_acc <- mean(glm_pred == test_data$Churn)
print(round(glm_acc, 4))
#Rf
set.seed(123)
rf_model <- randomForest(Churn ~ ., data = train_data, ntree = 300)
rf_probs <- predict(rf_model, newdata = test_data, type = "prob")[, "Yes"]
rf_pred <- factor(ifelse(rf_probs >= 0.5, "Yes", "No"), levels = c("No", "Yes"))
rf_acc <- mean(rf_pred == test_data$Churn)
print(round(rf_acc,4))
#deeplearning
num_cols <- c("tenure", "MonthlyCharges", "TotalCharges")
train_scaled <- train_data
test_scaled <- test_data
for (col in num_cols) {
  m <- mean(train_data[[col]])
  s <- sd(train_data[[col]])
  train_scaled[[col]] <- (train_data[[col]] - m) / s
  test_scaled[[col]] <- (test_data[[col]] - m) / s
}

set.seed(123)
dlm_model <- nnet(Churn ~ ., data = train_scaled, size = 5, decay = 0.01, maxit = 200, trace = FALSE)
dlm_probs <- predict(dlm_model, newdata = test_scaled, type = "raw")
dlm_pred <- factor(ifelse(dlm_probs >= 0.5, "Yes", "No"), levels = c("No", "Yes"))
dlm_acc <-mean(dlm_pred ==test_scaled$Churn)
print(round(dlm_acc,4))
#sum
results <- data.frame(
  Model = c("GLM", "Deep Learning", " Random Forest"),
  Accuracy = round(c(glm_acc, dlm_acc, rf_acc), 4)
)
print(results)

if (!dir.exists("outputs")) dir.create("outputs")

png("outputs/model_comparison.png", width = 800, height = 520, res = 100)
par(mar = c(5, 5, 4, 2), bg = "white")

bp <- barplot(
  results$Accuracy,
  names.arg = results$Model,
  ylim = c(0, 1.0),
  space = 0.8,
  width = 0.55,
  col = c("#4C72B0", "#DD8452", "#7A99AC"),
  border = "black",
  main = "Model Test Accuracy Comparison",
  ylab = "Test Accuracy",
  xlab = "Model",
  cex.main = 1.25,
  cex.names = 1.05,
  cex.axis = 0.95,
  las = 1
)

grid(nx = NA, ny = NULL, col = "gray90", lty = "dotted")
barplot(
  results$Accuracy,
  names.arg = results$Model,
  ylim = c(0, 1.0),
  space = 0.8,
  width = 0.55,
  col = c("#4C72B0", "#DD8452", "#7A99AC"),
  border = "black",
  main = "Model Test Accuracy Comparison",
  ylab = "Test Accuracy",
  xlab = "Model",
  cex.main = 1.25,
  cex.names = 1.05,
  cex.axis = 0.95,
  las = 1,
  add = TRUE
)

text(
  x = bp,
  y = results$Accuracy + 0.03,
  labels = sprintf("%.4f", results$Accuracy),
  font = 2,
  cex = 1.0
)

dev.off()
