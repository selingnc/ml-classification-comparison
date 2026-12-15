setwd("C:/Users/guncs/OneDrive/Documents/ml-classification-comparison")
source("scripts/02clean.R")

library(nnet)

set.seed(123)
n <- nrow(telco_clean)
train_idx <- sample(seq_len(n), size = floor(0.8 * n))

train_data <- telco_clean[train_idx, ]
test_data  <- telco_clean[-train_idx, ]
num_cols <- sapply(train_data, is.numeric)
means <- sapply(train_data[, num_cols], mean)
sds   <- sapply(train_data[, num_cols], sd)
train_scaled <- train_data
test_scaled  <- test_data
train_scaled[, num_cols] <- scale(train_data[, num_cols], center = means, scale = sds)
test_scaled[, num_cols]  <- scale(test_data[, num_cols],  center = means, scale = sds)
set.seed(123)
dlm_model <- nnet(
  Churn ~ .,
  data = train_scaled,
  size = 5,
  decay = 0.01,
  maxit = 200,
  trace = FALSE
)

dlm_probs <- predict(dlm_model, newdata = test_scaled, type = "raw")
dlm_pred  <- factor(ifelse(dlm_probs >= 0.5, "Yes", "No"), levels = c("No", "Yes"))
dlm_conf_mat <- table(Predicted = dlm_pred, Actual = test_scaled$Churn)
print(dlm_conf_mat)

dlm_accuracy <- mean(dlm_pred == test_scaled$Churn)
cat("Deep Learning Test Accuracy:", round(dlm_accuracy, 4), "\n")
# Verified test accuracy (0.8152) against GLM (0.8266) and Random Forest (0.8081)