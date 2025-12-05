library(timeROC)
library(survival)
train_data <- read_excel("E:/PerfusionHabitat/Analysis Final/trainingset01.xlsx")
fit <-coxph(Surv(Time, Status==1)~ HRS + KPS + GTR + MGMT, data=train_data)
train_data$lp <- predict(fit, type = "lp")
roc_results <- timeROC(T = train_data$Time, delta = train_data$Status, marker = train_data$lp, cause = 1, times = c(6, 12, 24), iid = TRUE)
roc_results
AUC_values <- roc_results$AUC
se_values <- roc_results$inference$vect_sd_1
lower_CI <- AUC_values - 1.96 * se_values
upper_CI <- AUC_values + 1.96 * se_values

result_table <- data.frame(
  Time = c(6, 12, 24),
  AUC = round(AUC_values, 3),
  SE = round(se_values, 3),
  Lower_95CI = round(lower_CI, 3),
  Upper_95CI = round(upper_CI, 3)
)

print(result_table)


validation_data <-read_excel("E:/PerfusionHabitat/Analysis Final/perspective validation02.xlsx")
validation_data$lp <- predict(fit, newdata = validation_data, type = "lp")
roc_val <- timeROC(T = validation_data$Time, delta = validation_data$Status, marker = validation_data$lp, cause = 1, times = c(6, 12, 24), iid = TRUE)
AUC_values <- roc_val$AUC
se_values <- roc_val$inference$vect_sd_1
lower_CI <- AUC_values - 1.96 * se_values
upper_CI <- AUC_values + 1.96 * se_values

result_table <- data.frame(
  Time = c(6, 12, 24),
  AUC = round(AUC_values, 3),
  SE = round(se_values, 3),
  Lower_95CI = round(lower_CI, 3),
  Upper_95CI = round(upper_CI, 3)
)

print(result_table)

