
library(survminer)
library(readxl)
library(survival)

# 读取数据
train_data <- read_excel("E:/PerfusionHabitat/Analysis Final/trainingset01.xlsx")

# COX 回归
fit <- coxph(Surv(Time, Status == 1) ~ HRS + MGMT + KPS + Age, data = train_data)
sum.surv <- summary(fit)

# 提取 C-index 和标准误
c_index <- sum.surv$concordance
cindex_value <- c_index[1]
cindex_se <- c_index[2]

# 使用近似正态分布计算 95% CI
lower_ci <- cindex_value - 1.96 * cindex_se
upper_ci <- cindex_value + 1.96 * cindex_se

# 输出结果
cat("C-index:", round(cindex_value, 4), "\n")
cat("标准误 (SE):", round(cindex_se, 4), "\n")
cat("95% CI:", paste0("[", round(lower_ci, 4), ", ", round(upper_ci, 4), "]"), "\n")


validation_data <-read_excel("E:/PerfusionHabitat/Analysis Final/validationsetall.xlsx")
pre1<-predict(fit, newdata=validation_data)
fit1 <- coxph(Surv(Time, Status) ~ pre1, data = validation_data)
sum.surv<-summary(fit1)
sum.surv
# 提取 C-index 和标准误
c_index <- sum.surv$concordance
cindex_value <- c_index[1]
cindex_se <- c_index[2]

# 使用近似正态分布计算 95% CI
lower_ci <- cindex_value - 1.96 * cindex_se
upper_ci <- cindex_value + 1.96 * cindex_se

# 输出结果
cat("C-index:", round(cindex_value, 4), "\n")
cat("标准误 (SE):", round(cindex_se, 4), "\n")
cat("95% CI:", paste0("[", round(lower_ci, 4), ", ", round(upper_ci, 4), "]"), "\n")

