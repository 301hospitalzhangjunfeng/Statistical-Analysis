library(survival)
library(readxl)
library(writexl)
data <- read_excel("E:/PerfusionHabitat/Analysis Final/trainingset01.xlsx")
cox_model <- coxph(Surv(Time, Status == 1) ~ HRS + MGMT + KPS + GTR, data = data)
data$lp <- predict(cox_model, type = "lp")
write_xlsx(data[, c("HRS", "MGMT", "KPS", "GTR", "lp")], "E:/PerfusionHabitat/Analysis Final/trainingset_lp_output.xlsx")


train_data <- read_excel("E:/PerfusionHabitat/Analysis Final/trainingset01.xlsx")
cox_model <- coxph(Surv(Time, Status == 1) ~ HRS + MGMT + KPS + GTR, data = train_data)
valid_data <- read_excel("E:/PerfusionHabitat/Analysis Final/validationsetall.xlsx")
valid_data$lp <- predict(cox_model, newdata = valid_data, type = "lp")
write_xlsx(valid_data[, c("HRS", "MGMT", "KPS", "GTR", "lp")], "E:/PerfusionHabitat/Analysis Final/validationset_lp_output.xlsx")