library(survminer)
library(readxl)
library(survival)
library(compareC)

train_data <- read_excel("E:/PerfusionHabitat/Analysis Final/trainingset01.xlsx")

fit1 <- coxph(Surv(Time, Status == 1) ~ MGMT + GTR + KPS, data = train_data)
fit2 <- coxph(Surv(Time, Status == 1) ~ HRS, data = train_data)

validation_data <-read_excel("E:/PerfusionHabitat/Analysis Final/perspective validation02.xlsx")
lp1 <- predict(fit1, newdata = validation_data, type = "lp")
lp2 <- predict(fit2, newdata = validation_data, type = "lp")
time <- validation_data$Time
status <- validation_data$Status

res_val <- compareC(time, status, lp1, lp2)
print(res_val)