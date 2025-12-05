library(timeROC)
library(survival)
  
train_data <- read_excel("E:/PerfusionHabitat/Analysis Final/trainingset01.xlsx")
fit <-coxph(Surv(Time, Status==1)~ MGMT + KPS + GTR, data=train_data)
train_data$lp1 <- predict(fit, type = "lp")
roc_1<- timeROC(T = train_data$Time, delta = train_data$Status, marker = train_data$lp1, cause = 1, times = c(6, 12, 24), iid = TRUE)
  
train_data <- read_excel("E:/PerfusionHabitat/Analysis Final/trainingset01.xlsx")
fit <-coxph(Surv(Time, Status==1)~ HRS + MGMT + GTR + KPS, data=train_data)
train_data$lp2 <- predict(fit, type = "lp")
roc_2 <- timeROC(T = train_data$Time, delta = train_data$Status, marker = train_data$lp2, cause = 1, times = c(6, 12, 24), iid = TRUE)
  
compare_result <- compare(roc_1, roc_2, adjusted = FALSE)
print(compare_result)