library(ggscidca)
library(survival)
library(readxl)
raw_data <- read_excel("E:/PerfusionHabitat/Analysis/trainingset01.xlsx")
fit1 <- coxph(Surv(Time, Status == 1) ~ HRS, data = raw_data)
fit2 <- coxph(Surv(Time, Status == 1) ~ MGMT + GTR + KPS, data = raw_data)
fit3 <- coxph(Surv(Time, Status == 1) ~ HRS + MGMT + GTR + KPS, data = raw_data)
raw_data$Model1 <- predict(fit1, type = "lp")
raw_data$Model2 <- predict(fit2, type = "lp")
raw_data$Model3 <- predict(fit3, type = "lp")
train_data <- data.frame(Status = as.numeric(raw_data$Status), Time = as.numeric(raw_data$Time), HRS_model = raw_data$Model1, Clinical_model = raw_data$Model2, Nomogram_model = raw_data$Model3)
dca_all <- stdca(data = train_data, outcome = "Status", ttoutcome = "Time", predictors = c("HRS_model", "Clinical_model", "Nomogram_model"), probability = c(FALSE, FALSE, FALSE), timepoint = 6, xstart = 0.01, xstop = 1, xby = 0.01, smooth = TRUE)



library(tidyr)
library(dplyr)
library(ggplot2)

dca_net <- dca_all$net.benefit %>% select(threshold, all, none, HRS_model_sm, Clinical_model_sm, Nomogram_model_sm)
dca_long <- dca_net %>% pivot_longer(cols = -threshold, names_to = "Model", values_to = "NetBenefit")

dca_long$Model <- factor(dca_long$Model, levels = c("none", "all", "HRS_model_sm", "Clinical_model_sm", "Nomogram_model_sm"), labels = c("Treat None", "Treat All", "HRS Model", "Clinical Model", "Nomogram Model"))


ggplot(na.omit(dca_long), aes(x = threshold, y = NetBenefit, color = Model, linetype = NULL)) + geom_line(size = 0.8) + labs(title = "6-month Survival Prediction in Validation Set", x = "Threshold Probability", y = "Net Benefit", color = "Strategy",) + scale_color_manual(values = c("HRS Model" = "#D73027", "Clinical Model" = "#4575B4", "Nomogram Model" = "#1A9850")) + scale_linetype_manual(values = c("Treat None" = "solid", "Treat All" = "solid", "HRS Model" = "solid", "Clinical Model" = "solid", "Nomogram Model" = "solid")) + coord_cartesian(ylim = c(-0.05, 0.25)) + theme_classic(base_size = 14) + theme(legend.position = c(0.98, 0.98), legend.justification = c("right", "top"), plot.title = element_text(hjust = 0.4, face = "bold"), panel.grid.major = element_line(color = "gray90"), panel.grid.minor = element_line(color = "gray95"), panel.border = element_rect(color = "black", fill = NA, size = 1)) 
  







