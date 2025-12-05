library(ggscidca)
library(survival)
library(readxl)
library(tidyr)
library(dplyr)
library(ggplot2)

raw_data <- read_excel("E:/PerfusionHabitat/Analysis Final/trainingset01.xlsx")
fit1 <- coxph(Surv(Time, Status == 1) ~ HRS, data = raw_data)
fit2 <- coxph(Surv(Time, Status == 1) ~ MGMT + GTR + KPS, data = raw_data)
fit3 <- coxph(Surv(Time, Status == 1) ~ HRS + MGMT + GTR + KPS, data = raw_data)

valid_data <- read_excel("E:/PerfusionHabitat/Analysis Final/perspective validation02.xlsx")
valid_data$Model1 <- predict(fit1, newdata = valid_data, type = "lp")
valid_data$Model2 <- predict(fit2, newdata = valid_data, type = "lp")
valid_data$Model3 <- predict(fit3, newdata = valid_data, type = "lp")

dca_valid_data <- data.frame(Status = as.numeric(valid_data$Status), Time = as.numeric(valid_data$Time), HRS_model = valid_data$Model1, Clinical_model = valid_data$Model2, Nomogram_model = valid_data$Model3)

dca_valid <- stdca(data = dca_valid_data, outcome = "Status", ttoutcome = "Time", predictors = c("HRS_model", "Clinical_model", "Nomogram_model"), probability = c(FALSE, FALSE, FALSE), timepoint = 24, xstart = 0.01, xstop = 1, xby = 0.01, smooth = TRUE)

dca_net_valid <- dca_valid$net.benefit %>% select(threshold, all, none, HRS_model_sm, Clinical_model_sm, Nomogram_model_sm)

dca_long_valid <- dca_net_valid %>% pivot_longer(cols = -threshold, names_to = "Model", values_to = "NetBenefit")

dca_long_valid$Model <- factor(dca_long_valid$Model, levels = c("none", "all", "HRS_model_sm", "Clinical_model_sm", "Nomogram_model_sm"), labels = c("Treat None", "Treat All", "HRS Model", "Clinical Model", "Nomogram Model"))

ggplot(na.omit(dca_long_valid), aes(x = threshold, y = NetBenefit, color = Model)) + geom_line(size = 0.8) + labs(title = "2-year Survival Prediction in Validation Set", x = "Threshold Probability", y = "Net Benefit", color = "Strategy") + scale_color_manual(values = c("HRS Model" = "#D73027", "Clinical Model" = "#4575B4", "Nomogram Model" = "#1A9850")) + coord_cartesian(ylim = c(-0.05, 1)) + theme_classic(base_size = 14) + theme(legend.position = c(0.98, 0.98), legend.justification = c("right", "top"), plot.title = element_text(hjust = 0.4, face = "bold"), panel.grid.major = element_line(color = "gray90"), panel.grid.minor = element_line(color = "gray95"),panel.border = element_rect(color = "black", fill = NA, size = 1))
















