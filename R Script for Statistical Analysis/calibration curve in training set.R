library(survival)
library(rms)
library(pec)
library(ggplot2)
library(readxl)
library(grid)

train_data <- read_excel("E:/PerfusionHabitat/Analysis/trainingset01.xlsx")
dd <- datadist(train_data)
options(datadist = "dd")

cox_model <- cph(Surv(Time, Status == 1) ~MGMT + KPS + GTR, data = train_data, x = TRUE, y = TRUE, surv = TRUE)
time_points <- c(6, 12, 24)

cal_list <- list()
for (t in time_points) {
  pred_surv <- predictSurvProb(cox_model, newdata = train_data, times = t)
  event <- ifelse(train_data$Time <= t & train_data$Status == 1, 1, 0)
  cal_df <- data.frame(pred = 1 - pred_surv, obs = event, time = paste0(t, " months"))
  cal_list[[as.character(t)]] <- cal_df
}

cal_all <- do.call(rbind, cal_list)

curve_colors <- c("6 months" = "#D62728", "12 months" = "#1F77B4", "24 months" = "#2CA02C")
fill_colors <- c("6 months" = "#F08080", "12 months" = "#87CEFA", "24 months" = "#98FB98")



ggplot(cal_all, aes(x = pred, y = obs, color = time, fill = time)) + geom_smooth(method = "loess", se = TRUE, span = 0.85, alpha = 0.25) + geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray40") + scale_color_manual(values = curve_colors) + scale_fill_manual(values = fill_colors) + scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) + scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) + labs(x = "Predicted Probability of Survival", y = "Observed Probability of Survival", color = "Time Point", title = "Continuous Calibration Curves of HRS Model") + coord_fixed() + theme_classic(base_size = 14) + theme(panel.grid.major = element_line(color = "gray80", size = 0.5))





