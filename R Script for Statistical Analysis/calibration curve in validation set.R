library(survival)
library(rms)
library(pec)
library(ggplot2)
library(readxl)
library(grid)

train_data <- read_excel("E:/PerfusionHabitat/Analysis Final/trainingset01.xlsx")
dd <- datadist(train_data)
options(datadist = "dd")

cox_model <- cph(Surv(Time, Status == 1) ~ HRS + MGMT + KPS + GTR, data = train_data, x = TRUE, y = TRUE, surv = TRUE)
time_points <- c(6, 12, 24)
cal_list <- list()

validation_data <- read_excel("E:/PerfusionHabitat/Analysis Final/perspective validation02.xlsx")
dd_val <- datadist(validation_data)
options(datadist = "dd_val")

cal_list_val <- list()
for (t in time_points) {
  pred_surv <- predictSurvProb(cox_model, newdata = validation_data, times = t)
  event <- ifelse(validation_data$Time <= t & validation_data$Status == 1, 1, 0)
  cal_df <- data.frame(pred = 1 - pred_surv, obs = event, time = paste0(t, " months"))
  cal_list_val[[as.character(t)]] <- cal_df
}

cal_all_val <- do.call(rbind, cal_list_val)

curve_colors <- c("6 months" = "#D62728", "12 months" = "#1F77B4", "24 months" = "#2CA02C")
fill_colors <- c("6 months" = "#F08080", "12 months" = "#87CEFA", "24 months" = "#98FB98")

ggplot(cal_all_val, aes(x = pred, y = obs, color = time, fill = time)) +
  geom_smooth(method = "loess", se = TRUE, span = 0.95, alpha = 0.25) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray40") +
  scale_color_manual(values = curve_colors) +
  scale_fill_manual(values = fill_colors) +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  labs(x = "Predicted Probability of Survival", y = "Observed Probability of Survival",
       color = "Time Point", title = "Calibration Curves of Clinical Model in Validation Set") +
  coord_fixed() +
  theme_classic(base_size = 14) +
  theme(panel.grid.major = element_line(color = "gray80", size = 0.5))









