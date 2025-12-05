library(rms)
library(survival)
library(survminer)
library(readxl)
train_data <- read_excel("E:/PerfusionHabitat/Analysis Final/trainingset01.xlsx")
fit <-coxph(Surv(Time, Status==1)~ HRS + MGMT + KPS + GTR, data=train_data)


train_data$risk_score <- predict(fit, type = "lp")
cutpoint <- surv_cutpoint(train_data, time = "Time", event = "Status", variables = "risk_score")
cutoff_value <- summary(cutpoint)$cutpoint
train_data$risk_group <- factor( ifelse(train_data$risk_score > cutoff_value, "High", "Low"), levels = c("Low", "High"))
fit_km <- survfit(Surv(Time, Status) ~ risk_group, data = train_data)

my_theme_border <- theme_bw() + theme(panel.border = element_rect(color = "black", linewidth = 0.85), axis.line = element_line(linewidth = 0.6, color = "black"), axis.title = element_text(face = "bold", size = 14), axis.text = element_text(face = "bold", size = 12), legend.title = element_text(face = "bold", size = 14), legend.text = element_text(size = 12), legend.position = "top")

ggsurvplot(fit_km, data = train_data, risk.table = TRUE,  conf.int = TRUE, pval = TRUE, legend.title = "Habitat Risk Score",  surv.median.line = "hv", legend.labs = c("Low", "High"), palette = c("blue", "red"), xlab = "Time (months)", ylab = "Survival Probability", break.time.by = 6, xlim = c(0, 54), ggtheme = my_theme_border, risk.table.height = 0.25, risk.table.y.text.col = TRUE, risk.table.y.text = FALSE)

library(ggplot2)
library(reshape2)

plot_data <- train_data[order(train_data$risk_score), ]
plot_data$index <- 1:nrow(plot_data)


index_cutoff <- which(plot_data$risk_score > cutoff_value)[1]
index_cutoff <- which(plot_data$risk_score > cutoff_value)[1]

x_breaks <- seq(0, nrow(plot_data), by = 50)

p1 <- ggplot(plot_data, aes(x = index, y = risk_score, color = risk_group)) +
  geom_point(size = 1.5) +
  scale_color_manual(values = c("Low" = "blue", "High" = "red")) +
  scale_x_continuous(
    breaks = x_breaks,
    labels = x_breaks,
    expand = c(0, 0)
  ) +
  labs(
    x = "Patients (increasing risk)",
    y = "Risk Score",
    color = "Risk Group"
  ) +
  my_theme_border +
  theme(legend.position = "top") +
  
  # 添加纵向虚线，cutoff位置患者序号（risk_score首次超过cutoff的index）
  geom_vline(xintercept = index_cutoff, linetype = "dashed", color = "black", size = 0.8) +
  
  # 添加横向虚线，cutoff风险得分值
  geom_hline(yintercept = cutoff_value, linetype = "dashed", color = "black", size = 0.8) +
  
  annotate(
    "text",
    x = max(plot_data$index) * 0.95,
    y = max(plot_data$risk_score) * 0.95,
    label = paste0("Cutoff = ", round(cutoff_value, 3)),
    hjust = 1,
    vjust = 1,
    size = 5,
    fontface = "bold",
    color = "black"
  )


print(p1)

library(ComplexHeatmap)
library(circlize)

plot_data$GTR_numeric <- ifelse(plot_data$GTR %in% c("positive", "1", 1), 1, 0)
plot_data$MGMT_numeric <- ifelse(plot_data$MGMT %in% c("positive", "1", 1), 1, 0)

plot_data$KPS_numeric <- as.numeric(plot_data$KPS)
plot_data$HRS_numeric <- as.numeric(plot_data$HRS)

heatmap_df <- data.frame(
  HRS = plot_data$HRS_numeric,
  MGMT = plot_data$MGMT_numeric,
  KPS = plot_data$KPS_numeric,
  GTR = plot_data$GTR_numeric
)

heatmap_scaled <- apply(heatmap_df, 2, function(x) (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE)))

heatmap_matrix <- t(heatmap_scaled)
colnames(heatmap_matrix) <- plot_data$index
rownames(heatmap_matrix) <- c("HRS", "MGMT", "KPS", "GTR")

col_fun <- colorRamp2(c(0, 0.5, 1), c("blue", "white", "red"))

ht <- Heatmap(
  heatmap_matrix,
  name = "Normalized",
  col = col_fun,
  cluster_rows = FALSE,
  cluster_columns = FALSE,
  show_row_names = TRUE,
  show_column_names = FALSE,
  column_title = NULL,
  heatmap_legend_param = list(direction = "horizontal"),
  height = unit(3, "cm"),            # 热图高度，可根据需要进一步减小
  width = unit(18, "cm")             # 固定宽度防止超出显示
)

draw(ht, heatmap_legend_side = "bottom")


validation_data <-read_excel("E:/PerfusionHabitat/Analysis Final/validationsetall_therapysubgroupOTHER.xlsx")
validation_data$risk_score <- predict(fit, newdata = validation_data, type = "lp")
validation_data$risk_group <- factor(ifelse(validation_data$risk_score > cutoff_value, "High", "Low"), levels = c("Low", "High"))
table(validation_data$risk_group)
fit_km <- survfit(Surv(Time, Status) ~ risk_group, data = validation_data)

my_theme_border <- theme_bw() + theme(panel.border = element_rect(color = "black", linewidth = 0.85), axis.line = element_line(linewidth = 0.6, color = "black"), axis.title = element_text(face = "bold", size = 14), axis.text = element_text(face = "bold", size = 12), legend.title = element_text(face = "bold", size = 14), legend.text = element_text(size = 12), legend.position = "top")

ggsurvplot(fit_km, data = validation_data, risk.table = TRUE,  conf.int = TRUE, pval = TRUE, legend.title = "Habitat Risk Score",  surv.median.line = "hv", legend.labs = c("Low", "High"), palette = c("blue", "red"), xlab = "Time (months)", ylab = "Survival Probability", break.time.by = 6, xlim = c(0, 54), ggtheme = my_theme_border, risk.table.height = 0.25, risk.table.y.text.col = TRUE, risk.table.y.text = FALSE)

plot_valid <- validation_data[order(validation_data$risk_score), ]
plot_valid$index <- 1:nrow(plot_valid)

x_breaks_valid <- seq(0, nrow(plot_valid), by = 20)

p_valid <- ggplot(plot_valid, aes(x = index, y = risk_score, color = risk_group)) +
  geom_point(size = 1.5) +
  
  # 添加纵向虚线 (cutoff 样本位置)
  geom_vline(
    xintercept = which(plot_valid$risk_score > cutoff_value)[1],
    linetype = "dashed",
    color = "black",
    linewidth = 0.8
  ) +
  
  # 添加横向虚线 (cutoff 风险得分值)
  geom_hline(
    yintercept = cutoff_value,
    linetype = "dashed",
    color = "black",
    linewidth = 0.8
  ) +
  
  scale_color_manual(values = c("Low" = "blue", "High" = "red")) +
  scale_x_continuous(
    breaks = x_breaks_valid,
    labels = x_breaks_valid,
    expand = c(0, 0)
  ) +
  labs(
    x = "Patients",
    y = "Nomogram Risk Score",
    color = "Risk Group"
  ) +
  my_theme_border +
  theme(legend.position = "top") +
  
  # Cutoff 值文字标注
  annotate(
    "text",
    x = max(plot_valid$index) * 0.95,
    y = max(plot_valid$risk_score) * 0.95,
    label = paste0("Cutoff = ", round(cutoff_value, 3)),
    hjust = 1,
    vjust = 1,
    size = 5,
    fontface = "bold",
    color = "black"
  )

print(p_valid)

library(ComplexHeatmap)
library(circlize)

# ==== 1️⃣ 确保二分类变量编码为 0/1 ====
plot_valid$GTR_numeric <- ifelse(plot_valid$GTR %in% c("positive", "1", 1), 1, 0)
plot_valid$MGMT_numeric <- ifelse(plot_valid$MGMT %in% c("positive", "1", 1), 1, 0)

# ==== 2️⃣ 确保 KPS 和 HRS 为数值 ====
plot_valid$KPS_numeric <- as.numeric(plot_valid$KPS)
plot_valid$HRS_numeric <- as.numeric(plot_valid$HRS)

# ==== 3️⃣ 构建热图矩阵 ====
heatmap_df_valid <- data.frame(
  HRS = plot_valid$HRS_numeric,
  MGMT = plot_valid$MGMT_numeric,
  KPS = plot_valid$KPS_numeric,
  GTR = plot_valid$GTR_numeric
)

# ==== 4️⃣ 0-1标准化 ====
heatmap_scaled_valid <- apply(heatmap_df_valid, 2, function(x) (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE)))

# ==== 5️⃣ 转置矩阵（变量在行，患者在列） ====
heatmap_matrix_valid <- t(heatmap_scaled_valid)
colnames(heatmap_matrix_valid) <- plot_valid$index
rownames(heatmap_matrix_valid) <- c("HRS", "MGMT", "KPS", "GTR")

# ==== 6️⃣ 定义蓝-白-红渐变色 ====
col_fun <- colorRamp2(c(0, 0.5, 1), c("blue", "white", "red"))

# ==== 7️⃣ 绘制热图 ====
ht_valid <- Heatmap(
  heatmap_matrix_valid,
  name = "Normalized",
  col = col_fun,
  cluster_rows = FALSE,
  cluster_columns = FALSE,
  show_row_names = TRUE,
  show_column_names = FALSE,
  column_title = NULL,
  heatmap_legend_param = list(direction = "horizontal"),
  height = unit(3, "cm"),             # 高度可调节
  width = unit(18, "cm")              # 固定宽度以便完整显示
)

# ==== 8️⃣ 显示热图 ====
draw(ht_valid, heatmap_legend_side = "bottom")















