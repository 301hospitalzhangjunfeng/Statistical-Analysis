library(timeROC)
library(survival)
library(readxl)
train_data <- read_excel("E:/PerfusionHabitat/Analysis Final/trainingset01.xlsx")
fit <-coxph(Surv(Time, Status==1)~ HRS, data=train_data)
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


# 基于 Youden 指数在指定时间点选择最佳阈值，并返回 Se/Sp 及其95%CI
sens_spec_youden <- function(T, delta, marker, times,
                             cause = 1,
                             weighting = "marginal",  # iid=TRUE 时建议使用 "marginal"
                             CR_def = 1,              # 竞争风险时：1=事件自由(Sp1), 2=非病例(Sp2)
                             grid_n = 200,            # 阈值搜索网格数量
                             alpha = 0.05) {
  
  z <- qnorm(1 - alpha/2)
  
  # 为提高稳定性与速度，用分位数组成的候选阈值网格
  cut_grid <- as.numeric(unique(quantile(marker,
                                         probs = seq(0.02, 0.98, length.out = grid_n),
                                         na.rm = TRUE, names = FALSE)))
  
  one_time <- function(ti) {
    best <- NULL
    bestJ <- -Inf
    
    for (cp in cut_grid) {
      ss <- timeROC::SeSpPPVNPV(cutpoint = cp,
                                T = T, delta = delta, marker = marker,
                                cause = cause, weighting = weighting,
                                times = ti, iid = TRUE)
      
      idx <- which.min(abs(ss$times - ti))  # 取 ti 对应位置
      
      Se <- ss$TP[idx]
      se_Se <- ss$inference$vect_se_Se[idx]
      
      # 无竞争风险返回 FP；有竞争风险返回 FP_1 / FP_2
      if (!is.null(ss$FP)) {
        Sp <- 1 - ss$FP[idx]
        se_Sp <- ss$inference$vect_se_Sp1[idx]  # 无竞争风险下与 Sp1 一致
      } else {
        if (CR_def == 1) {
          Sp <- 1 - ss$FP_1[idx]
          se_Sp <- ss$inference$vect_se_Sp1[idx]
        } else {
          Sp <- 1 - ss$FP_2[idx]
          se_Sp <- ss$inference$vect_se_Sp2[idx]
        }
      }
      
      J <- Se + Sp - 1
      if (!is.na(J) && J > bestJ) {
        bestJ <- J
        best <- data.frame(
          Time = ti,
          Cutpoint = ss$cutpoint,
          Sensitivity = Se,
          Sens_L = pmax(0, Se - z * se_Se),
          Sens_U = pmin(1, Se + z * se_Se),
          Specificity = Sp,
          Spec_L = pmax(0, Sp - z * se_Sp),
          Spec_U = pmin(1, Sp + z * se_Sp),
          Youden = J
        )
      }
    }
    best
  }
  
  do.call(rbind, lapply(times, one_time))
}

# 和你前面的 times 一致（单位需与 Time 一致）
times_vec <- c(6, 12, 24)

# 如果线性预测值越小表示风险越高，请改用 marker = -train_data$lp
se_sp_tbl <- sens_spec_youden(
  T = train_data$Time,
  delta = train_data$Status,
  marker = train_data$lp,
  times = times_vec,
  cause = 1,
  weighting = "marginal",
  CR_def = 1,     # 如有竞争风险且希望用 Sp_2，可改为 2
  grid_n = 200,
  alpha = 0.05
)

# 美化输出
se_sp_tbl_out <- within(se_sp_tbl, {
  Sensitivity <- round(Sensitivity, 3)
  Sens_L <- round(Sens_L, 3); Sens_U <- round(Sens_U, 3)
  Specificity <- round(Specificity, 3)
  Spec_L <- round(Spec_L, 3); Spec_U <- round(Spec_U, 3)
  Cutpoint <- signif(Cutpoint, 4)
  Youden <- round(Youden, 3)
})

print(se_sp_tbl_out, row.names = FALSE)

validation_data <- read_excel("E:/PerfusionHabitat/Analysis Final/perspective validation02.xlsx")
validation_data$lp <- predict(fit, newdata = validation_data, type = "lp")

# 从训练集结果中提取与 times_vec 一一对应的阈值
train_cutpoints <- se_sp_tbl$Cutpoint
stopifnot(length(train_cutpoints) == length(times_vec))  # times_vec 一般为 c(6,12,24)

# 在“固定阈值”下计算指定时间点的灵敏度/特异度及95%CI
sens_spec_fixed <- function(T, delta, marker, times, cutpoints,
                            cause = 1,
                            weighting = "marginal",
                            CR_def = 1,      # 如有竞争风险且要用 Sp2，可改为 2
                            alpha = 0.05) {
  stopifnot(length(times) == length(cutpoints))
  z <- qnorm(1 - alpha/2)
  
  rows <- lapply(seq_along(times), function(i) {
    ti <- times[i]; cp <- cutpoints[i]
    
    ss <- timeROC::SeSpPPVNPV(
      cutpoint = cp,
      T        = T,
      delta    = delta,
      marker   = marker,
      cause    = cause,
      weighting= weighting,
      times    = ti,
      iid      = TRUE
    )
    
    idx <- which.min(abs(ss$times - ti))
    
    Se    <- ss$TP[idx]
    se_Se <- ss$inference$vect_se_Se[idx]
    
    # 无竞争风险：使用 FP；若存在竞争风险，可切换到 FP_1 / FP_2
    if (!is.null(ss$FP)) {
      Sp    <- 1 - ss$FP[idx]
      se_Sp <- ss$inference$vect_se_Sp1[idx]
    } else {
      if (CR_def == 1) {
        Sp    <- 1 - ss$FP_1[idx]
        se_Sp <- ss$inference$vect_se_Sp1[idx]
      } else {
        Sp    <- 1 - ss$FP_2[idx]
        se_Sp <- ss$inference$vect_se_Sp2[idx]
      }
    }
    
    data.frame(
      Time        = ti,
      Cutpoint    = cp,
      Sensitivity = Se,
      Sens_L      = pmax(0, Se - z * se_Se),
      Sens_U      = pmin(1, Se + z * se_Se),
      Specificity = Sp,
      Spec_L      = pmax(0, Sp - z * se_Sp),
      Spec_U      = pmin(1, Sp + z * se_Sp)
    )
  })
  
  do.call(rbind, rows)
}

# 用训练集阈值评估验证集
val_se_sp <- sens_spec_fixed(
  T         = validation_data$Time,
  delta     = validation_data$Status,
  marker    = validation_data$lp,  # 若 lp 方向相反，请改为 -validation_data$lp
  times     = times_vec,           # c(6,12,24)
  cutpoints = train_cutpoints,
  cause     = 1,
  weighting = "marginal",
  CR_def    = 1,
  alpha     = 0.05
)

# 美化输出
val_se_sp_out <- within(val_se_sp, {
  Sensitivity <- round(Sensitivity, 3)
  Sens_L <- round(Sens_L, 3); Sens_U <- round(Sens_U, 3)
  Specificity <- round(Specificity, 3)
  Spec_L <- round(Spec_L, 3); Spec_U <- round(Spec_U, 3)
  Cutpoint <- signif(Cutpoint, 4)
})

cat("\n==== Validation Sensitivity/Specificity (using training Youden cutpoints) ====\n")
print(val_se_sp_out, row.names = FALSE)



