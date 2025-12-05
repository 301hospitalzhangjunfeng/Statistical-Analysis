library(survival)
library(rms)
library(pec)
library(readxl)

set.seed(2025)

## 读取数据
train_data <- read_excel("E:/PerfusionHabitat/Analysis Final/trainingset01.xlsx")
validation_data <- read_excel("E:/PerfusionHabitat/Analysis Final/perspective validation02.xlsx")

## 拟合 Cox 模型
dd <- datadist(train_data); options(datadist = "dd")
cox_model <- cph(Surv(Time, Status == 1) ~ HRS + MGMT + GTR +KPS,
                 data = train_data, x = TRUE, y = TRUE, surv = TRUE)

## 指定时间点
time_points <- c(6, 12, 24)

## ============ 点估计：训练集（Boot632, B=1000） ============
pec_obj <- pec(
  object = cox_model,
  formula = Surv(Time, Status == 1) ~ 1,
  data = train_data,
  times = time_points,
  exact = FALSE,
  cens.model = "marginal",
  splitMethod = "Boot632",
  B = 1000
)

## 提取训练集 Brier 分数（去掉 time=0）
brier_train_point <- unname(pec_obj$AppErr$cph[-1])
names(brier_train_point) <- paste0(time_points, " months")
cat("== Brier (Train, point estimates) ==\n")
print(round(brier_train_point, 4)); cat("\n")

## ============ 点估计：验证集（无重采样） ============
pec_obj_val <- pec(
  object = cox_model,
  formula = Surv(Time, Status == 1) ~ 1,
  data = validation_data,
  times = time_points,
  exact = FALSE,
  cens.model = "marginal",
  splitMethod = "none"
)

brier_valid_point <- unname(pec_obj_val$AppErr$cph[-1])
names(brier_valid_point) <- paste0(time_points, " months")
cat("== Brier (Validation, point estimates) ==\n")
print(round(brier_valid_point, 4)); cat("\n")

## =========================================================
##           95% CI 计算（外层 Bootstrap）
## =========================================================
n_boot <- 200        # 外层Bootstrap次数（发表建议≥200或以上）
inner_B_boot <- 200  # 外层中 pec 的 Boot632 次数（控时，训练集用）

## 工具：确保 rms::datadist 在每次循环可见（放到全局）
set_dd_global <- function(df) {
  dd_tmp <- datadist(df)
  assign("dd", dd_tmp, envir = .GlobalEnv)
  options(datadist = "dd")
}

## --- 训练集：每次重采样、重拟合、再 pec（Boot632） ---
brier_train_boot <- matrix(NA_real_, nrow = n_boot, ncol = length(time_points))
colnames(brier_train_boot) <- paste0(time_points, " months")

for (b in seq_len(n_boot)) {
  idx <- sample(seq_len(nrow(train_data)), replace = TRUE)
  dtr <- train_data[idx, , drop = FALSE]
  
  ## 更新datadist到全局，避免rms作用域报错
  set_dd_global(dtr)
  
  ## 重拟合 Cox
  cox_b <- cph(Surv(Time, Status == 1) ~ HRS + MGMT + GTR +KPS,
               data = dtr, x = TRUE, y = TRUE, surv = TRUE)
  
  ## 训练集 pec（内层 Boot632 用较小B以控时）
  pec_b <- pec(
    object = cox_b,
    formula = Surv(Time, Status == 1) ~ 1,
    data = dtr,
    times = time_points,
    exact = FALSE,
    cens.model = "marginal",
    splitMethod = "Boot632",
    B = inner_B_boot
  )
  
  brier_train_boot[b, ] <- unname(pec_b$AppErr$cph[-1])
}

## 训练集 CI
train_ci_lower <- apply(brier_train_boot, 2, function(x) quantile(x, 0.025, na.rm = TRUE))
train_ci_upper <- apply(brier_train_boot, 2, function(x) quantile(x, 0.975, na.rm = TRUE))

## --- 验证集：固定模型，仅重采样验证集 ---
brier_valid_boot <- matrix(NA_real_, nrow = n_boot, ncol = length(time_points))
colnames(brier_valid_boot) <- paste0(time_points, " months")

for (b in seq_len(n_boot)) {
  idx <- sample(seq_len(nrow(validation_data)), replace = TRUE)
  dval <- validation_data[idx, , drop = FALSE]
  
  ## 验证集不重拟合模型，不需改 datadist
  pec_bv <- pec(
    object = cox_model,                    # 固定训练好的模型
    formula = Surv(Time, Status == 1) ~ 1,
    data = dval,
    times = time_points,
    exact = FALSE,
    cens.model = "marginal",
    splitMethod = "none"
  )
  
  brier_valid_boot[b, ] <- unname(pec_bv$AppErr$cph[-1])
}

## 验证集 CI
valid_ci_lower <- apply(brier_valid_boot, 2, function(x) quantile(x, 0.025, na.rm = TRUE))
valid_ci_upper <- apply(brier_valid_boot, 2, function(x) quantile(x, 0.975, na.rm = TRUE))

## =========================================================
##                 汇总打印
## =========================================================
pretty_ci <- function(est, lo, hi) {
  paste0(sprintf("%.4f", est), " (", sprintf("%.4f", lo), " ~ ", sprintf("%.4f", hi), ")")
}

cat("== Brier with 95% CI (Train) ==\n")
for (j in seq_along(time_points)) {
  nm <- paste0(time_points[j], " months")
  cat(nm, ": ", pretty_ci(brier_train_point[j], train_ci_lower[j], train_ci_upper[j]), "\n", sep = "")
}
cat("\n")

cat("== Brier with 95% CI (Validation) ==\n")
for (j in seq_along(time_points)) {
  nm <- paste0(time_points[j], " months")
  cat(nm, ": ", pretty_ci(brier_valid_point[j], valid_ci_lower[j], valid_ci_upper[j]), "\n", sep = "")
}
