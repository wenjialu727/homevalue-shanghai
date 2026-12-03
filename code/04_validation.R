# ============================================================
# 04_validation.R
# 稳健性验证：5 折交叉验证 + 缩尾影响面敏感性
#
# 目的:
#   1. 单次 70/30 划分的指标波动有多大？模型之间的排序是否稳定？
#   2. 1%/99% 缩尾影响了多少样本，剔除后结论是否改变？
#
# 输出: results/cv_regression.csv, results/cv_classification.csv,
#       results/validation_summary.csv, results/validation_log.txt
# ============================================================

set.seed(20261203)
.args <- commandArgs(trailingOnly = FALSE)
.script <- sub("^--file=", "", grep("^--file=", .args, value = TRUE))
.code_dir <- if (length(.script)) dirname(.script) else "code"
source(file.path(.code_dir, "00_paths.R"))
root <- project_root()
resdir <- file.path(root, "results")

suppressPackageStartupMessages({
  library(dplyr); library(ggplot2); library(lme4); library(MASS); library(e1071); library(pROC)
})

d <- read.csv(file.path(root, "data", "processed", "housing_clean.csv"),
              fileEncoding = "UTF-8", stringsAsFactors = FALSE)
d$district   <- factor(d$district)
d$floor_zone <- factor(d$floor_zone, levels = c("低", "中", "高"))
d$log_area   <- log(d$area)
d$log_total  <- log(d$total_price_w)

feat_reg <- "log_area + bedrooms + living_rooms + district + floor_zone +
             south_facing + building_age + total_floors"
feat_cls_base <- "log_area + bedrooms + living_rooms + district + floor_zone +
                  south_facing + building_age + total_floors"
feat_cls <- paste(feat_cls_base, "+ rel_area")

sink(file.path(resdir, "validation_log.txt"), split = TRUE)
cat("================ 稳健性验证日志 ================\n")
cat("时间:", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n\n")

# ---------------- 1. 缩尾影响面 ----------------
cat("================ 1. 缩尾影响面 ================\n")
area_cap  <- 348.016; area_floor  <- 31.4231
price_cap <- 2500;    price_floor <- 122
w_area_up   <- d$area >= area_cap
w_area_lo   <- d$area <= area_floor
w_price_up  <- d$total_price_w >= price_cap
w_price_lo  <- d$total_price_w <= price_floor
cat(sprintf("面积缩尾触及: 下界 %d 行 + 上界 %d 行 = %d 行（日志记录修改 524 行）\n",
            sum(w_area_lo), sum(w_area_up), sum(w_area_lo | w_area_up)))
cat(sprintf("总价缩尾触及: 下界 %d 行 + 上界 %d 行 = %d 行（日志记录修改 496 行）\n",
            sum(w_price_lo), sum(w_price_up), sum(w_price_lo | w_price_up)))
cat(sprintf("上界（被截断）一侧: 面积 %d + 总价 %d，两者同时触及 %d 行\n",
            sum(w_area_up), sum(w_price_up), sum(w_area_up & w_price_up)))
w_up <- w_area_up | w_price_up
n_any <- sum(w_up)
cat(sprintf("被上限截断的去重行数: %d，占清洗样本 %.1f%%（审计此前按 982 行 / 3.8%% 估计，实为两变量行数直接相加未去重）\n",
            n_any, 100 * n_any / nrow(d)))

# 敏感性: 剔除被上限截断的行，重拟合 M1 / M3
set.seed(20261203)
n <- nrow(d); idx <- sample(seq_len(n), size = round(0.7 * n))
tr <- d[idx, ]; te <- d[-idx, ]
keep_tr <- !w_up[idx]; keep_te <- !w_up[-idx]

cat("\n--- 敏感性结果（70/30 同一种子，剔除被上限缩尾的行） ---\n")
met <- function(actual, pred) c(RMSE = sqrt(mean((actual - pred)^2)),
                                MAE = mean(abs(actual - pred)),
                                MAPE = mean(abs(actual - pred) / actual) * 100)
sens <- data.frame()
for (variant in c("全样本", "剔除缩尾")) {
  trv <- if (variant == "全样本") tr else tr[keep_tr, ]
  tev <- if (variant == "全样本") te else te[keep_te, ]
  m1v <- lm(as.formula(paste("log_total ~", feat_reg)), data = trv)
  p1v <- exp(predict(m1v, newdata = tev))
  m3v <- lmer(as.formula(paste("log_total ~", feat_reg, "+ (1|community)")), data = trv)
  p3v <- exp(predict(m3v, newdata = tev, allow.new.levels = TRUE))
  sens <- rbind(sens, data.frame(Variant = variant, n_test = nrow(tev),
                                 M1_RMSE = round(met(tev$total_price_w, p1v)["RMSE"], 2),
                                 M1_MAPE = round(met(tev$total_price_w, p1v)["MAPE"], 2),
                                 M3_RMSE = round(met(tev$total_price_w, p3v)["RMSE"], 2),
                                 M3_MAPE = round(met(tev$total_price_w, p3v)["MAPE"], 2),
                                 MeanPrice = round(mean(tev$total_price_w), 1),
                                 row.names = NULL))
}
print(sens)
cat(sprintf("M3 RMSE 变化: %.2f 万 -> %.2f 万（%.1f%%）\n",
            sens$M3_RMSE[1], sens$M3_RMSE[2],
            100 * (sens$M3_RMSE[2] - sens$M3_RMSE[1]) / sens$M3_RMSE[1]))
cat(sprintf("M1 RMSE 变化: %.2f 万 -> %.2f 万（%.1f%%）\n",
            sens$M1_RMSE[1], sens$M1_RMSE[2],
            100 * (sens$M1_RMSE[2] - sens$M1_RMSE[1]) / sens$M1_RMSE[1]))

# ---------------- 2. 回归 5 折交叉验证 ----------------
cat("\n================ 2. 回归 5 折交叉验证 ================\n")
set.seed(20261203)
fid <- sample(rep(1:5, length.out = n))
models <- c("N3", "M1", "M2", "M3")
fold_met <- array(NA_real_, dim = c(5, 3, length(models)),
                  dimnames = list(paste0("fold", 1:5), c("RMSE", "MAE", "MAPE"), models))
se_sum <- setNames(numeric(length(models)), models)
ae_sum <- setNames(numeric(length(models)), models)
ape_sum <- setNames(numeric(length(models)), models)
unseen_rows <- 0

for (k in 1:5) {
  trk <- d[fid != k, ]; tek <- d[fid == k, ]
  cm <- trk %>% group_by(community) %>% summarise(m = median(unit_price), .groups = "drop")
  dm <- trk %>% group_by(district)  %>% summarise(m = median(unit_price), .groups = "drop")
  mu <- cm$m[match(tek$community, cm$community)]
  du <- dm$m[match(tek$district,  dm$district)]
  mu[is.na(mu)] <- du[is.na(mu)]; mu[is.na(mu)] <- median(trk$unit_price)
  p_n3 <- mu * tek$area / 10000

  m1k <- lm(as.formula(paste("log_total ~", feat_reg)), data = trk)
  m2k <- update(m1k, . ~ . + I(log_area^2) + I(building_age^2))
  m3k <- lmer(as.formula(paste("log_total ~", feat_reg, "+ (1|community)")), data = trk)

  preds <- list(N3 = p_n3,
                M1 = exp(predict(m1k, newdata = tek)),
                M2 = exp(predict(m2k, newdata = tek)),
                M3 = exp(predict(m3k, newdata = tek, allow.new.levels = TRUE)))
  unseen_rows <- unseen_rows + sum(!tek$community %in% trk$community)

  for (mo in models) {
    e <- tek$total_price_w - preds[[mo]]
    fold_met[k, , mo] <- met(tek$total_price_w, preds[[mo]])
    se_sum[mo]  <- se_sum[mo]  + sum(e^2)
    ae_sum[mo]  <- ae_sum[mo]  + sum(abs(e))
    ape_sum[mo] <- ape_sum[mo] + sum(abs(e) / tek$total_price_w)
  }
  rownames(fold_met)[k] <- paste0("fold", k)
}
n_test_all <- sum(fid > 0)  # 全部行各被预测一次
cat("各折测试行中「小区在训练折未出现」的合计:", unseen_rows,
    sprintf("（%.1f%%）\n", 100 * unseen_rows / n))

cv_reg <- data.frame()
for (mo in models) {
  cv_reg <- rbind(cv_reg, data.frame(
    Model = mo,
    RMSE_mean = mean(fold_met[, "RMSE", mo]), RMSE_sd = sd(fold_met[, "RMSE", mo]),
    MAPE_mean = mean(fold_met[, "MAPE", mo]), MAPE_sd = sd(fold_met[, "MAPE", mo]),
    RMSE_pooled = sqrt(se_sum[mo] / n),
    MAPE_pooled = 100 * ape_sum[mo] / n))
}
cat("\n--- 回归 5 折（均值 ± 标准差，合并预测） ---\n")
print(cv_reg, digits = 4)
write.csv(cv_reg %>% mutate(across(where(is.numeric), ~ round(.x, 4))),
          file.path(resdir, "cv_regression.csv"), row.names = FALSE)

cat("\n--- 每折 RMSE（看波动幅度） ---\n")
print(round(fold_met[, "RMSE", ], 2))

# ---------------- 3. 分类 5 折交叉验证 ----------------
cat("\n================ 3. 分类 5 折交叉验证 ================\n")
comm_n <- d %>% count(community) %>% filter(n >= 5) %>% pull(community)
dc <- d %>% filter(community %in% comm_n) %>%
  group_by(community) %>%
  mutate(below_market = ifelse(unit_price < median(unit_price), 1L, 0L)) %>%
  ungroup()
cnt <- table(dc$district)
dc <- dc[!(dc$district %in% names(which(cnt > 0 & cnt < 30))), ]
dc$district <- droplevels(dc$district)
cat("分类样本:", nrow(dc), "小区:", length(unique(dc$community)), "\n")

set.seed(20261203)
fidc <- sample(rep(1:5, length.out = nrow(dc)))
cls_models <- c("C1", "C2", "C3")
auc_fold <- array(NA_real_, dim = c(5, length(cls_models)),
                  dimnames = list(paste0("fold", 1:5), cls_models))
oof <- data.frame(y = integer(0), p1 = numeric(0), p2 = numeric(0), p3 = numeric(0))

for (k in 1:5) {
  trk <- dc[fidc != k, ]; tek <- dc[fidc == k, ]
  trk$below_market <- factor(trk$below_market, levels = c("0", "1"))
  tek$below_market <- factor(tek$below_market, levels = c("0", "1"))
  # rel_area: 只用训练折的中位面积，避免折间信息泄漏
  ma <- trk %>% group_by(community) %>% summarise(med_area = median(area), .groups = "drop")
  g  <- median(trk$area)
  add_rel <- function(x) x %>% left_join(ma, by = "community") %>%
    mutate(med_area = ifelse(is.na(med_area), g, med_area), rel_area = area / med_area)
  trk <- add_rel(trk); tek <- add_rel(tek)

  c1k <- glm(as.formula(paste("below_market ~", feat_cls)), data = trk, family = binomial)
  c2k <- lda(as.formula(paste("below_market ~", feat_cls)), data = trk)
  c3k <- naiveBayes(as.formula(paste("below_market ~", feat_cls)), data = trk)

  p1k <- predict(c1k, newdata = tek, type = "response")
  p2k <- predict(c2k, newdata = tek)$posterior[, "1"]
  p3k <- predict(c3k, newdata = tek, type = "raw")[, "1"]

  auc_fold[k, ] <- c(
    C1 = as.numeric(auc(tek$below_market, p1k, levels = c("0", "1"), direction = "<")),
    C2 = as.numeric(auc(tek$below_market, p2k, levels = c("0", "1"), direction = "<")),
    C3 = as.numeric(auc(tek$below_market, p3k, levels = c("0", "1"), direction = "<")))
  oof <- rbind(oof, data.frame(y = as.numeric(as.character(tek$below_market)),
                               p1 = p1k, p2 = p2k, p3 = p3k))
}
cat("\n--- 每折 AUC ---\n"); print(round(auc_fold, 4))

cv_cls <- data.frame(
  Model = cls_models,
  AUC_mean = colMeans(auc_fold),
  AUC_sd = apply(auc_fold, 2, sd),
  AUC_pooled = c(as.numeric(auc(oof$y, oof$p1, direction = "<")),
                 as.numeric(auc(oof$y, oof$p2, direction = "<")),
                 as.numeric(auc(oof$y, oof$p3, direction = "<"))))
cat("\n--- 分类 5 折（均值 ± 标准差，合并样本外预测） ---\n")
print(cv_cls, digits = 4)
write.csv(cv_cls %>% mutate(across(where(is.numeric), ~ round(.x, 4))),
          file.path(resdir, "cv_classification.csv"), row.names = FALSE)

# ---------------- 4. 稳定性图表 ----------------
figdir <- file.path(root, "figures")
cv_df <- as.data.frame.table(fold_met[, "RMSE", ])
names(cv_df) <- c("Fold", "Model", "RMSE")
p17 <- ggplot(cv_df, aes(Fold, RMSE, fill = Model)) +
  geom_col(position = "dodge", width = 0.78) +
  scale_fill_manual(values = c(N3 = "#C9A227", M1 = "#2C5F8A", M2 = "#7A9E6D", M3 = "#B5564A")) +
  labs(title = "5 折交叉验证：各折测试集 RMSE（万元）", x = "", y = "RMSE（万元）") +
  theme_minimal(base_size = 12) + theme(plot.title = element_text(hjust = 0.5))
ggsave(file.path(figdir, "17_cv_rmse.png"), p17, width = 7.6, height = 4.2, dpi = 150)

auc_df <- data.frame(Fold = rep(rownames(auc_fold), times = length(cls_models)),
                     Model = rep(cls_models, each = nrow(auc_fold)),
                     AUC = as.vector(auc_fold))
p18 <- ggplot(auc_df, aes(Fold, AUC, fill = Model)) +
  geom_col(position = "dodge", width = 0.78) +
  coord_cartesian(ylim = c(0.55, 0.72)) +
  scale_fill_manual(values = c(C1 = "#2C5F8A", C2 = "#B5564A", C3 = "#7A9E6D")) +
  labs(title = "5 折交叉验证：各折测试集 AUC", x = "", y = "AUC") +
  theme_minimal(base_size = 12) + theme(plot.title = element_text(hjust = 0.5))
ggsave(file.path(figdir, "18_cv_auc.png"), p18, width = 7.6, height = 4.2, dpi = 150)

file.copy(file.path(figdir, c("17_cv_rmse.png", "18_cv_auc.png")),
          file.path(root, "app", "www"), overwrite = TRUE)

# ---------------- 5. 汇总 ----------------
summary_tab <- rbind(
  data.frame(项目 = "缩尾上界受影响行数", 值 = n_any),
  data.frame(项目 = "缩尾受影响占比(%)", 值 = round(100 * n_any / nrow(d), 2)),
  data.frame(项目 = "缩尾双触及行数", 值 = sum(w_area_up & w_price_up)),
  data.frame(项目 = "M3_RMSE_全样本", 值 = round(sens$M3_RMSE[1], 2)),
  data.frame(项目 = "M3_RMSE_剔除缩尾", 值 = round(sens$M3_RMSE[2], 2)),
  data.frame(项目 = "M3_MAPE_全样本", 值 = round(sens$M3_MAPE[1], 2)),
  data.frame(项目 = "M3_MAPE_剔除缩尾", 值 = round(sens$M3_MAPE[2], 2)),
  data.frame(项目 = "CV_M3_RMSE_pooled", 值 = round(cv_reg$RMSE_pooled[4], 2)),
  data.frame(项目 = "CV_C1_AUC_pooled", 值 = round(cv_cls$AUC_pooled[1], 4)))
write.csv(summary_tab, file.path(resdir, "validation_summary.csv"), row.names = FALSE)

sink()
cat("VALIDATION_DONE\n")
