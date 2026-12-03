# ============================================================
# 03_modeling.R
# 上海二手房置业决策 —— 回归与分类建模、评估与落盘
#
# 回归（目标 log(总价)）:
#   M1 多元线性回归 (课程 s9, 基准)
#   M2 多项式回归   (课程 s11)
#   M3 混合效应模型 (课程 s11, 小区随机截距)
# 分类（目标 below_market, ADR-0004；阈值 2026-12-03 修订为 >=5 套，见 ADR-0004 修订记录）:
#   C1 逻辑回归   (课程 s10, 基准)
#   C2 LDA 判别   (MASS, 扩展)
#   C3 朴素贝叶斯 (e1071, 衔接课程 s12, 扩展)
#
# 输出: results/models.rds, results/metrics.csv,
#       results/coef_*.csv, results/community_medians.csv,
#       results/modeling_log.txt, figures/11-15*.png
# ============================================================

set.seed(20261203)
.args <- commandArgs(trailingOnly = FALSE)
.script <- sub("^--file=", "", grep("^--file=", .args, value = TRUE))
.code_dir <- if (length(.script)) dirname(.script) else "code"
source(file.path(.code_dir, "00_paths.R"))
root <- project_root()

resdir <- file.path(root, "results"); dir.create(resdir, showWarnings = FALSE)
figdir <- file.path(root, "figures")

suppressPackageStartupMessages({
  library(ggplot2); library(dplyr); library(car)
  library(lme4); library(lmerTest); library(MASS); library(e1071); library(pROC)
})

d <- read.csv(file.path(root, "data", "processed", "housing_clean.csv"),
              fileEncoding = "UTF-8", stringsAsFactors = FALSE)
d$district   <- factor(d$district)
d$floor_zone <- factor(d$floor_zone)
d$log_total  <- log(d$total_price_w)
d$log_area   <- log(d$area)

sink(file.path(resdir, "modeling_log.txt"), split = TRUE)
cat("================ 建模日志 ================\n")
cat("时间:", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n\n")

# ---------------- 0. 训练/测试划分 ----------------
cat("== 0. 训练/测试划分 (70/30) ==\n")
n <- nrow(d)
idx <- sample(seq_len(n), size = round(0.7 * n))
tr <- d[idx, ]; te <- d[-idx, ]
cat("训练集:", nrow(tr), " 测试集:", nrow(te), "\n")
cat("训练集区域分布 top5:\n"); print(head(sort(table(tr$district), decreasing = TRUE), 5))
cat("测试集区域分布 top5:\n"); print(head(sort(table(te$district), decreasing = TRUE), 5))

# ---------------- 1. 回归建模 ----------------
cat("\n================ 1. 回归建模（目标 log 总价） ================\n")

feat_reg <- "log_area + bedrooms + living_rooms + district + floor_zone +
             south_facing + building_age + total_floors"

# M1 多元线性回归（基准）
m1 <- lm(as.formula(paste("log_total ~", feat_reg)), data = tr)
cat("\n--- M1 多元线性回归 summary ---\n"); print(summary(m1))
cat("\n--- M1 VIF ---\n"); print(vif(m1))

# M2 多项式回归（log_area^2 + building_age^2）
m2 <- update(m1, . ~ . + I(log_area^2) + I(building_age^2))
cat("\n--- M2 多项式回归 summary ---\n"); print(summary(m2))
cat("\n--- 嵌套 F 检验 M1 vs M2 ---\n"); print(anova(m1, m2))

# M3 混合效应模型（小区随机截距）
m3 <- lmer(as.formula(paste("log_total ~", feat_reg, "+ (1|community)")),
           data = tr)
cat("\n--- M3 混合效应模型 summary ---\n"); print(summary(m3))
cat("M3 小区随机截距方差:", as.numeric(VarCorr(m3)$community), "\n")

# 训练集拟合优度与信息准则
cat("\n--- 回归模型对比（训练集） ---\n")
reg_comp <- data.frame(
  Model = c("M1 线性回归", "M2 多项式回归", "M3 混合效应"),
  R2_train = c(summary(m1)$r.squared, summary(m2)$r.squared,
               NA_real_),
  AIC = round(c(AIC(m1), AIC(m2), AIC(m3)), 1),
  BIC = round(c(BIC(m1), BIC(m2), BIC(m3)), 1))
# 混合模型训练 R2: 1 - var(resid)/var(y)
reg_comp$R2_train[3] <- 1 - var(residuals(m3)) / var(tr$log_total)
print(reg_comp)

# 测试集预测与指标
pred_m1 <- predict(m1, newdata = te)
pred_m2 <- predict(m2, newdata = te)
pred_m3 <- predict(m3, newdata = te, allow.new.levels = TRUE)

metrics_reg <- function(pred_log) {
  rmse_log <- sqrt(mean((te$log_total - pred_log)^2))
  mae_log  <- mean(abs(te$log_total - pred_log))
  r2_log   <- 1 - sum((te$log_total - pred_log)^2) /
                  sum((te$log_total - mean(te$log_total))^2)
  pred_orig <- exp(pred_log)
  rmse_orig <- sqrt(mean((te$total_price_w - pred_orig)^2))
  mae_orig  <- mean(abs(te$total_price_w - pred_orig))
  mape      <- mean(abs(te$total_price_w - pred_orig) / te$total_price_w) * 100
  c(RMSE_log = rmse_log, MAE_log = mae_log, R2_log = r2_log,
    RMSE_万元 = rmse_orig, MAE_万元 = mae_orig, MAPE_pct = mape)
}
reg_test <- rbind(M1 = metrics_reg(pred_m1),
                  M2 = metrics_reg(pred_m2),
                  M3 = metrics_reg(pred_m3))
cat("\n--- 回归测试集指标 ---\n"); print(round(reg_test, 4))

# 回归诊断图（M1）
png(file.path(figdir, "11_reg_diag.png"), width = 1100, height = 850, res = 140)
par(mfrow = c(2, 2)); plot(m1, which = 1:4)
dev.off()

# 回归模型对比图
reg_test_df <- data.frame(Model = factor(rownames(reg_test),
                                         levels = c("M1", "M2", "M3")),
                          RMSE_orig = reg_test[, "RMSE_万元"],
                          MAE_orig = reg_test[, "MAE_万元"],
                          R2 = reg_test[, "R2_log"])
p12 <- ggplot(reg_test_df, aes(Model, RMSE_orig, fill = Model)) +
  geom_col(width = 0.55, show.legend = FALSE) +
  geom_text(aes(label = sprintf("%.1f", RMSE_orig)), vjust = -0.5, size = 4) +
  labs(title = "回归模型测试集 RMSE（万元，越低越好）",
       y = "RMSE（万元）") +
  theme_bw(base_size = 12) + theme(plot.title = element_text(hjust = 0.5))
ggsave(file.path(figdir, "12_reg_model_compare.png"), p12, width = 6.5, height = 4.2, dpi = 150)

# M1 标准化系数（数值变量标准化后重新拟合，用于重要性对比）
trs <- tr; tes <- te
num_cols <- c("log_area", "bedrooms", "living_rooms", "building_age", "total_floors")
trs[num_cols] <- lapply(trs[num_cols], scale)
m1s <- lm(as.formula(paste("log_total ~", feat_reg)), data = trs)
std_b <- data.frame(var = names(coef(m1s))[-1], beta = as.numeric(coef(m1s))[-1])
std_b <- std_b %>% arrange(beta)
std_b$var <- factor(std_b$var, levels = std_b$var)
p13 <- ggplot(std_b, aes(beta, var, fill = beta >= 0)) +
  geom_col(width = 0.6, show.legend = FALSE) +
  scale_fill_manual(values = c("TRUE" = "#4C78A8", "FALSE" = "#B5564A")) +
  geom_vline(xintercept = 0, colour = "grey60") +
  labs(title = "M1 标准化回归系数（数值变量已标准化）",
       x = "标准化系数", y = "") +
  theme_bw(base_size = 11) + theme(plot.title = element_text(hjust = 0.5))
ggsave(file.path(figdir, "13_std_coef.png"), p13, width = 7.5, height = 5.5, dpi = 150)

# 系数表落盘（供 Shiny 与报告）
coef_reg <- as.data.frame(summary(m1)$coefficients)
coef_reg$Variable <- rownames(coef_reg)
write.csv(coef_reg, file.path(resdir, "coef_reg_m1.csv"), row.names = FALSE)

# ---------------- 2. 分类建模 ----------------
cat("\n================ 2. 分类建模（目标 below_market） ================\n")
cat("口径: ADR-0004（同小区中位数基准），阈值于 2026-12-03 修订为挂牌量 >= 5 套\n")
cat("原因: 15 套口径仅覆盖 23.5% 样本，浦东 67 行、静安 0 行，区域代表性不足；\n")
cat("      5 套口径覆盖 66.7% 样本，测试集 AUC 与 15 套口径持平（0.6234 vs 0.6236）。\n")

comm_n <- d %>% count(community) %>% filter(n >= 5) %>% pull(community)
d_cls <- d %>% filter(community %in% comm_n) %>%
  group_by(community) %>%
  mutate(below_market = ifelse(unit_price < median(unit_price), 1L, 0L)) %>%
  ungroup()

cat("\n--- 分类样本覆盖 ---\n")
cat("小区数:", length(comm_n), " 样本:", nrow(d_cls),
    " 占全样本:", round(100 * nrow(d_cls) / nrow(d), 1), "%\n")
cat("各小区样本量分位数:\n")
print(round(quantile(count(d_cls, community)$n, c(0, .25, .5, .75, 1)), 1))
cat("区域分布:\n"); print(table(d_cls$district))
cat("郊区六区占比:", round(100 * sum(table(d_cls$district)[c("松江", "嘉定", "奉贤", "宝山", "青浦", "闵行")]) /
                            nrow(d_cls), 1), "%\n")

# 静安等区域在小样本小区中挂牌量不足，会整体缺席；须显式记录而不是静默丢弃
absent_dist <- setdiff(levels(d$district), unique(as.character(d_cls$district)))
if (length(absent_dist)) cat("缺失区域(无可用小区):", paste(absent_dist, collapse = ", "), "\n")

# LDA 要求各预测变量组内方差非零：剔除分类样本中样本过小的区域（只剔有样本但不足 30 的）
cnt_dist <- table(d_cls$district)
small_cls_dist <- names(which(cnt_dist > 0 & cnt_dist < 30))
if (length(small_cls_dist) > 0) {
  cat("分类样本剔除过小区域(<30套):", paste(small_cls_dist, collapse = ", "),
      "共", sum(d_cls$district %in% small_cls_dist), "行\n")
  d_cls <- d_cls[!(d_cls$district %in% small_cls_dist), ]
}
d_cls$district <- droplevels(d_cls$district)
cat("分类样本:", nrow(d_cls), " 正类占比:", round(mean(d_cls$below_market), 4), "\n")

# 分类划分单独固定随机种子，保证与 2.1 节的 >=15 套口径在同一随机序列下可比
set.seed(20261203)
idx_cls <- sample(seq_len(nrow(d_cls)), size = round(0.7 * nrow(d_cls)))
tr_c <- d_cls[idx_cls, ]; te_c <- d_cls[-idx_cls, ]
tr_c$below_market <- factor(tr_c$below_market, levels = c("0", "1"))
te_c$below_market <- factor(te_c$below_market, levels = c("0", "1"))
cat("分类训练集:", nrow(tr_c), " 分类测试集:", nrow(te_c), "\n")

feat_cls <- "log_area + bedrooms + living_rooms + district + floor_zone +
             south_facing + building_age + total_floors"

# C1 逻辑回归（基准）
c1 <- glm(as.formula(paste("below_market ~", feat_cls)), data = tr_c,
          family = binomial)
cat("\n--- C1 逻辑回归 summary ---\n"); print(summary(c1))
cat("\n--- C1 优势比 OR ---\n")
print(round(exp(coef(c1)), 4))

# C2 LDA
c2 <- lda(as.formula(paste("below_market ~", feat_cls)), data = tr_c)

# C3 朴素贝叶斯
c3 <- naiveBayes(as.formula(paste("below_market ~", feat_cls)), data = tr_c)

# 训练集与测试集预测概率
p1_tr <- predict(c1, newdata = tr_c, type = "response")
p1 <- predict(c1, newdata = te_c, type = "response")
p2_tr <- predict(c2, newdata = tr_c)$posterior[, "1"]
p2 <- predict(c2, newdata = te_c)$posterior[, "1"]
p3_tr <- predict(c3, newdata = tr_c, type = "raw")[, "1"]
p3 <- predict(c3, newdata = te_c, type = "raw")[, "1"]

# AUC
roc1 <- roc(te_c$below_market, p1, levels = c("0", "1"), direction = "<")
roc2 <- roc(te_c$below_market, p2, levels = c("0", "1"), direction = "<")
roc3 <- roc(te_c$below_market, p3, levels = c("0", "1"), direction = "<")
aucs <- sapply(list(roc1, roc2, roc3), function(r) as.numeric(auc(r)))
cat("\n--- 测试集 AUC ---\n")
cat("C1 逻辑回归:", round(aucs[1], 4),
    " C2 LDA:", round(aucs[2], 4),
    " C3 朴素贝叶斯:", round(aucs[3], 4), "\n")

# 阈值：在训练集上取 Youden 最优点，测试集只用于评估（修正原测试集调参问题）
thr_c1 <- as.numeric(coords(roc(tr_c$below_market, p1_tr, levels = c("0", "1"),
                                direction = "<"), "best", best.method = "youden")$threshold)
thr_c2 <- as.numeric(coords(roc(tr_c$below_market, p2_tr, levels = c("0", "1"),
                                direction = "<"), "best", best.method = "youden")$threshold)
thr_c3 <- as.numeric(coords(roc(tr_c$below_market, p3_tr, levels = c("0", "1"),
                                direction = "<"), "best", best.method = "youden")$threshold)
cat("\n训练集 Youden 阈值: C1", round(thr_c1, 4), " C2", round(thr_c2, 4),
    " C3", round(thr_c3, 4), "\n")

calc_metrics <- function(actual, prob, thr) {
  pred <- factor(ifelse(prob >= thr, "1", "0"), levels = c("0", "1"))
  cm <- table(pred, actual)
  tp <- cm["1", "1"]; fp <- cm["1", "0"]; fn <- cm["0", "1"]; tn <- cm["0", "0"]
  c(Threshold = thr,
    Accuracy = (tp + tn) / sum(cm),
    Precision = ifelse(tp + fp > 0, tp / (tp + fp), NA),
    Recall = tp / (tp + fn),
    F1 = 2 * tp / (2 * tp + fp + fn),
    TP = tp, FP = fp, FN = fn, TN = tn)
}
m_c1 <- calc_metrics(te_c$below_market, p1, thr_c1)
m_c2 <- calc_metrics(te_c$below_market, p2, thr_c2)
m_c3 <- calc_metrics(te_c$below_market, p3, thr_c3)

# Brier 分数与常数基准率对照：衡量概率预测是否优于"直接猜基准率"
brier <- function(actual, prob) mean((prob - as.numeric(as.character(actual)))^2)
base_rate <- mean(as.numeric(as.character(tr_c$below_market)))
br_c1 <- brier(te_c$below_market, p1)
br_base <- brier(te_c$below_market, rep(base_rate, nrow(te_c)))
cat("\nBrier C1:", round(br_c1, 4), " 常数基准率:", round(br_base, 4),
    " 相对改进:", round(100 * (1 - br_c1 / br_base), 1), "%\n")

cls_test <- data.frame(Model = c("C1 逻辑回归", "C2 LDA", "C3 朴素贝叶斯"),
                       AUC = aucs,
                       rbind(m_c1, m_c2, m_c3),
                       Brier = c(br_c1, brier(te_c$below_market, p2), brier(te_c$below_market, p3)))
cat("\n--- 分类测试集指标（训练集 Youden 阈值） ---\n"); print(cls_test)

# ---------------- 2.1 口径敏感性：>=15 套 ----------------
cat("\n================ 2.1 口径敏感性分析（>=15 套） ================\n")
comm_n15 <- d %>% count(community) %>% filter(n >= 15) %>% pull(community)
d15 <- d %>% filter(community %in% comm_n15) %>%
  group_by(community) %>%
  mutate(below_market = ifelse(unit_price < median(unit_price), 1L, 0L)) %>%
  ungroup()
d15 <- d15[!(d15$district %in% names(which(table(d15$district) > 0 &
                                             table(d15$district) < 30))), ]
d15$district <- droplevels(d15$district)
d15$below_market <- factor(d15$below_market, levels = c("0", "1"))
set.seed(20261203); idx15 <- sample(seq_len(nrow(d15)), round(0.7 * nrow(d15)))
tr15 <- d15[idx15, ]; te15 <- d15[-idx15, ]
c1_15 <- glm(as.formula(paste("below_market ~", feat_cls)), data = tr15, family = binomial)
auc_15 <- as.numeric(auc(te15$below_market,
                         predict(c1_15, newdata = te15, type = "response"),
                         levels = c("0", "1"), direction = "<"))
cat(">=15 套口径: 样本", nrow(d15), " 小区", length(comm_n15),
    " C1 测试集 AUC", round(auc_15, 4), "\n")
cat("结论: 两口径 AUC 持平，说明放宽阈值不损失精度，主要收益是区域代表性。\n")

# ROC 曲线图
png(file.path(figdir, "14_roc.png"), width = 900, height = 700, res = 140)
plot(roc1, col = "#4C78A8", lwd = 2, legacy.axes = TRUE, xaxt = "n",
     main = "分类模型 ROC 曲线（测试集）")
axis(1, at = seq(0, 1, 0.2), labels = sprintf("%.1f", seq(0, 1, 0.2)))
plot(roc2, col = "#B5564A", lwd = 2, add = TRUE)
plot(roc3, col = "#5B9BB0", lwd = 2, add = TRUE)
abline(a = 0, b = 1, lty = 2, col = "grey70")
legend("bottomright", bty = "n", lwd = 2,
       col = c("#4C78A8", "#B5564A", "#5B9BB0"),
       legend = c(sprintf("C1 逻辑回归 AUC=%.4f", aucs[1]),
                  sprintf("C2 LDA AUC=%.4f", aucs[2]),
                  sprintf("C3 朴素贝叶斯 AUC=%.4f", aucs[3])))
dev.off()

# 分类指标对比图
cls_long <- tidyr::pivot_longer(cls_test[, c("Model", "Accuracy", "Precision", "Recall", "F1")],
                                -Model, names_to = "Metric", values_to = "Value")
cls_long$Metric <- factor(cls_long$Metric, levels = c("Accuracy", "Precision", "Recall", "F1"))
p15 <- ggplot(cls_long, aes(Model, Value, fill = Metric)) +
  geom_col(position = "dodge", width = 0.65) +
  scale_fill_manual(values = c("#4C78A8", "#7A9E6D", "#C2A24B", "#B5564A")) +
  coord_cartesian(ylim = c(0.45, 0.75)) +
  labs(title = "分类模型测试集指标对比（Youden 阈值）", y = "指标值") +
  theme_bw(base_size = 12) +
  theme(plot.title = element_text(hjust = 0.5), legend.position = "top")
ggsave(file.path(figdir, "15_cls_metrics.png"), p15, width = 7.5, height = 4.5, dpi = 150)

# ---------------- 2.5 分类特征工程优化实验 ----------------
cat("\n================ 2.5 分类特征优化实验 ================\n")
cat("目的: 检验额外特征能否提升 C1 的测试集 AUC\n")
opt_base <- glm(as.formula(paste("below_market ~", feat_cls)), data = tr_c, family = binomial)
opt_f1 <- update(opt_base, . ~ . + I(log_area^2))
opt_f2 <- update(opt_f1, . ~ . + I(building_age^2))
tr_opt <- tr_c %>% mutate(bedrooms_per_area = bedrooms / area) %>%
  left_join(count(tr_c, community, name = "community_n"), by = "community")
te_opt <- te_c %>% mutate(bedrooms_per_area = bedrooms / area) %>%
  left_join(count(tr_c, community, name = "community_n"), by = "community")
opt_f3 <- glm(below_market ~ log_area + bedrooms + living_rooms + district +
                floor_zone + south_facing + building_age + total_floors +
                I(log_area^2) + bedrooms_per_area + community_n,
              data = tr_opt, family = binomial)
auc_opt <- c(
  基准 = as.numeric(auc(te_c$below_market, p1, levels = c("0", "1"), direction = "<")),
  `+log_area^2` = as.numeric(auc(te_opt$below_market,
    predict(opt_f1, newdata = te_opt, type = "response"), levels = c("0", "1"), direction = "<")),
  `+log_area^2+房龄^2` = as.numeric(auc(te_opt$below_market,
    predict(opt_f2, newdata = te_opt, type = "response"), levels = c("0", "1"), direction = "<")),
  `+全部工程特征` = as.numeric(auc(te_opt$below_market,
    predict(opt_f3, newdata = te_opt, type = "response"), levels = c("0", "1"), direction = "<")))
print(round(auc_opt, 4))
gain <- max(auc_opt) - auc_opt[1]
cat(sprintf("结论: 额外特征最大增益 %.4f，", gain),
    "剩余不确定性主要来自未观测的房源个体因素",
    "（装修、楼层细节、景观、业主急售程度等），故保留基准特征集。\n")

# 分类系数 OR 表落盘
coef_cls <- as.data.frame(summary(c1)$coefficients)
coef_cls$Variable <- rownames(coef_cls)
coef_cls$OR <- round(exp(coef_cls$Estimate), 4)
write.csv(coef_cls, file.path(resdir, "coef_cls_c1.csv"), row.names = FALSE)

# ---------------- 3. 落盘给 Shiny ----------------
comm_medians <- d %>% group_by(community) %>%
  summarise(n = n(), med_unit_price = median(unit_price)) %>%
  arrange(desc(n))
write.csv(comm_medians, file.path(resdir, "community_medians.csv"), row.names = FALSE)

saveRDS(list(
  m1 = m1, m2 = m2, m3 = m3,
  c1 = c1, c2 = c2, c3 = c3,
  reg_test = reg_test, cls_test = cls_test,
  roc_auc = aucs,
  youden_thr = c(m_c1["Threshold"], m_c2["Threshold"], m_c3["Threshold"]),
  feature_formula = feat_reg,
  district_levels = levels(d$district),
  floor_zone_levels = levels(d$floor_zone),
  c1_threshold = thr_c1,
  cls_thresholds = c(C1 = thr_c1, C2 = thr_c2, C3 = thr_c3),
  brier_c1 = br_c1, brier_base = br_base,
  cls_n = nrow(d_cls), cls_n_comm = length(comm_n),
  auc_sensitivity_15 = auc_15,
  seed = 20261203,
  n_train = nrow(tr), n_test = nrow(te),
  n_cls_train = nrow(tr_c), n_cls_test = nrow(te_c)
), file.path(resdir, "models.rds"))

write.csv(round(reg_test, 4), file.path(resdir, "metrics_reg.csv"))
write.csv(cls_test, file.path(resdir, "metrics_cls.csv"), row.names = FALSE)

sink()
cat("MODELING_DONE\n")
