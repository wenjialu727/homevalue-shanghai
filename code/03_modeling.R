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
# 附加分析（2026-12-03 评审视角复核后新增）:
#   0.5 朴素基线对照（无模型规则）与解释力归属
#   2.6 标签死区敏感性（±2% / ±5%）
#   2.7 标签结构诊断（面积与标签的重合度）
#
# 输出: results/models.rds, results/metrics_reg.csv, results/metrics_cls.csv,
#       results/baseline_naive.csv, results/label_deadzone.csv,
#       results/model_diagnostics.csv, results/coef_*.csv,
#       results/community_medians.csv, results/modeling_log.txt,
#       figures/11-16*.png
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
d$floor_zone <- factor(d$floor_zone, levels = c("低", "中", "高"))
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

# ---------------- 0.5 朴素基线（无模型规则） ----------------
# 评审视角: 任何模型都必须先回答「比不用模型强多少」。此处给出三条不使用
# 任何回归/分类模型、只用中位数乘法的规则，作为 M1-M3 的对照组。
cat("\n================ 0.5 朴素基线对照 ================\n")
cat("说明: 三条规则均在训练集上取中位数，在测试集上评估，与 M1-M3 同口径。\n")

metrics_orig <- function(actual, pred) {
  c(RMSE_万元 = sqrt(mean((actual - pred)^2)),
    MAE_万元  = mean(abs(actual - pred)),
    MAPE_pct  = mean(abs(actual - pred) / actual) * 100,
    R2_orig   = 1 - sum((actual - pred)^2) / sum((actual - mean(actual))^2))
}

dm_tr <- tr %>% group_by(district)  %>% summarise(m = median(unit_price), .groups = "drop")
cm_tr <- tr %>% group_by(community) %>% summarise(m = median(unit_price), .groups = "drop")
g_med_unit  <- median(tr$unit_price)
g_med_total <- median(tr$total_price_w)

pred_n1 <- rep(g_med_total, nrow(te))
pred_n2 <- { m <- dm_tr$m[match(te$district, dm_tr$district)]
             m[is.na(m)] <- g_med_unit; m * te$area / 10000 }   # 元/㎡ × ㎡ → 万元
pred_n3 <- { m <- cm_tr$m[match(te$community, cm_tr$community)]
             dm_v <- dm_tr$m[match(te$district, dm_tr$district)]
             m[is.na(m)] <- dm_v[is.na(m)]; m[is.na(m)] <- g_med_unit; m * te$area / 10000 }

naive_tab <- rbind(
  "N1 全局中位总价"       = metrics_orig(te$total_price_w, pred_n1),
  "N2 区域中位单价×面积"  = metrics_orig(te$total_price_w, pred_n2),
  "N3 小区中位单价×面积"  = metrics_orig(te$total_price_w, pred_n3))
cat("\n--- 朴素基线（测试集） ---\n"); print(round(naive_tab, 3))

# 解释力归属: 小区组均值饱和模型（等价于小区固定效应）的 R²
ss_within <- sum((tr$log_total - ave(tr$log_total, tr$community))^2)
ss_total  <- sum((tr$log_total - mean(tr$log_total))^2)
r2_comm   <- 1 - ss_within / ss_total
cat("\n小区固定效应 R²（组均值饱和）:", round(r2_comm, 4), "\n")
cat("含义: 仅凭「知道是哪个小区」，log 总价的解释力已达",
    round(r2_comm, 3), "；其余全部特征合计只能在其上再加一点。\n")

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

# ICC 与「区域项是否必要」的 AIC 对照
tau2_m3 <- as.numeric(VarCorr(m3)$community)
sig2_m3 <- sigma(m3)^2
icc_m3  <- tau2_m3 / (tau2_m3 + sig2_m3)
cat("M3 残差方差:", round(sig2_m3, 5), " ICC:", round(icc_m3, 4), "\n")

# 不同固定效应结构的模型比较须用 ML 而非 REML
m3_ml <- update(m3, REML = FALSE)
m3_nd <- lmer(as.formula("log_total ~ log_area + bedrooms + living_rooms + floor_zone +
                          south_facing + building_age + total_floors + (1|community)"),
              data = tr, REML = FALSE)
cat("AIC（ML）含 district:", round(AIC(m3_ml), 1),
    " 不含 district:", round(AIC(m3_nd), 1),
    " 差值:", round(AIC(m3_nd) - AIC(m3_ml), 1), "\n")
cat("解读: 区域与小区概念重叠，但去掉区域项 AIC 明显变差；区域项的价值在\n")
cat("      「无小区信息时的兜底预测」，不是与随机截距争夺解释力。\n")

# 训练集拟合优度与信息准则
cat("\n--- 回归模型对比（训练集） ---\n")
reg_comp <- data.frame(
  Model = c("M1 线性回归", "M2 多项式回归", "M3 混合效应"),
  R2_train = c(summary(m1)$r.squared, summary(m2)$r.squared,
               NA_real_),
  AIC = round(c(AIC(m1), AIC(m2), AIC(m3_ml)), 1),
  BIC = round(c(BIC(m1), BIC(m2), BIC(m3_ml)), 1))
# 混合模型的 AIC/BIC 取 ML 口径（m3_ml）：REML 下的 AIC 与 lm 的 ML 口径不可横比
cat("注: M3 的 AIC/BIC 为 ML 口径（AIC(m3_ml) =", round(AIC(m3_ml), 1),
    "；REML 值", round(AIC(m3), 1), "不可与 lm 并列比较）。\n")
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

# 朴素基线 + 三模型合并对照（报告「模型评估」第一节直接引用此表）
baseline_cmp <- rbind(
  naive_tab,
  "M1 多元线性回归" = metrics_orig(te$total_price_w, exp(pred_m1)),
  "M2 多项式回归"   = metrics_orig(te$total_price_w, exp(pred_m2)),
  "M3 混合效应"     = metrics_orig(te$total_price_w, exp(pred_m3)))
cat("\n--- 朴素基线 vs 模型（同一测试集，按 RMSE 升序） ---\n")
print(round(baseline_cmp[order(baseline_cmp[, "RMSE_万元"]), ], 2))
write.csv(round(baseline_cmp, 4), file.path(resdir, "baseline_naive.csv"))

gain_n3 <- (baseline_cmp["N3 小区中位单价×面积", "RMSE_万元"] -
            baseline_cmp["M3 混合效应", "RMSE_万元"]) /
            baseline_cmp["N3 小区中位单价×面积", "RMSE_万元"]
loss_n3 <- (baseline_cmp["M1 多元线性回归", "RMSE_万元"] -
            baseline_cmp["N3 小区中位单价×面积", "RMSE_万元"]) /
            baseline_cmp["N3 小区中位单价×面积", "RMSE_万元"]
cat(sprintf("M3 相对 N3 的 RMSE 改进: %.1f%%；M1 相对 N3 的 RMSE 退步: %.1f%%\n",
            gain_n3 * 100, loss_n3 * 100))

# 图 16: 朴素基线 vs 统计模型
bc_df <- data.frame(Model = rownames(baseline_cmp),
                    RMSE  = as.numeric(baseline_cmp[, "RMSE_万元"]),
                    stringsAsFactors = FALSE) %>%
  mutate(Kind  = ifelse(grepl("^N", Model), "朴素规则（无模型）", "统计模型"),
         Model = factor(Model, levels = Model[order(RMSE)]))
p16 <- ggplot(bc_df, aes(RMSE, Model, fill = Kind)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = sprintf("%.1f", RMSE)), hjust = -0.15, size = 3.6) +
  scale_fill_manual(values = c("朴素规则（无模型）" = "#B5564A",
                               "统计模型" = "#2C5F8A")) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(title = "测试集 RMSE 对照：朴素规则 vs 统计模型（万元）",
       x = "RMSE（万元）", y = "", fill = "") +
  theme_bw(base_size = 11) +
  theme(plot.title = element_text(hjust = 0.5), legend.position = "bottom")
ggsave(file.path(figdir, "16_baseline_compare.png"), p16, width = 8.2, height = 4.0, dpi = 150)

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
  scale_fill_manual(values = c(M1 = "#2C5F8A", M2 = "#7A9E6D", M3 = "#B5564A")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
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
label_map <- c(log_area = "log(面积)", bedrooms = "卧室数", living_rooms = "客厅数",
               floor_zone低 = "楼层：低区", floor_zone中 = "楼层：中区",
               floor_zone高 = "楼层：高区", south_facingTRUE = "南向",
               building_age = "房龄", total_floors = "总层数")
std_b$label <- ifelse(grepl("^district", std_b$var),
                      paste0(sub("^district", "", std_b$var), "区"),
                      ifelse(std_b$var %in% names(label_map),
                             label_map[std_b$var], std_b$var))
std_b$var <- factor(std_b$label, levels = std_b$label)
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
names(coef_reg) <- c("Estimate", "Std.Error", "t值", "p值")
coef_reg$Variable <- rownames(coef_reg)
coef_reg <- coef_reg[, c("Variable", "Estimate", "Std.Error", "t值", "p值")]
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

feat_cls_base <- "log_area + bedrooms + living_rooms + district + floor_zone +
                  south_facing + building_age + total_floors"

# 相对面积 rel_area = 房源面积 / 同小区训练集中位面积
# 只用面积与小区身份，不触碰任何价格字段，不构成标签泄漏（已单独核对）。
# 它补上「这套房在本小区里算大还是小」这一与标签同构的参照系：
# 标签是小区内的相对价格，模型却此前完全没有小区内的相对尺度。
med_area_tr <- tr_c %>% group_by(community) %>%
  summarise(med_area = median(area), .groups = "drop")
g_area_tr <- median(tr_c$area)
add_rel_area <- function(df) {
  df %>% left_join(med_area_tr, by = "community") %>%
    mutate(med_area = ifelse(is.na(med_area), g_area_tr, med_area),
           rel_area = area / med_area)
}
tr_c <- add_rel_area(tr_c)
te_c <- add_rel_area(te_c)
cat("\n相对面积 rel_area: 参照中位面积", round(g_area_tr, 1), "㎡, 训练集取值",
    paste(round(range(tr_c$rel_area), 2), collapse = " ~ "), "\n")
cat("覆盖: 测试集中小区不在训练集的行数",
    sum(!te_c$community %in% med_area_tr$community),
    "（这些行回退到全局中位面积）\n")

feat_cls <- paste(feat_cls_base, "+ rel_area")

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
# 本节固定用基础特征集（不含 rel_area），目的是与 2.0 节「>=5 套」口径的结果
# 直接可比，即证明「换阈值本身不损失精度」。rel_area 的增益在 2.5 节单独量化。
c1_15 <- glm(as.formula(paste("below_market ~", feat_cls_base)), data = tr15, family = binomial)
auc_15 <- as.numeric(auc(te15$below_market,
                         predict(c1_15, newdata = te15, type = "response"),
                         levels = c("0", "1"), direction = "<"))
cat(">=15 套口径: 样本", nrow(d15), " 小区", length(comm_n15),
    " C1 测试集 AUC", round(auc_15, 4), "\n")
cat("结论: 两口径 AUC 持平，说明放宽阈值不损失精度，主要收益是区域代表性。\n")

# ROC 曲线图（自己画坐标轴，避免 pROC 默认把 1-特异度 反向排布）
png(file.path(figdir, "14_roc.png"), width = 950, height = 720, res = 130)
par(mar = c(4.4, 4.4, 3.2, 1.6), pty = "s")
plot(NA, xlim = c(0, 1), ylim = c(0, 1), las = 1, asp = 1,
     xlab = "1 - 特异度（假正率）", ylab = "敏感度（真正率）",
     main = "分类模型 ROC 曲线（测试集）")
abline(a = 0, b = 1, lty = 2, col = "grey70")
cols <- c("#4C78A8", "#B5564A", "#5B9BB0")
rocs <- list(roc1, roc2, roc3)
for (i in 1:3) {
  lines(1 - rocs[[i]]$specificities, rocs[[i]]$sensitivities, col = cols[i], lwd = 2)
}
legend("bottomright", bty = "n", lwd = 2, cex = 0.85, inset = c(0.02, 0.02),
       col = cols,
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

# ---------------- 2.5 分类特征增益实验 ----------------
cat("\n================ 2.5 分类特征增益实验 ================\n")
cat("目的: 逐个量化候选特征对 C1 测试集 AUC 的贡献，并定位 rel_area 的位置。\n")

auc_c1 <- function(f, train, test) {
  fit <- glm(as.formula(paste("below_market ~", f)), data = train, family = binomial)
  as.numeric(auc(test$below_market, predict(fit, newdata = test, type = "response"),
                 levels = c("0", "1"), direction = "<"))
}

tr_opt <- tr_c %>% mutate(bedrooms_per_area = bedrooms / area) %>%
  left_join(count(tr_c, community, name = "community_n"), by = "community")
te_opt <- te_c %>% mutate(bedrooms_per_area = bedrooms / area) %>%
  left_join(count(tr_c, community, name = "community_n"), by = "community")

auc_opt <- c(
  "基准（八特征）"       = auc_c1(feat_cls_base, tr_c, te_c),
  "+log_area^2"         = auc_c1(paste(feat_cls_base, "+ I(log_area^2)"), tr_c, te_c),
  "+log_area^2+房龄^2"  = auc_c1(paste(feat_cls_base, "+ I(log_area^2) + I(building_age^2)"), tr_c, te_c),
  "+卧室密度+小区挂牌量" = auc_c1(paste(feat_cls_base, "+ bedrooms_per_area + community_n"), tr_opt, te_opt),
  "+rel_area（采用）"    = auc_c1(feat_cls, tr_c, te_c))
print(round(auc_opt, 4))

gain_rel   <- auc_opt["+rel_area（采用）"] - auc_opt["基准（八特征）"]
gain_other <- max(auc_opt[2:4]) - auc_opt["基准（八特征）"]
cat(sprintf("结论: 三个常规工程特征的最大增益 %.4f（噪声量级）；rel_area 单项增益 %.4f。\n",
            gain_other, gain_rel))
cat("      之前「特征无效」的判断，是因为特征集缺了与标签同构的「小区内相对尺度」，\n")
cat("      不是数据没有信息。rel_area 只用到面积与小区身份，不含任何价格字段。\n")

# rel_area 与 log_area 同源分解（rel_area = area / 小区中位面积），VIF 偏高属预期，
# 报告需说明：共线性抬高标准误，但不影响 AUC 与点预测，只影响系数可解释性。
cat("\n--- C1 共线性检查（GVIF 调整值） ---\n")
print(round(car::vif(c1)[, "GVIF^(1/(2*Df))", drop = FALSE], 2))

# ---------------- 2.6 标签死区敏感性 ----------------
# 标签是「低于小区中位单价」的硬切分，与中位数只差零点几个百分点的房源
# 被标成高性价比，这些样本对任何模型都是不可学的噪声。剔除后看 AUC 上界。
cat("\n================ 2.6 标签死区敏感性 ================\n")

dz_split <- function(data, p, feats) {
  sub <- data %>% group_by(community) %>%
    mutate(dev = (unit_price - median(unit_price)) / median(unit_price)) %>%
    ungroup() %>% filter(abs(dev) > p)
  sub$below_market <- as.integer(sub$below_market)
  set.seed(20261203)
  i <- sample(seq_len(nrow(sub)), round(0.7 * nrow(sub)))
  a <- sub[i, ]; b <- sub[-i, ]
  a$below_market <- factor(a$below_market, levels = c("0", "1"))
  b$below_market <- factor(b$below_market, levels = c("0", "1"))
  # 死区剔除后个别区域样本骤减，须保证训练/测试的因子水平一致
  a$district <- droplevels(a$district)
  b$district <- factor(as.character(b$district), levels = levels(a$district))
  ma <- a %>% group_by(community) %>% summarise(med_area = median(area), .groups = "drop")
  g  <- median(a$area)
  prep <- function(x) x %>% left_join(ma, by = "community") %>%
    mutate(med_area = ifelse(is.na(med_area), g, med_area), rel_area = area / med_area)
  a <- prep(a); b <- prep(b)
  c(n       = nrow(sub),
    pos     = mean(as.numeric(as.character(sub$below_market))),
    auc_base = auc_c1(feats$base, a, b),
    auc_rel  = auc_c1(feats$rel,  a, b))
}

feats_dz <- list(base = feat_cls_base, rel = feat_cls)
dz_tab <- rbind(
  "现行（无死区）" = dz_split(d_cls, -1,   feats_dz),
  "死区 ±2%"       = dz_split(d_cls, 0.02, feats_dz),
  "死区 ±5%"       = dz_split(d_cls, 0.05, feats_dz))
cat("\n--- 死区口径对照 ---\n"); print(round(dz_tab, 4))
write.csv(round(dz_tab, 4), file.path(resdir, "label_deadzone.csv"))
cat("解读: 剔除贴中位数的噪声标签后 AUC 上升到", round(dz_tab["死区 ±5%", "auc_rel"], 4),
    "（±5%）与", round(dz_tab["死区 ±2%", "auc_rel"], 4), "（±2%）。\n")
cat("      这说明 0.62 级 AUC 有相当部分来自标签噪声，不是模型缺能力；\n")
cat("      但死区样本更少、口径更严，只作为敏感性分析，不替换主口径。\n")

# ---------------- 2.7 标签结构诊断（面积与标签的重合度） ----------------
cat("\n================ 2.7 标签结构诊断 ================\n")
area_by <- d_cls %>% group_by(below_market) %>%
  summarise(n = n(), mean_area = mean(area), med_area = median(area), .groups = "drop")
print(area_by)
auc_area  <- auc_c1("log_area", tr_c, te_c)
auc_area2 <- auc_c1("log_area + bedrooms", tr_c, te_c)
cat(sprintf("仅 log_area 的 AUC %.4f；log_area + bedrooms %.4f；全特征 %.4f\n",
            auc_area, auc_area2, auc_opt["基准（八特征）"]))
cat("解读: 单变量「面积」已接近全特征模型，说明标签与「户型大」高度重合；\n")
cat("      「单价低于小区中位」在同一小区里天然偏向大户型，业务解读须谨慎。\n")

# ---------------- 2.8 应用页口径诊断（折价率与预测区间） ----------------
cat("\n================ 2.8 应用页口径诊断 ================\n")

unit_m3_te <- exp(predict(m3, newdata = te, allow.new.levels = TRUE)) * 10000 / te$area
cm_full    <- d %>% group_by(community) %>% summarise(m = median(unit_price), .groups = "drop")
bench_te   <- cm_full$m[match(te$community, cm_full$community)]
disc_te    <- (bench_te - unit_m3_te) / bench_te
disc_bias  <- mean(disc_te)
cat(sprintf("折价率: 均值 %.4f  SD %.4f  5%% 分位 %.4f  95%% 分位 %.4f  |折价|>5%% 占 %.1f%%\n",
            disc_bias, sd(disc_te), quantile(disc_te, .05), quantile(disc_te, .95),
            100 * mean(abs(disc_te) > 0.05)))
cat("零点偏置:", round(disc_bias, 4), "（应用页将按此值校准，使「持平」显示 0%）\n")

z80 <- qnorm(0.9)
pi_known <- {
  pl <- predict(m3, newdata = te, allow.new.levels = TRUE)
  mean(te$total_price_w >= exp(pl - z80 * sigma(m3)) &
       te$total_price_w <= exp(pl + z80 * sigma(m3)))
}
pi_unseen <- {
  nd <- te; nd$community <- "__unseen__"
  s  <- sqrt(sigma(m3)^2 + tau2_m3)
  pl <- predict(m3, newdata = nd, allow.new.levels = TRUE)
  mean(te$total_price_w >= exp(pl - z80 * s) &
       te$total_price_w <= exp(pl + z80 * s))
}
cat(sprintf("80%% 预测区间实际覆盖: 已知小区 %.3f；未知小区 %.3f（名义 0.80）\n",
            pi_known, pi_unseen))
cat("解读: 已知小区覆盖接近名义值；未知小区的区间过宽（区域固定效应吸收了部分\n")
cat("      小区差异，tau 单独加回会重复计数），页面须标注两者可信度不同。\n")

# 未登记小区在应用层切换为 M1 兜底，这里单独核对 M1 的区间覆盖率
pi_m1 <- predict(m1, newdata = te, interval = "prediction", level = 0.8)
pi_m1_cov <- mean(te$total_price_w >= exp(pi_m1[, "lwr"]) &
                  te$total_price_w <= exp(pi_m1[, "upr"]))
cat(sprintf("M1 80%% 预测区间覆盖: 整体 %.3f（未登记小区段 %.3f）\n", pi_m1_cov,
            mean(te$total_price_w[!(te$community %in% tr$community)] >=
                   exp(pi_m1[!(te$community %in% tr$community), "lwr"]) &
                 te$total_price_w[!(te$community %in% tr$community)] <=
                   exp(pi_m1[!(te$community %in% tr$community), "upr"]))))

diag_tab <- data.frame(
  指标 = c("小区固定效应R2", "M3训练集R2", "特征净增量R2", "M3_ICC",
           "AIC含district_ML", "AIC不含district_ML", "面积单变量AUC",
           "折价率均值", "折价率标准差", "PI覆盖_已知小区", "PI覆盖_未知小区",
           "PI覆盖_M1"),
  值 = c(r2_comm, reg_comp$R2_train[3], reg_comp$R2_train[3] - r2_comm, icc_m3,
         AIC(m3_ml), AIC(m3_nd), auc_area, disc_bias, sd(disc_te), pi_known, pi_unseen,
         pi_m1_cov))
write.csv(diag_tab, file.path(resdir, "model_diagnostics.csv"), row.names = FALSE)

# 分类系数 OR 表落盘
coef_cls <- as.data.frame(summary(c1)$coefficients)
names(coef_cls) <- c("Estimate", "Std.Error", "z值", "p值")
coef_cls$OR <- round(exp(coef_cls$Estimate), 4)
coef_cls$Variable <- rownames(coef_cls)
coef_cls <- coef_cls[, c("Variable", "Estimate", "Std.Error", "z值", "p值", "OR")]
write.csv(coef_cls, file.path(resdir, "coef_cls_c1.csv"), row.names = FALSE)

# ---------------- 3. 落盘给 Shiny ----------------
comm_medians <- d %>% group_by(community) %>%
  summarise(n = n(), med_unit_price = median(unit_price),
            med_area = median(area), .groups = "drop") %>%
  arrange(desc(n))
write.csv(comm_medians, file.path(resdir, "community_medians.csv"), row.names = FALSE)

# 面积参照表：应用层按「输入面积 / 参照中位面积」实时算 rel_area，与训练口径对齐
comm_area_ref <- comm_medians$med_area
names(comm_area_ref) <- comm_medians$community
dist_area_ref <- d %>% group_by(district) %>%
  summarise(med_area = median(area), .groups = "drop")
dist_area_ref <- setNames(dist_area_ref$med_area, dist_area_ref$district)

saveRDS(list(
  m1 = m1, m2 = m2, m3 = m3,
  c1 = c1, c2 = c2, c3 = c3,
  reg_test = reg_test, cls_test = cls_test,
  roc_auc = aucs,
  youden_thr = c(m_c1["Threshold"], m_c2["Threshold"], m_c3["Threshold"]),
  feature_formula = feat_reg,
  feature_formula_cls = feat_cls,
  district_levels = levels(d$district),
  floor_zone_levels = levels(d$floor_zone),
  c1_threshold = thr_c1,
  cls_thresholds = c(C1 = thr_c1, C2 = thr_c2, C3 = thr_c3),
  brier_c1 = br_c1, brier_base = br_base,
  cls_n = nrow(d_cls), cls_n_comm = length(comm_n),
  auc_sensitivity_15 = auc_15,
  auc_area_only = auc_area,
  baseline_naive = baseline_cmp,
  label_deadzone = dz_tab,
  area_ref = list(comm = comm_area_ref, district = dist_area_ref,
                  global = median(d$area)),
  m3_sigma = sigma(m3), m3_tau = sqrt(tau2_m3), icc_m3 = icc_m3,
  pi_coverage = c(known = pi_known, unseen = pi_unseen),
  discount_bias = disc_bias,
  r2_community = r2_comm,
  seed = 20261203,
  n_train = nrow(tr), n_test = nrow(te),
  n_cls_train = nrow(tr_c), n_cls_test = nrow(te_c)
), file.path(resdir, "models.rds"))

reg_out <- data.frame(Model = rownames(reg_test),
                      round(as.data.frame(reg_test), 4), row.names = NULL)
write.csv(reg_out, file.path(resdir, "metrics_reg.csv"), row.names = FALSE)
write.csv(cls_test, file.path(resdir, "metrics_cls.csv"), row.names = FALSE)

# 同步图表到 app/www，避免两份副本长期不一致
file.copy(list.files(figdir, pattern = "\\.png$", full.names = TRUE),
          file.path(root, "app", "www"), overwrite = TRUE)
cat("图表已同步至 app/www\n")

sink()
cat("MODELING_DONE\n")
