# ============================================================
# 05_diagnostics.R
# 交付前审查用诊断：专门检验「可能是漏洞」的几个假设
#   A. AIC 口径（REML vs ML）
#   B. M3 在「未见小区」上的真实退化幅度
#   C. 对数回变换的 smearing 与分段偏置
#   D. 分区县最小样本量（静安 38 行）的系数稳定性
#   E. floor_zone × total_floors 交互是否有增益
#   F. rel_area 的增益是否只是「单价=总价/面积」的机械产物
#   G. 应用页参照中位面积用全样本 vs 训练集的差异
# 输出：results/review_diagnostics.csv + 控制台日志
# ============================================================

set.seed(20261203)
.args <- commandArgs(trailingOnly = FALSE)
.script <- sub("^--file=", "", grep("^--file=", .args, value = TRUE))
.code_dir <- if (length(.script)) dirname(.script) else "code"
source(file.path(.code_dir, "00_paths.R"))
root <- project_root(); resdir <- file.path(root, "results")

suppressPackageStartupMessages({
  library(dplyr); library(lme4); library(pROC)
})

d <- read.csv(file.path(root, "data", "processed", "housing_clean.csv"),
              fileEncoding = "UTF-8", stringsAsFactors = FALSE)
d$district   <- factor(d$district)
d$floor_zone <- factor(d$floor_zone, levels = c("低", "中", "高"))
d$log_area   <- log(d$area)
d$log_total  <- log(d$total_price_w)

feat_reg <- "log_area + bedrooms + living_rooms + district + floor_zone +
             south_facing + building_age + total_floors"

set.seed(20261203)
n <- nrow(d); idx <- sample(seq_len(n), size = round(0.7 * n))
tr <- d[idx, ]; te <- d[-idx, ]

m1 <- lm(as.formula(paste("log_total ~", feat_reg)), data = tr)
m3 <- lmer(as.formula(paste("log_total ~", feat_reg, "+ (1|community)")), data = tr)
m3_ml <- update(m3, REML = FALSE)

cat("================ 交付前诊断 ================\n")
cat("时间:", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n\n")

out <- data.frame(项目 = character(), 值 = numeric(), 说明 = character(),
                  stringsAsFactors = FALSE)
add <- function(item, value, note = "") out <<- rbind(out, data.frame(项目 = item, 值 = value, 说明 = note))

# ---------------- A. AIC 口径 ----------------
cat("================ A. AIC 口径 ================\n")
cat(sprintf("AIC(m3, REML) = %.1f ；AIC(m3_ml, ML) = %.1f\n", AIC(m3), AIC(m3_ml)))
cat(sprintf("AIC(m1) = %.1f ；AIC(m2 略) —— lm 的 AIC 是 ML 口径\n", AIC(m1)))
cat("结论: 若表里用 AIC(m3) 与 AIC(m1) 并列，两者口径不同（REML vs ML），不可比。\n")
add("AIC_M3_REML", AIC(m3), "REML 口径")
add("AIC_M3_ML", AIC(m3_ml), "ML 口径，应与 lm 的 AIC 比较")
add("AIC_M1_ML", AIC(m1), "lm 为 ML")
cat(sprintf("口径错误会导致 M3 的 AIC 被高估/低估约 %.1f\n", AIC(m3_ml) - AIC(m3)))

# ---------------- B. 未见小区上的退化 ----------------
cat("\n================ B. M3 在未见小区上的退化 ================\n")
seen_flag <- te$community %in% tr$community
p_m3 <- exp(predict(m3, newdata = te, allow.new.levels = TRUE))
p_m1 <- exp(predict(m1, newdata = te))
cat(sprintf("测试集中「小区未在训练集出现」: %d 行（%.1f%%）\n",
            sum(!seen_flag), 100 * mean(!seen_flag)))
rmse <- function(a, b) sqrt(mean((a - b)^2))
for (nm in c("seen", "unseen")) {
  k <- if (nm == "seen") seen_flag else !seen_flag
  cat(sprintf("%s: n=%d  M3 RMSE %.1f   M1 RMSE %.1f   M3-M1 %+.1f\n",
              nm, sum(k), rmse(te$total_price_w[k], p_m3[k]),
              rmse(te$total_price_w[k], p_m1[k]),
              rmse(te$total_price_w[k], p_m3[k]) - rmse(te$total_price_w[k], p_m1[k])))
}
add("RMSE_M3_seen", rmse(te$total_price_w[seen_flag], p_m3[seen_flag]))
add("RMSE_M3_unseen", rmse(te$total_price_w[!seen_flag], p_m3[!seen_flag]))
add("RMSE_M1_unseen", rmse(te$total_price_w[!seen_flag], p_m1[!seen_flag]))
add("unseen占比", 100 * mean(!seen_flag), "测试集行占比")

# ---------------- C. 对数回变换与分段偏置 ----------------
cat("\n================ C. 对数回变换与分段偏置 ================\n")
res_log <- te$log_total - predict(m3, newdata = te, allow.new.levels = TRUE)
smear <- mean(exp(res_log))
cat(sprintf("M3 对数残差均值 %.4f（≈ %+.2f%% 的几何偏置）\n", mean(res_log), 100 * mean(res_log)))
cat(sprintf("smearing 因子 E[exp(u)] = %.4f（理论 exp(sigma^2/2) = %.4f）\n",
            smear, exp(sigma(m3)^2 / 2)))
cat(sprintf("整体比例偏置 mean((pred-y)/y) = %+.3f%%\n", 100 * mean((p_m3 - te$total_price_w) / te$total_price_w)))

seg <- cut(te$total_price_w, breaks = c(0, 400, 800, 1500, Inf),
           labels = c("<400万", "400-800万", "800-1500万", ">1500万"))
seg_tab <- data.frame(
  segment = levels(seg),
  n = as.integer(table(seg)),
  MAPE = as.numeric(tapply(abs(p_m3 - te$total_price_w) / te$total_price_w, seg, mean) * 100),
  Bias = as.numeric(tapply((p_m3 - te$total_price_w) / te$total_price_w, seg, mean) * 100)
)
print(seg_tab, digits = 3)
cat("解读: 高端段（>1500 万）若 MAPE/负偏置明显更大，说明 2,500 万缩尾上界压平了高端，\n")
cat("      模型在高价段系统性低估，报告须披露预测上限。\n")
add("smearing因子", smear, "中位数预测转均值预测应乘此因子")
add("整体比例偏置%", 100 * mean((p_m3 - te$total_price_w) / te$total_price_w))
for (i in seq_len(nrow(seg_tab))) {
  add(paste0("MAPE_", seg_tab$segment[i]), seg_tab$MAPE[i], paste0("n=", seg_tab$n[i]))
}

# ---------------- D. 静安 38 行的系数稳定性 ----------------
cat("\n================ D. 分区县最小样本量与静安系数 ================\n")
cnt <- d %>% count(district, name = "n")
cat("样本量最少的 5 个区:\n"); print(head(cnt %>% arrange(n), 5))
cat(sprintf("静安: %d 行；分类集里已剔除（<30 行），但回归里仍作为一个固定效应水平\n",
            cnt$n[cnt$district == "静安"]))
coefs <- replicate(50, {
  i2 <- sample(seq_len(n), size = round(0.7 * n))
  s <- lm(as.formula(paste("log_total ~", feat_reg)), data = d[i2, ])
  unname(coef(s)[grep("district静安", names(coef(s)))])
})
cat(sprintf("district静安 系数: 全样本 %.3f；50 次 70%% 重抽样的 sd %.3f（区间 %.3f ~ %.3f）\n",
            unname(coef(m1)[grep("district静安", names(coef(m1)))])[1],
            sd(coefs), min(coefs), max(coefs)))
add("静安系数sd_50次重抽样", sd(coefs), "含38行样本时的不稳定性")

# ---------------- E. floor_zone × total_floors 交互 ----------------
cat("\n================ E. 楼层区间 × 总层数 交互 ================\n")
m_int <- update(m1, . ~ . + floor_zone:total_floors)
cat(sprintf("M1 AIC %.1f → 加交互 AIC %.1f（Δ=%.1f，参数 +2）\n",
            AIC(m1), AIC(m_int), AIC(m_int) - AIC(m1)))
cat(sprintf("M1 测试集 RMSE %.1f → 加交互 %.1f\n",
            rmse(te$total_price_w, p_m1),
            rmse(te$total_price_w, exp(predict(m_int, newdata = te)))))
print(anova(m1, m_int))
add("AIC_M1加楼层交互", AIC(m_int), paste0("Δ=", round(AIC(m_int) - AIC(m1), 1)))
add("RMSE_M1加楼层交互", rmse(te$total_price_w, exp(predict(m_int, newdata = te))))

# ---------------- F. rel_area 增益是否机械 ----------------
cat("\n================ F. rel_area 增益的来源检验 ================\n")
comm_n <- d %>% count(community) %>% filter(n >= 5) %>% pull(community)
dc <- d %>% filter(community %in% comm_n) %>%
  group_by(community) %>%
  mutate(below_unit  = ifelse(unit_price < median(unit_price), 1L, 0L),
         below_total = ifelse(total_price_w < median(total_price_w), 1L, 0L)) %>%
  ungroup()
c2 <- table(dc$district); dc <- dc[!(dc$district %in% names(which(c2 > 0 & c2 < 30))), ]
dc$district <- droplevels(dc$district)

set.seed(20261203)
idc <- sample(seq_len(nrow(dc)), size = round(0.7 * nrow(dc)))
trc <- dc[idc, ]; tec <- dc[-idc, ]
ma <- trc %>% group_by(community) %>% summarise(med_area = median(area), .groups = "drop")
g  <- median(trc$area)
add_rel <- function(x) x %>% left_join(ma, by = "community") %>%
  mutate(med_area = ifelse(is.na(med_area), g, med_area), rel_area = area / med_area)
trc <- add_rel(trc); tec <- add_rel(tec)

base_f <- "log_area + bedrooms + living_rooms + district + floor_zone +
           south_facing + building_age + total_floors"
auc_of <- function(lab, formula, tr, te) {
  y <- factor(tr[[lab]], levels = c(0, 1)); y2 <- factor(te[[lab]], levels = c(0, 1))
  g1 <- glm(as.formula(paste(lab, "~", formula)), data = tr, family = binomial)
  as.numeric(auc(y2, predict(g1, newdata = te, type = "response"), levels = c("0", "1"),
                 direction = "<"))
}
res_F <- data.frame(
  标签 = c("单价低于小区中位（现行）", "总价低于小区中位（安慰剂）"),
  基准 = c(auc_of("below_unit", base_f, trc, tec),
           auc_of("below_total", base_f, trc, tec)),
  加rel_area = c(auc_of("below_unit", paste(base_f, "+ rel_area"), trc, tec),
                 auc_of("below_total", paste(base_f, "+ rel_area"), trc, tec))
)
res_F$增益 <- res_F$加rel_area - res_F$基准
print(res_F, digits = 4)
cat("解读: 若「总价中位」标签下 rel_area 增益接近 0，而「单价中位」下增益大，\n")
cat("      说明增益很大程度来自「单价 = 总价 / 面积」这一恒等关系的机械产物，\n")
cat("      即模型实际学到的是「面积在小区内偏大」，不完全是「价格便宜」。\n")
for (i in seq_len(nrow(res_F))) {
  add(paste0("AUC_", res_F$标签[i], "_基准"), res_F$基准[i])
  add(paste0("AUC_", res_F$标签[i], "_加rel"), res_F$加rel_area[i])
}

# ---------------- G. 应用页参照面积口径 ----------------
cat("\n================ G. 应用页参照中位面积口径 ================\n")
med_tr <- tr %>% group_by(community) %>% summarise(m_tr = median(area), .groups = "drop")
med_all <- d %>% group_by(community) %>% summarise(m_all = median(area), .groups = "drop")
cmp <- inner_join(med_tr, med_all, by = "community") %>% mutate(diff_pct = 100 * (m_all - m_tr) / m_tr)
cat(sprintf("小区数 %d，全样本中位面积相对训练集口径: 中位偏差 %.2f%%，|偏差|>1%% 的小区占 %.1f%%\n",
            nrow(cmp), median(cmp$diff_pct), 100 * mean(abs(cmp$diff_pct) > 1)))
add("参照面积口径中位偏差%", median(cmp$diff_pct), "app 用全样本，训练用训练集")

# ---------------- 汇总 ----------------
write.csv(out, file.path(resdir, "review_diagnostics.csv"), row.names = FALSE)
cat("\n已写出 results/review_diagnostics.csv\n")
cat("DIAG_DONE\n")
