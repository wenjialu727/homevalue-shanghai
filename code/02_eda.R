# ============================================================
# 02_eda.R
# 上海二手房置业决策 —— 探索性数据分析与可视化
# 输入: data/processed/housing_clean.csv
# 输出: figures/*.png + data/processed/eda_summary.txt
# ============================================================

set.seed(20261203)

.args <- commandArgs(trailingOnly = FALSE)
.script <- sub("^--file=", "", grep("^--file=", .args, value = TRUE))
.code_dir <- if (length(.script)) dirname(.script) else "code"
source(file.path(.code_dir, "00_paths.R"))
root <- project_root()

d <- read.csv(file.path(root, "data", "processed", "housing_clean.csv"),
              fileEncoding = "UTF-8", stringsAsFactors = FALSE)

suppressPackageStartupMessages({
  library(ggplot2); library(dplyr); library(corrplot)
})

figdir <- file.path(root, "figures"); dir.create(figdir, showWarnings = FALSE)
logf <- file.path(root, "data", "processed", "eda_summary.txt")
sink(logf, split = TRUE)
cat("================ EDA 摘要 ================\n")
cat("时间:", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n")
cat("样本:", nrow(d), "套，", length(unique(d$community)), "个小区，",
    length(unique(d$district)), "个区域\n\n")

thm <- theme_bw(base_size = 12) +
  theme(plot.title = element_text(hjust = 0.5, size = 12))

# ---------- 图1 价格分布 ----------
p1 <- ggplot(d, aes(unit_price)) +
  geom_histogram(bins = 60, fill = "#4C78A8", alpha = 0.85, colour = "white") +
  labs(title = "挂牌单价分布（元/平方米）", x = "单价（元/㎡）", y = "房源数") + thm
ggsave(file.path(figdir, "01_price_hist.png"), p1, width = 7, height = 4.2, dpi = 150)

cat("单价: 中位", round(median(d$unit_price), 1), ", 均值", round(mean(d$unit_price), 1),
    ", IQR", round(IQR(d$unit_price), 1), ", 偏度", round(e1071::skewness(d$unit_price), 2), "\n")
cat("总价: 中位", median(d$total_price_w), "万, 均值", round(mean(d$total_price_w), 1), "万\n\n")

# ---------- 图2 区域单价箱线图 ----------
d$district <- factor(d$district)
med_dist <- d %>% group_by(district) %>% summarise(m = median(unit_price)) %>% arrange(m)
d$district <- factor(d$district, levels = med_dist$district)
p2 <- ggplot(d, aes(district, unit_price, fill = district)) +
  geom_boxplot(outlier.size = 0.4, show.legend = FALSE) +
  coord_flip() +
  labs(title = "各区域挂牌单价对比", x = "", y = "单价（元/㎡）") + thm
ggsave(file.path(figdir, "02_district_box.png"), p2, width = 7.5, height = 5.5, dpi = 150)

cat("区域单价中位数（升序）:\n")
print(med_dist %>% mutate(m = round(m, 0)) %>% pull(m) %>% setNames(med_dist$district))
cat("\n")

# ---------- 图3 面积 vs 总价散点 ----------
p3 <- ggplot(d, aes(area, total_price_w, colour = district)) +
  geom_point(alpha = 0.35, size = 0.7) +
  geom_smooth(method = "lm", se = FALSE, colour = "black", linetype = 2, linewidth = 0.7) +
  scale_colour_manual(values = rep(c("#4C78A8", "#B5564A", "#7A9E6D", "#C2A24B",
                                     "#8E7BB0", "#5B9BB0", "#D98A5B", "#6D8B74",
                                     "#B5838D", "#9B7EA6", "#5C8F73", "#C99A6B",
                                     "#7A9BB5", "#A56B5B", "#8B8F9E"), 2),
                     guide = "none") +
  labs(title = "面积与挂牌总价的关系（虚线为线性拟合）",
       x = "建筑面积（㎡）", y = "挂牌总价（万元）") + thm
ggsave(file.path(figdir, "03_area_price_scatter.png"), p3, width = 7.5, height = 5, dpi = 150)

cor_area <- cor(d$area, d$total_price_w)
cat("面积-总价 Pearson 相关:", round(cor_area, 3), "\n")
cat("面积-单价 Pearson 相关:", round(cor(d$area, d$unit_price), 3), "\n\n")

# ---------- 图4 户型结构与均价 ----------
lay_sum <- d %>% group_by(layout) %>%
  summarise(n = n(), med_price = median(unit_price)) %>%
  filter(n >= 100) %>% arrange(desc(n))
p4 <- ggplot(lay_sum, aes(reorder(layout, n), n, fill = med_price)) +
  geom_col() + coord_flip() +
  scale_fill_gradient(low = "#4C78A8", high = "#B5564A", name = "单价中位") +
  labs(title = "主流户型挂牌量与单价中位数", x = "户型", y = "房源数") + thm
ggsave(file.path(figdir, "04_layout_bar.png"), p4, width = 7.5, height = 4.5, dpi = 150)

# ---------- 图5 楼层区间 vs 单价 ----------
p5 <- ggplot(d, aes(floor_zone, unit_price, fill = floor_zone)) +
  geom_boxplot(show.legend = FALSE, outlier.size = 0.4) +
  labs(title = "楼层区间与挂牌单价", x = "楼层区间", y = "单价（元/㎡）") + thm
ggsave(file.path(figdir, "05_floor_zone_box.png"), p5, width = 6, height = 4.2, dpi = 150)

cat("楼层区间单价中位数:\n")
print(tapply(d$unit_price, d$floor_zone, median) %>% round(0))
cat("\n")

# ---------- 图6 朝向 vs 单价 ----------
p6 <- ggplot(d, aes(ifelse(south_facing, "南向(含组合)", "非南向"), unit_price,
                    fill = ifelse(south_facing, "南向(含组合)", "非南向"))) +
  geom_boxplot(show.legend = FALSE, outlier.size = 0.4) +
  labs(title = "朝向与挂牌单价", x = "朝向", y = "单价（元/㎡）") + thm
ggsave(file.path(figdir, "06_orientation_box.png"), p6, width = 6, height = 4.2, dpi = 150)

cat("南向占比:", round(mean(d$south_facing), 4), "\n\n")

# ---------- 图7 房龄 vs 单价 ----------
p7 <- ggplot(d, aes(building_age, unit_price)) +
  geom_point(alpha = 0.15, size = 0.6, colour = "#5B9BB0") +
  geom_smooth(colour = "#B5564A", se = TRUE) +
  labs(title = "房龄与挂牌单价（含平滑曲线与置信带）",
       x = "房龄（年）", y = "单价（元/㎡）") + thm
ggsave(file.path(figdir, "07_age_price.png"), p7, width = 7, height = 4.5, dpi = 150)

cat("房龄-单价 Spearman 相关:", round(cor(d$building_age, d$unit_price, method = "spearman"), 3), "\n\n")

# ---------- 图8 数值变量相关矩阵 ----------
num_vars <- d[, c("area", "bedrooms", "living_rooms", "total_floors",
                  "building_age", "total_price_w", "unit_price")]
names(num_vars) <- c("面积", "卧室数", "客厅数", "总层数", "房龄", "总价", "单价")
M <- cor(num_vars, use = "complete.obs")
png(file.path(figdir, "08_corr_matrix.png"), width = 900, height = 760, res = 150)
corrplot(M, method = "color", addCoef.col = "black", number.cex = 0.75,
         tl.col = "black", tl.cex = 0.95, cl.cex = 0.8,
         col = colorRampPalette(c("#B5564A", "white", "#4C78A8"))(200))
dev.off()

# ---------- 图9 小区挂牌量分布（支撑 ADR-0004 阈值） ----------
comm_n <- d %>% count(community) %>% arrange(desc(n))
p9 <- ggplot(comm_n, aes(n)) +
  geom_histogram(bins = 60, fill = "#8E7BB0", alpha = 0.85, colour = "white") +
  geom_vline(xintercept = 5, colour = "#B5564A", linetype = 1) +
  geom_vline(xintercept = 15, colour = "#7A9E6D", linetype = 2) +
  annotate("text", x = 34, y = Inf, vjust = 1.6, colour = "#B5564A",
           label = "主口径：小区挂牌量 ≥ 5 套") +
  annotate("text", x = 34, y = Inf, vjust = 3.6, colour = "#7A9E6D",
           label = "敏感性分析：≥ 15 套") +
  labs(title = "小区挂牌量分布", x = "小区内房源数", y = "小区个数") + thm
ggsave(file.path(figdir, "09_community_listing_count.png"), p9, width = 7, height = 4.2, dpi = 150)

# ---------- 图10 小区单价中位数分布 ----------
comm_med <- d %>% group_by(community) %>%
  summarise(n = n(), med = median(unit_price))
p10 <- ggplot(comm_med, aes(med)) +
  geom_histogram(bins = 50, fill = "#C2A24B", alpha = 0.85, colour = "white") +
  labs(title = "小区单价中位数分布", x = "小区单价中位数（元/㎡）", y = "小区个数") + thm
ggsave(file.path(figdir, "10_community_median_dist.png"), p10, width = 7, height = 4.2, dpi = 150)

# ---------- 分类标签校准（ADR-0004，主口径 ≥5，敏感性 ≥15） ----------
calibrate <- function(k) {
  comm_ok <- comm_n %>% filter(n >= k) %>% pull(community)
  d_cls <- d %>% filter(community %in% comm_ok) %>%
    group_by(community) %>%
    mutate(below_market = ifelse(unit_price < median(unit_price), 1L, 0L)) %>%
    ungroup()
  cat(sprintf("分类口径校准（阈值=%d）:\n", k))
  cat("  参与小区数:", length(comm_ok), "/", length(unique(d$community)), "\n")
  cat("  参与样本:", nrow(d_cls), "/", nrow(d), "(", round(100 * nrow(d_cls) / nrow(d), 1), "% )\n")
  cat("  正类(高性价比)占比:", round(mean(d_cls$below_market), 4), "\n")
  cat("  正类样本数:", sum(d_cls$below_market), "\n")
}
calibrate(5)
calibrate(15)

sink()
cat("EDA_DONE\n")
