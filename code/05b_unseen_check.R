# 交叉核验：M3 在未见小区上的误差，是模型退化还是样本分布差异
set.seed(20261203)
.args <- commandArgs(trailingOnly = FALSE)
.script <- sub("^--file=", "", grep("^--file=", .args, value = TRUE))
source(file.path(dirname(if (length(.script)) .script else "code"), "00_paths.R"))
root <- project_root()
suppressPackageStartupMessages({ library(dplyr); library(lme4) })
d <- read.csv(file.path(root, "data/processed/housing_clean.csv"), fileEncoding = "UTF-8")
d$district <- factor(d$district)
d$floor_zone <- factor(d$floor_zone, levels = c("低","中","高"))
d$log_area <- log(d$area); d$log_total <- log(d$total_price_w)
feat <- "log_area + bedrooms + living_rooms + district + floor_zone + south_facing + building_age + total_floors"
set.seed(20261203); n <- nrow(d); idx <- sample(seq_len(n), round(.7*n)); tr <- d[idx,]; te <- d[-idx,]
m1 <- lm(as.formula(paste("log_total ~", feat)), tr)
m3 <- lmer(as.formula(paste("log_total ~", feat, "+ (1|community)")), tr)
seen <- te$community %in% tr$community
p3 <- exp(predict(m3, te, allow.new.levels = TRUE)); p1 <- exp(predict(m1, te))

cat("== 分组分布 ==\n")
print(table(district = te$district, unseen = ifelse(seen, "seen", "unseen")) %>%
        as.data.frame() %>% filter(Freq > 0) %>% arrange(unseen, district) %>% head(40))
cat(sprintf("\n平均总价: seen %.0f 万  unseen %.0f 万  全测试 %.0f 万\n",
            mean(te$total_price_w[seen]), mean(te$total_price_w[!seen]), mean(te$total_price_w)))
cat(sprintf("平均面积: seen %.1f ㎡  unseen %.1f ㎡\n",
            mean(te$area[seen]), mean(te$area[!seen])))
cat(sprintf("平均预测: M1 unseen %.0f 万 / M3 unseen %.0f 万  （差 %+.1f%%）\n",
            mean(p1[!seen]), mean(p3[!seen]), 100*(mean(p3[!seen])/mean(p1[!seen])-1)))

cat("\n== 同区县内比较（控制区县构成） ==\n")
res <- te %>% mutate(unseen = !seen, m1 = p1, m3 = p3) %>%
  group_by(district, unseen) %>%
  summarise(n = n(), rmse_m1 = sqrt(mean((m1-total_price_w)^2)),
            rmse_m3 = sqrt(mean((m3-total_price_w)^2)), .groups="drop") %>%
  filter(n >= 30) %>% mutate(diff = rmse_m3 - rmse_m1)
print(as.data.frame(res), digits = 3)
cat(sprintf("\n区县内 unseen:M3-M1 平均差 %+.1f 万（seen 为 %+.1f 万）\n",
            mean(res$diff[res$unseen]), mean(res$diff[!res$unseen])))

cat("\n== counterfactual: unseen predicted by M1, overall RMSE ==\n")
y <- te$total_price_w
ss <- sum((p3[seen] - y[seen])^2) + sum((p1[!seen] - y[!seen])^2)
rmse_all <- sqrt(mean((p3 - y)^2))
rmse_hyb <- sqrt(ss / length(y))
cat("all M3:", round(rmse_all, 1), " hybrid:", round(rmse_hyb, 1), "\n")

re <- ranef(m3)$community[[1]]
cat("ranef mean:", round(mean(re), 4), " sd:", round(sd(re), 4),
    " min:", round(min(re), 3), " max:", round(max(re), 3), "\n")
cat("mean pred seen: M3", round(mean(p3[seen])), " M1", round(mean(p1[seen])), "\n")
cat("mean actual seen:", round(mean(y[seen])), " unseen:", round(mean(y[!seen])), "\n")


