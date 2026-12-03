# ============================================================
# 01_preprocess.R
# 上海二手房置业决策 —— 数据预处理流水线
# 输入: data/raw/sh.csv (GBK)
# 输出: data/processed/housing_clean.csv (UTF-8)
#       data/processed/preprocess_log.txt
# ============================================================

set.seed(20261203)

.args <- commandArgs(trailingOnly = FALSE)
.script <- sub("^--file=", "", grep("^--file=", .args, value = TRUE))
.code_dir <- if (length(.script)) dirname(.script) else "code"
source(file.path(.code_dir, "00_paths.R"))
root <- project_root()

raw    <- file.path(root, "data", "raw", "sh.csv")
outcsv <- file.path(root, "data", "processed", "housing_clean.csv")
logf   <- file.path(root, "data", "processed", "preprocess_log.txt")

sink(logf, split = TRUE)
cat("================ 预处理日志 ================\n")
cat("时间:", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n\n")

# ---------- 1. 读取原始数据（GBK -> UTF-8） ----------
cat("== Step 1 读取原始数据 ==\n")
d <- read.csv(raw, fileEncoding = "GBK", check.names = FALSE,
              stringsAsFactors = FALSE)
cat("原始维度:", nrow(d), "x", ncol(d), "\n")

names(d) <- c("community", "layout", "area", "district", "floor",
              "orientation", "total_price_w", "unit_price", "built_year_raw")
cat("重命名后列名:", paste(names(d), collapse = ", "), "\n\n")

# ---------- 2. 结构检查 ----------
cat("== Step 2 结构检查 ==\n")
stopifnot(ncol(d) == 9)
cat("数值列类型: total_price_w =", class(d$total_price_w),
    ", unit_price =", class(d$unit_price), "\n")

# 缺失统计（原始）
na0 <- sapply(d, function(x) sum(is.na(x) | trimws(x) == ""))
cat("原始缺失数(NA/空串):\n"); print(na0); cat("\n")

# ---------- 3. 解析结构化字段 ----------
cat("== Step 3 解析结构化字段 ==\n")

# 3.1 户型 "2室2厅" -> bedrooms / living_rooms
d$bedrooms      <- as.integer(sub("^([0-9]+)室.*", "\\1", d$layout))
d$living_rooms  <- as.integer(sub("^[0-9]+室([0-9]+)厅.*", "\\1", d$layout))
cat("户型解析失败行数:", sum(is.na(d$bedrooms) | is.na(d$living_rooms)), "\n")
cat("户型分布(top):\n"); print(head(sort(table(d$layout), decreasing = TRUE), 8))

# 3.2 楼层 "低区/6层" / "地上2层 地下1层" -> floor_zone / total_floors
d$floor_zone   <- sub("^(低|中|高)区.*", "\\1", d$floor)
d$total_floors <- suppressWarnings(as.integer(sub("^[低中高]区/([0-9]+)层.*", "\\1", d$floor)))
# 无"低/中/高区"标注的房源(如"地上N层")：单独解析地上层数
gt <- suppressWarnings(as.integer(sub("^地上([0-9]+)层.*", "\\1", d$floor)))
no_zone <- !(d$floor_zone %in% c("低", "中", "高"))
d$total_floors[no_zone] <- gt[no_zone]
# 按地上层数推导区间：<=3 低, 4-9 中, >=10 高
d$floor_zone[no_zone] <- ifelse(gt[no_zone] <= 3, "低",
                                ifelse(gt[no_zone] <= 9, "中", "高"))
cat("\n楼层解析失败行数:", sum(is.na(d$floor_zone) | is.na(d$total_floors)), "\n")
cat("特殊格式(地上N层)行数:", sum(no_zone), "-> 按地上层数推导楼层区间\n")
cat("楼层区间分布:\n"); print(table(d$floor_zone, useNA = "ifany"))
cat("总层数范围:", range(d$total_floors, na.rm = TRUE), "\n")

# 3.3 建筑时间 "1992年建" -> built_year
d$built_year <- as.integer(sub("^([0-9]{4})年建.*", "\\1", d$built_year_raw))
cat("\n建筑时间解析失败(非空但无年份)行数:",
    sum(!is.na(d$built_year_raw) & d$built_year_raw != "" & is.na(d$built_year)), "\n")
cat("建筑年代范围:", range(d$built_year, na.rm = TRUE), "\n")

# 3.4 朝向 -> orientation_group / south_facing
d$orientation <- trimws(d$orientation)
south_set <- c("朝南", "朝南北", "朝东南", "朝西南", "(进门) 南")
d$south_facing <- ifelse(d$orientation %in% south_set, TRUE,
                         ifelse(d$orientation == "", NA, FALSE))
cat("\n朝向映射结果:\n"); print(table(d$orientation, useNA = "ifany"))
cat("south_facing:", sum(d$south_facing, na.rm = TRUE), "套朝南(含南向组合)，",
    sum(!d$south_facing, na.rm = TRUE), "套非南向，", sum(is.na(d$south_facing)), "套缺失\n\n")

# ---------- 4. 单价一致性校验 ----------
cat("== Step 4 单价一致性校验 ==\n")
calc_unit <- d$total_price_w * 10000 / d$area
mism <- abs(calc_unit - d$unit_price) / calc_unit > 0.02
cat("单价与总价/面积偏差>2%的行数:", sum(mism), "(统一按总价/面积重算单价)\n")
d$unit_price <- round(calc_unit, 1)
cat("重算后单价范围:", range(d$unit_price), "\n\n")

# ---------- 5. 重复记录处理 ----------
cat("== Step 5 重复记录 ==\n")
dup_rows <- duplicated(d)
cat("完全重复行数:", sum(dup_rows), "-> 删除\n")
d <- d[!dup_rows, ]
cat("去重后行数:", nrow(d), "\n")

# 5.2 小样本区域处理：挂牌量<20的区域（崇明、金山）样本过少，区域效应不可靠估计，直接删除；
#     静安(38套)保留独立层级，避免并入"其他"造成无法解释的伪类别
small_districts <- names(which(table(d$district) < 20))
cat("删除挂牌量<20的区域样本:", paste(small_districts, collapse=", "),
    "共", sum(d$district %in% small_districts), "行\n")
d <- d[!(d$district %in% small_districts), ]
cat("删除后区域数:", length(unique(d$district)), ", 行数:", nrow(d), "\n\n")

# ---------- 6. 异常值处理（1% / 99% 分位缩尾） ----------
cat("== Step 6 异常值处理 ==\n")
win <- function(x, lo = 0.01, hi = 0.99) {
  q <- quantile(x, c(lo, hi), na.rm = TRUE)
  n <- sum(x < q[1] | x > q[2], na.rm = TRUE)
  list(v = pmax(pmin(x, q[2]), q[1]), n = n, q = q)
}
w_area <- win(d$area); w_price <- win(d$total_price_w)
cat("area 缩尾: 修改", w_area$n, "行, 阈值", round(w_area$q, 2), "\n")
cat("total_price_w 缩尾: 修改", w_price$n, "行, 阈值", round(w_price$q, 2), "\n")
d$area           <- w_area$v
d$total_price_w  <- w_price$v
d$unit_price     <- round(d$total_price_w * 10000 / d$area, 1)
cat("缩尾后 area 范围:", range(d$area),
    ", total_price_w 范围:", range(d$total_price_w), "\n\n")

# ---------- 7. 缺失值填补 ----------
cat("== Step 7 缺失值填补 ==\n")

# 7.1 built_year: 小区中位数 -> 区域中位数 -> 全局中位数
fill_year <- function(x) {
  m <- median(x, na.rm = TRUE)
  ifelse(is.na(x), m, x)
}
n_before <- sum(is.na(d$built_year))
d$built_year <- ave(d$built_year, d$community, FUN = function(x) {
  if (all(is.na(x))) x else fill_year(x)
})
cat("built_year 小区级填补后缺失:", sum(is.na(d$built_year)), "\n")
d$built_year <- ave(d$built_year, d$district, FUN = function(x) {
  if (all(is.na(x))) x else fill_year(x)
})
cat("built_year 区域级填补后缺失:", sum(is.na(d$built_year)), "\n")
d$built_year <- fill_year(d$built_year)
cat("built_year 全局填补后缺失:", sum(is.na(d$built_year)),
    "(共填补", n_before, "行)\n")

# 7.2 south_facing: 区域众数 -> 全局众数（朝南）
mode_val <- function(x) {
  tb <- sort(table(x), decreasing = TRUE)
  names(tb)[1]
}
n_before_s <- sum(is.na(d$south_facing))
d$south_facing <- ave(d$south_facing, d$district, FUN = function(x) {
  if (all(is.na(x))) x else ifelse(is.na(x), mode_val(x), x)
})
cat("south_facing 区域级填补后缺失:", sum(is.na(d$south_facing)), "\n")
d$south_facing <- ifelse(is.na(d$south_facing), mode_val(d$south_facing), d$south_facing)
d$south_facing <- as.logical(d$south_facing)
cat("south_facing 全局填补后缺失:", sum(is.na(d$south_facing)),
    "(共填补", n_before_s, "行)\n")

# 7.3 房龄: 以数据采集参考年为基准
ref_year <- max(d$built_year, na.rm = TRUE)
ref_year <- max(ref_year, 2017)  # 数据集发布年份下限
d$building_age <- ref_year - d$built_year
cat("房龄基准年:", ref_year, ", building_age 范围:", range(d$building_age), "\n")
d$building_age[d$building_age < 0] <- 0
cat("建筑年代异常(负房龄)行数已归零:", sum(d$building_age == 0 & d$built_year > ref_year), "\n\n")

# ---------- 8. 变量筛选与整理 ----------
cat("== Step 8 变量整理 ==\n")
d$district <- factor(d$district)
d$floor_zone <- factor(d$floor_zone, levels = c("低", "中", "高"))

keep <- c("community", "district", "layout", "bedrooms", "living_rooms",
          "area", "floor_zone", "total_floors", "south_facing",
          "built_year", "building_age", "total_price_w", "unit_price",
          "orientation")
d_out <- d[keep]
cat("输出变量:", paste(names(d_out), collapse = ", "), "\n")
cat("最终维度:", nrow(d_out), "x", ncol(d_out), "\n")
cat("最终缺失数:\n"); print(sapply(d_out, function(x) sum(is.na(x))))
cat("区域分布:\n"); print(sort(table(d_out$district), decreasing = TRUE))

# ---------- 9. 落盘 ----------
write.csv(d_out, outcsv, fileEncoding = "UTF-8", row.names = FALSE)
cat("\n已写出:", outcsv, "(", file.info(outcsv)$size, "bytes )\n")
sink()
cat("PREPROCESS_DONE\n")
