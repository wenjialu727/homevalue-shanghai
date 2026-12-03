# 应用层验收脚本（testServer 级别）
# 覆盖: 已知小区 / 不在列表+浦东 / 不在列表+静安 / 边界值
library(shiny)

app_dir <- "C:/Users/wenji/Desktop/统计分析与建模/期末项目-上海二手房置业决策/app"
setwd(app_dir)
app <- shinyAppFile("app.R")

pass <- 0L; fail <- 0L
check <- function(label, expr) {
  r <- tryCatch(expr, error = function(e) structure(list(msg = conditionMessage(e)), class = "err"))
  if (inherits(r, "err")) { cat("[FAIL]", label, "->", r$msg, "\n"); fail <<- fail + 1L }
  else { cat("[OK]  ", label, "->", r, "\n"); pass <<- pass + 1L }
}

testServer(app, {
  # 1. 已知小区（>=5 套，含 rel_area 路径）
  session$setInputs(app_community = "奥林匹克花园", app_area = 90, app_bed = 2,
                    app_liv = 1, app_zone = "中", app_south = TRUE,
                    app_age = 15, app_floors = 18, app_go = 1)
  check("已知小区 概率", round(app_result()$prob, 4))
  check("已知小区 主估价", round(app_result()$price, 1))
  check("已知小区 模型口径", app_result()$model_main)
  check("已知小区 折价率", paste0(round(app_result()$discount * 100, 2), "%"))
  check("已知小区 参照面积", round(app_result()$a_ref, 1))
  check("估值卡片渲染", length(output$app_value_boxes) > 0)
  check("评级卡片渲染", length(output$app_rating) > 0)

  # 2. 不在列表 + 浦东（退化为区域参照）
  session$setInputs(app_community = "__other__", app_district = "浦东",
                    app_go = 2)
  check("未知小区 概率", round(app_result()$prob, 4))
  check("未知小区 主估价", round(app_result()$price, 1))
  check("未知小区 已切 M1", grepl("M1", app_result()$model_main))
  check("未知小区 M1=M3兜底估算", isTRUE(all.equal(app_result()$price, app_result()$m1)))
  check("未知小区 参照面积", round(app_result()$a_ref, 1))

  # 3. 不在列表 + 静安（无分类评级分支）
  session$setInputs(app_district = "静安", app_go = 3)
  check("静安 评级不可用", is.na(app_result()$prob))
  check("静安 评级卡片渲染", length(output$app_rating) > 0)

  # 4. 边界: 30㎡ / 105 年 / 低区
  session$setInputs(app_district = "松江", app_area = 30, app_age = 100,
                    app_zone = "低", app_floors = 6, app_go = 4)
  check("边界值 主估价", round(app_result()$price, 1))
  check("边界值 区间", paste(round(app_result()$lo, 1), round(app_result()$hi, 1)))

  # 5. 指标表读取（新模型，从落盘文件核对）
  check("分类指标行数", nrow(read.csv(file.path(app_dir, "..", "results", "metrics_cls.csv"))))
  check("回归指标行数", nrow(read.csv(file.path(app_dir, "..", "results", "metrics_reg.csv"))))
  check("C1 系数含rel_area", "rel_area" %in% read.csv(file.path(app_dir, "..", "results", "coef_cls_c1.csv"))$Variable)
})

cat(sprintf("\nRESULT pass=%d fail=%d\n", pass, fail))
