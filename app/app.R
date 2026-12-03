# ============================================================
# 上海二手房置业决策系统 —— Shiny 原型系统
# 运行: shiny::runApp("app")
# 依赖: data/processed/housing_clean.csv, results/*.rds, results/*.csv
# ============================================================

suppressPackageStartupMessages({
  library(shiny); library(bslib); library(DT); library(plotly)
  library(ggplot2); library(dplyr)
})

# 注意: bslib 0.12.0 的 sidebar() 不填充 open 默认值会导致
# "argument is of length zero" 渲染错误，两处 sidebar 均显式传 open 参数规避。

# ---------- 全局数据加载 ----------
d <- read.csv(file.path("..", "data", "processed", "housing_clean.csv"),
              fileEncoding = "UTF-8", stringsAsFactors = FALSE)
d$district   <- factor(d$district)
d$floor_zone <- factor(d$floor_zone)
d$log_area   <- log(d$area)

mods        <- readRDS(file.path("..", "results", "models.rds"))
coef_reg    <- read.csv(file.path("..", "results", "coef_reg_m1.csv"))
coef_cls    <- read.csv(file.path("..", "results", "coef_cls_c1.csv"))
metrics_reg <- read.csv(file.path("..", "results", "metrics_reg.csv"))
metrics_cls <- read.csv(file.path("..", "results", "metrics_cls.csv"))
comm_med    <- read.csv(file.path("..", "results", "community_medians.csv"))

cls_districts <- mods$c1$xlevels$district
d_sample <- d %>% slice_sample(n = 3000)
c1_thr   <- mods$c1_threshold

# ---------- 主题 ----------
app_theme <- bs_theme(
  version = 5, bootswatch = "flatly",
  primary = "#2C5F8A"
)

# ---------- UI ----------
ui <- page_navbar(
  title = "上海二手房置业决策系统",
  theme = app_theme,
  window_title = "上海二手房置业决策系统",

  nav_panel("项目概览",
    layout_columns(
      value_box("挂牌样本", paste0(format(nrow(d), big.mark = ","), " 套"), showcase = bsicons::bs_icon("house"),
                theme = "primary"),
      value_box("覆盖区域", paste0(length(levels(d$district)), " 个行政区"), showcase = bsicons::bs_icon("geo-alt"),
                theme = "info"),
      value_box("单价中位数", paste0(format(round(median(d$unit_price)), big.mark = ","), " 元/㎡"), showcase = bsicons::bs_icon("currency-yen"),
                theme = "success"),
      value_box("总价中位数", paste0(median(d$total_price_w), " 万元"), showcase = bsicons::bs_icon("wallet2"),
                theme = "warning")
    ),
    card(
      card_header("项目说明"),
      markdown("
**上海二手房置业决策系统** 是《统计分析与建模》期末项目的原型系统，基于链家上海 26,131 套挂牌房源数据构建。

- **回归模型**：以多元线性回归（课程基准）为起点，扩展多项式回归与混合效应模型（小区随机截距），预测房源挂牌总价；
- **分类模型**：以逻辑回归（课程基准）为起点，扩展 LDA 与朴素贝叶斯，识别「低于本小区行情」的高性价比房源；
- **应用场景**：在「置业决策」页输入房源特征，系统实时给出估价区间与高性价比评级，辅助购房决策。

数据来源：和鲸《链家二手房数据集》（小鲸, 2017），GitLab 镜像（Apache-2.0）。
      ")
    )
  ),

  nav_panel("数据可视化",
    layout_sidebar(
      sidebar(
        selectInput("eda_district", "区域筛选",
                    choices = c("全部", levels(d$district)), selected = "全部"),
        selectInput("eda_var", "分析变量",
                    choices = c("挂牌单价" = "unit_price", "挂牌总价（万元）" = "total_price_w",
                                "建筑面积（㎡）" = "area", "房龄（年）" = "building_age"),
                    selected = "unit_price"),
        checkboxInput("eda_log", "对单价/总价取对数", value = FALSE),
        open = list(desktop = "open", mobile = "always"),
        width = 280
      ),
      card(card_header("分布与区域对比"), plotlyOutput("eda_hist", height = "340px")),
      card(card_header("楼层区间 × 朝向 对比"), plotlyOutput("eda_box", height = "340px")),
      card(card_header("面积-总价 关系（随机抽样 3,000 套）"),
           plotlyOutput("eda_scatter", height = "400px"))
    )
  ),

  nav_panel("数据预处理",
    layout_columns(
      value_box("原始样本", "28,201 套", showcase = bsicons::bs_icon("database")),
      value_box("去重删除", "-2,049 套", showcase = bsicons::bs_icon("filter")),
      value_box("小样本区域剔除", "-21 套", showcase = bsicons::bs_icon("slash-circle")),
      value_box("建模样本", "26,131 套", showcase = bsicons::bs_icon("check2-circle"), theme = "success")
    ),
    card(
      card_header("预处理步骤流水账"),
      DT::dataTableOutput("prep_table")
    ),
    card(
      card_header("缺失值与异常值处理说明"),
      markdown("
- **朝向缺失 1,355 条**：以区域众数填补（上海市场南向占优，众数为「朝南」）；
- **建筑时间缺失 6,216 条**：先以同小区中位数填补（同一小区建筑年代一致），再以区域中位数、全局中位数兜底；
- **面积 / 总价异常值**：1% 与 99% 分位缩尾，分别修正 524 / 458 条，消除 1,832㎡ 等极端挂牌对模型的影响；
- **楼层字段**：解析「低区/6层」与「地上N层」两种格式，缺失降至 0；
- **单价一致性**：全部 28,201 条单价与总价/面积完全一致（偏差均 <2%），按总价/面积重算保证口径统一。
      ")
    )
  ),

  nav_panel("回归建模",
    card(
      card_header("模型方案"),
      markdown("
以 **M1 多元线性回归**（课程 s9）为基准，扩展：
- **M2 多项式回归**（课程 s11）：加入 log(面积)² 与房龄² 项；
- **M3 混合效应模型**（课程 s11）：在固定效应基础上加入**小区随机截距**，吸收地段品质、学区、物业等未观测的小区层因素。

目标变量为 log(挂牌总价)，70/30 划分训练/测试集。
      ")
    ),
    card(card_header("测试集指标对比"), DT::dataTableOutput("reg_metrics")),
    card(card_header("模型对比：测试集 RMSE（万元）"),
         tags$img(src = "12_reg_model_compare.png", width = "100%")),
    card(card_header("M1 回归诊断四图"),
         tags$img(src = "11_reg_diag.png", width = "100%")),
    card(card_header("M1 标准化系数（数值变量已标准化）"),
         tags$img(src = "13_std_coef.png", width = "100%")),
    card(card_header("M1 系数表"), DT::dataTableOutput("reg_coef"))
  ),

  nav_panel("分类建模",
    card(
      card_header("模型方案"),
      markdown("
分类目标（ADR-0004）：房源单价是否**低于同小区中位数单价**（即「高性价比」）。仅保留小区内挂牌量 ≥ 15 套的样本以保证基准稳定，共 6,128 套，正类占比 48.5%。

以 **C1 逻辑回归**（课程 s10）为基准，扩展 **C2 LDA**（判别分析）与 **C3 朴素贝叶斯**（衔接课程 s12）。70/30 划分训练/测试集，阈值为各自 ROC 的 Youden 最优点。
      ")
    ),
    card(card_header("ROC 曲线（测试集）"),
         tags$img(src = "14_roc.png", width = "100%")),
    card(card_header("分类指标对比"), DT::dataTableOutput("cls_metrics")),
    card(card_header("C1 逻辑回归系数与优势比 OR"), DT::dataTableOutput("cls_coef")),
    card(
      card_header("特征工程优化结论"),
      markdown("
尝试加入 log(面积)²、房龄²、卧室密度、小区挂牌量等工程特征后，测试集 AUC 提升不足 0.002（0.6221 → 0.6247），说明剩余不确定性主要来自未观测的房源个体因素（装修品质、楼层细节、景观、业主急售程度等）。这正是统计模型的诚实边界：**可观测特征只能解释有限的价格离散**。
      ")
    )
  ),

  nav_panel("置业决策",
    layout_sidebar(
      sidebar(
        selectInput("app_district", "区域", choices = cls_districts),
        numericInput("app_area", "建筑面积（㎡）", value = 90, min = 30, max = 350, step = 1),
        numericInput("app_bed", "卧室数", value = 2, min = 0, max = 8, step = 1),
        numericInput("app_liv", "客厅数", value = 1, min = 0, max = 4, step = 1),
        radioButtons("app_zone", "楼层区间", choices = c("低", "中", "高"), inline = TRUE),
        radioButtons("app_south", "朝向是否南向", choices = c("是" = TRUE, "否" = FALSE), inline = TRUE),
        numericInput("app_age", "房龄（年）", value = 15, min = 1, max = 105, step = 1),
        numericInput("app_floors", "楼栋总层数", value = 18, min = 1, max = 90, step = 1),
        actionButton("app_go", "生成估价与评级", class = "btn-primary", width = "100%"),
        open = list(desktop = "open", mobile = "always"),
        width = 300
      ),
      card(card_header("估价结果（万元）"),
           uiOutput("app_value_boxes")),
      card(card_header("高性价比评级"),
           uiOutput("app_rating")),
      card(card_header("模型解读"),
           markdown("
- 估价采用 **M3 混合效应模型**（测试集 MAPE 8.9%），同时给出 M1/M2 作对照；对未指定小区的房源，预测使用总体平均截距，区间为 ±1 倍残差标准差（对数尺度）。
- 评级采用 **C1 逻辑回归**：输出「低于本小区行情」的概率，超过 Youden 阈值即判为高性价比。
- 注意：估价基于 2017 年挂牌数据，仅作方法演示，不构成任何置业建议。
      "))
    )
  )
)

# ---------- Server ----------
server <- function(input, output, session) {

  # ---- EDA ----
  eda_data <- reactive({
    dd <- d
    if (input$eda_district != "全部") dd <- dd %>% filter(district == input$eda_district)
    dd
  })

  output$eda_hist <- renderPlotly({
    dd <- eda_data()
    v  <- input$eda_var
    x  <- dd[[v]]
    if (input$eda_log && v %in% c("unit_price", "total_price_w")) x <- log(x)
    gg <- ggplot(data.frame(x = x), aes(x)) +
      geom_histogram(bins = 45, fill = "#2C5F8A", colour = "white", alpha = 0.9) +
      labs(x = input$eda_var, y = "房源数") + theme_minimal(base_size = 12)
    ggplotly(gg) %>% layout(margin = list(t = 20))
  })

  output$eda_box <- renderPlotly({
    dd <- eda_data()
    v  <- input$eda_var
    gg <- ggplot(dd, aes(floor_zone, .data[[v]], fill = floor_zone)) +
      geom_boxplot(outlier.size = 0.5, alpha = 0.85) +
      facet_wrap(~ ifelse(south_facing, "南向", "非南向")) +
      scale_fill_manual(values = c("#2C5F8A", "#B5564A", "#7A9E6D")) +
      labs(x = "楼层区间", y = input$eda_var) +
      theme_minimal(base_size = 12) + theme(legend.position = "none")
    ggplotly(gg) %>% layout(margin = list(t = 20))
  })

  output$eda_scatter <- renderPlotly({
    dd <- eda_data()
    gg <- ggplot(dd %>% slice_sample(n = min(3000, nrow(dd))),
                 aes(area, total_price_w, colour = floor_zone)) +
      geom_point(alpha = 0.45, size = 1) +
      geom_smooth(method = "lm", se = FALSE, colour = "black", linetype = 2, linewidth = 0.6) +
      scale_colour_manual(values = c("#2C5F8A", "#B5564A", "#7A9E6D")) +
      labs(x = "建筑面积（㎡）", y = "挂牌总价（万元）", colour = "楼层区间") +
      theme_minimal(base_size = 12)
    ggplotly(gg) %>% layout(margin = list(t = 20))
  })

  # ---- 预处理 ----
  output$prep_table <- DT::renderDataTable({
    steps <- data.frame(
      步骤 = c("读取原始数据", "重命名与类型检查", "解析户型/楼层/朝向/建筑时间",
               "单价一致性校验", "去重", "剔除小样本区域（崇明、金山）",
               "面积/总价 1%-99% 缩尾", "建筑时间缺失填补", "朝向缺失填补", "落盘清洗数据"),
      处理结果 = c("28,201 行 × 9 列（GBK → UTF-8）",
                    "9 列全部解析成功",
                    "户型 0 失败；楼层 0 失败（含 755 条「地上N层」推导）；朝向映射完成；年份 0 失败",
                    "28,201 条偏差均 <2%，按总价/面积重算单价",
                    "删除 2,049 条完全重复",
                    "删除 21 条（区域效应不可靠估计）",
                    "修正 524 条面积、458 条总价",
                    "小区中位数 → 区域中位数 → 全局中位数，共填 5,799 条",
                    "区域众数 → 全局众数，共填 1,306 条",
                    "26,131 行 × 14 列，零缺失"))
    datatable(steps, options = list(dom = "t", pageLength = 10), rownames = FALSE)
  })

  # ---- 回归 ----
  output$reg_metrics <- DT::renderDataTable({
    m <- metrics_reg %>% mutate(across(where(is.numeric), ~ round(.x, 4)))
    datatable(m, options = list(dom = "t", pageLength = 5), rownames = TRUE)
  })

  output$reg_coef <- DT::renderDataTable({
    datatable(coef_reg %>% mutate(across(where(is.numeric), ~ round(.x, 4))),
              options = list(pageLength = 10, dom = "tp"), rownames = FALSE)
  })

  # ---- 分类 ----
  output$cls_metrics <- DT::renderDataTable({
    datatable(metrics_cls %>% mutate(across(where(is.numeric), ~ round(.x, 4))),
              options = list(dom = "t", pageLength = 5), rownames = FALSE)
  })

  output$cls_coef <- DT::renderDataTable({
    datatable(coef_cls %>% mutate(across(where(is.numeric), ~ round(.x, 4))),
              options = list(pageLength = 10, dom = "tp"), rownames = FALSE)
  })

  # ---- 置业决策 ----
  app_result <- eventReactive(input$app_go, {
    nd <- data.frame(
      community     = "新输入房源",
      log_area      = log(input$app_area),
      bedrooms      = input$app_bed,
      living_rooms  = input$app_liv,
      district      = factor(input$app_district, levels = cls_districts),
      floor_zone    = factor(input$app_zone, levels = c("低", "中", "高")),
      south_facing  = as.logical(input$app_south),
      building_age  = input$app_age,
      total_floors  = input$app_floors
    )
    p_m1 <- exp(predict(mods$m1, newdata = nd))
    p_m2 <- exp(predict(mods$m2, newdata = nd))
    p_m3 <- exp(predict(mods$m3, newdata = nd, allow.new.levels = TRUE))
    prob <- as.numeric(predict(mods$c1, newdata = nd, type = "response"))
    list(m1 = p_m1, m2 = p_m2, m3 = p_m3, prob = prob,
         unit = p_m3 * 10000 / input$app_area)
  }, ignoreNULL = TRUE)

  output$app_value_boxes <- renderUI({
    res <- app_result()
    layout_columns(
      value_box("M3 混合效应（推荐）", paste0(round(res$m3), " 万元"),
                paste0("约 ", format(round(res$unit), big.mark = ","), " 元/㎡"),
                showcase = bsicons::bs_icon("graph-up-arrow"), theme = "primary"),
      value_box("M1 线性回归", paste0(round(res$m1), " 万元"), "课程基准模型",
                showcase = bsicons::bs_icon("graph-up")),
      value_box("M2 多项式回归", paste0(round(res$m2), " 万元"), "课程扩展模型",
                showcase = bsicons::bs_icon("graph-up-arrow"), theme = "info")
    )
  })

  output$app_rating <- renderUI({
    res <- app_result()
    is_high <- res$prob >= c1_thr
    card_body(
      layout_columns(
        value_box(
          ifelse(is_high, "高性价比", "市场价水平"),
          sprintf("低于本小区行情概率 %.1f%%", res$prob * 100),
          ifelse(is_high,
                 "超过 Youden 阈值，建议关注该房源",
                 "未超过 Youden 阈值，按市场价判断"),
          showcase = bsicons::bs_icon(ifelse(is_high, "check2-circle", "dash-circle")),
          theme_color = ifelse(is_high, "success", "warning")
        ),
        value_box("判定阈值", sprintf("%.3f", c1_thr),
                  "C1 逻辑回归 Youden 最优点",
                  showcase = bsicons::bs_icon("sliders"))
      )
    )
  })
}

shinyApp(ui, server)

