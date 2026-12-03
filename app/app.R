# ============================================================
# 上海二手房置业决策系统 —— Shiny 原型系统
# 运行: shiny::runApp("app")
# 依赖: data/processed/housing_clean.csv, results/*.rds, results/*.csv
# ============================================================

suppressPackageStartupMessages({
  library(shiny); library(bslib); library(DT); library(plotly)
  library(ggplot2); library(dplyr)
})

# 注意: bslib 0.12.0 下 page_navbar 默认 fillable = TRUE，会把同一页签内的多个
# card 压缩到等高、图片被裁成窄条；layout_sidebar 的折叠按钮也会被拉成整块图标。
# 因此全站改为文档流布局（fillable = FALSE），页签内用纯 card + layout_columns。

# ---------- 全局数据加载 ----------
d <- read.csv(file.path("..", "data", "processed", "housing_clean.csv"),
              fileEncoding = "UTF-8", stringsAsFactors = FALSE)
d$district   <- factor(d$district)
d$floor_zone <- factor(d$floor_zone, levels = c("低", "中", "高"))
d$log_area   <- log(d$area)

# 变量显示名（数字可视化页坐标轴用）
var_label <- c(unit_price = "挂牌单价（元/㎡）",
               total_price_w = "挂牌总价（万元）",
               area = "建筑面积（㎡）",
               building_age = "房龄（年）")

mods        <- readRDS(file.path("..", "results", "models.rds"))
coef_reg    <- read.csv(file.path("..", "results", "coef_reg_m1.csv"))
coef_cls    <- read.csv(file.path("..", "results", "coef_cls_c1.csv"))
metrics_reg <- read.csv(file.path("..", "results", "metrics_reg.csv"))
if (names(metrics_reg)[1] != "Model") names(metrics_reg)[1] <- "Model"
metrics_cls <- read.csv(file.path("..", "results", "metrics_cls.csv"))
comm_med    <- read.csv(file.path("..", "results", "community_medians.csv"))

# 稳健性验证结果（由 code/04_validation.R 产出，缺失时页面降级为不显示）
cv_reg <- if (file.exists(file.path("..", "results", "cv_regression.csv")))
  read.csv(file.path("..", "results", "cv_regression.csv")) else NULL
cv_cls <- if (file.exists(file.path("..", "results", "cv_classification.csv")))
  read.csv(file.path("..", "results", "cv_classification.csv")) else NULL

# 系数表格式化：保留 3 位有效数字，p 值用科学计数（避免整列显示 0）
fmt_coef <- function(df) {
  num_cols <- names(df)[vapply(df, is.numeric, logical(1))]
  num_cols <- setdiff(num_cols, "p值")
  df <- df %>% mutate(across(all_of(num_cols), ~ signif(.x, 3)))
  if ("p值" %in% names(df)) {
    p <- df$p值
    df$p值 <- ifelse(is.na(p), NA_character_,
                     ifelse(p < 1e-15, "<1e-15",
                            formatC(p, format = "g", digits = 3)))
  }
  df
}

cls_districts <- mods$c1$xlevels$district
c1_thr   <- mods$c1_threshold

# 可选小区：仅保留挂牌量 >= 5 套的小区（基准中位数才具参考性），按挂牌量降序
comm_stat <- d %>%
  group_by(community) %>%
  summarise(n_comm = n(), med_unit = median(unit_price), .groups = "drop") %>%
  arrange(desc(n_comm))
comm_opt <- comm_stat %>% filter(n_comm >= 5)
comm_choices <- setNames(
  c(comm_opt$community, "__other__"),
  c(sprintf("%s（%d 套）", comm_opt$community, comm_opt$n_comm), "不在列表中（仅按区域估算）")
)
comm_median <- setNames(comm_stat$med_unit, comm_stat$community)
district_median <- d %>%
  group_by(district) %>%
  summarise(m = median(unit_price), n = n(), .groups = "drop")

# 面积参照：应用层按「输入面积 / 参照中位面积」实时算 rel_area，与训练口径对齐
area_comm    <- setNames(comm_med$med_area, comm_med$community)
area_dist_df <- d %>% group_by(district) %>%
  summarise(a = median(area), .groups = "drop")
area_dist    <- setNames(area_dist_df$a, area_dist_df$district)
area_global  <- median(d$area)
disc_bias    <- if (is.null(mods$discount_bias)) 0 else mods$discount_bias

# 混合模型残差标准差与小区层标准差（对数尺度），用于近似预测区间
vc_m3    <- lme4::VarCorr(mods$m3)
m3_sigma <- as.numeric(attr(vc_m3, "sc"))
m3_tau   <- as.numeric(vc_m3$community)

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
  fillable = FALSE,
  header = tags$style(HTML(
    "/* DT 的 htmlwidget 在 html-fill-container 里会被 flex-basis:400px 撑成固定高度，
       短表下方会留大片空白；这里改成随内容自适应 */
     .datatables.html-widget { height: auto !important; flex: 0 0 auto !important; }
     .datatables.html-widget .dataTables_wrapper { height: auto !important; }")),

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
    card(
      card_header("筛选条件"),
      layout_columns(
        col_widths = c(4, 4, 4),
        selectInput("eda_district", "区域筛选",
                    choices = c("全部", levels(d$district)), selected = "全部"),
        selectInput("eda_var", "分析变量",
                    choices = c("挂牌单价" = "unit_price", "挂牌总价（万元）" = "total_price_w",
                                "建筑面积（㎡）" = "area", "房龄（年）" = "building_age"),
                    selected = "unit_price"),
        checkboxInput("eda_log", "对单价/总价取对数", value = FALSE)
      )
    ),
    card(card_header("分布与区域对比（横轴截取 1%–99% 分位）"), plotlyOutput("eda_hist", height = "340px")),
    card(card_header("楼层区间 × 朝向 对比（纵轴截取 0.5%–99.5% 分位）"), plotlyOutput("eda_box", height = "340px")),
    card(card_header("面积-总价 关系（抽样 3,000 套；总价 2,500 万处为缩尾上界，故呈水平线）"),
         plotlyOutput("eda_scatter", height = "420px"))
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
- **朝向缺失**：原始 1,355 条，去重后剩 1,301 条，以区域众数填补（上海市场南向占优，众数为「朝南」）；
- **建筑时间缺失**：原始 6,216 条，去重后剩 5,797 条，先以同小区中位数填补（同一小区建筑年代一致），再以区域中位数、全局中位数兜底；
- **面积 / 总价异常值**：1% 与 99% 分位缩尾，分别修正 524 / 496 条，消除 1,832㎡ 等极端挂牌对模型的影响；
- **楼层字段**：解析「低区/6层」与「地上N层」两种格式，缺失降至 0；
- **单价字段**：单价即「总价/面积」的取整派生值，28,201 条偏差恒为 0；这属字段恒等关系，不是独立信息，因此建模只使用总价，避免同一信息重复进入模型。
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
    card(
      card_header("5 折交叉验证：结论是不是一次划分的运气"),
      markdown("
把 26,131 套按同一随机种子重做 5 折，每折 80% 训练 / 20% 测试，测试折互不重叠，最后把 5 折的样本外预测合并成 pooled 指标。

- **排序稳定**：5 折中每一折都是 M3 < N3 < M2 ≈ M1，没有一折翻转；
- **量级稳定**：M3 各折 RMSE 落在 101.9–114.8 万（标准差 4.8），与单次 70/30 的 106.6 万几乎相同；
- **风险点**：M3 有 10.2% 的测试行属于「训练折里没见过的小区」，只能退回总体截距预测，这是折间波动的主要来源。
      "),
      DT::dataTableOutput("reg_cv"),
      tags$img(src = "17_cv_rmse.png", width = "100%")
    ),
    card(
      card_header("缩尾敏感性：把被截断的样本剔掉会怎样"),
      markdown("
1%–99% 缩尾把 388 行（1.5%）的上端截平，其中 141 行面积与总价同时被截。剔除这些行后重拟合：

- M3 测试集 RMSE 从 106.6 万降到 92.2 万，M1 从 164.8 万降到 141.2 万——但两组的平均总价也从 568 万降到 544 万，说明降幅主要来自**去掉高价大户型这个难预测的尾巴**，不是模型变好；
- MAPE 只从 8.91% 动到 8.77%（M3）、16.68% 到 16.37%（M1），相对误差口径几乎不受影响；
- 结论：缩尾影响的是误差的**量级**，不影响模型之间的排序与相对精度判断。
      ")
    ),
    card(
      card_header("与朴素基线的对照（无模型规则）"),
      tags$img(src = "16_baseline_compare.png", width = "100%"),
      markdown("
- 「小区中位单价 × 面积」这条不需要任何模型的规则，测试集 **RMSE 112.6 万**，优于 M1 的 164.8 万，仅比 M3 的 106.6 万差 5.6%。
- 所以 M3 的价值不是「从零预测价格」，而是**把小区均价按面积、房龄、楼层做微调**。M1/M2 输给一条规则，输在漏掉了最主导的层级——小区。
- 价格方差的 **82%** 在小区之间（ICC 0.8217）。只用「这是哪个小区」这一项，log 总价的解释力已达 89.5%（小区固定效应 R² 0.8949）；面积、房龄、楼层、朝向合计只再加 **8.5 个百分点**。
      ")
    ),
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
分类目标（ADR-0004，阈值已于 2026-12-03 修订）：房源单价是否**低于同小区中位数单价**（即「高性价比」）。保留挂牌量 ≥5 套的小区，共 **17,433 套、1,738 个小区**，正类占比 46.8%。静安因挂牌分散在零星小小区，无可用样本，未进入分类集。

以 **C1 逻辑回归**（课程 s10）为基准，扩展 **C2 LDA**（判别分析）与 **C3 朴素贝叶斯**（衔接课程 s12）。70/30 划分，阈值在**训练集**上取 Youden 最优点，测试集只用于评估。

测试集 **AUC：C1 0.6711、C2 0.6694、C3 0.6368**。C1 的 Brier 为 0.2275，对照「直接猜基准率」0.2488，相对改进 8.6%——比只看 AUC 更能说明概率是否可用。

覆盖限制：分类样本中郊区六区占 48.8%，中心城区样本偏少，评级对郊区大盘更可靠；可观测特征对「小区内相对价格」的解释力本身有限，这是任务性质决定的，不是模型缺陷。
      ")
    ),
    card(card_header("ROC 曲线（测试集）"),
         tags$img(src = "14_roc.png", width = "100%")),
    card(card_header("分类指标对比"), DT::dataTableOutput("cls_metrics")),
    card(
      card_header("5 折交叉验证：分类结论的稳定性"),
      markdown("
分类集（17,433 套）同样做 5 折；每折的「小区中位面积」只用该折训练部分计算，避免折间信息泄漏。

- 5 折 AUC 均值：C1 0.6695（sd 0.011）、C2 0.6664（sd 0.011）、C3 0.6293（sd 0.009），与单次 70/30 的 0.6711 / 0.6694 / 0.6368 基本重合；
- 合并样本外预测的 pooled AUC：C1 0.6693、C2 0.6661、C3 0.6288，排序不变；
- 需诚实说明：AUC 的折间波动约 ±0.011，C1 与 C2 的差距（0.003）落在这个范围之内，**二者优劣并不显著**，只能说都明显优于朴素贝叶斯。
      "),
      DT::dataTableOutput("cls_cv"),
      tags$img(src = "18_cv_auc.png", width = "100%")
    ),
    card(card_header("C1 逻辑回归系数与优势比 OR"), DT::dataTableOutput("cls_coef")),
    card(
      card_header("关键特征：小区内相对面积 rel_area"),
      markdown("
标签是「本小区内的相对价格」，但最初的八特征集里没有任何「小区内的相对尺度」。补上 **rel_area = 本房面积 / 本小区中位面积**（只用面积与小区身份，不含价格，已核对无泄漏），测试集 AUC 的逐步变化：

- 基准八特征：0.6234
- 加 log(面积)²：0.6230
- 加 log(面积)² 与房龄²：0.6244
- 加卧室密度与小区挂牌量：0.6240
- **加 rel_area：0.6711**

三个常规工程特征的增益都在 0.001 量级，rel_area 单项 **+0.0477**。它与 log(面积) 的调整 GVIF 只有 1.16，不构成共线性问题。

两个必须说明的标签局限：
- **标签与「户型大」重合**：正类平均面积 102.6㎡、负类 89.6㎡，仅用面积一个变量 AUC 就有 0.5895，接近八特征模型；
- **贴着中位数的样本是噪声**：剔除偏离中位数 ±2% / ±5% 的样本后，AUC 升到 0.7149 / 0.7408。0.67 的 AUC 有相当部分受标签噪声限制，而非模型能力。
      ")
    )
  ),

  nav_panel("置业决策",
    card(
      card_header("房源输入"),
      layout_columns(
        col_widths = c(7, 5),
        selectizeInput("app_community", "选择小区（可输入名称搜索）",
                       choices = comm_choices, selected = comm_opt$community[1],
                       options = list(placeholder = "输入小区名，如「中远两湾城」",
                                      maxOptions = 2000)),
        numericInput("app_area", "建筑面积（㎡）", value = 90, min = 30, max = 350, step = 1)
      ),
      conditionalPanel(
        condition = "input.app_community == '__other__'",
        selectInput("app_district", "区域（仅未指定小区时生效）", choices = levels(d$district))
      ),
      layout_columns(
        col_widths = c(4, 4, 4),
        numericInput("app_bed", "卧室数", value = 2, min = 0, max = 8, step = 1),
        numericInput("app_liv", "客厅数", value = 1, min = 0, max = 4, step = 1),
        radioButtons("app_zone", "楼层区间", choices = c("低", "中", "高"), inline = TRUE),
        radioButtons("app_south", "朝向是否南向", choices = c("是" = TRUE, "否" = FALSE), inline = TRUE),
        numericInput("app_age", "房龄（年）", value = 15, min = 1, max = 105, step = 1),
        numericInput("app_floors", "楼栋总层数", value = 18, min = 1, max = 90, step = 1)
      ),
      actionButton("app_go", "生成估价与评级", class = "btn-primary")
    ),
    card(card_header("估价结果（万元）"),
         uiOutput("app_value_boxes")),
    card(card_header("性价比评级"),
         uiOutput("app_rating")),
    card(card_header("模型解读"),
         markdown("
- 选定小区后，估价采用 **M3 混合效应模型**：小区随机截距生效，相当于把该小区的挂牌水平作为先验，测试集 MAPE 8.9%。
- 选择「不在列表中」时，M3 没有随机截距，只剩总体截距加区域固定效应；实测该口径 RMSE 175.9 万，反而差于 M1 的 159.8 万（约高 10%），因此系统自动切换为 M1 估价，并采用 M1 的 80% 区间（实测覆盖 81.7%）。整体 RMSE 由 106.6 万降到 103.5 万。
- 评级采用 **C1 逻辑回归**，关键变量是「小区内相对面积」；测试集 AUC 0.6711。同一小区里面积越大，单价越可能低于中位——这是户型结构效应，不等于房子划算。
- 折价率：已知小区按测试集均值校准（原始偏置约 -0.4%），使「持平」显示为 0%；未登记小区改用区域中位单价比较，不做小区级校准。
- 预测区间按残差方差解析计算，条件于所选小区；不代表成交价，也不构成置业建议。
- 数据为 2017 年挂牌价，与当前市场存在时间差，仅作方法演示。
      "))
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
    use_log <- input$eda_log && v %in% c("unit_price", "total_price_w")
    if (use_log) x <- log(x)
    xr <- unname(quantile(x, c(0.01, 0.99)))
    gg <- ggplot(data.frame(x = x), aes(x)) +
      geom_histogram(bins = 45, fill = "#2C5F8A", colour = "white", alpha = 0.9) +
      coord_cartesian(xlim = xr) +
      labs(x = if (use_log) paste0("log(", var_label[[v]], ")") else var_label[[v]],
           y = "房源数") +
      theme_minimal(base_size = 12)
    ggplotly(gg) %>% layout(margin = list(t = 20))
  })

  output$eda_box <- renderPlotly({
    dd <- eda_data()
    v  <- input$eda_var
    dd$face <- factor(ifelse(dd$south_facing, "南向", "非南向"),
                      levels = c("南向", "非南向"))
    yr <- unname(quantile(dd[[v]], c(0.005, 0.995)))
    gg <- ggplot(dd, aes(floor_zone, .data[[v]], fill = floor_zone)) +
      geom_boxplot(outlier.size = 0.35, alpha = 0.85) +
      facet_wrap(~ face) +
      coord_cartesian(ylim = yr) +
      scale_fill_manual(values = c(低 = "#2C5F8A", 中 = "#B5564A", 高 = "#7A9E6D")) +
      labs(x = "楼层区间", y = var_label[[v]]) +
      theme_minimal(base_size = 12) +
      theme(legend.position = "none")
    ggplotly(gg) %>% layout(margin = list(t = 20))
  })

  output$eda_scatter <- renderPlotly({
    dd <- eda_data()
    gg <- ggplot(dd %>% slice_sample(n = min(3000, nrow(dd))),
                 aes(area, total_price_w, colour = floor_zone)) +
      geom_point(alpha = 0.45, size = 1) +
      geom_smooth(method = "lm", se = FALSE, colour = "black", linetype = 2, linewidth = 0.6) +
      scale_colour_manual(values = c(低 = "#2C5F8A", 中 = "#B5564A", 高 = "#7A9E6D")) +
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
                    "修正 524 条面积、496 条总价",
                    "小区中位数 → 区域中位数 → 全局中位数，共填 5,797 条",
                    "区域众数 → 全局众数，共填 1,301 条",
                    "26,131 行 × 14 列，零缺失"))
    datatable(steps, options = list(dom = "t", pageLength = 10, ordering = FALSE),
              rownames = FALSE)
  })

  # ---- 回归 ----
  output$reg_metrics <- DT::renderDataTable({
    m <- metrics_reg %>% mutate(across(where(is.numeric), ~ round(.x, 4)))
    datatable(m, options = list(dom = "t", pageLength = 6), rownames = FALSE)
  })

  output$reg_cv <- DT::renderDataTable({
    if (is.null(cv_reg))
      return(datatable(data.frame(提示 = "尚未生成 results/cv_regression.csv，请先运行 code/04_validation.R"),
                       rownames = FALSE, options = list(dom = "t")))
    m <- cv_reg %>%
      transmute(Model,
                `RMSE 均值` = round(RMSE_mean, 1),
                `RMSE 标准差` = round(RMSE_sd, 1),
                `RMSE 合并` = round(RMSE_pooled, 1),
                `MAPE 均值(%)` = round(MAPE_mean, 2),
                `MAPE 标准差` = round(MAPE_sd, 2))
    datatable(m, rownames = FALSE, options = list(dom = "t", pageLength = 6))
  })

  output$reg_coef <- DT::renderDataTable({
    datatable(fmt_coef(coef_reg),
              options = list(pageLength = 10, dom = "tp"), rownames = FALSE)
  })

  output$cls_cv <- DT::renderDataTable({
    if (is.null(cv_cls))
      return(datatable(data.frame(提示 = "尚未生成 results/cv_classification.csv，请先运行 code/04_validation.R"),
                       rownames = FALSE, options = list(dom = "t")))
    m <- cv_cls %>%
      transmute(Model,
                `AUC 均值` = round(AUC_mean, 4),
                `AUC 标准差` = round(AUC_sd, 4),
                `AUC 合并` = round(AUC_pooled, 4))
    datatable(m, rownames = FALSE, options = list(dom = "t", pageLength = 6))
  })

  # ---- 分类 ----
  output$cls_metrics <- DT::renderDataTable({
    datatable(metrics_cls %>% mutate(across(where(is.numeric), ~ round(.x, 4))),
              options = list(dom = "t", pageLength = 5), rownames = FALSE)
  })

  output$cls_coef <- DT::renderDataTable({
    datatable(fmt_coef(coef_cls),
              options = list(pageLength = 10, dom = "tp"), rownames = FALSE)
  })

  # ---- 置业决策 ----
  app_result <- eventReactive(input$app_go, {
    req(input$app_area, input$app_bed, input$app_liv, input$app_age, input$app_floors)
    validate(need(input$app_area >= 20 && input$app_age >= 0,
                  "请输入合理的建筑面积（≥20㎡）与房龄"))

    is_other <- identical(input$app_community, "__other__")
    if (!is_other) {
      district_val <- as.character(d$district[match(input$app_community, d$community)])
      comm_val     <- input$app_community
      bench        <- unname(comm_median[input$app_community])
      bench_n      <- comm_stat$n_comm[match(input$app_community, comm_stat$community)]
      bench_label  <- "该小区中位挂牌单价"
    } else {
      district_val <- input$app_district
      comm_val     <- "新输入房源"
      dm           <- district_median %>% filter(district == district_val)
      bench        <- dm$m; bench_n <- dm$n
      bench_label  <- "该区域中位挂牌单价"
    }

    # 面积参照：所选小区 -> 该区域 -> 全局，逐级回退（与训练时的 rel_area 口径一致）
    a_ref <- if (!is_other) unname(area_comm[input$app_community]) else NA_real_
    if (is.na(a_ref)) a_ref <- unname(area_dist[district_val])
    if (is.na(a_ref)) a_ref <- area_global

    base <- data.frame(
      community     = comm_val,
      log_area      = log(input$app_area),
      bedrooms      = input$app_bed,
      living_rooms  = input$app_liv,
      floor_zone    = factor(input$app_zone, levels = c("低", "中", "高")),
      south_facing  = as.logical(input$app_south),
      building_age  = input$app_age,
      total_floors  = input$app_floors,
      rel_area      = input$app_area / a_ref,
      stringsAsFactors = FALSE
    )
    nd_reg <- base
    nd_reg$district <- factor(district_val, levels = mods$district_levels)

    # 分类模型只见过有足够样本的区域（静安缺席），需单独判断
    cls_ok <- district_val %in% mods$c1$xlevels$district
    nd_cls <- base
    if (cls_ok) nd_cls$district <- factor(district_val, levels = mods$c1$xlevels$district)

    fit_m1 <- predict(mods$m1, newdata = nd_reg, interval = "prediction", level = 0.8)
    fit_m2 <- predict(mods$m2, newdata = nd_reg, interval = "prediction", level = 0.8)

    # M3 固定效应口径（未登记小区时没有随机截距可用）
    p_m3_fix <- as.numeric(exp(predict(mods$m3, newdata = nd_reg, allow.new.levels = TRUE)))
    sd_pred  <- if (is_other) sqrt(m3_sigma^2 + m3_tau) else m3_sigma
    z80      <- qnorm(0.9)
    pi_m3    <- p_m3_fix * exp(c(-1, 1) * z80 * sd_pred)

    # 未登记小区：M3 只剩固定效应，实测 RMSE 175.9 万，差于 M1 的 159.8 万（约 +10%），
    # 主估价切换为 M1，区间用 M1 的 80% 预测区间（未登记段实测覆盖 81.7%）
    if (is_other) {
      price      <- as.numeric(exp(fit_m1[1, "fit"]))
      pi_use     <- c(as.numeric(exp(fit_m1[1, "lwr"])), as.numeric(exp(fit_m1[1, "upr"])))
      model_main <- "M1 线性回归（兜底）"
      disc_cal   <- 0   # disc_bias 按 M3 口径校准，M1 口径不适用
    } else {
      price      <- p_m3_fix
      pi_use     <- pi_m3
      model_main <- "M3 混合效应（推荐）"
      disc_cal   <- disc_bias
    }

    prob <- if (cls_ok) as.numeric(predict(mods$c1, newdata = nd_cls, type = "response")) else NA_real_

    unit_pred <- price * 10000 / input$app_area
    list(m1 = as.numeric(exp(fit_m1[1, "fit"])),
         m1_lo = as.numeric(exp(fit_m1[1, "lwr"])), m1_hi = as.numeric(exp(fit_m1[1, "upr"])),
         m2 = as.numeric(exp(fit_m2[1, "fit"])),
         price = price, lo = pi_use[1], hi = pi_use[2],
         model_main = model_main,
         m3_ref = p_m3_fix, m3_ref_lo = pi_m3[1], m3_ref_hi = pi_m3[2],
         prob = prob, cls_ok = cls_ok,
         unit = unit_pred, bench = bench, bench_n = bench_n,
         bench_label = bench_label, is_other = is_other,
         district = district_val, community = comm_val,
         a_ref = a_ref,
         # 折价率零点校准：测试集上 M3 预测单价系统性略高于小区中位单价，
         # 原始折价率均值 disc_bias，减去该值后「持平」才显示为 0%
         discount = (bench - unit_pred) / bench - disc_cal)
  }, ignoreNULL = TRUE)

  output$app_value_boxes <- renderUI({
    if (is.null(input$app_go) || input$app_go == 0)
      return(card_body(p(class = "text-muted", "设置好房源参数后，点击「生成估价与评级」。")))
    res <- app_result()
    tag <- if (res$is_other) "未登记小区：M3 无随机截距，已切换 M1 兜底" else sprintf("小区随机截距生效 · %s", res$community)
    third_title <- if (res$is_other) "M3 仅固定效应 / M2" else "M1 / M2 对照"
    third_val   <- if (res$is_other) {
      paste0(round(res$m3_ref), " / ", round(res$m2), " 万元")
    } else {
      paste0(round(res$m1), " / ", round(res$m2), " 万元")
    }
    third_sub   <- if (res$is_other) "M3 无随机截距，实测误差高约 10%" else "课程基准 / 扩展模型"
    layout_columns(
      value_box(res$model_main,
                paste0(round(res$price), " 万元"),
                paste0("80% 区间 ", round(res$lo), "–", round(res$hi), " 万"),
                showcase = bsicons::bs_icon("graph-up-arrow"), theme = "primary"),
      value_box("单位单价", paste0(format(round(res$unit), big.mark = ","), " 元/㎡"),
                tag, showcase = bsicons::bs_icon("currency-yen")),
      value_box(third_title, third_val,
                third_sub, showcase = bsicons::bs_icon("bar-chart"))
    )
  })

  output$app_rating <- renderUI({
    if (is.null(input$app_go) || input$app_go == 0)
      return(card_body(p(class = "text-muted", "生成估价后，这里会给出「高性价比 / 市场价水平」评级与判定概率。")))
    res <- app_result()
    if (!res$cls_ok) {
      return(card_body(
        value_box("该区域暂无性价比评级",
                  "分类样本未覆盖此处",
                  "静安等区域的挂牌分散在极小小区，未进入分类训练集，只提供回归估价",
                  showcase = bsicons::bs_icon("info-circle"), theme = "secondary"),
        p(sprintf("%s：%s 元/㎡（%d 套样本）", res$bench_label,
                  format(round(res$bench), big.mark = ","), res$bench_n))
      ))
    }
    is_high <- res$prob >= c1_thr
    disc_txt <- if (res$discount >= 0) {
      sprintf("低于基准 %.1f%%", res$discount * 100)
    } else {
      sprintf("高于基准 %.1f%%", -res$discount * 100)
    }
    card_body(
      layout_columns(
        value_box(
          ifelse(is_high, "高性价比", "市场价水平"),
          disc_txt,
          sprintf("C1 判定概率 %.1f%%（阈值 %.3f）", res$prob * 100, c1_thr),
          showcase = bsicons::bs_icon(ifelse(is_high, "check2-circle", "dash-circle")),
          theme = ifelse(is_high, "success", "warning")
        ),
        value_box(res$bench_label,
                  paste0(format(round(res$bench), big.mark = ","), " 元/㎡"),
                  sprintf("%d 套挂牌的中位数，作为本房源比较基准", res$bench_n),
                  showcase = bsicons::bs_icon("rulers"))
      ),
      p(class = "text-muted small",
        sprintf("该房源面积 %.0f㎡，为参照中位面积（%.0f㎡）的 %.2f 倍；这个「小区内相对面积」是 C1 的关键解释变量。",
                input$app_area, res$a_ref, input$app_area / res$a_ref)),
      if (res$is_other) {
        p(class = "text-muted small",
          "折价率按区域中位单价比较，未做小区级校准（原校准量按 M3 口径估计，与 M1 口径相差约 ±0.5%）；判定概率来自 C1 逻辑回归，仅作参考。")
      } else {
        p(class = "text-muted small",
          "折价率已按测试集均值校准（原始偏置约 -0.4%，即模型预测单价系统性略高于小区中位单价）；判定概率来自 C1 逻辑回归，两者口径不同，仅作交叉参考。")
      },
      if (res$is_other) p(class = "text-warning small",
        "未指定小区：基准已改用区域中位数，C1 的「同小区」假设不成立，此处评级仅供参考，建议选择具体小区后重算；M3 已切换为 M1 兜底（实测 159.8 万，优于 M3 固定效应 175.9 万）。")
    )
  })
}

shinyApp(ui, server)

