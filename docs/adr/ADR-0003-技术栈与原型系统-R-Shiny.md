# ADR-0003 技术栈与原型系统：R 4.6.1 + Shiny + R Markdown

- 状态：已采纳
- 日期：2026-12-03

## 背景

原型系统的形态（交互式应用 vs 静态报告 vs Python 方案）决定整个开发路径，中期更换成本高。

## 候选方案

1. R + Shiny 交互应用 + R Markdown 报告（课程语言，答辩现场可演示）
2. 纯 R Markdown / HTML 静态报告（成本低，但「原型系统」演示感弱）
3. Python + Streamlit（生态成熟，但偏离课程模型体系，需另建环境）

## 决策

采用方案 1。建模与评估全部用 R：回归用 lm（课程 s9 线性回归）为基准，多项式回归与混合效应模型（课程 s11）为扩展；分类用逻辑回归（课程 s10 GLM）为基准，LDA（MASS）与朴素贝叶斯（e1071，衔接课程 s12 贝叶斯）为扩展；评估用 pROC（AUC/ROC）与自实现指标函数。原型系统用 Shiny（bslib 主题、DT 交互表格、plotly 交互图），报告用 R Markdown 生成。

## 理由

- 评分重点「课程所介绍建模方法的应用」，R 生态与其完全一致；
- Shiny 可在答辩现场演示「输入房源特征 → 输出估价与评级」的完整应用场景；
- 本机已有 R 4.6.1 及核心包（tidyverse、glmnet、MASS、pROC、car、rmarkdown）。

## 后果

- 需补装 shiny、shinythemes、DT、plotly、corrplot、lmerTest；
- Shiny 应用依赖本地运行，答辩演示使用个人电脑。
