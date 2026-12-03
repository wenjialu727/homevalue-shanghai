# -*- coding: utf-8 -*-
"""生成答辩用 PPTX（16:9，深色科技风）。"""
from pathlib import Path
from pptx import Presentation
from pptx.util import Inches, Pt, Emu
from pptx.dml.color import RGBColor
from pptx.enum.text import PP_ALIGN, MSO_ANCHOR
from pptx.enum.shapes import MSO_SHAPE

ROOT = Path(r"C:\Users\wenji\Desktop\统计分析与建模\期末项目-上海二手房置业决策")
FIG = ROOT / "figures"
SHOT = ROOT / "docs" / "screenshots"
OUT = ROOT / "report" / "2451316-统计分析与建模答辩.pptx"

BG = RGBColor(0x0A, 0x11, 0x20)
CARD = RGBColor(0x11, 0x1C, 0x2E)
CARD2 = RGBColor(0x0E, 0x18, 0x28)
ACCENT = RGBColor(0x22, 0xD3, 0xEE)
ACCENT2 = RGBColor(0x60, 0xA5, 0xFA)
TEXT = RGBColor(0xE8, 0xEE, 0xF7)
MUTED = RGBColor(0x8F, 0xA3, 0xBF)
WARN = RGBColor(0xF5, 0x9E, 0x0B)
WHITE = RGBColor(0xFF, 0xFF, 0xFF)
GREEN = RGBColor(0x34, 0xD3, 0x99)

W, H = Inches(13.333), Inches(7.5)
prs = Presentation()
prs.slide_width = W
prs.slide_height = H
BLANK = prs.slide_layouts[6]

CN = "Microsoft YaHei"
MONO = "Consolas"


def slide():
    s = prs.slides.add_slide(BLANK)
    b = s.shapes.add_shape(MSO_SHAPE.RECTANGLE, 0, 0, W, H)
    b.fill.solid()
    b.fill.fore_color.rgb = BG
    b.line.fill.background()
    b.shadow.inherit = False
    return s


def box(s, l, t, w, h, text, size=16, color=TEXT, bold=False, font=CN,
        align=PP_ALIGN.LEFT, anchor=MSO_ANCHOR.TOP, space=6, line=1.25):
    tb = s.shapes.add_textbox(l, t, w, h)
    tf = tb.text_frame
    tf.word_wrap = True
    tf.margin_left = 0
    tf.margin_right = 0
    tf.margin_top = 0
    tf.margin_bottom = 0
    tf.vertical_anchor = anchor
    lines = text.split("\n")
    for i, ln in enumerate(lines):
        p = tf.paragraphs[0] if i == 0 else tf.add_paragraph()
        p.alignment = align
        p.space_after = Pt(space)
        p.line_spacing = line
        r = p.add_run()
        r.text = ln
        r.font.size = Pt(size)
        r.font.bold = bold
        r.font.color.rgb = color
        r.font.name = font
    return tb


def rect(s, l, t, w, h, fill=CARD, line_color=None, radius=False):
    shp = s.shapes.add_shape(MSO_SHAPE.ROUNDED_RECTANGLE if radius else MSO_SHAPE.RECTANGLE, l, t, w, h)
    shp.fill.solid()
    shp.fill.fore_color.rgb = fill
    if line_color is None:
        shp.line.fill.background()
    else:
        shp.line.color.rgb = line_color
        shp.line.width = Pt(1)
    shp.shadow.inherit = False
    if radius:
        shp.adjustments[0] = 0.06
    return shp


def header(s, kicker, title, page=None):
    rect(s, Inches(0.85), Inches(0.5), Inches(0.09), Inches(0.09), ACCENT)
    box(s, Inches(1.08), Inches(0.42), Inches(11), Inches(0.35), kicker, 13, ACCENT, True)
    box(s, Inches(0.85), Inches(0.78), Inches(11.0), Inches(0.85), title, 28, TEXT, True)
    rect(s, Inches(0.85), Inches(1.62), Inches(11.6), Emu(9525 * 2), ACCENT2)
    if page:
        box(s, Inches(11.6), Inches(6.95), Inches(1.0), Inches(0.3), str(page), 13, MUTED, False, MONO, PP_ALIGN.RIGHT)


def kpi(s, l, t, w, value, label, color=ACCENT, note=None, vh=0.85):
    box(s, l, t, w, Inches(vh), value, 40, color, True, MONO)
    box(s, l, t + Inches(vh), w, Inches(0.4), label, 14, MUTED)
    if note:
        box(s, l, t + Inches(vh + 0.42), w, Inches(0.6), note, 13, TEXT)


def pic_card(s, path, l, t, w, h, pad=Inches(0.14)):
    from PIL import Image
    rect(s, l, t, w, h, WHITE)
    iw, ih = Image.open(path).size
    ratio = iw / ih
    iw_av, ih_av = w - pad * 2, h - pad * 2
    if ratio > iw_av / ih_av:
        pw, ph = iw_av, iw_av / ratio
    else:
        ph, pw = ih_av, ih_av * ratio
    px = l + (w - pw) / 2
    py = t + (h - ph) / 2
    s.shapes.add_picture(str(path), int(px), int(py), width=int(pw))


def table(s, l, t, w, headers, rows, col_w, row_h=0.42, fs=14, align_first_left=True):
    nrow, ncol = len(rows) + 1, len(headers)
    shape = s.shapes.add_table(nrow, ncol, l, t, w, Inches(row_h * nrow))
    tbl = shape.table
    tbl.first_row = False
    tbl.horz_banding = False
    for j, cw in enumerate(col_w):
        tbl.columns[j].width = Inches(cw)
    for i in range(nrow):
        tbl.rows[i].height = Inches(row_h)
    for j, htxt in enumerate(headers):
        c = tbl.cell(0, j)
        c.fill.solid()
        c.fill.fore_color.rgb = RGBColor(0x16, 0x4E, 0x63)
        c.margin_left = Inches(0.08)
        c.margin_top = Inches(0.03)
        c.margin_bottom = Inches(0.03)
        c.vertical_anchor = MSO_ANCHOR.MIDDLE
        p = c.text_frame.paragraphs[0]
        p.alignment = PP_ALIGN.LEFT if (j == 0 and align_first_left) else PP_ALIGN.CENTER
        r = p.add_run()
        r.text = htxt
        r.font.size = Pt(fs)
        r.font.bold = True
        r.font.color.rgb = WHITE
        r.font.name = CN
    for i, row in enumerate(rows, start=1):
        for j, val in enumerate(row):
            c = tbl.cell(i, j)
            c.fill.solid()
            c.fill.fore_color.rgb = CARD2 if i % 2 else CARD
            c.margin_left = Inches(0.08)
            c.margin_top = Inches(0.03)
            c.margin_bottom = Inches(0.03)
            c.vertical_anchor = MSO_ANCHOR.MIDDLE
            p = c.text_frame.paragraphs[0]
            p.alignment = PP_ALIGN.LEFT if (j == 0 and align_first_left) else PP_ALIGN.CENTER
            r = p.add_run()
            r.text = str(val)
            r.font.size = Pt(fs)
            r.font.bold = (i == 1 and len(rows) == 3)
            r.font.color.rgb = TEXT
            r.font.name = CN
    return tbl


def notes(s, txt):
    s.notes_slide.notes_text_frame.text = txt


# ================= P1 封面 =================
s = slide()
rect(s, Inches(0), Inches(0), Inches(13.333), Inches(0.06), ACCENT)
rect(s, Inches(0.85), Inches(2.15), Inches(0.1), Inches(2.4), ACCENT)
box(s, Inches(1.2), Inches(1.95), Inches(11), Inches(0.4), "STATISTICAL ANALYSIS & MODELING  /  FINAL PROJECT", 14, ACCENT, True, MONO)
box(s, Inches(1.2), Inches(2.45), Inches(11.2), Inches(1.4), "上海二手房置业决策", 54, TEXT, True)
box(s, Inches(1.2), Inches(3.55), Inches(11.2), Inches(0.6), "混合效应定价与性价比识别", 24, ACCENT2)
box(s, Inches(1.2), Inches(4.55), Inches(11), Inches(0.4), "28,201 条挂牌  ·  26,131 条分析集  ·  6,280 个小区  ·  15 个行政区", 15, MUTED)
rect(s, Inches(1.2), Inches(5.05), Inches(5.2), Emu(9525 * 1), MUTED)
box(s, Inches(1.2), Inches(5.25), Inches(5), Inches(0.9), "闻家陆   2451316\n同济大学 软件学院 网络软件与智能方向", 15, TEXT, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 2)
box(s, Inches(12.0), Inches(6.55), Inches(0.9), Inches(0.3), "2026.12", 14, MUTED, False, MONO, PP_ALIGN.RIGHT)
notes(s, "各位老师好，我是软件学院闻家陆。这个项目用上海二手房挂牌数据做了一套置业决策原型，"
         "重点不是把预测误差压到多低，而是搞清楚三件事：小区信息值多少钱、性价比能不能被分类出来、模型在没见过的小区上还能不能用。"
         "先给结论：0.82 的组内相关、0.671 的 AUC、103.5 万元的部署误差。")

# ================= P2 三个问题 =================
s = slide()
header(s, "01  问题", "一个训练于历史截面的模型，在真实决策中能回答什么", 2)
items = [
    ("解释力", "小区信息到底值多少？", "去掉小区标识，模型还能解释多少价格差异。"),
    ("识别力", "性价比能不能学？", "把“低于同小区中位单价”当作标签，分类的上限在哪里。"),
    ("边界", "没见过的小区还能用吗？", "内插与外推是两种能力，混为一谈会让系统在真实场景里失效。"),
]
x = Inches(0.85)
for i, (tag, q, d) in enumerate(items):
    rect(s, x, Inches(2.1), Inches(3.72), Inches(2.5), CARD, radius=True)
    box(s, x + Inches(0.28), Inches(2.3), Inches(3.2), Inches(0.35), "0%d" % (i + 1), 13, ACCENT, True, MONO)
    box(s, x + Inches(0.28), Inches(2.65), Inches(3.2), Inches(0.5), tag, 20, TEXT, True)
    box(s, x + Inches(0.28), Inches(3.15), Inches(3.2), Inches(0.45), q, 15, ACCENT2, True)
    box(s, x + Inches(0.28), Inches(3.65), Inches(3.15), Inches(0.9), d, 13, MUTED)
    x += Inches(4.0)
box(s, Inches(0.85), Inches(5.0), Inches(11.6), Inches(0.4), "本文的答案", 14, MUTED, True)
vals = [("0.82", "组内相关系数\n小区解释八成方差", ACCENT),
        ("0.671", "分类 AUC\n上限由标签决定", ACCENT2),
        ("103.5", "部署后 RMSE\n内插 106.6 / 外推 192.7", GREEN)]
x = Inches(0.85)
for v, lab, col in vals:
    box(s, x, Inches(5.42), Inches(2.4), Inches(0.7), v, 34, col, True, MONO)
    box(s, x, Inches(6.05), Inches(3.4), Inches(0.9), lab, 13, MUTED, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 2)
    x += Inches(4.0)
notes(s, "整个报告围绕三个问题展开。第一，去掉小区标识，模型还能解释多少；第二，性价比作为一个标签能不能学；"
         "第三，模型遇到训练集里没有的小区还能不能用。右边三个数字是答案，后面逐页展开。")

# ================= P3 数据 =================
s = slide()
header(s, "02  数据", "从 28,201 条原始挂牌到 26,131 条零缺失分析集", 3)
kpi(s, Inches(0.85), Inches(2.0), Inches(2.6), "28,201", "原始挂牌行数", ACCENT, "9 个字段，GBK 编码")
kpi(s, Inches(3.55), Inches(2.0), Inches(2.6), "2,049", "完全重复删除", ACCENT2, "全字段一致才删")
kpi(s, Inches(6.25), Inches(2.0), Inches(2.6), "388", "缩尾影响 1.5%", WARN, "1%/99% 分位，只压端点")
pic_card(s, FIG / "01_price_hist.png", Inches(9.1), Inches(1.95), Inches(3.45), Inches(2.55))
box(s, Inches(9.1), Inches(4.6), Inches(3.45), Inches(0.3), "图 1  挂牌单价分布（缩尾后）", 12, MUTED)
rect(s, Inches(0.85), Inches(5.15), Inches(11.6), Emu(9525 * 1), RGBColor(0x1E, 0x2A, 0x3F))
box(s, Inches(0.85), Inches(5.32), Inches(11.6), Inches(1.5),
    "建筑年份缺失 6,216 条（22.0%），按小区中位→区县中位→全局中位三级填补；朝向缺失 1,355 条，先二值化为“是否朝南”再按区县众数补齐。\n"
    "15 个行政区中静安仅 38 条，其余 14 区在 1,374—1,999 条之间；6,280 个小区的挂牌量中位只有 2 套，小区级估计天然不稳定。",
    14, TEXT, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 10, 1.4)
notes(s, "原始数据两万八千条，九列。去重两千零四十九，剔除崇明金山二十一，面积和总价各按百分之一九十九缩尾，改了一千零二十行，去重后剩 388 行受影响。"
         "建筑年份缺了百分之二十二，用三级回退填补。最需要注意的是静安只有 38 条，小区中位挂牌只有两套，后面所有小区级估计都要考虑这个不稳定。")

# ================= P4 变量与标签 =================
s = slide()
header(s, "03  构造", "两个派生量，一条标签，一个必须排除的字段", 4)
rect(s, Inches(0.85), Inches(2.0), Inches(3.6), Inches(4.2), CARD, radius=True)
box(s, Inches(1.15), Inches(2.25), Inches(3.0), Inches(0.35), "REL_AREA", 13, ACCENT, True, MONO)
box(s, Inches(1.15), Inches(2.62), Inches(3.05), Inches(1.0),
    "面积 / 小区中位面积\n只在训练集内计算，测试集用同一映射", 14, TEXT, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 6, 1.3)
box(s, Inches(1.15), Inches(3.72), Inches(3.05), Inches(0.9), "衡量“这套房在本小区里算大还是小”", 13, MUTED)
box(s, Inches(1.15), Inches(4.75), Inches(3.05), Inches(1.1), "有效，但增益不纯\n安慰剂检验见第 10 页", 13, WARN, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 4)

rect(s, Inches(4.75), Inches(2.0), Inches(3.6), Inches(4.2), CARD, radius=True)
box(s, Inches(5.05), Inches(2.25), Inches(3.0), Inches(0.35), "LABEL", 13, ACCENT2, True, MONO)
box(s, Inches(5.05), Inches(2.62), Inches(3.0), Inches(1.0), "单价低于所在小区中位单价 = 1", 15, TEXT)
box(s, Inches(5.05), Inches(3.2), Inches(3.0), Inches(1.6),
    "17,433 套  ·  1,738 个小区\n正例 46.84%\n覆盖全部房源的 66.7%", 14, MUTED, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 8)
box(s, Inches(5.05), Inches(4.9), Inches(3.0), Inches(1.0), "只保留挂牌 ≥5 套的小区\n否者同小区没有可比样本", 13, MUTED)

rect(s, Inches(8.65), Inches(2.0), Inches(3.8), Inches(4.2), RGBColor(0x1A, 0x14, 0x0E), WARN, radius=True)
box(s, Inches(8.95), Inches(2.25), Inches(3.2), Inches(0.35), "EXCLUDED", 13, WARN, True, MONO)
box(s, Inches(8.95), Inches(2.62), Inches(3.2), Inches(0.5), "unit_price 不入特征", 16, TEXT, True)
box(s, Inches(8.95), Inches(3.2), Inches(3.2), Inches(2.6),
    "单价由总价与面积直接导出，用它预测“是否低于小区中位单价”的 AUC 为 0.985，\n"
    "属于用答案预测答案。\n\n它只用于构造标签与计算折价率。", 13, TEXT, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 10, 1.4)
notes(s, "构造上有三个决定。相对面积是一个小区内位置变量，只在训练集算中位数，测试集套用，避免泄漏。"
         "标签是单价低于小区中位，只保留挂牌五套以上的小区，覆盖三分之二房源。"
         "单价这个字段绝对不能进特征，它单独就能把 AUC 打到 0.985，是典型的标签泄漏。")

# ================= P5 模型 =================
s = slide()
header(s, "04  方法", "三个回归模型：从固定效应到小区随机截距", 5)
rect(s, Inches(0.85), Inches(1.95), Inches(11.6), Inches(1.55), CARD, radius=True)
box(s, Inches(1.1), Inches(2.12), Inches(1.6), Inches(0.35), "M1 / M2", 13, ACCENT, True, MONO)
box(s, Inches(1.1), Inches(2.48), Inches(11.0), Inches(0.9),
    "ln(P) = β0 + Σ βk xk + ε        多项式版本追加 ln(area)² 与 building_age²", 19, TEXT, False, MONO)
box(s, Inches(1.1), Inches(3.05), Inches(11.0), Inches(0.35),
    "8 个房源特征 + 14 个区县哑变量，OLS，房源等权", 13, MUTED)
rect(s, Inches(0.85), Inches(3.65), Inches(11.6), Inches(1.75), CARD, radius=True)
box(s, Inches(1.1), Inches(3.82), Inches(1.6), Inches(0.35), "M3", 13, ACCENT2, True, MONO)
box(s, Inches(1.1), Inches(4.18), Inches(11.0), Inches(0.55),
    "ln(Pij) = β0 + Σ βk xk,ij + ui + εij        ui ~ N(0, τ²)", 19, TEXT, False, MONO)
box(s, Inches(1.1), Inches(4.75), Inches(11.0), Inches(0.55),
    "小区随机截距吸收“小区基准价”，固定效应只描述小区内部相对定价；REML 估方差，ML 算信息准则", 13, MUTED)
kpi(s, Inches(0.85), Inches(5.62), Inches(2.9), "0.8217", "ICC", ACCENT, "82% 的方差在小区之间", 0.72)
kpi(s, Inches(3.9), Inches(5.62), Inches(2.9), "0.0849", "净增量 R²", ACCENT2, "特征在小区之上的贡献", 0.72)
box(s, Inches(6.9), Inches(5.68), Inches(5.6), Inches(1.2),
    "M3 的固定效应是 GLS 且小区等权，M1 是 OLS 且房源等权。\n两者描述的是“典型小区”与“典型房源”，第 12 页会看到这个差别。",
    13, WARN, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 6, 1.35)
notes(s, "回归三个模型。M1 是课程讲的多元线性，M2 加二次项，M3 是小区随机截距。"
         "ICC 零点八二，意味着价格差异八成在小区之间，只有两成在小区内部，这是 M3 唯一的增益来源。"
         "还要强调一个技术细节：M3 的固定效应是广义最小二乘、小区等权，M1 是普通最小二乘、房源等权，两者估计的总体不一样，这个差别在第十二页会变成一个实际问题。")

# ================= P6 回归结果 =================
s = slide()
header(s, "05  结果", "混合效应把误差从 164.8 万元压到 106.6 万元", 6)
table(s, Inches(0.85), Inches(1.95), Inches(4.5),
      ["模型", "RMSE", "MAPE", "R²"],
      [["M1 线性", "164.8", "16.68%", "0.833"],
       ["M2 多项式", "164.0", "16.55%", "0.835"],
       ["M3 混合效应", "106.6", "8.91%", "0.930"]],
      [1.35, 1.05, 1.05, 1.05], 0.55, 14)
box(s, Inches(0.85), Inches(4.2), Inches(4.5), Inches(0.35), "单位：万元；R² 为原始总价尺度", 12, MUTED)
box(s, Inches(0.85), Inches(4.55), Inches(4.5), Inches(1.8),
    "M2 只比 M1 好 0.7 万元，二次项没有抓住主要非线性。\nM3 的 58 万元改进全部来自小区随机截距。",
    14, TEXT, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 10, 1.4)
pic_card(s, FIG / "12_reg_model_compare.png", Inches(5.45), Inches(1.95), Inches(7.0), Inches(4.2))
box(s, Inches(5.45), Inches(6.25), Inches(7.0), Inches(0.3), "图 2  三种回归模型的测试集 RMSE", 12, MUTED)
notes(s, "测试集三成，两万六千里的一千二百二十三条训练、五千二百三十条测试。"
         "M1 误差 164.8 万，M2 164.0，几乎没动；M3 降到 106.6 万，降低百分之三十五。"
         "这个降幅看起来很漂亮，但下一页会看到它其实只比查表好一点点。")

# ================= P7 基线 =================
s = slide()
header(s, "06  对照", "最刺眼的结果：线性回归打不过一条小区中位单价", 7)
pic_card(s, FIG / "16_baseline_compare.png", Inches(0.85), Inches(1.95), Inches(6.3), Inches(4.15))
box(s, Inches(0.85), Inches(6.2), Inches(6.3), Inches(0.3), "图 3  模型与三组朴素基线的 RMSE", 12, MUTED)
rows = [["N1 全局中位", "426.6"], ["N2 区县中位×面积", "176.0"],
        ["N3 小区中位×面积", "112.6"], ["M1 线性", "164.8"], ["M3 混合效应", "106.6"]]
table(s, Inches(7.5), Inches(1.95), Inches(4.9), ["预测方式", "RMSE"], rows, [3.4, 1.5], 0.55, 14)
box(s, Inches(7.5), Inches(5.4), Inches(4.95), Inches(1.4),
    "M1 比 N3 差 46.2 万元（+41%）。\nM3 只比 N3 低 5.6%，五折交叉验证是 5.6%。\n\n能提取的信息已接近字段上限。",
    14, WARN, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 10, 1.4)
notes(s, "这一页是整份报告最重要的减法。N3 就是查表：拿小区中位单价乘面积，不需要任何模型。"
         "线性回归 164.8，比查表的 112.6 还差四十六万；混合效应 106.6，只比查表低百分之五点六。"
         "所以模型的角色不是从零预测价格，而是在小区价格水平上做微调。这个说法比宣称降低百分之三十五诚实得多。")

# ================= P8 诊断 =================
s = slide()
header(s, "07  诊断", "为什么 M3 有效：82% 的方差在小区之间", 8)
vals = [("0.8217", "ICC", ACCENT), ("0.8949", "小区固定效应 R²", ACCENT2), ("0.9798", "M3 训练集 R²", GREEN)]
x = Inches(0.85)
for v, lab, col in vals:
    rect(s, x, Inches(1.95), Inches(3.6), Inches(1.55), CARD, radius=True)
    box(s, x + Inches(0.25), Inches(2.08), Inches(3.1), Inches(0.75), v, 30, col, True, MONO)
    box(s, x + Inches(0.25), Inches(2.83), Inches(3.1), Inches(0.4), lab, 13, MUTED)
    x += Inches(4.0)

rect(s, Inches(0.85), Inches(3.85), Inches(6.4), Inches(2.5), CARD, radius=True)
box(s, Inches(1.1), Inches(4.05), Inches(5.9), Inches(0.35), "固定效应怎么读", 14, ACCENT, True)
box(s, Inches(1.1), Inches(4.42), Inches(5.9), Inches(1.8),
    "ln(area) 系数 0.950，接近 1：总价约等于单价乘面积。\n"
    "朝南 +5.2%，每间客厅 +6.9%，每间卧室 +1.6%。\n"
    "房龄系数为 0（p=0.99）：小区新旧已被随机截距吸收。",
    13, TEXT, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 8, 1.35)

rect(s, Inches(7.5), Inches(3.85), Inches(4.95), Inches(2.5), RGBColor(0x1A, 0x14, 0x0E), WARN, radius=True)
box(s, Inches(7.75), Inches(4.05), Inches(4.4), Inches(0.35), "信息准则的口径陷阱", 14, WARN, True)
box(s, Inches(7.75), Inches(4.42), Inches(4.4), Inches(1.8),
    "AIC(M3, REML) = −18,961\nAIC(M3, ML) = −19,155（差 194）\nM1 用 ML，AIC = −3,884\n\n"
    "REML 与 lm 的 ML 似然不可横比，表内统一改用 ML。", 13, TEXT, False, MONO, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 6, 1.3)
notes(s, "诊断三个数：ICC 0.82，只放小区固定效应 R² 就到 0.895，再加房源特征到 0.98，净增量只有 0.085。"
         "系数读起来很干净，面积弹性接近一，房龄在组内几乎为零，因为小区新旧被随机截距吃掉了。"
         "右边这个坑要专门讲：M3 的 AIC 在 REML 下是负一万八千九百六十一，在 ML 下是负一万九千一百五十五，差 194，跟 lm 的 AIC 不能直接比。")

# ================= P9 分类 =================
s = slide()
header(s, "08  分类", "识别“低于小区中位单价”，AUC 停在 0.671", 9)
table(s, Inches(0.85), Inches(1.95), Inches(5.4),
      ["模型", "AUC", "F1", "Brier"],
      [["C1 逻辑回归", "0.671", "0.614", "0.228"],
       ["C2 线性判别", "0.669", "0.626", "0.228"],
       ["C3 朴素贝叶斯", "0.637", "0.587", "0.244"]],
      [2.3, 1.0, 1.0, 1.0], 0.55, 14)
box(s, Inches(0.85), Inches(4.35), Inches(5.4), Inches(2.3),
    "C1 与 C2 差 0.002，小于五折标准差 0.011，可视为等价。\n"
    "C3 明显落后：特征以连续变量为主，类条件高斯假设不成立。\n\n"
    "混淆矩阵：TP 1,557 / FP 1,091 / FN 871。\n"
    "适合做初筛，不适合直接当购买建议。",
    13, TEXT, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 8, 1.35)
pic_card(s, FIG / "14_roc.png", Inches(6.55), Inches(1.95), Inches(5.9), Inches(3.95))
box(s, Inches(6.55), Inches(6.0), Inches(5.9), Inches(0.3), "图 4  三种分类器的 ROC 曲线", 12, MUTED)
notes(s, "分类用了三个模型，逻辑回归 0.671，LDA 0.669，朴素贝叶斯 0.637。"
         "前两个差 0.002，比五折标准差还小，排序没有统计意义。"
         "精确率 0.588，也就是说被判为便宜的房源里四成并不便宜，所以它在系统里只做初筛，不给购买建议。")

# ================= P10 特征真相 =================
s = slide()
header(s, "09  检验", "0.048 的增益里，有多少是真正的性价比信号", 10)
steps = [("0.623", "八个基础特征", MUTED),
         ("0.624", "+ 二次项 / 密度 / 挂牌量", MUTED),
         ("0.671", "+ rel_area", ACCENT),
         ("0.741", "±5% 死区后", ACCENT2)]
x = Inches(0.85)
for i, (v, lab, col) in enumerate(steps):
    box(s, x, Inches(1.95), Inches(2.7), Inches(0.75), v, 30, col, True, MONO)
    box(s, x, Inches(2.7), Inches(2.7), Inches(0.55), lab, 12, MUTED, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 2)
    if i < 3:
        box(s, x + Inches(2.55), Inches(1.95), Inches(0.4), Inches(0.7), ">", 22, RGBColor(0x33, 0x41, 0x55), True)
    x += Inches(3.0)

rect(s, Inches(0.85), Inches(3.5), Inches(6.3), Inches(2.85), RGBColor(0x1A, 0x14, 0x0E), WARN, radius=True)
box(s, Inches(1.1), Inches(3.7), Inches(5.8), Inches(0.35), "安慰剂检验", 14, WARN, True)
box(s, Inches(1.1), Inches(4.07), Inches(5.8), Inches(2.1),
    "把标签换成“总价低于小区中位总价”：\n"
    "AUC 0.757 → 0.903，增益 0.146。\n\n"
    "面积大的房源总价天然高，rel_area 直接编码了总价位置。\n"
    "所以 0.671 是“面积构成 + 相对单价”的混合信号。",
    13, TEXT, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 8, 1.35)

rect(s, Inches(7.4), Inches(3.5), Inches(5.05), Inches(2.85), CARD, radius=True)
box(s, Inches(7.65), Inches(3.7), Inches(4.6), Inches(0.35), "死区与单变量", 14, ACCENT, True)
box(s, Inches(7.65), Inches(4.07), Inches(4.6), Inches(2.1),
    "±2% 死区：AUC 0.715，正例仍约 0.50\n±5% 死区：AUC 0.741\n\n"
    "面积单变量 AUC 仅 0.589，说明多特征有联合信息，但靠近中位的样本本身噪声极大。",
    13, TEXT, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 8, 1.35)
notes(s, "特征增益只查出一个有效变量：相对面积，从 0.623 到 0.671。"
         "但安慰剂检验很关键：把标签换成总价低于小区中位，增益从 0.048 放大到 0.146，"
         "说明它捕捉的很大一部分是面积构成，不是纯性价比。"
         "死区检验说明靠近中位的样本本身没法分，AUC 的上限由标签定义决定。")

# ================= P11 稳健性 =================
s = slide()
header(s, "10  稳健", "五折交叉验证：排序稳定，但绝对差距不大", 11)
table(s, Inches(0.85), Inches(1.95), Inches(5.6),
      ["模型", "RMSE 均值", "标准差", "合并"],
      [["N3 查表", "113.1", "3.7", "113.1"],
       ["M1 线性", "165.7", "6.6", "165.8"],
       ["M2 多项式", "166.0", "8.0", "166.1"],
       ["M3 混合效应", "106.7", "4.8", "106.8"]],
      [2.1, 1.4, 1.0, 1.1], 0.55, 14)
box(s, Inches(0.85), Inches(4.85), Inches(5.6), Inches(1.6),
    "五折排序恒为 M3 < N3 < M2 ≈ M1，单次划分不是运气。\n"
    "M3 各折在 101.9—114.8 之间，波动主要来自未见小区的回退。\n\n"
    "缩尾剔除 388 行后：M3 106.6 → 92.2，但平均总价 568 → 544，\nMAPE 只从 8.91% 到 8.77%。",
    13, TEXT, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 8, 1.35)
pic_card(s, FIG / "17_cv_rmse.png", Inches(6.75), Inches(1.95), Inches(5.7), Inches(3.9))
box(s, Inches(6.75), Inches(5.95), Inches(5.7), Inches(0.3), "图 5  五折交叉验证 RMSE", 12, MUTED)
notes(s, "五折交叉验证把排序复现了，M3 小于查表、小于多项式、小于线性，五折都一样。"
         "缩尾敏感性要讲清楚：把极值剔掉误差降到九十二万，但平均总价也从五百六十八降到五百四十四，"
         "相对误差只从八点九一到八点七七，是分母变小，不是模型变准。")

# ================= P12 内插外推 =================
s = slide()
header(s, "11  边界", "106.6 是内插能力，192.7 才是外推能力", 12)
table(s, Inches(0.85), Inches(1.95), Inches(7.0),
      ["小区在训练集的挂牌数", "M3", "M1", "差值"],
      [["0（未见，12.1%）", "175.9", "159.8", "+16.1"],
       ["1 套", "104.2", "183.0", "−78.8"],
       ["2—4 套", "101.8", "174.7", "−72.9"],
       ["5—9 套", "83.7", "172.5", "−88.8"],
       ["10 套以上", "85.5", "135.6", "−50.1"]],
      [2.6, 1.4, 1.4, 1.6], 0.55, 14)
box(s, Inches(0.85), Inches(5.4), Inches(7.0), Inches(1.3),
    "只要小区出现过一套，M3 就占优；完全未见的 12.1% 上 M3 系统性低估 31 万元。\n"
    "分组 CV（测试小区全未见）：M3 192.7 vs M1 166.6，差 15.7%。",
    13, WARN, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 8, 1.35)
rect(s, Inches(8.15), Inches(1.95), Inches(4.3), Inches(4.3), CARD, radius=True)
box(s, Inches(8.4), Inches(2.15), Inches(3.8), Inches(0.35), "为什么", 14, ACCENT, True)
box(s, Inches(8.4), Inches(2.52), Inches(3.8), Inches(3.6),
    "ranef 均值 0、sd 0.20，排除整体偏移。\n\n"
    "预测均值：未见小区 M3 537 / M1 560 / 实际 568。\n\n"
    "固定效应是小区等权，描述“典型小区”；测试集未见小区在规模与价位上偏离典型。\n\n"
    "14 个区县中 13 个 M3 更差。", 12, TEXT, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 8, 1.35)
notes(s, "这一页是我最想讲的。按小区分层，只要小区在训练集出现过一套，M3 就明显更好；"
         "完全没见过的百分之十二，M3 反而差百分之十，因为它系统性低估三十一万。"
         "按小区分组做交叉验证，M3 是一百九十二点七，M1 是一百六十六点六。"
         "所以 106.6 是内插，192.7 是外推，报一个不报另一个就是在误导。")

# ================= P13 部署与原型 =================
s = slide()
header(s, "12  落地", "把统计事实变成部署规则：见则 M3，未见则 M1", 13)
pic_card(s, SHOT / "06-decision-seen.png", Inches(0.85), Inches(1.85), Inches(4.6), Inches(3.2))
box(s, Inches(0.85), Inches(5.15), Inches(4.6), Inches(0.55), "已登记小区（奥林匹克花园 90㎡）\nM3：425 万，区间 375—483", 12, TEXT, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 2)
pic_card(s, SHOT / "07-decision-unseen.png", Inches(5.65), Inches(1.85), Inches(4.6), Inches(3.2))
box(s, Inches(5.65), Inches(5.15), Inches(4.6), Inches(0.55), "未登记小区（浦东 90㎡）\nM1：553 万，区间 418—731", 12, TEXT, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 2)
rect(s, Inches(10.45), Inches(1.85), Inches(2.05), Inches(3.2), CARD, radius=True)
box(s, Inches(10.6), Inches(2.0), Inches(1.8), Inches(0.4), "整体 RMSE", 12, MUTED)
box(s, Inches(10.6), Inches(2.35), Inches(1.8), Inches(0.6), "103.5", 26, GREEN, True, MONO)
box(s, Inches(10.6), Inches(2.95), Inches(1.8), Inches(0.4), "106.6 → 103.5", 11, MUTED, False, MONO)
box(s, Inches(10.6), Inches(3.55), Inches(1.8), Inches(1.2), "未见样本仅占\n12.1%，故降幅 2.9%", 11, TEXT)
box(s, Inches(0.85), Inches(5.78), Inches(11.6), Inches(1.1),
    "同一套界面，两条分支：已登记小区给 M3 区间，未登记小区切 M1 并同时展示 M3 固定效应与 M2 供对照。规则写进界面文案与 README，避免把外推当内插用。",
    13, TEXT, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 4, 1.35)
notes(s, "部署规则很简单：训练集里见过的小区用 M3，没见过用 M1。"
         "左图是奥林匹克花园九十平，M3 给四百二十五万，区间三百七十五到四百八十三；"
         "右图是浦东一个没登记的小区，切 M1 给五百五十三万，同时把 M3 固定效应五百二十一、M2 五百四十二列出来对照。"
         "整体误差从一百零六点六降到一百零三点五。")

# ================= P14 结论 =================
s = slide()
header(s, "13  结论", "四条能带走的判断", 14)
cards = [
    ("小区是主轴", "ICC 0.82，小区固定效应单独 R² 0.895。资源应该投在识别小区与补充小区级信息上。", ACCENT),
    ("复杂化收益有限", "M3 相对查表只低 5.6%，M2 相对 M1 只低 0.5%。字段受限时信息已接近上限。", ACCENT2),
    ("识别上限由标签决定", "AUC 0.671 无法靠函数形式提升；死区放宽到 5% 才到 0.741。", GREEN),
    ("内插不等于外推", "106.6 与 192.7 必须同时报，部署要按场景分流。", WARN),
]
x, y = Inches(0.85), Inches(1.9)
for i, (t, d, col) in enumerate(cards):
    if i == 2:
        x, y = Inches(0.85), Inches(3.85)
    rect(s, x, y, Inches(5.6), Inches(1.8), CARD, col, radius=True)
    rect(s, x + Inches(0.3), y + Inches(0.25), Inches(0.07), Inches(0.42), col)
    box(s, x + Inches(0.5), y + Inches(0.2), Inches(4.8), Inches(0.45), t, 18, TEXT, True)
    box(s, x + Inches(0.5), y + Inches(0.78), Inches(4.85), Inches(0.9), d, 13, MUTED, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 4, 1.3)
    x += Inches(6.0)
box(s, Inches(0.85), Inches(5.85), Inches(11.6), Inches(0.9),
    "对置业决策的含义：系统给的不是“最低价”，而是一个可复核的相对位置——这套房在同小区同类房源里处于什么水平、区间多宽、依据是哪几条记录。", 12, TEXT, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.MIDDLE, 4, 1.3)
notes(s, "四条判断。小区是主轴；复杂化收益有限，M3 只比查表好百分之五点六；识别上限由标签决定，放宽死区才到 0.741；内插和外推必须分开报。"
         "对买方的意义是：系统给的是相对位置与区间，不是最低价。")

# ================= P15 局限与改进 =================
s = slide()
header(s, "14  局限", "哪些结论不能外推，下一步往哪里走", 15)
rect(s, Inches(0.85), Inches(1.95), Inches(5.6), Inches(4.3), RGBColor(0x1A, 0x14, 0x0E), WARN, radius=True)
box(s, Inches(1.1), Inches(2.15), Inches(5.1), Inches(0.35), "局限", 14, WARN, True)
box(s, Inches(1.1), Inches(2.55), Inches(5.1), Inches(3.5),
    "2017 年截面：结构可迁移，金额不可直接用\n"
    "建筑年份缺失 22%，三级填补平滑了新老差异\n"
    "缩尾高端低估：>1,500 万段偏置 −7.5%\n"
    "分类只覆盖 66.7% 房源（挂牌 ≥5 套）\n"
    "区间按正态近似，覆盖率略高于名义 80%\n"
    "静安 38 条：系数 0.559，重抽样 sd 0.048", 13, TEXT, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 10, 1.45)
rect(s, Inches(6.6), Inches(1.95), Inches(5.85), Inches(4.3), CARD, ACCENT, radius=True)
box(s, Inches(6.85), Inches(2.15), Inches(5.3), Inches(0.35), "下一步", 14, ACCENT, True)
box(s, Inches(6.85), Inches(2.55), Inches(5.3), Inches(3.5),
    "外部数据是唯一能显著突破的方向：地铁距离、学区、成交价。\n"
    "随机斜率 (1+ln(area)|小区)：RMSE 106.6 → 106.2，机制正确、收益小。\n"
    "楼层 × 总层数交互：F=83.1，AIC 改善 161.8，修正楼层方向异常。\n"
    "分位数回归替代正态近似，直接给区间。",
    13, TEXT, False, CN, PP_ALIGN.LEFT, MSO_ANCHOR.TOP, 8, 1.4)
notes(s, "局限我列了六条，最要紧的是时间截面和缺失率。改进方向里，外部数据是唯一能显著提升的，地铁学区成交价；"
         "模型层面随机斜率和楼层交互都试过，收益很小。这就是为什么我把精力放在交付与审查，而不是继续调模型。")

OUT.parent.mkdir(parents=True, exist_ok=True)
prs.save(str(OUT))
print("saved:", OUT)
print("slides:", len(prs.slides))
