# -*- coding: utf-8 -*-
"""生成《统计分析与建模》期末项目报告 DOCX。"""
from pathlib import Path
from docx import Document
from docx.shared import Pt, Cm, RGBColor
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.enum.table import WD_TABLE_ALIGNMENT
from docx.enum.section import WD_SECTION
from docx.oxml.ns import qn
from docx.oxml import OxmlElement

ROOT = Path(r"C:\Users\wenji\Desktop\统计分析与建模\期末项目-上海二手房置业决策")
FIG = ROOT / "figures"
OUT = ROOT / "report" / "2451316-统计分析与建模期末报告.docx"

BODY = 10.5   # 五号
TITLE_SZ = 18 # 小二
H1 = 12       # 小四
H2 = 10.5
CAP = 9       # 小五


def set_run_font(run, cn="宋体", size=BODY, bold=False, color=None):
    run.font.name = "Times New Roman"
    run.font.size = Pt(size)
    run.font.bold = bold
    rpr = run._element.get_or_add_rPr()
    rf = rpr.find(qn("w:rFonts"))
    if rf is None:
        rf = OxmlElement("w:rFonts")
        rpr.append(rf)
    rf.set(qn("w:eastAsia"), cn)
    rf.set(qn("w:ascii"), "Times New Roman")
    rf.set(qn("w:hAnsi"), "Times New Roman")
    if color is not None:
        run.font.color.rgb = color


def para(text, indent=True, align=WD_ALIGN_PARAGRAPH.JUSTIFY, size=BODY,
         cn="宋体", bold=False, before=0, after=0, line=1.5):
    p = doc.add_paragraph()
    pf = p.paragraph_format
    pf.alignment = align
    pf.line_spacing = line
    pf.space_before = Pt(before)
    pf.space_after = Pt(after)
    pf.first_line_indent = Pt(size * 2) if indent else Pt(0)
    # 处理上标引用 {n}
    buf = ""
    i = 0
    while i < len(text):
        ch = text[i]
        if ch == "{":
            j = text.find("}", i)
            if j > 0:
                if buf:
                    r = p.add_run(buf)
                    set_run_font(r, cn, size, bold)
                    buf = ""
                r = p.add_run("[" + text[i + 1:j] + "]")
                set_run_font(r, cn, size - 1, bold)
                r.font.superscript = True
                i = j + 1
                continue
        buf += ch
        i += 1
    if buf:
        r = p.add_run(buf)
        set_run_font(r, cn, size, bold)
    return p


def heading(text, level=1):
    p = doc.add_paragraph(style="Heading %d" % level)
    r = p.add_run(text)
    if level == 1:
        set_run_font(r, "黑体", H1, True, RGBColor(0, 0, 0))
    else:
        set_run_font(r, "黑体", H2, True, RGBColor(0, 0, 0))
    pf = p.paragraph_format
    pf.alignment = WD_ALIGN_PARAGRAPH.LEFT
    pf.first_line_indent = Pt(0)
    pf.line_spacing = 1.5
    pf.space_before = Pt(12 if level == 1 else 6)
    pf.space_after = Pt(6 if level == 1 else 3)
    pf.keep_with_next = True
    return p


def plain(text, size=CAP, cn="黑体", align=WD_ALIGN_PARAGRAPH.CENTER,
          before=6, after=3, bold=False, line=1.0, indent=False):
    p = doc.add_paragraph()
    pf = p.paragraph_format
    pf.alignment = align
    pf.line_spacing = line
    pf.space_before = Pt(before)
    pf.space_after = Pt(after)
    pf.first_line_indent = Pt(0)
    r = p.add_run(text)
    set_run_font(r, cn, size, bold)
    return p


def _borders(tbl_pr, spec):
    old = tbl_pr.find(qn("w:tblBorders"))
    if old is not None:
        tbl_pr.remove(old)
    b = OxmlElement("w:tblBorders")
    for tag, sz in spec:
        el = OxmlElement("w:" + tag)
        if sz:
            el.set(qn("w:val"), "single")
            el.set(qn("w:sz"), str(sz))
            el.set(qn("w:space"), "0")
            el.set(qn("w:color"), "000000")
        else:
            el.set(qn("w:val"), "none")
            el.set(qn("w:sz"), "0")
            el.set(qn("w:space"), "0")
            el.set(qn("w:color"), "auto")
        b.append(el)
    ref = tbl_pr.find(qn("w:tblW"))
    if ref is not None:
        ref.addnext(b)
    else:
        tbl_pr.insert(0, b)


def table_block(caption, headers, rows, widths=None, note=None):
    plain(caption, size=CAP, cn="黑体", before=8, after=2)
    t = doc.add_table(rows=1 + len(rows), cols=len(headers))
    t.alignment = WD_TABLE_ALIGNMENT.CENTER
    t.autofit = False
    tbl_pr = t._tbl.tblPr
    _borders(tbl_pr, [("top", 8), ("left", 0), ("bottom", 8), ("right", 0),
                      ("insideH", 0), ("insideV", 0)])
    # 表头下 0.5pt 线
    for c in t.rows[0].cells:
        tcpr = c._tc.get_or_add_tcPr()
        tb = OxmlElement("w:tcBorders")
        bot = OxmlElement("w:bottom")
        bot.set(qn("w:val"), "single")
        bot.set(qn("w:sz"), "4")
        bot.set(qn("w:space"), "0")
        bot.set(qn("w:color"), "000000")
        tb.append(bot)
        tcpr.append(tb)
        shd = OxmlElement("w:shd")
        shd.set(qn("w:val"), "clear")
        shd.set(qn("w:color"), "auto")
        shd.set(qn("w:fill"), "F2F2F2")
        tcpr.append(shd)
    data = [headers] + rows
    for i, row in enumerate(data):
        tr = t.rows[i]
        trpr = tr._tr.get_or_add_trPr()
        cs = OxmlElement("w:cantSplit")
        trpr.append(cs)
        if i == 0:
            th = OxmlElement("w:tblHeader")
            trpr.append(th)
        for j, val in enumerate(row):
            cell = tr.cells[j]
            if widths:
                cell.width = Cm(widths[j])
            cp = cell.paragraphs[0]
            cp.paragraph_format.alignment = WD_ALIGN_PARAGRAPH.CENTER if (i == 0 or j == 0) else WD_ALIGN_PARAGRAPH.CENTER
            cp.paragraph_format.line_spacing = 1.0
            cp.paragraph_format.space_before = Pt(2)
            cp.paragraph_format.space_after = Pt(2)
            cp.paragraph_format.first_line_indent = Pt(0)
            r = cp.add_run(str(val))
            set_run_font(r, "宋体", CAP, i == 0)
            cell.vertical_alignment = 1  # center
    if note:
        plain(note, size=CAP, cn="宋体", align=WD_ALIGN_PARAGRAPH.LEFT, before=2, after=8)
    else:
        doc.add_paragraph().paragraph_format.space_after = Pt(6)


def fig_block(name, caption, width=12.5):
    path = FIG / (name + ".png")
    p = doc.add_paragraph()
    p.paragraph_format.alignment = WD_ALIGN_PARAGRAPH.CENTER
    p.paragraph_format.space_before = Pt(6)
    p.paragraph_format.space_after = Pt(2)
    p.paragraph_format.first_line_indent = Pt(0)
    p.paragraph_format.keep_with_next = True
    p.add_run().add_picture(str(path), width=Cm(width))
    plain(caption, size=CAP, cn="黑体", before=0, after=10)


def toc():
    p = doc.add_paragraph()
    p.paragraph_format.first_line_indent = Pt(0)
    r = p.add_run()
    f1 = OxmlElement("w:fldChar"); f1.set(qn("w:fldCharType"), "begin")
    r._r.append(f1)
    r2 = p.add_run()
    ins = OxmlElement("w:instrText"); ins.set(qn("xml:space"), "preserve")
    ins.text = ' TOC \\o "1-2" \\h \\z \\u '
    r2._r.append(ins)
    r3 = p.add_run()
    f2 = OxmlElement("w:fldChar"); f2.set(qn("w:fldCharType"), "separate")
    r3._r.append(f2)
    r4 = p.add_run("目录（打开文档后右键更新域）")
    set_run_font(r4, "宋体", BODY)
    r5 = p.add_run()
    f3 = OxmlElement("w:fldChar"); f3.set(qn("w:fldCharType"), "end")
    r5._r.append(f3)


def page_field(section, start=None):
    section.footer.is_linked_to_previous = False
    fp = section.footer.paragraphs[0]
    fp.paragraph_format.alignment = WD_ALIGN_PARAGRAPH.CENTER
    fp.paragraph_format.first_line_indent = Pt(0)
    r = fp.add_run()
    f1 = OxmlElement("w:fldChar"); f1.set(qn("w:fldCharType"), "begin")
    r._r.append(f1)
    r2 = fp.add_run()
    ins = OxmlElement("w:instrText"); ins.set(qn("xml:space"), "preserve")
    ins.text = " PAGE "
    r2._r.append(ins)
    r3 = fp.add_run()
    f2 = OxmlElement("w:fldChar"); f2.set(qn("w:fldCharType"), "separate")
    r3._r.append(f2)
    r4 = fp.add_run("1")
    set_run_font(r4, "宋体", CAP)
    r5 = fp.add_run()
    f3 = OxmlElement("w:fldChar"); f3.set(qn("w:fldCharType"), "end")
    r5._r.append(f3)
    if start is not None:
        sect = section._sectPr
        pg = OxmlElement("w:pgNumType")
        pg.set(qn("w:start"), str(start))
        cols = sect.find(qn("w:cols"))
        if cols is not None:
            cols.addprevious(pg)
        else:
            sect.append(pg)


def empty_footer(section):
    section.footer.is_linked_to_previous = False
    fp = section.footer.paragraphs[0]
    for r in list(fp.runs):
        r._r.getparent().remove(r._r)


doc = Document()

# 页面
for s in doc.sections:
    s.page_width = Cm(21.0)
    s.page_height = Cm(29.7)
    s.left_margin = Cm(2.5)
    s.right_margin = Cm(2.5)
    s.top_margin = Cm(2.5)
    s.bottom_margin = Cm(2.5)
    s.header_distance = Cm(1.5)
    s.footer_distance = Cm(1.75)

# 样式
st = doc.styles["Normal"]
st.font.name = "Times New Roman"
st.font.size = Pt(BODY)
rpr = st.element.get_or_add_rPr()
rf = rpr.find(qn("w:rFonts"))
if rf is None:
    rf = OxmlElement("w:rFonts")
    rpr.append(rf)
rf.set(qn("w:eastAsia"), "宋体")

for lvl, sz in ((1, H1), (2, H2), (3, H2)):
    hs = doc.styles["Heading %d" % lvl]
    hs.font.name = "Times New Roman"
    hs.font.size = Pt(sz)
    hs.font.bold = True
    hs.font.color.rgb = RGBColor(0, 0, 0)
    hr = hs.element.get_or_add_rPr()
    hf = hr.find(qn("w:rFonts"))
    if hf is None:
        hf = OxmlElement("w:rFonts")
        hr.append(hf)
    hf.set(qn("w:eastAsia"), "黑体")

# 打开时自动更新域
settings = doc.settings.element
upd = OxmlElement("w:updateFields")
upd.set(qn("w:val"), "true")
settings.append(upd)

empty_footer(doc.sections[0])

# ============ 封面 ============
for _ in range(2):
    plain("", size=12, cn="宋体", before=0, after=0)
plain("统计分析与建模", size=14, cn="黑体", before=6, after=30)
plain("上海二手房置业决策", size=TITLE_SZ, cn="黑体", before=0, after=6)
plain("——混合效应定价与性价比识别", size=14, cn="黑体", before=0, after=24)
plain("Housing Decision Support for the Shanghai Resale Market:", size=10.5, cn="宋体", before=0, after=2)
plain("Mixed-Effects Pricing and Value Identification", size=10.5, cn="宋体", before=0, after=40)
plain("闻家陆", size=12, cn="楷体", before=0, after=4)
plain("学号 2451316", size=10.5, cn="宋体", before=0, after=4)
plain("同济大学 软件学院  网络软件与智能方向", size=9, cn="宋体", before=0, after=40)
plain("2026 年 12 月", size=10.5, cn="宋体", before=0, after=0)

# ============ 摘要页 ============
s2 = doc.add_section(WD_SECTION.NEW_PAGE)
empty_footer(s2)
plain("摘  要", size=H1, cn="黑体", before=0, after=12)
abstract = ("本文以上海二手房公开挂牌数据为对象，构建一套从价格预测到性价比识别的置业决策原型。"
            "数据经去重、缺失填补与分位缩尾后保留 26,131 条记录、15 个行政区、14 个字段。"
            "回归部分以课程讲授的多元线性回归为基准，扩展多项式回归与小区随机截距混合效应模型，"
            "并设置三组朴素基线作为“不建模”的对照：测试集均方根误差（RMSE）分别为线性模型 164.8 万元、"
            "多项式模型 164.0 万元、混合效应模型 106.6 万元，对应查表基线（区县与小区中位单价乘面积）为 112.6 万元。"
            "组内相关系数 0.82 说明总价对数方差的八成属于小区之间，这是混合效应模型唯一的实质增益来源，"
            "相对查表基线也仅降低 5.3%。分类部分以“单价低于所在小区中位单价”为标签训练逻辑回归、"
            "线性判别分析与朴素贝叶斯，测试集曲线下面积（AUC）依次为 0.671、0.669、0.637，"
            "引入小区内相对面积特征使 AUC 提升 0.048，但安慰剂检验显示其中一部分判别力来自面积构成而非性价比本身。"
            "五折交叉验证的模型排序与单次划分一致；按小区分组的交叉验证显示混合效应模型在全新小区上 RMSE 为 192.7 万元，"
            "反而劣于线性模型的 166.6 万元，据此把前者定位为小区已知时的内插模型，并在原型系统中对未登记小区切换为线性模型，"
            "整体 RMSE 降至 103.5 万元。报告最后披露缩尾造成的高端低估、分类覆盖不足与区间近似等局限，"
            "并说明提升空间主要取决于外部数据而非模型形式。")
para(abstract, indent=True)
p = doc.add_paragraph()
p.paragraph_format.first_line_indent = Pt(BODY * 2)
p.paragraph_format.line_spacing = 1.5
p.paragraph_format.space_before = Pt(12)
r = p.add_run("关键词：")
set_run_font(r, "黑体", CAP, True)
r = p.add_run("二手房定价；混合效应模型；随机截距；逻辑回归；交叉验证；置业决策")
set_run_font(r, "仿宋", CAP)
p2 = doc.add_paragraph()
p2.paragraph_format.line_spacing = 1.0
p2.paragraph_format.space_before = Pt(18)
p2.paragraph_format.first_line_indent = Pt(0)
r = p2.add_run("Keywords: ")
set_run_font(r, "Times New Roman", CAP, True)
r = p2.add_run("resale housing price; mixed-effects model; random intercept; logistic regression; cross-validation; housing decision")
set_run_font(r, "Times New Roman", CAP)

# ============ 目录 ============
s3 = doc.add_section(WD_SECTION.NEW_PAGE)
empty_footer(s3)
plain("目  录", size=H1, cn="黑体", before=0, after=10, align=WD_ALIGN_PARAGRAPH.CENTER)
toc()

# ============ 正文 ============
s4 = doc.add_section(WD_SECTION.NEW_PAGE)
page_field(s4, start=1)

heading("1  引言", 1)
heading("1.1  研究背景", 2)
para("上海二手房市场的挂牌信息高度透明，成交量与价格长期位居全国前列。买方真正的困难不是缺少房源，"
     "而是信息不可比：同样 500 万元的预算，可以买到内环 60 平方米的老公房，也可以买到外环 110 平方米的新盘，"
     "两者的居住体验与保值能力差异很大。挂牌单价与同小区同类房源的偏离，往往比总价本身更能回答“这套房子贵不贵”。"
     "中介估价依赖从业经验，买方缺少一套可以复核、可以追溯到数据的参照。")
para("从统计建模角度看，房价数据具有明显的层次结构：房源嵌套于小区，小区嵌套于行政区。"
     "同一小区内的房源共享区位、配套与物业服务，价格差异主要来自面积、楼层、朝向与房龄；"
     "小区之间的差异则由区位决定。忽略这种层次结构，把小区当作普通类别变量，会浪费大量可用的组内信息；"
     "而直接对全样本做线性回归，又会把“小区基准价”与“房源相对定价”混在同一个截距里。")
heading("1.2  研究问题", 2)
para("本文围绕三个问题展开。第一，在只使用公开挂牌字段、没有成交价与地铁学区数据的条件下，"
     "房价能被解释到什么程度，小区层面的信息能带来多少增量。第二，把“单价低于同小区同类型房源中位”"
     "定义为一个可学习的标签，分类模型能识别到什么程度，瓶颈在哪里。第三，一个训练于历史截面的模型，"
     "在遇到训练集中从未出现的小区时是否仍然可用，应当如何在系统中安排模型的适用边界。")
heading("1.3  主要工作", 2)
para("（1）建立可复现的数据管道，把 28,201 条原始挂牌整理为 26,131 条、14 个字段的分析集，"
     "每一步清洗规则与影响行数写入日志，保证他人可以逐行复算。", indent=True)
para("（2）以课程讲授的多元线性回归为基准，扩展多项式回归与小区随机截距混合效应模型，"
     "并配置全局中位、区县中位单价、小区中位单价三组朴素基线，避免用复杂模型对比简单模型而夸大改进。")
para("（3）用逻辑回归、线性判别分析与朴素贝叶斯完成性价比分类，并以特征增益、标签死区与安慰剂三重检验"
     "判断增益究竟来自信息还是来自标签构造。")
para("（4）交付可运行的原型系统（Shiny 六页签），在部署层按“小区是否在训练集中出现”切换模型，"
     "把测试集整体 RMSE 从 106.6 万元降到 103.5 万元，并把这一规则写入界面文案与仓库说明。")
heading("1.4  报告结构", 2)
para("第 2 节说明数据来源、清洗流程与变量构造；第 3 节给出评估设计、三类模型的形式与稳健性方案；"
     "第 4 节按描述性分析、回归、诊断、分类、稳健性、分层误差的顺序报告结果；"
     "第 5 节讨论发现、局限与改进方向；第 6 节给出结论。附录提供复现命令、文件清单与过程记录。")

heading("2  数据与预处理", 1)
heading("2.1  数据来源与许可", 2)
para("数据为链家上海二手房公开挂牌数据的 2017 年截面，原始文件 9 个字段、28,201 行、1.7 MB，"
     "以 GBK 编码保存。字段包括小区名、行政区、户型、卧室数、客厅数、建筑面积、楼层区间、总层数、"
     "朝向、建筑年份、挂牌总价与单价。数据集以 Apache-2.0 许可随代码一同公开，报告中的全部数字均可由仓库脚本复算。"
     "项目代码、数据与说明文档已按要求开源，公开仓库地址："
     "https://github.com/wenjialu727/homevalue-shanghai（GitHub 主仓库，含 data、code、docs、report 与视频摘要）。")
para("选用该截面而非更新的数据，原因有二：其一，字段完整、口径统一，适合作为方法演示；其二，"
     "公开镜像的许可清晰，便于课程提交与第三方复核。代价是价格水平停留在 2017 年，这一点在 5.2 节作为首要局限列出。")
heading("2.2  清洗流程", 2)
para("清洗按“先结构、后数值、再缺失”的顺序进行，规则与影响行数见表 1。完全重复的记录直接删除；"
     "崇明与金山仅 21 条，且市场机制与中心城区差异明显，予以剔除；面积与总价按 1% 与 99% 分位缩尾，"
     "只压极端值、不改动中间分布；建筑年份缺失 6,216 条（22.0%），按小区中位、区县中位、全局中位的顺序三级填补，"
     "再换算为以 2017 为基准的房龄；朝向缺失 1,355 条，先转为“是否朝南”的二值变量，再按区县众数补齐。"
     "最终得到 26,131 行、14 列、零缺失的分析集。")
table_block("表 1  数据清洗步骤与影响范围",
            ["步骤", "规则", "影响"],
            [["原始导入", "GBK 解码，9 个字段", "28,201 行"],
             ["去重", "全部字段完全相同的记录", "删除 2,049 行"],
             ["区域筛选", "剔除崇明、金山", "删除 21 行"],
             ["面积缩尾", "1%/99% 分位，31.42—348.02 平方米", "改动 524 行"],
             ["总价缩尾", "1%/99% 分位，122—2,500 万元", "改动 496 行"],
             ["建筑年份填补", "小区中位→区县中位→全局中位", "填补 5,797 行"],
             ["朝向处理", "二值化为是否朝南，区县众数填补", "填补 1,301 行"],
             ["输出", "26,131 行 × 14 列，零缺失", "26,131 行"]],
            widths=[1, 2, 1],
            note="注：缩尾只改动端点值；填补行为按层级回退，无法回退时才使用全局中位。")
para("缩尾的影响需要单独说明。被缩尾的记录共 388 行（占 1.5%），其中面积上界 262 行、总价上界 267 行，"
     "两者重叠 141 行。剔除这些记录后重新估计，混合效应模型的 RMSE 从 106.6 万元降到 92.2 万元，"
     "看起来改善明显，但同期样本平均总价从 568 万元降到 544 万元，MAPE 只从 8.91% 降到 8.77%。"
     "这说明指标的改善主要来自分母变小，而不是模型变准。本文因此保留缩尾后的主结果，"
     "并在 5.2 节说明缩尾在高端造成的方向性偏置。")
heading("2.3  变量构造", 2)
para("进入模型的变量见表 2。多数变量直接来自原始字段，需要说明的是三个派生量。房龄由建筑年份换算，"
     "基准年取 2017，取值范围 1 至 105 年。相对面积 rel_area 定义为房源面积与所在小区中位面积之比，"
     "中位数在训练集内计算并原样应用到测试集，避免测试信息回流。引入它的动机来自分类任务："
     "面积的绝对值与总价强相关，但在同一小区内，“这套房比邻居大多少”才对应总价的相对高低。")
para("挂牌单价 unit_price 不进入任何模型的特征矩阵。单价由总价与面积直接导出，若作为特征会构成标签泄漏，"
     "单独用它预测“是否低于小区中位单价”的 AUC 高达 0.985，属于典型的“用答案预测答案”。"
     "它在本文只有两个用途：构造分类标签，以及计算房源相对小区中位的折价率。")
table_block("表 2  变量定义",
            ["变量", "类型", "说明"],
            [["community", "字符", "小区名，混合效应模型的分组变量"],
             ["district", "因子", "15 个行政区，回归中作固定效应"],
             ["layout", "字符", "户型描述，如“2室1厅”，仅用于描述性分析"],
             ["bedrooms", "整数", "卧室数"],
             ["living_rooms", "整数", "客厅数"],
             ["area", "数值", "建筑面积（平方米），已缩尾"],
             ["floor_zone", "因子", "低、中、高楼层，相对总层数划分"],
             ["total_floors", "整数", "楼栋总层数"],
             ["south_facing", "逻辑", "是否朝南，由原始朝向二值化"],
             ["building_age", "整数", "房龄，2017 减建筑年份"],
             ["total_price_w", "数值", "挂牌总价（万元），已缩尾，回归因变量"],
             ["unit_price", "数值", "挂牌单价（元/平方米），仅用于标签与折价率"],
             ["orientation", "字符", "原始朝向细类，仅用于描述性分析"],
             ["rel_area", "数值", "派生：面积与小区中位面积之比"]],
            widths=[1, 2, 1],
            note="注：rel_area 的小区中位数只在训练集内计算，测试集按训练集映射取值。")
heading("2.4  样本结构", 2)
para("清洗后样本覆盖 15 个行政区。除静安仅 38 条外，其余 14 个区的样本量在 1,374 至 1,999 条之间，"
     "分布相对均衡。小区共 6,280 个，挂牌量中位为 2 套，75% 分位为 5 套，90% 分位为 9 套，"
     "这意味着多数小区只有一两套挂牌，小区层面的估计天然不稳定，后文用收缩估计处理这一问题。"
     "分类任务要求小区内有足够的同类房源可比较，因此限定挂牌不少于 5 套的小区，得到 17,433 条、1,738 个小区，"
     "覆盖全部房源的 66.7%。")

heading("3  方法", 1)
heading("3.1  评估设计", 2)
para("全流程固定随机种子 20261203。回归与分类均按 7:3 划分，训练集 12,203 条、测试集 5,230 条，"
     "划分以房源为单位，同一小区的房源可能同时出现在两侧，这与真实使用场景一致：系统面对的多数是"
     "已有挂牌记录的小区。主指标为回归的 RMSE 与平均绝对百分比误差（MAPE）、分类的 AUC 与 F1。"
     "单次划分存在偶然性，因此另做五折交叉验证复核模型排序，并对关键结论做按小区分组的交叉验证，"
     "专门考察外推能力。")
heading("3.2  回归模型", 2)
para("以总价对数为因变量，可把右偏分布拉回近似对称，系数也可直接读作弹性或半弹性。基准模型 M1 为多元线性回归：")
plain("ln(P) = β0 + Σ βk xk + ε,  ε ~ N(0, σ²)", size=BODY, cn="宋体", align=WD_ALIGN_PARAGRAPH.CENTER,
      before=4, after=4)
para("其中 xk 包括面积对数、卧室数、客厅数、房龄、总层数、是否朝南、楼层区间哑变量与区县哑变量，"
     "以宝山区为参照。M2 在 M1 上加入面积对数的平方与房龄的平方，用于检验非线性。"
     "M3 为小区随机截距模型：")
plain("ln(Pij) = β0 + Σ βk xk,ij + ui + εij,  ui ~ N(0, τ²)", size=BODY, cn="宋体",
      align=WD_ALIGN_PARAGRAPH.CENTER, before=4, after=4)
para("下标 i 表示小区、j 表示小区内房源。ui 是小区自身的价格水平，服从均值为零、方差为 τ² 的正态分布；"
     "固定效应只描述小区内部的相对定价。模型用限制极大似然（REML）估计方差成分，"
     "信息准则另用极大似然（ML）口径计算，两种口径不可混用，这一细节在第 4 节单独说明。"
     "组内相关系数 ICC = τ²/(τ²+σ²) 衡量总方差中属于小区之间的比例，是判断“小区是否有用”的直接统计量。")
para("需要指出 M3 与 M1 的估计目标并不相同。M3 的固定效应由广义最小二乘给出，各小区等权；"
     "M1 由普通最小二乘给出，各房源等权。前者描述“典型小区”，后者描述“典型房源”。"
     "在上海，小区规模差异很大，两种加权方式对应不同的总体，这一区别在 4.6 节的分层检验中直接显形。")
heading("3.3  分类模型", 2)
para("分类标签定义为房源单价低于所在小区中位单价记为 1，否则为 0。正例占 46.84%，类别接近平衡，"
     "无需重采样。特征为面积对数、相对面积、卧室数、客厅数、房龄、总层数、是否朝南、楼层区间与区县哑变量。"
     "C1 为逻辑回归，C2 为线性判别分析，C3 为高斯朴素贝叶斯。三者使用同一特征集与同一划分，"
     "以便把差异归因于判别机制而非特征。C1 的分类阈值在训练集上按约登指数选取为 0.4529，"
     "测试集不参与阈值选择，避免阈值本身被测试集调优。")
heading("3.4  基线与稳健性", 2)
para("朴素基线的作用是给出“不建模能做到什么”。N1 用全局中位总价作常数预测；"
     "N2 用所在区县的中位单价乘以面积；N3 用所在小区的中位单价乘以面积，未见小区回退到区县中位。"
     "N3 等价于“查表”，不需要任何模型，却已包含区县与小区两层信息，是本文最重要的对照。"
     "任何模型若打不过 N3，其增益就只是复杂化带来的错觉。")
para("稳健性检验五项。其一，五折交叉验证，报告各折均值与合并误差，检验排序是否稳定。"
     "其二，缩尾敏感性，剔除被缩尾记录后重估，区分“模型变准”与“分母变小”。"
     "其三，分组交叉验证，按小区划分三折，测试折的小区不出现在训练折，专门测外推。"
     "其四，标签死区，把标签改为“偏离小区中位单价超过 2% 或 5%”才计入，检验阈值附近的噪声。"
     "其五，安慰剂检验，把标签换成“总价低于小区中位总价”，观察相对面积特征的增益是否仍然存在——"
     "若增益放大，说明它捕捉的是面积构成而非性价比。")
heading("3.5  部署规则", 2)
para("原型系统的估价页按小区是否在训练集中出现分流。已登记小区使用 M3，可给出小区水平与随机截距方差构成的区间；"
     "未登记小区使用 M1 的固定效应，并把 M1 的预测区间作为展示区间；两种情况下都同时显示 M3 固定效应与 M2 的结果，"
     "供用户对照。折价率以小区中位单价为基准计算，并按实测均值 −0.42% 做零点校准。"
     "该规则同时写入 README 与界面说明，避免用户把外推结果当作内插结果使用。")

heading("4  结果", 1)
heading("4.1  描述性分析", 2)
para("挂牌单价分布明显右偏，长尾由少数高价房源构成，缩尾后总价均值为 544 万元。面积与总价在双对数坐标下近似线性，"
     "这解释了为何面积对数是最有效的单变量。区县间的价格差异构成第二层结构："
     "以宝山为参照，静安、黄浦、徐汇的对数价格分别高出 0.559、0.520、0.449，奉贤与青浦则低 0.522 与 0.253，"
     "区县哑变量合计贡献了 4,230 个单位的 AIC 改善。")
fig_block("01_price_hist", "图 1  挂牌单价分布（缩尾后）")
fig_block("02_district_box", "图 2  各行政区总价分布")
fig_block("08_corr_matrix", "图 3  主要数值变量相关系数矩阵")
para("相关系数矩阵显示，面积对数与总价对数的相关性最强，房龄与总价的相关性弱且方向不稳定，"
     "总层数与总价几乎不相关。这一结构提示：房源级特征中真正有解释力的只有面积，"
     "其余变量的作用需要在控制小区之后才能显现。")
heading("4.2  回归结果", 2)
para("三种回归模型与三组基线的测试集指标见表 3。以原始尺度衡量，混合效应模型的 RMSE 为 106.6 万元、"
     "MAPE 为 8.91%，多项式模型 164.0 万元、16.55%，线性模型 164.8 万元、16.68%。"
     "对数尺度上三者 R² 分别为 0.9515、0.8711、0.8690。")
table_block("表 3  回归模型与朴素基线的测试集指标",
            ["模型", "规则或特征", "RMSE/万元", "MAE/万元", "MAPE/%", "R²"],
            [["N1", "全局中位总价", "426.56", "263.69", "45.81", "−0.118"],
             ["N2", "区县中位单价 × 面积", "176.02", "103.09", "17.37", "0.810"],
             ["N3", "小区中位单价 × 面积", "112.58", "56.75", "9.46", "0.922"],
             ["M1", "线性回归，8 特征 + 区县", "164.76", "96.88", "16.68", "0.833"],
             ["M2", "M1 + 面积、房龄平方项", "164.01", "96.19", "16.55", "0.835"],
             ["M3", "M1 固定效应 + 小区随机截距", "106.60", "54.44", "8.91", "0.930"]],
            widths=[1, 3, 1.4, 1.4, 1.2, 1],
            note="注：R² 为原始总价尺度，便于与基线比较；对数尺度 R² 见正文。N1 的 R² 为负，说明常数预测劣于样本均值。")
para("表 3 有两个必须正视的结果。第一，线性回归打不过查表基线：M1 的 RMSE 比 N3 高 46.2 万元，"
     "相当于多错 41%。这说明在小样本、强层次的房价数据上，八个房源级特征提供的信息不如"
     "“这个小区大概卖多少钱一平方米”这一条外部信息。第二，M2 相对 M1 几乎无改进，"
     "RMSE 只差 0.7 万元，说明二次项没有抓住主要非线性，瓶颈不在函数形式。"
     "混合效应模型的改进则来自结构：随机截距吸收了小区之间的全部水平差异。")
para("固定效应系数的方向与量级值得逐条解读。面积对数的系数为 0.950，接近 1，符合“总价约等于单价乘面积”的直觉；"
     "客厅数每增加一间带来 6.9% 的价格提升，卧室数为 1.6%，朝南为 5.2%，总层数为 0.4%。"
     "房龄的系数为 3.6×10⁻⁶ 且不显著（p=0.99），这与常识不符，原因在于小区随机截距已吸收了小区的新旧程度，"
     "组内房龄差异本来就小。楼层区间的系数为负：中楼层相对低楼层低 1.9%，高楼层低 4.1%。"
     "这一方向与“高楼层更贵”的常识相反，可能源于低楼层样本中包含低密度住宅，也可能源于高楼层多位于远郊大盘，"
     "本文未做进一步机制检验，将其列入局限。")
fig_block("12_reg_model_compare", "图 4  三种回归模型的误差对比")
fig_block("13_std_coef", "图 5  线性模型标准化系数")
heading("4.3  混合效应诊断", 2)
para("ICC 为 0.8217，即总价对数方差的 82.2% 位于小区之间，只有 17.8% 位于小区内部。"
     "仅用小区固定效应即可解释 0.8949 的方差，加入房源级特征后训练集 R² 达到 0.9798，净增量为 0.0849。"
     "这组数字说明：小区是价格结构的主轴，房源级特征只是主轴上的微调。"
     "换个角度，若抹去小区标识，模型只能解释区县内部约 13% 的差异，这正是 M1 与 M3 差距的来源。")
para("信息准则需要谨慎使用。M3 的 AIC 在 REML 口径下为 −18,961.2，在 ML 口径下为 −19,154.9，相差 193.8；"
     "M1 用 ML 估计，AIC 为 −3,884.1。REML 似然不含固定效应的自由度，与 lm 的 ML 似然不可直接横比。"
     "本文统一改用 ML 口径，并把这一说明写入结果表注。即便计入口径差，M3 与 M1 的 15,270 个单位差距仍远大于 193.8，"
     "结论方向不受影响。")
fig_block("11_reg_diag", "图 6  线性模型残差诊断")
para("残差对拟合值无明显弯曲，说明对数变换已处理主要非线性；正态分位图两端略厚，对应高价房源的少数大残差，"
     "这是缩尾与缺失填补共同作用的结果，而非模型设定错误。")
heading("4.4  分类结果", 2)
para("三种分类器的测试集指标见表 4。逻辑回归的 AUC 为 0.671，线性判别分析为 0.669，朴素贝叶斯为 0.637。"
     "前两者的差为 0.002，小于五折交叉验证的标准差 0.011，可以视为等价；朴素贝叶斯明显落后，"
     "原因是特征以连续变量为主，类条件高斯假设与实际分布不符。")
table_block("表 4  分类模型测试集指标",
            ["模型", "AUC", "阈值", "准确率", "精确率", "召回率", "F1", "Brier"],
            [["C1 逻辑回归", "0.671", "0.4529", "0.6249", "0.5880", "0.6413", "0.6135", "0.2275"],
             ["C2 线性判别", "0.669", "0.4361", "0.6191", "0.5753", "0.6862", "0.6258", "0.2280"],
             ["C3 朴素贝叶斯", "0.637", "0.3995", "0.6010", "0.5649", "0.6116", "0.5873", "0.2436"]],
            widths=[1.6, 0.9, 1, 1, 1, 1, 0.9, 1],
            note="注：阈值为训练集按约登指数选取；Brier 分数越低表示概率校准越好。")
para("逻辑回归的混淆矩阵为：真正例 1,557、假正例 1,091、假负例 871、真负例 1,711。"
     "精确率 0.588 意味着被判为“便宜”的房源中约四成并不便宜，召回率 0.641 意味着真正便宜的房源中有三成六被漏掉。"
     "这一水平适合做初筛，不适合直接作为购买建议。")
para("系数层面，相对面积的胜算比为 8.47，是全部特征中最强的：面积比小区中位大 10%，被判为“单价偏低”的胜算约提高 24%。"
     "面积对数本身的胜算比为 2.29，方向相反——控制小区后，面积越大单价越便宜，这是典型的“大面积折价”。"
     "中楼层的胜算比为 0.654，朝南为 0.834，房龄为 1.011，说明楼层与朝向带来的溢价会降低“便宜”的概率。")
fig_block("14_roc", "图 7  分类模型 ROC 曲线")
para("特征增益实验给出了清晰的排序。以八个基础特征的 AUC 0.623 为起点，加入面积平方项、房龄平方项、"
     "卧室密度或小区挂牌量，提升均不超过 0.001；加入相对面积后升至 0.671，提升 0.048，是唯一有效的特征。"
     "这说明分类的瓶颈不在函数形式，而在“是否提供了小区内的相对位置信息”。")
para("安慰剂检验改变了这一结论的强度。把标签换成“总价低于小区中位总价”，相对面积的增益从 0.048 放大到 0.146，"
     "AUC 从 0.757 升到 0.903。原因很直接：面积大的房源总价天然高，“相对面积”直接编码了总价的相对位置。"
     "因此 0.671 应理解为“面积构成 + 相对单价”的混合信号，不能全部归因于性价比识别。"
     "本文保留该特征，但在系统文案中把结论表述为“相对同小区同类房源的单价偏离”，不做“捡漏”承诺。")
para("标签死区检验进一步刻画了可分性。把偏离不足 2% 的房源排除后，AUC 升至 0.715；放宽到 5% 后升至 0.741，"
     "正例比例基本稳定在 0.47 至 0.50。这说明靠近小区中位的房源本身噪声极大，"
     "模型真正能分辨的是明确偏离的那一部分，AUC 的上限受标签定义制约，而非受模型容量制约。")
heading("4.5  稳健性", 2)
para("五折交叉验证的结果见表 5。混合效应模型的合并 RMSE 为 106.8 万元，查表基线 113.1 万元，"
     "线性与多项式模型 165.8 与 166.1 万元；五折的排序恒为 M3 < N3 < M2 ≈ M1，与单次划分一致。"
     "分类的合并 AUC 为 C1 0.6693、C2 0.6661、C3 0.6288，同样稳定。")
table_block("表 5  五折交叉验证结果",
            ["模型", "RMSE 均值±标准差/万元", "合并 RMSE/万元", "合并 MAPE/%"],
            [["N3 查表基线", "113.07 ± 3.73", "113.12", "9.38"],
             ["M1 线性回归", "165.70 ± 6.62", "165.81", "16.79"],
             ["M2 多项式回归", "165.97 ± 8.04", "166.12", "16.65"],
             ["M3 混合效应", "106.71 ± 4.84", "106.80", "8.71"]],
            widths=[1.6, 2.4, 1.6, 1.4],
            note="注：分类模型合并 AUC 为 C1 0.6693、C2 0.6661、C3 0.6288，各折标准差约 0.011。")
para("这组数字给出了本文最重要的减法结论：混合效应模型相对于“查表”只降低 5.6% 的误差，"
     "而模型复杂度、估计成本与解释难度都显著上升。若目标是快速估价，区县与小区中位单价乘以面积已能拿到九成效果；"
     "混合效应模型的价值在于它能给出小区水平的区间与组内分解，而不是把点预测再压低几个百分点。")
para("缩尾敏感性与分组交叉验证的结果见 2.2 节与 4.6 节。前者的结论是指标改善来自分母收缩，"
     "后者的结论是外推能力明显弱于内插能力，二者都指向同一个判断：这套模型的适用边界比它的精度更值得强调。")
fig_block("16_baseline_compare", "图 8  模型与朴素基线的 RMSE 对比")
fig_block("17_cv_rmse", "图 9  五折交叉验证 RMSE")
fig_block("18_cv_auc", "图 10  五折交叉验证 AUC")
heading("4.6  分层误差与部署", 2)
para("把测试集按“所在小区在训练集的挂牌数”分层，误差结构立刻显形（表 6）。小区完全未见的 12.1% 房源上，"
     "混合效应模型 RMSE 为 175.9 万元，线性模型为 159.8 万元，前者反而差 10.1%；"
     "只要小区在训练集出现过一套，混合效应模型即显著占优：1 套时 104.2 对 183.0，"
     "2 至 4 套时 101.8 对 174.7，5 至 9 套时 83.7 对 172.5，10 套以上时 85.5 对 135.6。")
table_block("表 6  按小区挂牌数分层的测试集 RMSE",
            ["训练集中该小区挂牌数", "M3/万元", "M1/万元", "差值/万元"],
            [["0（未见）", "175.9", "159.8", "+16.1"],
             ["1", "104.2", "183.0", "−78.8"],
             ["2—4", "101.8", "174.7", "−72.9"],
             ["5—9", "83.7", "172.5", "−88.8"],
             ["10 以上", "85.5", "135.6", "−50.1"],
             ["已见合计（87.9%）", "93.1", "165.4", "−72.3"],
             ["整体", "106.6", "164.8", "−58.2"]],
            widths=[2.4, 1.2, 1.2, 1.4],
            note="注：差值为 M3 减 M1，负值表示 M3 更优；未见的 951 条占测试集 12.1%。")
para("机制排查排除了三种解释。随机截距的均值为 0、标准差 0.2007，不存在整体偏移；"
     "已见样本上 M3 的预测均值 563 万元、M1 为 548 万元、实际为 568 万元；"
     "未见样本上 M3 为 537 万元、M1 为 560 万元、实际仍为 568 万元。也就是说，M3 在未见小区上系统性低估约 31 万元（−5.5%），"
     "这与 3.2 节指出的估计目标差异一致：固定效应描述典型小区，而测试集未见小区在规模与价位上偏离典型小区。"
     "按区县分别比较，14 个区县中有 13 个在未见小区上 M3 更差，平均差 +16.4 万元，说明这不是个别区县的偶然。")
para("据此设计部署规则：已见小区用 M3，未见小区用 M1。该规则把整体 RMSE 从 106.6 万元降到 103.5 万元，"
     "降幅 2.9%，小于两个模型在各自优势区间的差距，原因是未见样本只占 12.1%。"
     "分组交叉验证给出了更严格的外推估计：按小区三折划分、测试小区全部未见时，"
     "M3 的三折 RMSE 为 209.6、192.0、176.4，均值 192.7 万元，M1 为 166.6 万元，M3 差 15.7%。"
     "把 106.6 与 192.7 同时报告，比只报前者更接近真实使用条件。")
para("区间覆盖率方面，M3 的名义 80% 区间在已见小区覆盖 79.0%、未见小区 82.8%；"
     "M1 的整体覆盖率 83.4%，未登记段 81.7%。覆盖率略高于名义值，说明区间偏保守，主要因为随机截距方差按正态近似、"
     "未做参数自助法。折价率的均值为 −0.42%、标准差 10.89%，零点校准后系统展示的“低于/高于小区基准”与实际偏离一致。")

heading("5  讨论", 1)
heading("5.1  主要发现", 2)
para("第一，小区是价格结构的主轴。ICC 0.82、小区固定效应单独解释 0.89 的方差，这两个数字决定了建模的资源应该投在哪里。"
     "把预算花在房源级的特征工程上，收益接近于零；把预算花在识别小区、补充小区级外部信息上，收益立竿见影。"
     "查表基线的表现正是这一判断的极端版本：一条“小区中位单价”就打败了八个房源特征。")
para("第二，复杂化的边际收益有限。混合效应模型相对查表只赢 5.6%，多项式模型相对线性只赢 0.5%。"
     "这不是说模型无用，而是说在字段受限的条件下，能提取的信息已经接近上限。"
     "把这一点写进报告，比宣称“RMSE 降低 35%”更诚实，也更有决策价值：若只做快速估价，查表足够；"
     "若要做区间与组内解释，才需要混合效应。")
para("第三，分类天花板由标签定义决定。AUC 0.671 在特征增益试验中已无法通过函数形式提升，"
     "死区试验显示可分性集中在明确偏离的样本上，安慰剂试验显示相对面积的一部分判别力来自面积构成。"
     "三者共同指向：公开字段能识别的“性价比”是有限的，剩下的差异由装修、户型细节、产权状况等未观测因素决定。")
para("第四，内插与外推是两种能力。106.6 万元是内插口径，192.7 万元是外推口径，两者相差 81%。"
     "一个只报告前者的模型会在真实场景中失效，这正是本文在系统中加入分流规则的原因。")
heading("5.2  局限", 2)
para("时间效度。数据为 2017 年截面，绝对价格与当前市场存在系统性差距，本文的结构性结论（小区主导、面积弹性接近 1、"
     "分类上限）可以迁移，具体金额不可直接使用。")
para("缺失与填补。建筑年份缺失 22.0%，三级填补会平滑小区内部的新老差异，这也是房龄系数不显著的原因之一。"
     "朝向只保留“是否朝南”，丢失了东、西、北向的折价信息；实测朝西相对朝南低 8.6%、朝北低 6.5%，"
     "但这两类样本合计仅占 4%，单独建模的收益不足以抵消样本稀疏的代价。")
para("缩尾的双向偏置。缩尾在高端造成低估：总价 1,500 万元以上区间的 MAPE 为 13.9%、比例偏置 −7.5%；"
     "400 万元以下区间则是高估 3.4%；整体比例偏置 +0.7%，方向为高估。"
     "按对数正态回变换的理论偏置应为 +0.49%，实测 +0.70%，差异来自缩尾与填补，量级可接受但不应忽略。"
     "需要澄清的是，这一偏置的方向与常见“回变换低估”的直觉相反，原因是对数尺度上的 smearing 因子为 1.0103，"
     "放大的效应被缩尾抵消后仍略占上风。")
para("覆盖不足。分类只覆盖挂牌不少于 5 套的小区，占全部房源的 66.7%，其余三分之一无法给出判定。"
     "原型系统对这些房源只展示价格，不展示性价比评级，这是有意的功能留白。")
para("区间近似。随机截距模型的标准误未计入参数不确定性，区间覆盖率略高于名义值；"
     "若用于正式决策，应以参数自助法或分位数回归替代正态近似。")
para("小样本区县。静安区仅 38 条，区县系数 0.559，70% 重抽样的标准差为 0.048（相对 ±8.7%），"
     "系数数值不稳定但方向明确。本文保留该区县，不做合并，并在系统中对静安房源加注样本量提示。")
heading("5.3  改进方向", 2)
para("外部数据是唯一能显著突破当前上限的方向。地铁站点距离、学区划分、历史成交价三项，"
     "任一进入模型都可能改变 AUC 的量级，而不是小数点后第三位。成本约一到两天，收益不确定，本文没有做，"
     "原因是课程周期内优先保证交付完整与结论可靠。")
para("模型形式的改进有三条可行路径。其一，随机斜率，允许面积弹性随小区变化：实测把残差标准差从 0.0991 降到 0.0971、"
     "RMSE 从 106.6 降到 106.2 万元，收敛且非奇异，收益小但机制正确。其二，楼层区间与总层数的交互："
     "对线性模型 F 值为 83.1、AIC 改善 161.8、RMSE 从 164.8 降到 163.6 万元，可修正 4.2 节指出的方向异常。"
     "其三，分位数回归或梯度提升的分位数损失，直接给出区间，替代正态近似。")
para("标签层面也值得改进。当前标签以小区中位单价为界，未考虑面积构成；若改为“同小区、同面积段的中位单价”，"
     "可削弱面积构成的干扰，代价是小区内可比样本进一步减少，覆盖会低于 66.7%。这是一个明确的精度与覆盖的权衡，"
     "本文选择覆盖优先。")

heading("6  结论", 1)
para("本文用上海二手房挂牌数据完成了一次完整的统计建模实践，回答了三个问题。在解释力上，"
     "小区层次解释了总价对数方差的 82%，房源级特征只能解释剩余的 18%，八个房源特征的信息量不如一条小区中位单价。"
     "在增量来源上，混合效应模型的全部收益来自随机截距，相对查表基线仅降低 5.6%，多项式扩展与特征工程近乎无效。"
     "在识别上限上，性价比分类的 AUC 为 0.671，受标签定义与未观测因素制约，提升空间取决于外部数据而非模型容量。")
para("工程上，本文把“内插优于外推”这一统计事实转化为可执行的部署规则：已登记小区用混合效应模型，"
     "未登记小区切换线性模型，整体误差降至 103.5 万元；同时把 106.6 与 192.7 两个口径同时披露，"
     "避免把内插精度当作通用精度。对置业决策而言，这套系统提供的不是“最低价”，而是可复核的相对位置："
     "这套房在同小区同类房源中处于什么水平，区间有多宽，依据是哪几条记录。")

heading("参考文献", 1)
refs = [
    "Bates D, Mächler M, Bolker B, Walker S. Fitting linear mixed-effects models using lme4[J]. "
    "Journal of Statistical Software, 2015, 67(1): 1-48.",
    "Pinheiro J C, Bates D M. Mixed-Effects Models in S and S-PLUS[M]. New York: Springer, 2000.",
    "Hastie T, Tibshirani R, Friedman J. The Elements of Statistical Learning: Data Mining, Inference, "
    "and Prediction[M]. 2nd ed. New York: Springer, 2009.",
    "Hanley J A, McNeil B J. The meaning and use of the area under a receiver operating characteristic "
    "(ROC) curve[J]. Radiology, 1982, 143(1): 29-36.",
    "Efron B, Tibshirani R J. An Introduction to the Bootstrap[M]. New York: Chapman & Hall, 1993.",
]
for i, t in enumerate(refs, 1):
    p = doc.add_paragraph()
    pf = p.paragraph_format
    pf.alignment = WD_ALIGN_PARAGRAPH.JUSTIFY
    pf.line_spacing = 1.0
    pf.space_before = Pt(0)
    pf.space_after = Pt(3)
    pf.left_indent = Pt(CAP * 2)
    pf.first_line_indent = Pt(-CAP * 2)
    r = p.add_run("[%d] " % i)
    set_run_font(r, "宋体", CAP)
    r = p.add_run(t)
    set_run_font(r, "宋体", CAP)

heading("附录 A  复现说明与文件清单", 1)
para("项目开源仓库：https://github.com/wenjialu727/homevalue-shanghai，"
     "数据、代码、说明文档与视频摘要均公开于该仓库（Apache-2.0 数据许可随 NOTICE 文件声明）。")
para("运行环境为 R 4.6.1，依赖包包括 readr、dplyr、ggplot2、lme4、pROC、MASS、shiny 与 bslib。"
     "在仓库根目录依次执行以下命令即可复现全部结果，随机种子固定为 20261203。")
for cmd in ["Rscript code/01_preprocess.R", "Rscript code/02_eda.R", "Rscript code/03_modeling.R",
            "Rscript code/04_validation.R", "Rscript code/05_diagnostics.R",
            "Rscript code/05b_unseen_check.R", "Rscript code/test_app.R"]:
    p = doc.add_paragraph()
    pf = p.paragraph_format
    pf.line_spacing = 1.0
    pf.space_before = Pt(0)
    pf.space_after = Pt(2)
    pf.left_indent = Pt(BODY * 2)
    r = p.add_run(cmd)
    set_run_font(r, "Consolas", 9)
para("主要产物：data/processed/housing_clean.csv（分析集）、data/processed/preprocess_log.txt（清洗日志）、"
     "results/models.rds（六个模型对象与阈值）、results/metrics_reg.csv 与 metrics_cls.csv（主指标）、"
     "results/cv_regression.csv 与 cv_classification.csv（交叉验证）、results/model_diagnostics.csv（诊断量）、"
     "results/review_diagnostics.csv（审查用诊断）、figures/01—18*.png（图件）。"
     "原型系统用 Rscript run_app.R 启动，默认监听 127.0.0.1:8787。")
heading("附录 B  AI 工具使用说明", 1)
para("本项目使用 AI 助手辅助完成三项工作：代码编写与调试、结果审查、文档与界面文案整理。"
     "使用边界如下：所有统计数字由 R 脚本产出并写入 results/，AI 不参与任何数值的生成或修改；"
     "AI 提出的每一处修改都需通过脚本重跑或断言测试验证后才进入仓库。")
para("审查过程共四轮，记录保存在 docs/ 下的三份 REVIEW 文档与七份 ADR。"
     "审查发现并修复的主要问题包括：应用页曾把小区名写死导致误差从 32.8 万元放大到 86.9 万元；"
     "信息准则混用 REML 与 ML 口径；三处硬编码绝对路径；分类阈值曾在测试集上调优的隐患；"
     "以及未登记小区被错误套用混合效应模型。每一处修复都有对应的断言、截图或复算记录，"
     "修复前后的指标对比写入审查文档第七节。")
heading("附录 C  项目过程记录", 1)
para("项目由一人完成，按阶段推进，每阶段结束即提交并留存证据。阶段划分如下："
     "数据获取与清洗（管道脚本、清洗日志）；描述性分析与图件（18 张图）；建模与验证（六个模型、交叉验证、"
     "缩尾与死区敏感性）；原型系统（六页签界面、19 条断言测试）；四轮审查与修复（三份审查文档、七份 ADR）；"
     "交付整理（报告、幻灯片、演示视频、压缩包）。")
para("过程管理的核心做法是“先写结论、再写证据”。每个阶段结束时先在 CONTEXT.md 记录术语与口径，"
     "再在审查文档记录发现与修复，最后才写对外文档。这样做的直接好处是：报告中出现的每个数字都能在 results/ 中找到出处，"
     "每个判断都能追溯到一次具体的检验。")

OUT.parent.mkdir(parents=True, exist_ok=True)
doc.save(str(OUT))

# 统计
chars = 0
for p in doc.paragraphs:
    chars += len(p.text)
print("saved:", OUT)
print("paragraphs:", len(doc.paragraphs))
print("chars(paragraphs):", chars)
print("tables:", len(doc.tables))
