# -*- coding: utf-8 -*-
"""补齐仓库交付材料：LICENSE、NOTICE、数据字典、界面截图与 README 截图节。"""
import shutil
from pathlib import Path

ROOT = Path(r"C:\Users\wenji\Desktop\统计分析与建模\期末项目-上海二手房置业决策")
TMP = Path(r"C:\Users\wenji\AppData\Local\Temp\ui-shot")

LICENSE_TEXT = """                                 Apache License
                           Version 2.0, January 2004
                        http://www.apache.org/licenses/

   TERMS AND CONDITIONS FOR USE, REPRODUCTION, AND DISTRIBUTION

   1. Definitions.

      "License" shall mean the terms and conditions for use, reproduction,
      and distribution as defined by Sections 1 through 9 of this document.

      "Licensor" shall mean the copyright owner or entity authorized by
      the copyright owner that is granting the License.

      "Legal Entity" shall mean the union of the acting entity and all
      other entities that control, are controlled by, or are under common
      control with that entity. For the purposes of this definition,
      "control" means (i) the power, direct or indirect, to cause the
      direction or management of such entity, whether by contract or
      otherwise, or (ii) ownership of fifty percent (50%) or more of the
      outstanding shares, or (iii) beneficial ownership of such entity.

      "You" (or "Your") shall mean an individual or Legal Entity
      exercising permissions granted by this License.

      "Source" form shall mean the preferred form for making modifications,
      including but not limited to software source code, documentation
      source, and configuration files.

      "Object" form shall mean any form resulting from mechanical
      transformation or translation of a Source form, including but
      not limited to compiled object code, generated documentation,
      and conversions to other media types.

      "Work" shall mean the work of authorship, whether in Source or
      Object form, made available under the License, as indicated by a
      copyright notice that is included in or attached to the work
      (an example is provided in the Appendix below).

      "Derivative Works" shall mean any work, whether in Source or Object
      form, that is based on (or derived from) the Work and for which the
      editorial revisions, annotations, elaborations, or other modifications
      represent, as a whole, an original work of authorship. For the purposes
      of this License, Derivative Works shall not include works that remain
      separable from, or merely link (or bind by name) to the interfaces of,
      the Work and Derivative Works thereof.

      "Contribution" shall mean any work of authorship, including
      the original version of the Work and any modifications or additions
      to that Work or Derivative Works thereof, that is intentionally
      submitted to Licensor for inclusion in the Work by the copyright owner
      or by an individual or Legal Entity authorized to submit on behalf of
      the copyright owner. For the purposes of this definition, "submitted"
      means any form of electronic, verbal, or written communication sent
      to the Licensor or its representatives, including but not limited to
      communication on electronic mailing lists, source code control systems,
      and issue tracking systems that are managed by, or on behalf of, the
      Licensor for the purpose of discussing and improving the Work, but
      excluding communication that is conspicuously marked or otherwise
      designated in writing by the copyright owner as "Not a Contribution."

      "Contributor" shall mean Licensor and any individual or Legal Entity
      on behalf of whom a Contribution has been received by Licensor and
      subsequently incorporated within the Work.

   2. Grant of Copyright License. Subject to the terms and conditions of
      this License, each Contributor hereby grants to You a perpetual,
      worldwide, non-exclusive, no-charge, royalty-free, irrevocable
      copyright license to reproduce, prepare Derivative Works of,
      publicly display, publicly perform, sublicense, and distribute the
      Work and such Derivative Works in Source or Object form.

   3. Grant of Patent License. Subject to the terms and conditions of
      this License, each Contributor hereby grants to You a perpetual,
      worldwide, non-exclusive, no-charge, royalty-free, irrevocable
      (except as stated in this section) patent license to make, have made,
      use, offer to sell, sell, import, and otherwise transfer the Work,
      where such license applies only to those patent claims licensable
      by such Contributor that are necessarily infringed by their
      Contribution(s) alone or by combination of their Contribution(s)
      with the Work to which such Contribution(s) was submitted. If You
      institute patent litigation against any entity (including a
      cross-claim or counterclaim in a lawsuit) alleging that the Work
      or a Contribution incorporated within the Work constitutes direct
      or contributory patent infringement, then any patent licenses
      granted to You under this License for that Work shall terminate
      as of the date such litigation is filed.

   4. Redistribution. You may reproduce and distribute copies of the
      Work or Derivative Works thereof in any medium, with or without
      modifications, and in Source or Object form, provided that You
      meet the following conditions:

      (a) You must give any other recipients of the Work or
          Derivative Works a copy of this License; and

      (b) You must cause any modified files to carry prominent notices
          stating that You changed the files; and

      (c) You must retain, in the Source form of any Derivative Works
          that You distribute, all copyright, patent, trademark, and
          attribution notices from the Source form of the Work,
          excluding those notices that do not pertain to any part of
          the Derivative Works; and

      (d) If the Work includes a "NOTICE" text file as part of its
          distribution, then any Derivative Works that You distribute must
          include a readable copy of the attribution notices contained
          within such NOTICE file, excluding those notices that do not
          pertain to any part of the Derivative Works, in at least one
          of the following places: within a NOTICE text file distributed
          as part of the Derivative Works; within the Source form or
          documentation, if provided along with the Derivative Works; or,
          within a display generated by the Derivative Works, if and
          wherever such third-party notices normally appear. The contents
          of the NOTICE file are for informational purposes only and
          do not modify the License. You may add Your own attribution
          notices within Derivative Works that You distribute, alongside
          or as an addendum to the NOTICE text from the Work, provided
          that such additional attribution notices cannot be construed
          as modifying the License.

      You may add Your own copyright statement to Your modifications and
      may provide additional or different license terms and conditions
      for use, reproduction, or distribution of Your modifications, or
      for any such Derivative Works as a whole, provided Your use,
      reproduction, and distribution of the Work otherwise complies with
      the conditions stated in this License.

   5. Submission of Contributions. Unless You explicitly state otherwise,
      any Contribution intentionally submitted for inclusion in the Work
      by You to the Licensor shall be under the terms and conditions of
      this License, without any additional terms or conditions.
      Notwithstanding the above, nothing herein shall supersede or modify
      the terms of any separate license agreement you may have executed
      with Licensor regarding such Contributions.

   6. Trademarks. This License does not grant permission to use the trade
      names, trademarks, service marks, or product names of the Licensor,
      except as required for reasonable and customary use in describing the
      origin of the Work and reproducing the content of the NOTICE file.

   7. Disclaimer of Warranty. Unless required by applicable law or
      agreed to in writing, Licensor provides the Work (and each
      Contributor provides its Contributions) on an "AS IS" BASIS,
      WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or
      implied, including, without limitation, any warranties or conditions
      of TITLE, NON-INFRINGEMENT, MERCHANTABILITY, or FITNESS FOR A
      PARTICULAR PURPOSE. You are solely responsible for determining the
      appropriateness of using or redistributing the Work and assume any
      risks associated with Your exercise of permissions under this License.

   8. Limitation of Liability. In no event and under no legal theory,
      whether in tort (including negligence), contract, or otherwise,
      unless required by applicable law (such as deliberate and grossly
      negligent acts) or agreed to in writing, shall any Contributor be
      liable to You for damages, including any direct, indirect, special,
      incidental, or consequential damages of any character arising as a
      result of this License or out of the use or inability to use the
      Work (including but not limited to damages for loss of goodwill,
      work stoppage, computer failure or malfunction, or any and all
      other commercial damages or losses), even if such Contributor
      has been advised of the possibility of such damages.

   9. Accepting Warranty or Additional Liability. While redistributing
      the Work or Derivative Works thereof, You may choose to offer,
      and charge a fee for, acceptance of support, warranty, indemnity,
      or other liability obligations and/or rights consistent with this
      License. However, in accepting such obligations, You may act only
      on Your own behalf and on Your sole responsibility, not on behalf
      of any other Contributor, and only if You agree to indemnify,
      defend, and hold each Contributor harmless for any liability
      incurred by, or claims asserted against, such Contributor by reason
      of your accepting any such warranty or additional liability.

   END OF TERMS AND CONDITIONS

   APPENDIX: How to apply the Apache License to your work.

      To apply the Apache License to your work, attach the following
      boilerplate notice, with the fields enclosed by brackets "[]"
      replaced with your own identifying information. (Don't include
      the brackets!) The text should be enclosed in the appropriate
      comment syntax for the file format. We also recommend that a
      file or class name and description of purpose be included on the
      same "printed page" as the copyright notice for easier
      identification within third-party archives.

   Copyright [yyyy] [name of copyright owner]

   Licensed under the Apache License, Version 2.0 (the "License");
   you may not use this file except in compliance with the License.
   You may obtain a copy of the License at

       http://www.apache.org/licenses/LICENSE-2.0

   Unless required by applicable law or agreed to in writing, software
   distributed under the License is distributed on an "AS IS" BASIS,
   WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
   See the License for the specific language governing permissions and
   limitations under the License.
"""

NOTICE_TEXT = """HomeValue Shanghai
Copyright 2026 Wen Jialu (student ID 2451316), Tongji University.

This repository contains code, figures, model objects and documentation
produced for the course "Statistical Analysis & Modeling" (Fall 2026).

Third-party data
---------------
data/raw/sh.csv is a mirror of the public Lianjia (链家) Shanghai
second-hand housing listing dataset, 2017 cross-section, 28,201 records,
distributed under the Apache License 2.0.
Original dataset: Heywhale 链家二手房数据集 (小鲸, 2017).
Mirror: https://gitlab.scnet.cn:9002/dataset/yiziqinx/Lianjia_Second-hand_Housing_Dataset

The data is used for coursework only. No warranty is given on the
accuracy of listing prices; all figures in this repository are estimates
produced by the scripts in code/ with random seed 20261203.

Statistical software
--------------------
R 4.6.1 with lme4, pROC, MASS, e1071, tidyverse, shiny and bslib.
See README.md for the full dependency list.
"""

DATA_DICT = """# Data dictionary

Cleaned analysis table: `data/processed/housing_clean.csv`
26,131 rows × 14 columns, no missing values, UTF-8, comma separated.
Raw table `data/raw/sh.csv` is GBK encoded, 28,201 rows × 9 columns.

| Field | Type | Unit / levels | Range in cleaned data | Source and rule |
|---|---|---|---|---|
| `community` | string | 6,280 levels | — | raw; grouping variable of the mixed-effects model |
| `district` | string | 15 levels | 14 districts with 1,374–1,999 rows, Jing'an 38 rows | raw; Chongming and Jinshan removed (21 rows) |
| `layout` | string | e.g. `2室1厅` | — | raw; descriptive use only, not a model feature |
| `bedrooms` | integer | rooms | 1–6 | raw |
| `living_rooms` | integer | rooms | 0–4 | raw |
| `area` | numeric | m² | 31.42–348.02 | raw; winsorized at 1%/99% (524 rows changed) |
| `floor_zone` | string | low / mid / high | 3 levels | raw; relative to total floors |
| `total_floors` | integer | floors | 1–? | raw |
| `south_facing` | logical | TRUE / FALSE | — | derived from `orientation`; missing filled by district mode (1,301 rows) |
| `built_year` | integer | year | 1912–2016 | raw; 6,216 missing filled by community median → district median → global median (5,797 rows) |
| `building_age` | integer | years | 1–105 | derived: 2017 − `built_year` |
| `total_price_w` | numeric | 10k CNY | 122–2,500 | raw; winsorized at 1%/99% (496 rows changed); regression response |
| `unit_price` | numeric | CNY/m² | — | derived: `total_price_w` × 10000 / `area`; label construction only, never a feature |
| `rel_area` | numeric | ratio | — | derived: `area` / community median area computed on the training split only |

## Notes

- `unit_price` is excluded from all feature matrices. Using it to predict
  "below community median unit price" gives AUC 0.985, i.e. label leakage.
- `rel_area` is computed inside each training split and applied unchanged to the
  matching test split; the full pipeline does not leak test information.
- 388 rows (1.5%) are affected by winsorization; 141 of them hit both the area
  and the total-price cap.
- `building_age` uses 2017 as the base year. For any other base year, subtract
  the base year from `built_year` instead of reusing this column.

## Label definition (classification tasks)

A listing is labelled 1 when its `unit_price` is below the median `unit_price`
of its community. Only communities with at least 5 listings are kept:
17,433 rows, 1,738 communities, 46.84% positive rate (66.7% of all listings).

## Related files

- `data/processed/preprocess_log.txt` — every cleaning step with row counts
- `results/community_medians.csv` — community median unit price and area
- `results/label_deadzone.csv` — label sensitivity at ±2% and ±5% dead zones
"""

def write(path, text):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8", newline="\n")
    print("written:", path, len(text))

write(ROOT / "LICENSE", LICENSE_TEXT)
write(ROOT / "NOTICE", NOTICE_TEXT)
write(ROOT / "docs" / "data-dictionary.md", DATA_DICT)

shots = ROOT / "docs" / "screenshots"
shots.mkdir(parents=True, exist_ok=True)
pairs = [
    ("ui2-项目概览.png", "01-overview.png"),
    ("ui2-数据可视化.png", "02-eda.png"),
    ("ui2-数据预处理.png", "03-preprocess.png"),
    ("ui2-回归建模.png", "04-regression.png"),
    ("ui2-分类建模.png", "05-classification.png"),
    ("ui3-决策-已知小区.png", "06-decision-seen.png"),
    ("ui3-决策-未登记小区.png", "07-decision-unseen.png"),
]
for src, dst in pairs:
    s = TMP / src
    if s.exists():
        shutil.copy2(s, shots / dst)
        print("copied:", dst)
    else:
        print("MISSING:", s)
