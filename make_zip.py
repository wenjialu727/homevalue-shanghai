# -*- coding: utf-8 -*-
"""按课程要求打包提交压缩包：data/ 与 code/ 必须在内。"""
import zipfile
from pathlib import Path

ROOT = Path(r"C:\Users\wenji\Desktop\统计分析与建模\期末项目-上海二手房置业决策")
OUT = ROOT / "2451316-统计分析与建模期末项目.zip"

EXCLUDE_DIRS = {".git", "video\\seg", "video\\slides", "video\\audio", "__pycache__"}
EXCLUDE_SUFFIX = {".log"}
EXCLUDE_NAMES = {"app_startup.log", "app_startup_out.log"}


def skip(rel: Path):
    parts = rel.parts
    for d in EXCLUDE_DIRS:
        if Path(d).parts == parts[: len(Path(d).parts)]:
            return True
    if rel.suffix in EXCLUDE_SUFFIX or rel.name in EXCLUDE_NAMES:
        return True
    return False


if OUT.exists():
    OUT.unlink()

n = 0
with zipfile.ZipFile(OUT, "w", zipfile.ZIP_DEFLATED, compresslevel=6) as z:
    for p in sorted(ROOT.rglob("*")):
        if p.is_dir():
            continue
        rel = p.relative_to(ROOT)
        if skip(rel):
            continue
        z.write(p, arcname=str(Path("2451316-统计分析与建模期末项目") / rel))
        n += 1

print("files", n)
print("size_mb", round(OUT.stat().st_size / 1024 / 1024, 1))
print(OUT)
