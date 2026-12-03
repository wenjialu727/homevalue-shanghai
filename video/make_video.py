# -*- coding: utf-8 -*-
"""把 PPT 页面与旁白合成为 5 分钟以内的演示视频。"""
import json
import subprocess
from pathlib import Path

ROOT = Path(r"C:\Users\wenji\Desktop\统计分析与建模\期末项目-上海二手房置业决策")
SLIDES = ROOT / "video" / "slides"
AUDIO = ROOT / "video" / "audio"
SEG = ROOT / "video" / "seg"
OUT = ROOT / "video" / "2451316-统计分析与建模演示.mp4"
FFMPEG = r"C:\Users\wenji\AppData\Local\Microsoft\WinGet\Packages\Gyan.FFmpeg_Microsoft.Winget.Source_8wekyb3d8bbwe\ffmpeg-9.0.2-full_build\bin\ffmpeg.exe"
FFPROBE = r"C:\Users\wenji\AppData\Local\Microsoft\WinGet\Packages\Gyan.FFmpeg_Microsoft.Winget.Source_8wekyb3d8bbwe\ffmpeg-9.0.2-full_build\bin\ffprobe.exe"
TEMPO = 1.12


def dur(path):
    r = subprocess.run([FFPROBE, "-v", "error", "-show_entries", "format=duration",
                        "-of", "json", str(path)], capture_output=True, text=True, encoding="utf-8")
    return float(json.loads(r.stdout)["format"]["duration"])


SEG.mkdir(parents=True, exist_ok=True)
for f in SEG.glob("*.mp4"):
    f.unlink()

total = 0.0
for i in range(1, 16):
    img = SLIDES / ("幻灯片%d.PNG" % i)
    if not img.exists():
        img = SLIDES / ("Slide%d.PNG" % i)
    wav = AUDIO / ("p%02d.wav" % i)
    seg = SEG / ("seg%02d.mp4" % i)
    d = dur(wav) / TEMPO
    cmd = [FFMPEG, "-y", "-loop", "1", "-i", str(img), "-i", str(wav),
           "-filter_complex",
           "[0:v]scale=1600:900,format=yuv420p[v];[1:a]atempo=%.2f[a]" % TEMPO,
           "-map", "[v]", "-map", "[a]",
           "-t", "%.2f" % d, "-r", "25",
           "-c:v", "libx264", "-preset", "medium", "-crf", "20",
           "-c:a", "aac", "-b:a", "128k", "-ar", "44100", "-ac", "1",
           str(seg)]
    r = subprocess.run(cmd, capture_output=True, text=True, encoding="utf-8")
    if r.returncode != 0:
        print("FAIL", i, r.stderr[-400:])
        raise SystemExit(1)
    total += d
    print("seg", i, round(d, 1))

lst = SEG / "list.txt"
lst.write_text("".join("file '%s'\n" % (SEG / ("seg%02d.mp4" % i)).as_posix()
                       for i in range(1, 16)), encoding="utf-8")
r = subprocess.run([FFMPEG, "-y", "-f", "concat", "-safe", "0", "-i", str(lst),
                    "-c", "copy", "-movflags", "+faststart", str(OUT)],
                   capture_output=True, text=True, encoding="utf-8")
if r.returncode != 0:
    print("CONCAT_FAIL", r.stderr[-500:])
    raise SystemExit(1)
print("total_sec", round(total, 1))
print("out", OUT, OUT.stat().st_size, "bytes")
print("video_dur", round(dur(OUT), 1))
