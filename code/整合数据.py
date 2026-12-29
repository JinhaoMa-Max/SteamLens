"""使用 data/Steam.csv 和固定版本 Fronkon games.csv 重建两张分析表。"""
import argparse
import csv
import datetime as dt
import hashlib
import io
import urllib.request
from pathlib import Path

DATA = Path(__file__).resolve().parents[1] / "data"
SOURCE = DATA / "Steam.csv"
VERSION = "3465405ac8e9d9761f886a9163c16d84973791f9"
URL = f"https://huggingface.co/datasets/FronkonGames/steam-games-dataset/resolve/{VERSION}/games.csv"
ORIGINAL_SHA = "ad7c1a2f4396569945bf0ff3ca7b2348745edd608fc7e524d19b803523b29a1e"
FROZEN_SHA = {
    "Steam_enriched.csv": "1012bad8f42e6c5a44d94b2644890fbcec3d91eaa9521d3710ef29193c37ae92",
    "Steam_reference.csv": "886e14357b8fc5457e0b7fc2abde8417477dc4d981581c41e7a36dc00413f3ac",
}
csv.field_size_limit(5_000_000)
FIELDS = """fg_matched fg_name_match fg_updated_utc fg_release_date release_date_match
fg_list_usd fg_final_usd fg_discount_pct fg_languages fg_lang_count fg_lang_ge10
fg_zh_cn fg_audio_count fg_zh_cn_audio fg_multiplayer fg_any_multi fg_coop fg_online_coop
fg_online_pvp fg_indie fg_early_access fg_developers fg_publishers fg_genres fg_tags5
lang_flag_diff multi_flag_diff coop_flag_diff price_bin_diff""".split()
REF = """appid year in_main fg_final_usd lang_count zh_cn multiplayer any_multi coop indie early_access
spy_positive spy_negative""".split()
MONTHS = "Jan Feb Mar Apr May Jun Jul Aug Sep Oct Nov Dec".split()


def parse_date(s):
    try:
        m, d, y = s.replace(",", "").split()
        return dt.date(int(y), MONTHS.index(m)+1, int(d)).isoformat()
    except ValueError:
        return ""


def language_list(s):
    # 源文件部分语言名含单引号，如 K'iche。按列表边界和逗号拆分，不执行表达式。
    if not s or s == "[]":
        return []
    if not (s.startswith("[") and s.endswith("]")):
        raise ValueError(s)
    names = [k.strip().strip("'\"").strip() for k in s[1:-1].split(",")]
    return list(dict.fromkeys(k for k in names if k))


def safe(s):
    # 防止电子表格软件把名称或标签误作公式。
    s = " ".join(s.split())
    return "'" + s if s.startswith(("=", "+", "-", "@")) else s


def category(s, item):
    return int(item in s.split(",")) if s.strip() else ""


def diff(x, y):
    return int(str(x) != str(y)) if x != "" and y != "" else ""


def money(v):
    return f"{float(v):.2f}" if v != "" else ""


def serialize(header, rows):
    buf = io.StringIO(newline="")
    writer = csv.writer(buf)
    writer.writerow(header)
    writer.writerows(rows)
    return buf.getvalue().encode("utf-8-sig")


def digest(data):
    # Git 在 Windows 上可能自动转换换行符，校验时统一为 LF。
    return hashlib.sha256(data.replace(b"\r\n", b"\n")).hexdigest()


def load_base():
    if digest(SOURCE.read_bytes()) != ORIGINAL_SHA:
        raise ValueError("原始 Steam.csv 校验值不匹配，请核对版本")
    with SOURCE.open(encoding="utf-8-sig", newline="") as f:
        rd = csv.DictReader(f)
        header = rd.fieldnames
        main = {r["appid"]: r for r in rd}
    if len(main) != 6614 or len(header) != 18:
        raise ValueError("底表应有 6,614 个唯一 AppID 和 18 列")
    return header, main


def build(stream, header, main):
    # 主表按底表顺序左连接。参照表单独筛选，不与主表纵向拼接。
    extra, reference, seen = {}, [], set()
    for r in csv.DictReader(stream):
        k = r["AppID"]
        if not k.isdigit() or k in seen or None in r or None in r.values():
            raise ValueError(f"键重复或行异常 {k}")
        seen.add(k)
        date = parse_date(r["Release date"])
        price = money(r["Initial price"])
        relevant = "2015" <= date[:4] <= "2024" and float(r["Price"] or 0) > 0
        if not (relevant or k in main):
            continue
        langs = language_list(r["Supported languages"])
        n = len(langs) or ""
        zh = int("Simplified Chinese" in langs) if n else ""
        cat, genre = r["Categories"], r["Genres"]
        multi = category(cat, "Multi-player")
        coop = category(cat, "Co-op")
        any_multi = int(bool(multi or coop)) if cat else ""
        indie = category(genre, "Indie")
        ea = category(genre, "Early Access")
        if relevant:
            # SteamSpy 双零可能表示未取得评测，保留该游戏，将两项计数置空。
            pos, neg = r["Positive"], r["Negative"]
            if not pos or not neg or int(pos) + int(neg) == 0:
                pos, neg = "", ""
            reference.append([
                k, date[:4], int(k in main), money(r["Price"]), n, zh, multi,
                any_multi, coop, indie, ea, pos, neg,
            ])
        if k not in main:
            continue
        a = main[k]
        audio = language_list(r["Full audio languages"])
        ge = int(n >= 10) if n else ""
        # 只有折前价有效时才跨来源核对价格档，保留原表的 T_price_bin。
        bucket = sum(float(price) >= t for t in (5, 10, 20, 30)) if float(price or 0) > 0 else ""
        display_price = money(r["Price"]) if float(r["Price"] or 0) > 0 or bucket != "" else ""
        tags = "|".join(r["Tags"].split(",")[:5])
        disc = r["Discount percent"]
        extra[k] = [
            1, int(safe(r["Name"]) == a["name"]), r["Last updated"], date, int(date == a["release_date"]) if date else "",
            price if bucket != "" else "", display_price,
            disc if bucket != "" else "", safe("|".join(langs)), n, ge, zh,
            len(audio) if n else "", int("Simplified Chinese" in audio) if n else "",
            multi, any_multi, coop, category(cat, "Online Co-op"), category(cat, "Online PvP"), indie, ea,
            safe(r["Developers"]), safe(r["Publishers"]), safe(genre), safe(tags),
            diff(ge, a["T_languages_high"]), diff(multi, a["T_supports_coop"]),
            diff(coop, a["T_supports_coop"]), diff(bucket, a["T_price_bin"][0]),
        ]
    if len(seen) != 156468:
        raise ValueError(f"下载不完整或上游行数变化 {len(seen)}")
    if len(extra) != len(main) or len(reference) != 74333:
        raise ValueError(f"匹配或筛选结果异常：主表 {len(extra)}，参照表 {len(reference)}")
    records = [list(row.values()) + extra[k] for k, row in main.items()]
    return {
        "Steam_enriched.csv": serialize(header + FIELDS, records),
        "Steam_reference.csv": serialize(REF, sorted(reference, key=lambda row: int(row[0]))),
    }


def run():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("csv", nargs="?", type=Path, help="本地 games.csv 路径，省略时在线流式读取")
    parser.add_argument("--check", action="store_true", help="只比对现有两张表，不写文件")
    args = parser.parse_args()
    header, main = load_base()
    source = args.csv.open("rb") if args.csv else urllib.request.urlopen(URL, timeout=180)
    with io.TextIOWrapper(source, encoding="utf-8-sig", newline="") as stream:
        outputs = build(stream, header, main)

    # 两张表都与冻结版本一致后才允许写入，避免上游文件异常破坏已有数据。
    for name, data in outputs.items():
        if digest(data) != FROZEN_SHA[name]:
            raise ValueError(f"{name} 重建结果与冻结版不一致，请检查 games.csv 版本")
    for name, data in outputs.items():
        path = DATA / name
        if path.exists() and digest(path.read_bytes()) == FROZEN_SHA[name]:
            print(f"{name} 校验通过，文件未改动")
        elif args.check:
            raise ValueError(f"{name} 缺失或与重建结果不一致")
        else:
            path.write_bytes(data)
            print(f"{name} 已重建")


if __name__ == "__main__":
    run()
