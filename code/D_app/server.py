"""SteamLens 本地服务。仅公开网页、研究图表和指定接口。"""
import csv
import json
import os
import shutil
import subprocess
import tempfile
import urllib.request
import webbrowser
from collections import Counter
from functools import lru_cache
from pathlib import Path
from threading import Timer, BoundedSemaphore
from typing import Literal

import uvicorn
from fastapi import FastAPI, HTTPException, Request
from fastapi.responses import JSONResponse, FileResponse
from fastapi.exceptions import RequestValidationError
from fastapi.staticfiles import StaticFiles
from fastapi.middleware.trustedhost import TrustedHostMiddleware
from pydantic import BaseModel, ConfigDict, Field

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[1]
app = FastAPI(title="SteamLens")
app.add_middleware(TrustedHostMiddleware, allowed_hosts=["localhost","127.0.0.1","testserver"])
slots = BoundedSemaphore(2)
for line in (ROOT / ".env").read_text("utf-8-sig").splitlines() if (ROOT / ".env").exists() else []:
    key, _, value = line.partition("=")
    if key.strip() in ("AI_URL","AI_KEY","AI_MODEL","RSCRIPT"):
        os.environ.setdefault(key.strip(), value.strip().strip('"'))

def find_r():
    exe = os.getenv("RSCRIPT") or shutil.which("Rscript")
    if exe:
        return exe
    for folder in [Path("D:/"),Path("C:/Program Files/R"),Path("C:/")]:
        for path in sorted(folder.glob("R-*/bin/Rscript.exe"),reverse=True):
            return str(path)
    raise HTTPException(503,"找不到 Rscript，请在 .env 设置 RSCRIPT 路径。")

class Plan(BaseModel):
    model_config = ConfigDict(extra="forbid", strict=True, str_max_length=4000)
    genre_cluster: Literal["action_arcade","casual_puzzle","other","rpg_adventure","strategy_sim"]
    release_year: int = Field(ge=2015,le=2024)
    T_release_month: int = Field(ge=1,le=12)
    fg_final_usd: float = Field(ge=0.49,le=89.99)
    fg_languages: str = Field(min_length=1)
    fg_genres: str
    fg_tags5: str
    fg_audio_count: int = Field(ge=0,le=103)
    fg_developers: str = ""
    fg_publishers: str = ""
    fg_any_multi: Literal[0,1]
    fg_coop: Literal[0,1]
    fg_online_coop: Literal[0,1]
    fg_online_pvp: Literal[0,1]
    fg_early_access: Literal[0,1]
    fg_zh_cn_audio: Literal[0,1]
    T_has_demo: Literal[0,1]
    platform_mac: Literal[0,1]
    platform_linux: Literal[0,1]

@app.exception_handler(RequestValidationError)
async def invalid(request, exc):
    return JSONResponse(status_code=422,content={"detail":"请核对两套方案的必填项、年份、价格、月份和配音数。"})

def table(name):
    with (ROOT/"data"/name).open(encoding="utf-8-sig",newline="") as f:
        return list(csv.DictReader(f))

@lru_cache
def catalog():
    rows = table("Steam_enriched.csv")
    langs = Counter(l for row in rows for l in row["fg_languages"].split("|") if l)
    return {"languages":list(dict(langs.most_common())),
            "examples":json.loads((HERE/"examples.json").read_text()),
            "years":table("A_market_by_year.csv"),"groups":table("B_group4_summary.csv")[:4],
            "ai":all(os.getenv(k) for k in ("AI_KEY","AI_URL","AI_MODEL"))}

@app.get("/api/catalog")
def options():
    return catalog()

@lru_cache(maxsize=32)
def evaluate(payload):
    with slots, tempfile.TemporaryDirectory() as folder:
        src, dest = (Path(folder)/f for f in ("plans.json","result.json"))
        src.write_text(payload,encoding="utf-8")
        try:
            subprocess.run([find_r(),"--vanilla","--encoding=UTF-8","code/D_bridge.R",src,dest],
                           cwd=ROOT,check=True,timeout=35,capture_output=True,
                           env={k:v for k,v in os.environ.items() if k not in ("AI_KEY","LC_ALL","LANG")})
            data = json.loads(dest.read_text("utf-8-sig"))
        except (OSError,ValueError,subprocess.SubprocessError) as exc:
            raise HTTPException(503,"统计计算失败，请检查 R、jsonlite、模型文件与启动目录。") from exc
        if "error" in data:
            raise HTTPException(422,data["error"])
        return data

@app.post("/api/compare")
def compare(plans: tuple[Plan,Plan]):
    for p in plans:
        langs = p.fg_languages.split("|")
        if len(set(langs)) != len(langs) or not set(langs).issubset(catalog()["languages"]):
            raise HTTPException(422,"请选择不重复且在样本中出现过的语言。")
    return evaluate(json.dumps([p.model_dump() for p in plans],ensure_ascii=False))

# 不让模型重写数值。模型只选择行动优先级并生成不含数字的定性建议。
def ask_model(data):
    evidence = []
    for p,b,c,s in zip(data["plans"],data["attention"],data["reputation"],data["similar"]):
        evidence.append(dict(features={k:v for k,v in p.items() if k not in
            ("fg_publishers","fg_developers","fg_genres","fg_tags5")},
            typical_reviews=b["reviews_median_hat"],probability_90=c["probability"],
            strict_n=c["matched_n"],sample=s["groups"]))
    prompt = ("你是游戏发行顾问。以下是按顺序排列的甲乙方案。评测量仅代表讨论度，probability_90 是好评率达标概率。"
              "仅据所给历史关联，用中文写简短的定性观察、验证本地化需求的具体行动和风险。"
              "区分同类历史样本和模型估计。严格匹配不足十款需谨慎。不能推断因果或销量。"
              "网页单独呈现数值，回答不要写数字、百分比或编造事实。纯文本，限三百字。")
    body = {"model":os.environ["AI_MODEL"],"messages":[{"role":"system","content":prompt},
            {"role":"user","content":json.dumps(evidence,ensure_ascii=False)}]}
    url = os.environ["AI_URL"]
    if not url.startswith(("https://","http://localhost:","http://127.0.0.1:")):
        raise ValueError("URL")
    req = urllib.request.Request(url,json.dumps(body).encode(),headers={
        "Content-Type":"application/json","Authorization":"Bearer "+os.environ["AI_KEY"]})
    with urllib.request.urlopen(req,timeout=15) as res:
        answer = json.load(res)["choices"][0]["message"]["content"].strip()
    if not answer or any(ch.isdigit() or ch in "%％" for ch in answer):
        raise ValueError("定量内容须由程序呈现")
    return answer

@app.post("/api/advice")
def advise(plans: tuple[Plan,Plan],request: Request):
    if request.headers.get("origin") not in (None,str(request.base_url).rstrip("/")):
        raise HTTPException(403,"仅接受同源请求")
    data = compare(plans)
    if not catalog()["ai"]:
        raise HTTPException(503,"尚未配置 AI 服务，仍可查看本地统计解读。")
    try:
        return {"answer":ask_model(data)}
    except Exception as exc:
        raise HTTPException(503,"AI 服务超时、不可用或返回了未经核验的数字。请稍后重试。") from exc

@app.get("/research")
def research():
    return FileResponse(ROOT/"docs/C_stages.html")

@app.get("/demo")
def demo():
    return FileResponse(ROOT/"docs/D_system.html")

app.mount("/figures",StaticFiles(directory=ROOT/"figures"))
app.mount("/",StaticFiles(directory=HERE/"web",html=True))
if __name__=="__main__":
    if os.getenv("OPEN_BROWSER")=="1":
        Timer(1.5,lambda:webbrowser.open("http://127.0.0.1:8765")).start()
    uvicorn.run(app,host="127.0.0.1",port=8765)
