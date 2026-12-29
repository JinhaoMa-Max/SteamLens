"""SteamLens 本地服务。仅公开网页、研究图表和指定接口。"""
import csv
import json
import os
import re
import shutil
import subprocess
import tempfile
import urllib.request
import urllib.error
from urllib.parse import urlparse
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

def is_deepseek():
    return urlparse(os.getenv("AI_URL","")).hostname == "api.deepseek.com"

@lru_cache
def catalog():
    rows = table("Steam_enriched.csv")
    langs = Counter(l for row in rows for l in row["fg_languages"].split("|") if l)
    return {"languages":list(dict(langs.most_common())),
            "examples":json.loads((HERE/"examples.json").read_text()),
            "years":table("A_market_by_year.csv"),"groups":table("B_group4_summary.csv")[:4],
            "provider":"DeepSeek" if is_deepseek() else "AI",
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

def parse_advice(raw):
    """只接受完整的决策与解释。定量内容由页面从当前计算结果填入。"""
    obj = json.loads(raw.strip().removeprefix("```json").removesuffix("```").strip())
    keys = {"choice","reason","action","risk"}
    if not isinstance(obj,dict) or set(obj) != keys:
        raise ValueError("建议结构不完整")
    if obj["choice"] not in ("甲","乙","暂不选择"):
        raise ValueError("无效方案")
    for k in ("reason","action","risk"):
        line = obj[k]
        if not isinstance(line,str) or not 1 <= len(line.strip()) <= 100:
            raise ValueError("建议内容无效")
        if re.search(r"[\d%％]|[零〇一二两三四五六七八九十百千万亿]+(?:[点成倍条款种项元天周月年]|个?百分)|百分之|千分之",line):
            raise ValueError("定量内容须由程序呈现")
        obj[k] = line.strip()
    return obj


def ask_model(data):
    evidence = []
    for name,p,b,c,s in zip("甲乙",data["plans"],data["attention"],data["reputation"],data["similar"]):
        evidence.append(dict(方案=name,语言数=p["fg_lang_count"],
            简体中文="支持" if p["fg_zh_cn"] else "不支持",
            features={k:v for k,v in p.items() if k not in
            ("fg_publishers","fg_developers","fg_genres","fg_tags5")},
            typical_reviews=b["reviews_median_hat"],probability_90=c["probability"],
            strict_n=c["matched_n"],sample=s["groups"]))
    prompt = """你帮预算有限、没有统计学基础的独立游戏开发者决定如何首发。
只返回 JSON 对象，恰好四个字段，不要 Markdown：
{"choice":"甲或乙或暂不选择","reason":"为什么值得这样选","action":"现在做什么，看到什么信号再投入","risk":"这次比较无法证明什么"}
choice 只填甲、乙、暂不选择之一。优先给明确选择，配置相同或无法区分时选暂不选择。
reason 说明推荐方案的取舍。typical_reviews 是评测条数估计，probability_90 是好评率达到百分之九十的概率。
区分讨论度和口碑，不笼统地说差异大或小。若选语言较少的方案而另一套评测量更高，请解释为何仍值得节省翻译预算。
action 给出开发者能立刻做的低成本动作和后续决策条件。不要假设已有玩家反馈，不承诺销量或回本。
risk 结合实际变化解释局限。如果语种数量和简体中文支持同时改变，说明不能分清哪项起作用。
strict_n 是口碑模型能参考的相近游戏数，sample 是同类历史分组。网页会自动展示数字和样本不足说明。
每个解释字段用自然中文短句，尽量不超过五十字。不要写任何数值、百分号、编号或标题。避免“复算、达标率、归因、验证需求”等术语。"""
    if data["plans"][0] == data["plans"][1]:
        prompt += "\n当前两套输入完全相同，请选暂不选择，建议只改变一个设置再比较。"
    body = {"model":os.environ["AI_MODEL"],"messages":[{"role":"system","content":prompt},
            {"role":"user","content":json.dumps(evidence,ensure_ascii=False)}]}
    url = os.environ["AI_URL"]
    if is_deepseek():
        body.update(thinking={"type":"disabled"},response_format={"type":"json_object"},
                    max_tokens=600,temperature=0.2)
    if not url.startswith(("https://","http://localhost:","http://127.0.0.1:")):
        raise ValueError("URL")
    req = urllib.request.Request(url,json.dumps(body).encode(),headers={
        "Content-Type":"application/json","Authorization":"Bearer "+os.environ["AI_KEY"]})
    with urllib.request.urlopen(req,timeout=15) as res:
        answer = json.load(res)["choices"][0]["message"]["content"].strip()
    advice = parse_advice(answer)
    if data["plans"][0] == data["plans"][1] and advice["choice"] != "暂不选择":
        raise ValueError("相同输入不应区分优劣")
    return advice

@app.post("/api/advice")
def advise(plans: tuple[Plan,Plan],request: Request):
    if request.headers.get("origin") not in (None,str(request.base_url).rstrip("/")):
        raise HTTPException(403,"仅接受同源请求")
    data = compare(plans)
    if not catalog()["ai"]:
        raise HTTPException(503,"尚未配置 AI 服务，仍可查看本地统计解读。")
    try:
        return {"answer":ask_model(data)}
    except urllib.error.HTTPError as exc:
        reason = {401:"密钥无效，请检查 AI_KEY 后重启服务。",402:"API 余额不足，请检查账户余额。",
                  429:"请求过于频繁，请稍后重试。",400:"请核对模型名称及请求参数。"}
        raise HTTPException(503,reason.get(exc.code,"AI 服务请求失败，请检查接口地址与服务状态。")) from exc
    except (TimeoutError,urllib.error.URLError) as exc:
        raise HTTPException(503,"AI 服务连接失败或超时，请检查网络后重试。") from exc
    except (ValueError,KeyError,IndexError,TypeError) as exc:
        raise HTTPException(503,"建议缺少必要内容或含有未核实的数字，请重新生成。") from exc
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
