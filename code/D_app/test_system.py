"""对真实 R 脚本做接口回归测试。AI 网络调用由受控响应替代。"""
import copy
import json
import unittest
from unittest.mock import patch
from fastapi.testclient import TestClient
import server

class Tests(unittest.TestCase):
    def setUp(self):
        self.client = TestClient(server.app)
        self.plans = copy.deepcopy(self.client.get("/api/catalog").json()["examples"])

    def compare(self):
        r = self.client.post("/api/compare",json=self.plans)
        self.assertEqual(r.status_code,200,r.text[:200])
        return r.json()

    def test_example(self):
        d = self.compare()
        self.assertEqual([p["fg_zh_cn"] for p in d["plans"]],[0,1])
        self.assertEqual([p["reviews_median_hat"] for p in d["attention"]],[821.8,2470.5])
        self.assertEqual([round(p["probability"]*100,2) for p in d["reputation"]],[24.81,26.82])
        self.assertEqual([p["matched_n"] for p in d["reputation"]],[32,8])
        self.assertEqual(d["similar"][0]["n"],470)

    def test_copy(self):
        self.plans[1]=self.plans[0]
        for rows in self.compare().values():
            self.assertEqual(rows[0],rows[1])

    def test_b_example(self):
        for p in self.plans:
            p.update(genre_cluster="casual_puzzle",release_year=2024,T_has_demo=1,
                     fg_coop=1,fg_online_pvp=0,fg_genres="Casual",fg_tags5="Puzzle")
        self.plans[0]["fg_languages"] += "|Simplified Chinese"
        d=self.compare()
        self.assertEqual([p["reviews_median_hat"] for p in d["attention"]],[418.6,995.1])

    def test_gen2e(self):
        a,b = self.compare()["attention"]
        for row in (a,b):
            self.assertEqual(row["model"],"Gen2e")
            self.assertFalse(row["known_publisher"])
            values = [row[key] for key in ("reviews_pi_low","reviews_ci_low","reviews_median_hat","reviews_ci_high","reviews_pi_high")]
            self.assertEqual(sorted(values),values)
        self.plans[1]["fg_languages"]=self.plans[1]["fg_languages"].replace("Simplified Chinese|","")
        self.assertEqual(self.compare()["attention"][1]["reviews_median_hat"],1892.8)
        self.plans[1]=dict(self.plans[0],fg_tags5="Action|Multiplayer|Arcade")
        self.assertEqual(self.compare()["attention"][1]["reviews_median_hat"],631.6)
        self.plans[0]["fg_publishers"]="Valve"
        self.plans[1]=dict(self.plans[0],fg_publishers="New Studio Example XYZ")
        seen,new=self.compare()["attention"]
        self.assertTrue(seen["known_publisher"])
        self.assertNotEqual(seen["reviews_median_hat"],a["reviews_median_hat"])
        self.assertEqual(a,new)

    def test_rating_charts(self):
        js=self.client.get("/app.js").text
        charts=["06_attention_rating","01_rating_distribution","02_high_rating_share",
                "03_language_play","04_genre_price","05_review_scales"]
        for chart in charts:
            self.assertIn("C/"+chart,js)
            r=self.client.get("/figures/C/"+chart+".png")
            self.assertEqual(r.status_code,200)
            self.assertEqual(r.headers["content-type"],"image/png")

    def test_pages(self):
        for url in ["/","/app.js","/style.css","/vue.global.prod.js","/research","/demo"]:
            self.assertEqual(self.client.get(url).status_code,200)
        self.assertEqual(self.client.get("/.env").status_code,404)

    def test_sparse(self):
        self.plans[0].update(genre_cluster="other",fg_final_usd=30)
        self.assertEqual(self.compare()["similar"][0]["status"],"insufficient")

    def test_invalid(self):
        for key,value in [("release_year",2026),("fg_languages","English|English"),
                          ("fg_audio_count",4),("fg_zh_cn_audio",1),("fg_tags5","a|b|c|d|e|f")]:
            plans=copy.deepcopy(self.plans)
            plans[0][key]=value
            self.assertEqual(self.client.post("/api/compare",json=plans).status_code,422)

    def test_ai(self):
        with patch.dict(server.catalog(),ai=False):
            self.assertEqual(self.client.post("/api/advice",json=self.plans).status_code,503)
        with patch.dict(server.catalog(),ai=True),patch.dict(server.os.environ,
             AI_URL="https://example.invalid",AI_MODEL="test",AI_KEY="test"),patch("urllib.request.urlopen") as fake:
            fake.side_effect=TimeoutError
            self.assertEqual(self.client.post("/api/advice",json=self.plans).status_code,503)
            fake.side_effect=None
            good=dict(choice="甲",reason="先节省翻译预算。",action="先在社区收集反馈。",risk="不能把评测量当作销量。")
            for content,status in [("只有一句建议",503),("{}",503),
                    (json.dumps(dict(good,reason="增加999条")),503),
                    (json.dumps(dict(good,choice="丙")),503),
                    (json.dumps(dict(good,risk="销量能翻三倍")),503),
                    (json.dumps(good),200)]:
                fake.return_value.__enter__.return_value.read.return_value=json.dumps(
                    {"choices":[{"message":{"content":content}}]})
                response=self.client.post("/api/advice",json=self.plans)
                self.assertEqual(response.status_code,status)
                if status==200:
                    self.assertEqual(response.json()["answer"],good)
            request = fake.call_args.args[0]
            body = json.loads(request.data)
            evidence = json.loads(body["messages"][1]["content"])
            self.assertEqual([e["typical_reviews"] for e in evidence], [821.8,2470.5])
            self.assertEqual([(e["方案"],e["语言数"],e["简体中文"]) for e in evidence],
                             [("甲",3,"不支持"),("乙",10,"支持")])
        self.compare()

if __name__=="__main__":
    unittest.main(verbosity=2)
