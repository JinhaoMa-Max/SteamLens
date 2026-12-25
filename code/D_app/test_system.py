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
        self.assertEqual([p["reviews_median_hat"] for p in d["attention"]],[721.8,4173.7])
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
        self.assertEqual([p["reviews_median_hat"] for p in d["attention"]],[719.4,2509.1])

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
            for content,status in [("增加999条",503),("建议验证本地化需求",200)]:
                fake.return_value.__enter__.return_value.read.return_value=json.dumps(
                    {"choices":[{"message":{"content":content}}]})
                self.assertEqual(self.client.post("/api/advice",json=self.plans).status_code,status)
        self.compare()

if __name__=="__main__":
    unittest.main(verbosity=2)
