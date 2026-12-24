// 从仓库或交接包的根目录运行 node code/C_course_test.js
const assert = require("node:assert/strict");
require("../models/C_course_data.js");
require("./C_course.js");
const d=globalThis.SteamLensCourseData;
assert.equal(d.version,"C-course-broad-v1");
function compare(row, expected) {
  const result=SteamLensCourse.predict(row);
  for(const [key,value] of Object.entries(expected)){
    if(typeof value==="number") assert.ok(Math.abs(result[key]-value)<1e-9,key+" 不一致");
    else assert.equal(result[key],value);
  }
  return result;
}
const answers=d.examples.map((row,i)=>compare(row,d.expected[i]));
assert.ok(Math.abs(answers[0].probability-0.248112117606531)<1e-8);
assert.ok(Math.abs(answers[1].probability-0.268191685171465)<1e-8);
const first=d.examples[0];
for(const change of [{release_year:2026},{fg_languages:"English||French"},
  {fg_languages:"English|English|French"},{fg_lang_ge10:1},{T_price_bin:"unknown"},
  {fg_any_multi:0},{fg_tags5:undefined}]) {
  assert.throws(()=>SteamLensCourse.predict({...first,...change}));
}
const replaced={...first,fg_publishers:"Example absent publisher",fg_final_usd:""};
const unknown=SteamLensCourse.predict(replaced);
const explicit=SteamLensCourse.predict({...first,fg_final_usd:6.99});
const self=SteamLensCourse.predict({...replaced,fg_developers:replaced.fg_publishers});
assert.equal(unknown.known_publisher,false);
assert.equal(unknown.price_imputed,true);
assert.ok(Math.abs(unknown.score-explicit.score)<1e-9);
assert.ok(Math.abs(self.score-unknown.score-d.w.same)<1e-9);
console.table(answers);
console.log("JavaScript course-runtime tests passed.");
// 可选，接收仓库全量复核生成的跨语言样例。
if(process.argv[2]){
  const data=JSON.parse(require("node:fs").readFileSync(process.argv[2],"utf8"));
  assert.equal(data.inputs.length,1325);
  data.inputs.forEach((row,i)=>compare(row,data.expected[i]));
  console.log("All 1325 held-out games matched across R and JavaScript.");
}
