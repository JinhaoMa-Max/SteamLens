# 自包含交互报告。滑块只展示训练集，不提供测试集试调。
x=read.csv("comparison.csv");y=read.csv("by_run.csv")
u=read.csv("../oof.csv")
k=seq(720,940)/10
grid=t(vapply(k,function(t){
 a=u$broad>=t
 c(sum(a&u$truth==1),sum(a&u$truth==0))
},numeric(2)))
stopifnot(all(grid[k==81.4,]==c(834,1206)),nrow(x)==51)
m=x[x$model=="broad",]
labels=c("原网格最大 F1","全部分界点最大 F1","ROC 距左上角最近","约登指数最大","误报与漏报等价","漏报代价为误报两倍","三次合并最大 F1","三次合并 ROC 最近","三次合并约登指数","三次合并等价损耗","三次合并漏报代价加倍")
html=c('<!DOCTYPE html><html lang="zh-CN"><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1"><title>SteamLens · 分类阈值比较</title><style>',
readLines("../../style.css",encoding="UTF-8"),
'section{background:#f0f7f6;padding:18px 24px}input{width:100%;accent-color:#00796d}output{font-weight:700;color:#00685f}small{color:#476776}h2{margin-top:30px}td,th{white-space:nowrap}td:first-child,th:first-child{text-align:left}table{text-align:right}svg{width:100%;display:block}button{cursor:pointer;padding:.4em .8em;background:white;border:1px solid #7aaaad;border-radius:5px;color:#095f5e;margin:4px}</style><body>
<header><h1>调阈值还能提高 F1 吗？</h1><p class="subtitle">SteamLens　/　成员 C　/　第 10 章第 26 页</p></header>
<p><strong>扩展标签模型建议保留 81.4 分。</strong> 首轮训练得到的精确分界点是 81.372457，按一位小数报告就是 81.4。使用完整精度时，测试集多 1 次误报，F1 从 0.5387 变为 0.5381。实际好评率达到 90% 才算高口碑。分数表示模型预测的连续好评率，不能解释成达标概率。</p>
<h2>为什么阈值在 81 分附近</h2>
<p>5,289 款训练游戏分成五折，每次用四折拟合，预测留出的另一折。合并后，每款游戏都有一个模型未用它训练时给出的分数。原方案从 0 到 100 每隔 0.1 分计算 F1，取最高值。F1 等于 2 倍命中数除以候选数与实际达标数之和。</p>
<section><strong>拖动门槛查看首轮训练折外表现</strong><br><small>蓝色为召回率，橙色为精确率，绿色为 F1。只显示 72 到 94 分的区间，实际选点使用全部分数。</small>
<svg viewBox="0 0 720 220" id="chart" role="img" aria-label="阈值提高时，召回率降低，精确率总体上升，F1 在 81 分附近达到高点"></svg>
<label>入选分数 ≥ <output id="v"></output><input type="range" id="s" min="720" max="940" step="1" value="814"></label>
<div id="res" aria-live="polite"></div><button onclick="pick(807)">80.7 分</button><button onclick="pick(814)">81.4 分</button><button onclick="pick(850)">85 分</button><button onclick="pick(900)">90 分</button></section>
<h2>固定阈值后，在同一测试集比较</h2>
<p>ROC 最近点最小化误报率与漏报率的平方和。约登指数最大化召回率与特异度之和减 1。最小损耗法按误报和漏报的代价加权，两个代价比例是教学情景。三者都不保证 F1 最高。更改门槛不改变排序，扩展标签模型的 AUC 始终为 0.7611。</p>
<table><thead><tr><th>训练集选点规则</th><th>阈值</th><th>测试 F1</th><th>精确率</th><th>召回率</th><th>误报</th><th>漏报</th></tr></thead><tbody>',
sprintf('<tr><td>%s</td><td>%.4f</td><td>%.4f</td><td>%.2f%%</td><td>%.2f%%</td><td>%d</td><td>%d</td></tr>',labels,m$cut,m$F1,m$precision*100,m$recall*100,m$FP,m$FN),
'</tbody></table><p>前三种精确选点方法在首轮碰巧一致。81.4 与 81.372457 在首轮训练折外的 F1 分别为 0.5053 和 0.5067。合并三次五折预测，按相同权重累计每款游戏的三次判断，得到 80.7068 分，测试集多找回 7 款，也多误报 41 款。三次分折均来自同一批训练游戏。</p>
<h2>如果成员 C 要输出达标概率</h2>
<p>改进 Logistic 的原概率阈值为 0.196。ROC 最近点选出约 0.22405，测试 F1 从 0.4865 到 0.4959，误报从 412 降至 330，漏报从 82 增至 103。精确率从 36.22% 到 39.23%，召回率从 74.05% 降至 67.41%。其训练折外 F1 从 0.4799 略降至 0.4789，无法确认这一测试提升可以复现。</p>
<p>本轮没有重新拟合模型。先在训练预测中比较全部不同分数，达到阈值即入选，并列取较低阈值。再在 1,325 款原测试游戏中核对锁定的规则。该测试集已用于多轮比较，结论仅供探索。表格为显示而四舍五入，精确值见结果文件。</p>
<p><a href="comparison.csv">六个模型的规则比较</a>　·　<a href="by_run.csv">逐轮训练指标</a>　·　<a href="01_select.R">阈值选择</a>　·　<a href="02_test.R">测试核对</a></p><small>结果表中 train_F1 按 runs 所示的轮数合并计算。original 是原阈值，带 pooled 前缀的是合并三次选点，其余使用第一轮。broad 表示扩展标签模型，logistic 表示改进 Logistic。</small>
<script>const g=[',
paste(sprintf("[%d,%d]",grid[,1],grid[,2]),collapse=","),
'];const by=id=>document.getElementById(id),s=by("s"),chart=by("chart"),x=i=>42+650*i/220,y=v=>188-170*v;
const stats=([a,b])=>[a/1261,a/(a+b),2*a/(1261+a+b)];
let svg="";
for(let j=0;j<=4;j++)svg+="<path stroke=#cfdfdf d=\\"M42 "+y(j/4)+"h650\\"/><text x=3 y="+(y(j/4)+5)+" font-size=13>"+j/4+"</text>";
for(let i=0;i<=220;i+=20)svg+="<text text-anchor=middle font-size=13 x="+x(i)+" y=211>"+(72+i/10)+"</text>";
["#2675ae","#bd6019","#008267"].forEach((c,j)=>{svg+="<polyline fill=none stroke="+c+" stroke-width=3 points=\\""+g.map((p,i)=>x(i)+","+y(stats(p)[j])).join(" ")+"\\"/>"});
chart.innerHTML=svg+"<path stroke=#254456 stroke-dasharray=5,3 id=mark />";
function pick(t){s.value=t;const i=t-720,[a,b]=g[i],[r,p,f]=stats(g[i]);by("v").textContent=(t/10).toFixed(1);by("mark").setAttribute("d","M"+x(i)+" 14V190");by("res").textContent="F1 "+f.toFixed(4)+"　精确率 "+(100*p).toFixed(2)+"%　召回率 "+(100*r).toFixed(2)+"%　误报 "+b+"　漏报 "+(1261-a)}
s.oninput=()=>pick(+s.value);pick(814);
</script></body></html>')
writeLines(enc2utf8(html),"阈值比较.html",useBytes=TRUE)
