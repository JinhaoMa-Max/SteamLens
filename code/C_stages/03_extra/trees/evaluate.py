from train import *
import joblib,html
from sklearn.model_selection import GroupKFold
def csv(f,x): x.to_csv(f+'.csv',index=False,encoding='utf-8-sig')
locked=pd.read_csv('locked.csv',float_precision='round_trip').set_index('model')
winner=locked.index[0]
test=d.loc[sp.split=='test'].copy()
assert len(test)==1325 and np.all((10*d.total_positive>=9*d.reviews)==d.high_rating_90)
z=test.high_rating_90.to_numpy()
assert z.sum()==316
pred=fit(train,test,True)
course=read(prev/'predictions.csv');prior=read(ridge/'holdout_scores.csv')
for r in [course,prior]:
    assert r.index.equals(test.index) and np.array_equal(r.truth,z)
cuts={'M2':.21,'Studio':.24,'broad':81.4,'odds':84.2,**locked.cut.to_dict()}
pred['M2']=prior.M2;pred['Studio']=prior.Studio;pred['broad']=course.broad;pred['odds']=course.odds
assert pred.index.equals(test.index) and np.isfinite(pred.to_numpy()).all()
known={}
for col,short in [('fg_publishers','pub'),('fg_developers','dev')]:
    known[short]=test[col].map(key).isin(set(train[col].map(key))-{''}).to_numpy()
groups={'all':np.ones(len(z),bool),'known_pub':known['pub'],'new_pub':~known['pub'],'new_dev':~known['dev'],'new_both':~known['pub']&~known['dev']}
rows=[]
for g,idx in groups.items():
    for m,c in cuts.items():
        rows.append(dict(group=g,model=m,cut=c,n=int(idx.sum()),**scores(z[idx],pred[m].to_numpy()[idx],c)))
table=pd.DataFrame(rows)
csv('groups',table)
full=table[table.group=='all'].set_index('model')
full.to_csv('test.csv')
print('LOCKED',winner,flush=True)
print(full.round(5).to_string(),flush=True)
print(table[table.model.isin([winner,'broad','Studio'])].round(4).to_string(index=False),flush=True)
assert abs(full.loc['broad','F1']-.53873659118)<1e-8 and abs(full.loc['Studio','F1']-.53066332916)<1e-8
flag=(pred[list(cuts)]>=pd.Series(cuts)).astype(int)
pred.insert(0,'truth',z)
pred.to_csv('predictions.csv')
flag.insert(0,'truth',z)
flag.to_csv('calls.csv')
for m in cuts:
    pos=flag[m].to_numpy()
    assert abs(2*np.dot(z,pos)/(z.sum()+pos.sum())-full.loc[m,'F1'])<1e-9
    assert full.loc[m,'TP']+full.loc[m,'FN']==316
def delta(idx,m):
    zz=z[idx]
    def f(j):
        p=flags[j][idx]
        return 2*np.dot(zz,p)/(zz.sum()+p.sum())
    return f(winner)-f(m)
flags={j:flag[j].to_numpy() for j in cuts}
rng=np.random.default_rng(20261224)
pub=test.fg_publishers.map(key).to_numpy().astype(object)
for i in np.where(pub=='')[0]:pub[i]=f'__missing_{i}'
code=pd.factorize(pub)[0]
n=1+code.max()
boot=[]
comp=['broad','Studio','M2','odds']
for unit in ['game','publisher']:
    vals=[]
    for j in range(3000):
        if unit=='game':ix=rng.integers(len(z),size=len(z))
        else:
            count=np.bincount(rng.integers(n,size=n),minlength=n)
            ix=np.repeat(np.arange(len(z)),count[code])
        vals.append([delta(ix,m) for m in comp])
    for m,(lo,hi) in zip(comp,np.quantile(vals,[.025,.975],axis=0).T):
        boot.append(dict(unit=unit,reference=m,delta=delta(np.arange(len(z)),m),low=lo,high=hi))
ci=pd.DataFrame(boot);csv('paired',ci)
print(ci.round(5).to_string(index=False),flush=True)
print(pd.read_csv('byrun.csv').query('model==@winner').to_string(index=False),flush=True)
# 从磁盘恢复训练好的模型，对全部测试行复算
saved=joblib.load('models.joblib')
T=saved['vectorizer'].transform(inputs(test))
wg=T.multiply(saved['weights']).tocsr()
_,ct=company(train,test)
tg=np.column_stack([T[:,saved['keep']].toarray(),ct])
corp=np.array([s.startswith(('dev:','pub:')) for s in saved['vectorizer'].get_feature_names_out()])
tags=np.array([s.startswith(('tag:','order:')) for s in saved['vectorizer'].get_feature_names_out()])
for m,model in saved['fits'].items():
    if m.startswith('gb'): v=model.booster_.predict(tg,num_threads=3)
    elif m=='trees':v=model.predict(tg)
    elif m=='binary':v=model.predict_proba(wg)[:,1]
    elif m=='title':v=model.predict(hstack([wg,saved['tf'].transform(test.name)*3.5]))
    elif m=='ridge_nofirm':v=model.predict(wg[:,~corp])
    elif m=='ridge_notags':v=model.predict(wg[:,~tags])
    else:v=model.predict(wg)
    assert np.allclose(v,pred[m])
assert np.allclose(pred['mix'],.5*pred.title+.3*pred.gb_cont+.2*pred.trees)
assert np.allclose(pred['blend'],.7*pred['mix']+.3*(2.2+.5*logit(np.clip(pred.binary,.001,.999))))
print('verified scores and reload',flush=True)
labels={'M2':'原始 Logistic','Studio':'上次课外岭 Logistic','broad':'课内扩展标签','odds':'课内训练首选','ridge_all':'分组加权岭回归','ridge_nofirm':'岭回归去掉厂商标识','ridge_notags':'岭回归去掉商店标签','binary':'分组加权岭 Logistic','title':'岭回归加游戏名文字特征','gb_cont':'LightGBM 回归','gb_binary':'LightGBM 分类','trees':'极端随机树回归','mix':'三模型加权平均','blend':'再融合分类得分'}
def name(m):return ('★ ' if m==winner else '')+labels[m]
groupsCN={'all':'全部','known_pub':'已见发行商','new_pub':'未见发行商','new_dev':'未见开发商','new_both':'两者均未见'}
def tab(headers,rows):
    return '<table><thead><tr>'+''.join('<th>'+v+'</th>' for v in headers.split())+'</tr></thead><tbody>'+''.join('<tr>'+''.join('<td>'+str(v)+'</td>' for v in row)+'</tr>' for row in rows)+'</tbody></table>'
css=Path('../../02_course/style.css').read_text(encoding='utf-8-sig')
a=full.loc[winner];b=full.loc['broad']
report=['<!DOCTYPE html><html lang="zh-CN"><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1"><title>SteamLens 课外优化</title><style>'+css+'td,th{text-align:right;white-space:nowrap}td:first-child,th:first-child{text-align:left}body{max-width:1150px}tr:has(td strong){background:#dff3ed}</style><body>',
'<header><h1>高口碑游戏筛选能否进一步改善？</h1><p class="subtitle">SteamLens　/　成员 C　/　课外方法复核</p></header>',
f'<p>按训练折外 F1 选出 <strong>{labels[winner]}</strong>。原测试集 F1 为 <strong>{a.F1:.4f}</strong>，比课内扩展标签模型变化 {a.F1-b.F1:+.4f}。命中数变化 {a.TP-b.TP:+.0f} 款，误报数变化 {a.FP-b.FP:+.0f} 款。历史测试集已多次比较，结果属探索性。</p>',
'<h2>同一批 1,325 款测试游戏</h2><p>高口碑始终指实际好评率至少 90%，共 316 款。★ 是在查看本轮测试预测前按训练表现选出的新方案。旧方案沿用各自的阈值。新方案训练 F1 为三次五折的预测合并计数，包含阈值选择过程。</p>']
def line(m,v):
    return [name(m),f'{locked.loc[m,"F1"]:.4f}' if m in locked.index else '—',f'{v.AUC:.4f}',f'{v.F1:.4f}',f'{v.Precision:.2%}',f'{v.Recall:.2%}',int(v.TP),int(v.FP),int(v.FN)]
report.append(tab('模型 训练F1 测试AUC 测试F1 精确率 召回率 命中 误报 漏报',[line(m,v) for m,v in full.iterrows()]))
report+=['<h2>差异是否稳定</h2><p>以训练首选减去旧方案，分别按游戏和发行商配对重抽 3,000 次。下面是 F1 差值的 95% 百分位区间。跨过零意味着本次证据不足以确认提升。区间只反映固定预测下测试样本的波动，没有纳入重新训练、选模和多次查看测试集的影响。</p>',
tab('参照模型 F1差值 按游戏区间 按发行商区间',[[labels[m],f'{a.F1-full.loc[m,"F1"]:+.4f}']+[f'[{r.low:+.4f}, {r.high:+.4f}]' for r in ci[ci.reference==m].itertuples()] for m in comp]),
'<h2>在训练中没有见过的厂商</h2><p>按小写化、整理空格后的完整厂商名称匹配。缺失视为未见。各组有重叠。</p>',
tab('测试范围 数量 课内F1 新方案F1 新方案AUC 精确率 召回率',[[groupsCN[g],int(t.n.iloc[0]),f"{t.set_index('model').loc['broad','F1']:.4f}"]+[f'{v:.4f}' for v in t.set_index('model').loc[winner,['F1','AUC','Precision','Recall']]] for g,t in table.groupby('group',sort=False)]),
f'<h2>怎样理解这个分数</h2><p>新方案按各自训练预测所有不同分数搜索 F1 最高的分界，达到门槛即入选。首选分界为 {a.cut:.7f}，仅适用于该模型。回归目标为好评率截在 0.001 至 0.999 后的 logit。回归与融合得到的是排序分数，不能解读为达标概率。分类模型直接拟合达标标签，尚未专门校准。</p>',
'<p>固定使用原 5,289 款训练游戏，沿用课内三次五折。输入包括发行时间、语言和语音、玩法、平台、类型、试玩、价格、标题特征与厂商等，商店标签排除部分直接涉及声誉的词。岭模型对不同变量组使用不同缩放，标题模型另用游戏名字符片段；树模型按训练折筛出出现至少 18 次的特征，并在训练折内部再分五折汇总其他作品的厂商得分。评测数量和好差评数只用来构造响应，不作为本款游戏的输入。未拼接参照表。</p>',
'<p>三模型按标题岭回归、提升树回归和极端随机树 5∶3∶2 混合，再融合方案给分类得分 30% 权重。参数和权重均为本次试验设置。比较去厂商标识、去商店标签与完整岭回归可观察信息来源的影响。各模型分别选阈值，F1 同时受排序与门槛影响。</p>',
'<p>商店标签和价格可能在发售后改变，同厂商的其他游戏也可能较晚发行。这里衡量历史样本筛选能力，不能据此推定发售前准确度，或断言多语言支持会改善口碑。</p>',
'<p><a href="locked.csv">训练选择</a> · <a href="byrun.csv">逐轮分数</a> · <a href="test.csv">测试表现</a> · <a href="groups.csv">厂商分组</a> · <a href="paired.csv">配对比较</a> · <a href="calls.csv">逐款分类</a></p></body></html>']
page='\n'.join(report).replace('；','。')
Path('课外优化报告.html').write_text(page,encoding='utf-8')
assert page.count('<table>')==3 and all(Path(f).exists() for f in re.findall('href="([^"]+)"',page))
print('report saved')
