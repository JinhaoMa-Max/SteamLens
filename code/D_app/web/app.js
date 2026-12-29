const {createApp,ref,computed,watch,onMounted}=Vue
const labels={action_arcade:'动作街机',casual_puzzle:'休闲解谜',rpg_adventure:'角色扮演 / 冒险',strategy_sim:'策略模拟',other:'其他'}
const flags={fg_any_multi:'多人玩法',fg_coop:'合作',fg_online_coop:'在线合作',fg_online_pvp:'在线 PvP',T_has_demo:'试玩版',platform_mac:'macOS',platform_linux:'Linux',fg_early_access:'抢先体验',fg_zh_cn_audio:'简中配音'}
const fields={...flags,genre_cluster:'类型',release_year:'参照年',T_release_month:'月份',fg_final_usd:'价格',fg_audio_count:'配音数',fg_languages:'支持语言',fg_genres:'细分类型',fg_tags5:'商店标签',fg_developers:'开发商',fg_publishers:'发行商'}
const chinese={'English':'英语','French':'法语','German':'德语','Simplified Chinese':'简体中文','Traditional Chinese':'繁体中文','Russian':'俄语','Spanish - Spain':'西班牙语','Italian':'意大利语','Korean':'韩语','Portuguese - Brazil':'葡萄牙语（巴西）','Japanese':'日语','Polish':'波兰语'}
const nav=['研究总览','市场洞察','关注度分析','口碑分析','应用']
const slugs=['home','market','attention','rating','app']
const studies=[
 {title:'哪些游戏进入了样本？',desc:'两张表有重叠作品，评测来源也不同。主表用于建模，参照表用于检查覆盖偏差，不能合并计数。',metrics:[['主表','6,614 款'],['参照表','74,333 款'],['训练 / 测试','5,289 / 1,325']],plots:[
 ['A/fig1_transform','数据预处理','按 AppID 对齐付费作品，核对发行日期、缺失值及正负评测合计。保留爆款，使用 log(1 + 评测量) 缓解长尾。'],
 ['A/fig3_year_price','年份与价格','展示价格可能包含折扣，不能直接作为首发定价。不同年份的累计评测窗口也不同。'],
 ['A/fig4_genre','游戏类型','相似作品按大类、多人玩法与价格档精确筛选。'],
 ['A/fig7_reference_indie','样本覆盖','主表偏向已有关注度的付费作品。低关注度新游戏的表现可能被高估。'],
 ['A/fig8_split','训练与留出','固定 AppID 划分，确保两套模型使用同一训练集和测试集。']]},
 {title:'多人玩法会放大语言组差异吗？',desc:'应用使用 Gen2e 估算典型评测量，纳入具体语种、游戏标签和发行商差异。基础模型中多人组的语言差距更大，加入这些信息后，交互项不再显著。',metrics:[['Gen2e 测试 R²','0.503'],['Gen2e 对数 RMSE','1.194'],['M3 基准 R²','0.279']],plots:[
 ['B/fig1_group4_interaction','四组比较','按多人玩法和是否达到 10 种语言分组，观察两条线的斜率差。'],
 ['B/fig5_simple_slopes','回归与区间','M3 交互项为 +0.502，HC3 稳健 95% 置信区间为 [0.267, 0.737]，单位是对数评测量。'],
 ['B/fig4_diagnostics','残差诊断','基础模型 M3 的残差方差不齐，采用 HC3 稳健标准误。此图用于诊断基础模型。'],
 ['B/stage1_model_evolution','三阶段优化','应用采用课内优化模型 Gen2e。对训练中未出现过的发行商，测试子组 R² 为 0.353，估算需谨慎。'],
 ['B/stage5_interaction_across_gens','稳健性','加入更多特征后，交互项降至 +0.089（p = 0.294）。不能把基础模型中的差距归因于翻译。']]},
 {title:'有多少游戏能达到 90% 好评？',desc:'课内优化版 C-course-broad-v1 使用扩展标签和发行商随机截距，再把分数校准为高口碑概率。未见发行商的随机截距按零处理。',metrics:[['测试 AUC','0.7611'],['F1','0.5387'],['召回率','71.52%']],plots:[
 ['C/06_attention_rating','关注度与口碑','以评测量中位数和 90% 好评率划分四个区域。橙色点代表好评率达标、评测量低于中位数的游戏。'],
 ['C/01_rating_distribution','好评率分布','每款游戏权重相同。虚线标出 90% 的好评率门槛。'],
 ['C/02_high_rating_share','高口碑占比','样本中约四分之一的游戏达到 90% 好评率。'],
 ['C/03_language_play','语言与玩法','在多人和非多人游戏中，支持至少 10 种语言的组达标比例都更高。这里尚未控制其他条件。'],
 ['C/04_genre_price','类型与价格','对比不同类型和价格档的好评率。箱体覆盖每组中间 50% 的游戏。'],
 ['C/05_review_scales','评测量变换','少数热门作品的评测量极高。对数变换后，更容易看清其余游戏的分布。']]}
]
const num=x=>Math.round(x).toLocaleString('zh-CN')
const pct=x=>(100*x).toFixed(2)+'%'
const copy=x=>JSON.parse(JSON.stringify(x))
async function api(path,body){
 const res=await fetch('/api/'+path,body?{method:'POST',headers:{'Content-Type':'application/json'},body:JSON.stringify(body)}:{})
 const data=await res.json()
 if(!res.ok)throw Error(data.detail)
 return data
}
createApp({setup(){
 const tab=ref(0),plot=ref(0),cat=ref(null),plans=ref([]),result=ref(null),busy=ref(false),error=ref(''),answer=ref(''),aiError=ref(''),asking=ref(false),sample=ref(0)
 let revision=0
 function route(){
  const slug=location.hash.slice(1)
  if(['compare','advisor'].includes(slug)) history.replaceState(null,'','#app')
  tab.value=Math.max(0,slugs.indexOf(location.hash.slice(1)))
  plot.value=0
  window.scrollTo(0,0)
 }
 route();window.addEventListener('hashchange',route)
 const study=computed(()=>studies[tab.value-1])
 const diffs=computed(()=>Object.keys(fields).filter(k=>JSON.stringify(plans.value[0]?.[k])!==JSON.stringify(plans.value[1]?.[k])))
 const selected=computed(()=>result.value?.similar[sample.value])
 const recommendation=computed(()=>{
  if(!answer.value||!result.value)return ''
  const choice=answer.value.choice
  if(choice==='暂不选择')return '先不定首发方案'
  const [a,b]=result.value.plans
  const chosen=choice==='甲'?a:b
  return '建议首发选方案'+choice+(a.fg_lang_count!==b.fg_lang_count?'，先支持 '+chosen.fg_lang_count+' 种语言':'')
 })
 const caution=computed(()=>result.value?.reputation.map((c,i)=>
  c.sparse?'方案'+(i?'乙':'甲')+'只有 '+c.matched_n+' 款相近游戏可供参考，口碑预测需要谨慎看待。':''
 ).join('')||'')
 watch(plans,()=>{revision++;result.value=null;error.value=answer.value=aiError.value=''}, {deep:true,flush:'sync'})
 function reset(){plans.value=copy(cat.value.examples).map(p=>({...p,fg_languages:p.fg_languages.split('|')}))}
 function payload(){return plans.value.map(p=>({...p,fg_languages:p.fg_languages.join('|')}))}
 function toggle(p,k){
  if(k==='fg_any_multi'&&!p[k])p.fg_online_pvp=p.fg_coop=p.fg_online_coop=0
  if(['fg_online_pvp','fg_coop','fg_online_coop'].includes(k)&&p[k])p.fg_any_multi=1
  if(k==='fg_online_coop'&&p[k])p.fg_coop=1
  if(k==='fg_coop'&&!p[k])p.fg_online_coop=0
 }
 async function calculate(){
  const id=revision
  busy.value=true;error.value='';result.value=null;sample.value=0;answer.value=aiError.value=''
  try{
   for(const p of plans.value){
    if(!p.fg_languages.length)throw Error('每套方案至少选择一种语言。')
    if(p.fg_audio_count>p.fg_languages.length)throw Error('配音数不能多于支持的语言数。')
    if(p.fg_zh_cn_audio&&(!p.fg_languages.includes('Simplified Chinese')||!p.fg_audio_count))throw Error('简中配音需要选择简体中文，且配音数至少为 1。')
   }
   const d=await api('compare',payload())
   if(!d.attention.every(row=>row.model==='Gen2e'))throw Error('本地服务仍在使用旧模型。请关闭原服务，重新运行 start.cmd 后再计算。')
   if(id===revision){result.value=d;setTimeout(()=>document.querySelector('#results')?.scrollIntoView({behavior:'smooth'}),40)}
  }catch(e){if(id===revision)error.value=e.message}finally{busy.value=false}
 }
 async function advise(){
  const id=revision;asking.value=true;answer.value=aiError.value=''
  try{const d=await api('advice',payload());if(id===revision){
   answer.value=d.answer
   requestAnimationFrame(()=>document.querySelector('.advisor')?.scrollIntoView({behavior:'smooth',block:'center'}))
  }}
  catch(e){if(id===revision)aiError.value=e.message}finally{asking.value=false}
 }
 onMounted(async()=>{try{cat.value=await api('catalog');reset()}catch(e){error.value=e.message}})
 const delta=computed(()=>{const d=result.value;if(!d)return ''
 const n=Math.round(d.attention[1].reviews_median_hat-d.attention[0].reviews_median_hat)
 const v=+(100*(d.reputation[1].probability-d.reputation[0].probability)).toFixed(2)
 return '乙相对甲，典型评测量估计差 '+(n>0?'+':'')+num(n)+' 条，高口碑概率差 '+(v>0?'+':'')+v.toFixed(2)+' 个百分点。'})
 return {cat,plans,tab,plot,nav,slugs,labels,flags,fields,chinese,study,copy,num,pct,diffs,reset,toggle,calculate,result,error,busy,sample,selected,delta,answer,aiError,asking,advise,recommendation,caution}
}}).mount('#app')
