from pathlib import Path
import numpy as np, pandas as pd, re
from scipy.special import logit,expit
from sklearn.feature_extraction import DictVectorizer
from sklearn.feature_extraction.text import TfidfVectorizer
from sklearn.linear_model import Ridge, LogisticRegression
from sklearn.model_selection import KFold
from sklearn.ensemble import ExtraTreesRegressor
from scipy.sparse import hstack,csr_matrix
from lightgbm import LGBMRegressor,LGBMClassifier

src=Path('../../../../data')
prev=Path('../../02_course/F1复核')
ridge=Path('../ridge')
def read(f): return pd.read_csv(f,index_col='appid').sort_index()
d=read(src/'Steam_enriched.csv')
sp=read(src/'A_split.csv')
assert d.index.is_unique and d.index.equals(sp.index)
train=d.loc[sp.split=='train'].copy()
assert len(train)==5289 and (train.high_rating_90==1).sum()==1261
# 仅使用明确列出的商店属性。AppID 只关联，不入模。
exclude={'Classic','Great Soundtrack','Cult Classic','Masterpiece','Well-Written','Award-Winning','Replay Value'}
nums='release_year T_release_month num_genres T_has_demo platform_mac platform_linux fg_lang_count fg_audio_count fg_zh_cn_audio fg_any_multi fg_coop fg_online_coop fg_online_pvp fg_early_access fg_lang_ge10'.split()
def key(s):
    return ' '.join(str(s).lower().split()) if pd.notna(s) else ''
def inputs(df):
    rows=[]
    for q in df.itertuples():
        f={c:float(getattr(q,c)) if pd.notna(getattr(q,c)) else 0. for c in nums}
        f['release_year']=(q.release_year-2017)/3
        f['T_release_month']=(q.T_release_month-6)/6
        f['num_genres']/=3
        f['fg_lang_count']=np.log1p(q.fg_lang_count)
        f['fg_audio_count']=np.log1p(q.fg_audio_count)
        f['audio_ratio']=q.fg_audio_count/max(1,q.fg_lang_count)
        f['int']=q.fg_any_multi*q.fg_lang_ge10
        f['has_audio']=int(q.fg_audio_count>0)
        f['price_bin']=int(q.T_price_bin[0])
        price=q.fg_final_usd
        f['price']=np.log1p(price if pd.notna(price) else [2.5,7.5,15,25,35][f['price_bin']])
        f['p2']=(f['price']-1.5)**2
        f['p_diff']=f['price']-np.log1p([2.5,7.5,15,25,35][f['price_bin']])
        f['name_length']=np.log1p(len(q.name))
        f['has_digit']=int(any(c.isdigit() for c in q.name))
        f['nonascii']=int(not q.name.isascii())
        f['year:'+str(q.release_year)]=1
        f['month:'+str(q.T_release_month)]=1
        f['price:'+q.T_price_bin]=1
        f['type:'+q.genre_cluster]=1
        for col,sep,prefix in [(q.fg_languages,'|','l:'),(q.fg_genres,',','g:'),(q.fg_tags5,'|','tag:')]:
            items=[s for s in str(col).split(sep) if s not in exclude] if pd.notna(col) else []
            for s in items: f[prefix+s]=1
            if prefix=='tag:':
                for j,s in enumerate(items[:2]): f['order:'+s]=1-.4*j
        for k,v in [('dev:',key(q.fg_developers)),('pub:',key(q.fg_publishers))]:
            if v: f[k+v]=1
        f['same']=int(bool(key(q.fg_developers)) and key(q.fg_developers)==key(q.fg_publishers))
        rows.append(f)
    return rows
def target(a):
    r=a.total_positive.to_numpy()/a.reviews.to_numpy()
    return logit(np.clip(r,.001,.999))
def company(a,b):
    # 给树模型提供同厂商其他作品的信息。每一条训练行内层交叉拟合，验证行仅用外层训练。
    def transform(x,y):
        v=target(x)
        res=[]
        for col in ['fg_developers','fg_publishers']:
            keys=x[col].map(key)
            t=pd.DataFrame({'k':keys,'v':v})
            t=t[t.k!=''].groupby('k').v.agg(['sum','count'])
            u=t.reindex(y[col].map(key)).fillna(0)
            n=u['count'].to_numpy()
            res.extend([np.log1p(n),(u['sum'].to_numpy()-n*v.mean())/(n+1.8)])
        return np.column_stack(res)
    z=np.zeros((len(a),4))
    for i,j in KFold(5,shuffle=True,random_state=729).split(a):
        z[j]=transform(a.iloc[i],a.iloc[j])
    return z,transform(a,b)
def fit(a,b,save=False):
    va=DictVectorizer(sort=True)
    x=va.fit_transform(inputs(a));t=va.transform(inputs(b))
    cols=va.get_feature_names_out()
    freq=np.asarray((x!=0).sum(0)).ravel()
    corp=np.array([s.startswith(('dev:','pub:')) for s in cols])
    tags=np.array([s.startswith(('tag:','order:')) for s in cols])
    w=np.array([3.2 if c else .7 if s.startswith('order:') else 1. if h else 1.45 for s,c,h in zip(cols,corp,tags)])
    z=target(a)
    y=a.high_rating_90.to_numpy()
    pred={};fits={}
    def model(n,m,X,T,resp=z,clf=False):
        m.fit(X,resp)
        if n.startswith('gb'):
            v=m.booster_.predict(T,num_threads=3)
        else:
            v=m.predict_proba(T)[:,1] if clf else m.predict(T)
        pred[n]=v
        if save: fits[n]=m
    X=x.multiply(w).tocsr();T=t.multiply(w).tocsr()
    def rr(n,A,B,alpha=16):
        model(n,Ridge(alpha=alpha,solver='lsqr',tol=1e-6),A,B)
    rr('ridge_all',X,T)
    rr('ridge_nofirm',X[:,~corp],T[:,~corp])
    rr('ridge_notags',X[:,~tags],T[:,~tags])
    model('binary',LogisticRegression(C=.35,max_iter=800,tol=1e-6),X,T,y,True)
    tf=TfidfVectorizer(analyzer='char_wb',ngram_range=(3,5),min_df=2,sublinear_tf=True)
    xa=tf.fit_transform(a.name);xb=tf.transform(b.name)
    rr('title',hstack([X,xa*3.5]),hstack([T,xb*3.5]))
    cf,ct=company(a,b)
    keep=(freq>=18)&~corp
    Xg=np.column_stack([x[:,keep].toarray(),cf])
    Tg=np.column_stack([t[:,keep].toarray(),ct])
    cfg=dict(n_estimators=190,learning_rate=.045,num_leaves=12,min_child_samples=28,
             colsample_bytree=.7,reg_lambda=4.,verbosity=-1,deterministic=True,force_col_wise=True,n_jobs=3,random_state=39)
    model('gb_cont',LGBMRegressor(**cfg),Xg,Tg)
    model('gb_binary',LGBMClassifier(**cfg),Xg,Tg,y,True)
    model('trees',ExtraTreesRegressor(n_estimators=200,min_samples_leaf=3,max_features=.42,n_jobs=4,random_state=177),Xg,Tg)
    # 固定权重，只形成排序分数。从概率转成同数量级的 log odds，未作概率校准。
    pred['mix']=.5*pred['title']+.3*pred['gb_cont']+.2*pred['trees']
    pred['blend']=.7*pred['mix']+.3*(2.2+.5*logit(np.clip(pred['binary'],.001,.999)))
    if save:
        import joblib
        joblib.dump(dict(fits=fits,vectorizer=va,weights=w,keep=keep,tf=tf), 'models.joblib',compress=3)
    return pd.DataFrame(pred,index=b.index)
