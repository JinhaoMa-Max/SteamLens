from models import *
from sklearn.metrics import roc_auc_score
def scores(z,p,c):
    tp=int(((p>=c)&(z==1)).sum());fp=int(((p>=c)&(z==0)).sum());fn=int(z.sum())-tp
    return dict(AUC=roc_auc_score(z,p),F1=2*tp/(2*tp+fp+fn),Precision=tp/(tp+fp),Recall=tp/(tp+fn),TP=tp,FP=fp,FN=fn,TN=len(z)-tp-fp-fn)
def select(z,p):
    # 最大片段中取最高 F1；遍历全部训练分数，不查看测试表现。
    ix=np.argsort(-p)
    f=2*np.cumsum(z[ix])/(z.sum()+np.arange(1,len(p)+1))
    ends=np.r_[p[ix][:-1]!=p[ix][1:],True]
    return p[ix][np.argmax(f*ends)]
def run():
    folds=read(prev/'oof.csv')[['fold']].rename(columns={'fold':'first'})
    assert folds.index.equals(train.index)
    other=pd.read_csv(prev/'repeat_oof.csv')
    for seed,h in other[other['mode']=='broad'].groupby('seed'):
        folds[str(seed)]=h.set_index('appid').k
    assert folds.shape==(5289,3) and not folds.isna().any().any()
    allpred=[]
    for id,f in folds.items():
        pred=[]
        for k in range(1,6):
            print(id,k,flush=True)
            pred.append(fit(train[f!=k],train[f==k]))
        q=pd.concat(pred).sort_index()
        assert q.index.equals(train.index) and not q.isna().any().any()
        cols=q.columns
        q['truth']=train.high_rating_90;q['run']=id;q['fold']=f
        allpred.append(q)
    oof=pd.concat(allpred)
    oof.to_csv('oof.csv')
    rows=[];by=[]
    for col in cols:
        p=oof[col].to_numpy();z=oof.truth.to_numpy();cut=select(z,p)
        rows.append(dict(model=col,cut=cut,**scores(z,p,cut)))
        for r in allpred: by.append(dict(model=col,run=r.run.iloc[0],cut=cut,**scores(r.truth,r[col],cut)))
    tab=pd.DataFrame(rows).sort_values(['F1','AUC'],ascending=False)
    tab.to_csv('locked.csv',index=False);pd.DataFrame(by).to_csv('byrun.csv',index=False)
    print(tab.to_string(index=False))
if __name__=='__main__':run()
