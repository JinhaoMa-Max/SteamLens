# 分组复核改判情况，重放宽标签模型；前一轮的冻结测试集保持不变。
source("models.R",encoding="UTF-8")
ps=read.csv("predictions.csv")
cv=read.csv("training.csv")
z=ps$truth
a=ps$previous>=cv$cut[match("previous",cv$mode)]
b=ps$broad>=cv$cut[match("broad",cv$mode)]
stopifnot(identical(ps$appid,test$appid))
group=cut(test$share,c(0,80,85,88,90,95,101),right=FALSE)
change=data.frame(appid=ps$appid,truth=z,previous=a,broad=b,actual_share=test$share,known=ps$known,group=group)
out(change,"broad_changes")
m=do.call(rbind,lapply(levels(group),function(v){
 i=group==v
 data.frame(band=v,n=sum(i),before=sum(a[i]),after=sum(b[i]),added=sum(!a[i]&b[i]),removed=sum(a[i]&!b[i]))
}))
out(m,"bands")
print(m)
# 保留首次阈值，横向比较，不重新挑选测试集最优点。
r=read.csv("repeat_scores.csv")
oof=read.csv("oof.csv")
ss=r[,c("seed","mode","cut","AUC","F1","Precision","Recall","TP","FP","FN")]
first=cv[cv$rule=="F1"&cv$mode%in%ss$mode,]
ss=rbind(data.frame(seed=20261222,first[,names(ss)[-1]]),ss)
ss=ss[order(ss$seed,ss$mode),]
out(ss,"stability")
print(ss)
# 锁定模型与折外结果一致
for(md in c("broad","odds","previous")){
 cut=first$cut[first$mode==md]
 stopifnot(abs(score(oof$truth,oof[[md]],cut)["F1"]-first$F1[first$mode==md])<1e-8)
}
print(colMeans(ss[ss$mode=="broad",c("AUC","F1")]))
print(colMeans(ss[ss$mode=="previous",c("AUC","F1")]))
print(colMeans(ss[ss$mode=="odds",c("AUC","F1")]))
# 事后比较同等筛选名额。测试集中原模型入选 515 款。
top=do.call(rbind,lapply(c("previous",modes),function(md){
 ord=order(-ps[[md]],ps$appid)
 do.call(rbind,lapply(c(100L,200L,316L,sum(a)),function(n){
  hits=sum(z[ord[seq_len(n)]])
  data.frame(mode=md,n=n,TP=hits,FP=n-hits,FN=sum(z)-hits,Precision=hits/n,Recall=hits/sum(z),F1=2*hits/(sum(z)+n))
 }))
}))
out(top,"same_size")
print(subset(top,n==sum(a)))
