# 在阈值比较目录运行。只读取已有训练集折外预测。全程用 >=，相同分数一起划入。
options(digits=10)
d=read.csv("../oof.csv");old=read.csv("../../oof.csv");r=read.csv("../repeat_oof.csv")
stopifnot(identical(d$appid,old$appid),identical(d$truth,old$truth),identical(d$fold,old$fold),
          nrow(d)==5289,sum(d$truth)==1261,!anyDuplicated(d$appid))
d$M2=old$M2;d$forward=old$forward
base=c(broad=81.4,odds=84.2,previous=81.3,logistic=.196,forward=.24,M2=.21)
metrics=function(y,p,t){
  P=sum(y);N=length(p)-P
  tp=P-findInterval(t,sort(p[y==1]),left.open=TRUE)
  fp=N-findInterval(t,sort(p[y==0]),left.open=TRUE)
  data.frame(cut=t,F1=2*tp/(P+tp+fp),precision=ifelse(tp+fp==0,NA,tp/(tp+fp)),recall=tp/P,specificity=1-fp/N,
             TP=tp,FP=fp,FN=P-tp,TN=N-fp,J=tp/P-fp/N,dist=sqrt((1-tp/P)^2+(fp/N)^2),loss=fp+P-tp,loss2=fp+2*(P-tp))
}
# 从低到高比较全部可区分的分数，另含全判负的情况；并列时保留较小阈值。
getrules=function(z,p){
  tab=metrics(z,p,c(sort(unique(p)),Inf))
  cuts=with(tab,c(F1=cut[which.max(F1)],ROC=cut[which.min(dist)],Youden=cut[which.max(J)],cost_1_1=cut[which.min(loss)],cost_1_2=cut[which.min(loss2)]))
  cuts
}
results=list();stability=list();curve=list()
for(m in names(base)){
 xx=list(seed22=d[[m]])
 if(m%in%unique(r$mode)){
  for(seed in sort(unique(r$seed))){
    u=r[r$mode==m&r$seed==seed,];u=u[order(u$i),]
    stopifnot(identical(u$appid,d$appid),identical(u$i,seq_len(nrow(d))))
    xx[[paste0("seed",seed)]]=u$p
  }
 }
 z=d$truth
 cuts=c(original=unname(base[m]),getrules(z,xx[[1]]))
 grid=if(m%in%c("broad","odds","previous"))seq(0,100,.1) else if(m=="logistic")seq(.001,.999,.001) else seq(.01,.99,.01)
 gridtab=metrics(z,xx[[1]],grid)
 stopifnot(abs(grid[which.max(gridtab$F1)]-base[m])<1e-8)
 if(length(xx)==3){
  # 预先按三次重复的训练预测合并计数最大化 F1。每款游戏等权重复三次，模型预测没有做平均。
  x=unlist(xx,use.names=FALSE);zz=rep(z,3)
  pooled=getrules(zz,x)
  cuts=c(cuts,setNames(pooled,paste0("pooled_",names(pooled))))
  comp=metrics(zz,x,cuts)
  curve[[m]]=data.frame(model=m,metrics(zz,x,seq(72,94,.1)))
 }else comp=metrics(z,xx[[1]],cuts)
 for(j in seq_along(xx)){
  stability[[paste0(m,j)]]=data.frame(model=m,run=j,rule=names(cuts),metrics(z,xx[[j]],cuts),row.names=NULL)
 }
 results[[m]]=data.frame(model=m,rule=names(cuts),runs=length(xx),comp,row.names=NULL)
}
locked=do.call(rbind,results)
stopifnot(all(is.finite(locked$cut)))
write.csv(locked,"locked.csv",row.names=FALSE)
write.csv(do.call(rbind,stability),"by_run.csv",row.names=FALSE)
write.csv(do.call(rbind,curve),"curve.csv",row.names=FALSE)
saveRDS(locked,"locked.rds")
print(subset(locked,model%in%c("broad","odds","logistic"),select=c(model,rule,cut,F1,precision,recall)),digits=7)
