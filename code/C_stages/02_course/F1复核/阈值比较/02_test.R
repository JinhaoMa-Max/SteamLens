# 只验证选定的分界点。测试集不搜索阈值。
a=readRDS("locked.rds");p=read.csv("../predictions.csv");b=read.csv("../../predictions.csv")
stopifnot(identical(p$appid,b$appid),identical(p$truth,b$truth),nrow(p)==1325,sum(p$truth)==316)
p$M2=b$M2;p$forward=b$forward
z=p$truth
result=do.call(rbind,lapply(seq_len(nrow(a)),function(i){
 md=a$model[i];t=a$cut[i];v=p[[md]];high=v>=t
 tp=sum(high&z==1);fp=sum(high&z==0);fn=sum(!high&z==1);tn=sum(!high&z==0)
 auc=(sum(rank(v)*z)-316*317/2)/316/1009
 data.frame(model=md,rule=a$rule[i],cut=t,train_F1=a$F1[i],runs=a$runs[i],AUC=auc,F1=2*tp/(2*tp+fp+fn),precision=tp/(tp+fp),recall=tp/316,TP=tp,FP=fp,FN=fn,TN=tn)
}))
stopifnot(all(result$TP+result$FN==316),all(result$FP+result$TN==1009),
          abs(result$F1[1]-0.53873659)<1e-6)
v=read.csv("../test_scores.csv")
for(md in c("broad","odds","previous","logistic","forward","M2")){
 ref=subset(v,model==md&rule=="F1");now=subset(result,model==md&rule=="original")
 stopifnot(nrow(ref)==1,nrow(now)==1,ref$TP==now$TP,ref$FP==now$FP,abs(ref$AUC-now$AUC)<1e-9)
}
write.csv(result,"comparison.csv",row.names=FALSE)
print(result[,c("model","rule","cut","train_F1","F1","precision","recall","TP","FP","FN")],digits=6)
print(subset(read.csv("by_run.csv"),model=="broad"&rule%in%c("original","F1","pooled_F1"),select=c(run,rule,cut,F1,TP,FP,FN)),digits=6)
