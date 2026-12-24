source("models.R",encoding="UTF-8")
cv=read.csv("training.csv");locked=read.csv("locked.csv");ps=read.csv("predictions.csv")
oldlog=read.csv("../predictions.csv")
stopifnot(identical(ps$appid,test$appid),identical(oldlog$appid,test$appid),all(ps$truth==test$high_rating_90),
          all(ps$known==(test$pub%in%train$pub)),all(is.finite(as.matrix(ps))))
z=ps$truth
sel=locked$mode[1]
# 两种筛选规则均在训练集固定
assess=function(i){
 r=do.call(rbind,lapply(seq_len(nrow(cv)),function(j){
  md=cv$mode[j];cut=cv$cut[j]
  data.frame(model=md,rule=cv$rule[j],cut=cut,as.list(score(z[i],ps[[md]][i],cut)))
 }))
 for(md in c("M2","forward")){
  cut=if(md=="M2").21 else .24
  r=rbind(r,data.frame(model=md,rule="F1",cut=cut,as.list(score(z[i],oldlog[[md]][i],cut))))
 }
 r
}
scores=assess(seq_along(z));out(scores,"test_scores")
print(scores[,c("model","rule","cut","AUC","F1","Precision","Recall","TP","FP","FN","TN")])
pair=function(q)paste(q$pub,q$studio,sep="\t")
seen=pair(test)%in%pair(train)
parts=list(seen_pub=ps$known,unseen_pub=!ps$known,seen_pair=seen,only_pub=!seen&ps$known)
grouped=do.call(rbind,lapply(names(parts),function(g)data.frame(group=g,assess(which(parts[[g]])))))
out(grouped,"group_scores")
print(subset(grouped,model%in%c("previous",sel)&rule=="F1",select=c(model,group,n,pos,AUC,F1,Precision,Recall,TP,FP,FN)))
a=ps$previous>=81.3
b=ps[[sel]]>=locked$cut[1]
changes=data.frame(appid=ps$appid,truth=z,previous=a,new=b,actual_share=test$share,known=ps$known)
out(changes,"errors")
print(table(z,a,b))
stopifnot(all(scores$TP+scores$FP+scores$FN+scores$TN==1325),all(scores$TP+scores$FN==316),
          abs(scores$F1[1]-.517448856799037)<1e-9,all(scores$F1==2*scores$TP/(2*scores$TP+scores$FP+scores$FN)))
q=prep(train,test)
for(md in setdiff(modes,"bayes")){
 fit=readRDS(paste0(md,".rds"))$fit
 pr=if(md=="logistic")as.numeric(predict(fit,q$b,type="response")) else predict_lme(fit,q$b,md%in%c("nested","odds"))
 if(md=="odds")pr=100*plogis(pr)
 stopifnot(max(abs(ps[[md]]-pr))<1e-7)
}
cat("Verified saved model scores.\n")
