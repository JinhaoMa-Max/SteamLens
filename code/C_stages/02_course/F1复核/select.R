# 仅训练折外结果参与比较。沿用上轮的阈值网格。
source("models.R",encoding="UTF-8")
old=read.csv("../adjusted_oof.csv")
stopifnot(identical(train$appid,old$appid))
oof=data.frame(appid=train$appid,fold=fold,truth=train$high_rating_90,previous=old$clean_tags_pub)
for(md in modes){
 p=numeric(nrow(train))
 for(k in 1:5)p[fold==k]=readRDS(paste0("folds/",md,k,".rds"))
 oof[[md]]=p
}
out(oof,"oof")
choose=function(md,z,p,fold){
 grid=if(md%in%c("bayes","logistic"))seq(.001,.999,.001) else seq(0,100,.1)
 tp=length(p[z==1])-findInterval(grid,sort(p[z==1]),left.open=TRUE)
 fp=length(p[z==0])-findInterval(grid,sort(p[z==0]),left.open=TRUE)
 f=2*tp/(sum(z)+tp+fp)
 ok=tp>=.68*sum(z)
 cuts=c(F1=grid[which.max(f)],recall68=grid[ok][which.max(f[ok])])
 auc=mean(sapply(1:5,function(j)score(z[fold==j],p[fold==j])["AUC"]))
 do.call(rbind,lapply(names(cuts),function(r){
   cv=score(z,p,cuts[r]);stopifnot(abs(cv["F1"]-f[grid==cuts[r]])<1e-9)
   data.frame(mode=md,rule=r,cut=unname(cuts[r]),meanAUC=auc,as.list(cv),row.names=NULL)
 }))
}
cv=do.call(rbind,lapply(c("previous",modes),function(md)choose(md,oof$truth,oof[[md]],oof$fold)))
out(cv,"training")
print(cv[,c("mode","rule","cut","meanAUC","F1","Precision","Recall","FP","FN")])
stopifnot(abs(cv$cut[1]-81.3)<1e-6)
sel=do.call(rbind,lapply(c("F1","recall68"),function(r){
 v=cv[cv$rule==r,]
 v[order(-v$F1,-v$meanAUC)[1],]
}))
out(sel,"locked")
print(sel)
