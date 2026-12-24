# 复现：先将工作目录设为本文件所在目录，再运行 source("01_models.R", encoding="UTF-8")
source("00_data.R",encoding="UTF-8",local=TRUE)
source(file.path(root,"code/C_predict.R"),encoding="UTF-8")
orig=load_c_model(file.path(root,"models/C_model.rds"))
source("00_features.R",encoding="UTF-8",local=TRUE)
tune=data.frame(); validation=list(); cuts=lambda=rep(NA_real_,length(models)); names(cuts)=names(lambda)=models
for(model in models){
 cat("CV",model,"\n")
 for(l in if(model=="M2") 0 else c(0.5,2,8,32)){
   pp=rep(NA_real_,length(tr))
   for(k in 1:5) pp[fold==k]=fit(model,tr[fold!=k],tr[fold==k],l)
   auc=mean(sapply(1:5,function(k)score(y[tr][fold==k],pp[fold==k])["AUC"]))
   cut=which.max(sapply(1:99/100,function(u)score(y[tr],pp,u)["F1"]))/100
   a=data.frame(model,lambda=l,cut,foldAUC=auc,as.list(score(y[tr],pp,cut)))
   tune=rbind(tune,a)
   validation[[paste(model,l)]]=pp
   print(a[,c("model","lambda","cut","foldAUC","F1","Brier")])
 }
 t0=subset(tune,tune$model==model)
 j=which.min(t0$Brier);cuts[model]=t0$cut[j];lambda[model]=t0$lambda[j]
}
out(tune,"tuning")
chosen=tune[tune$lambda==lambda[tune$model],]
best=chosen$model[which.min(chosen$Brier)]
print(chosen);stopifnot(cuts["M2"]==.21)
out(chosen,"cv_selected")
oof=sapply(models,function(m)validation[[paste(m,lambda[m])]])
out(data.frame(appid=d$appid[tr],fold,truth=y[tr],oof),"oof_scores")
pr=sapply(models,function(m)fit(m,tr,te,lambda[m],save=TRUE))
stopifnot(max(abs(pr[,"M2"]-predict_reputation(d[te,],orig)$probability))<1e-9)
out(data.frame(appid=d$appid[te],truth=y[te],group=d$group[te],pr),"holdout_scores")
evaluate=function(ids,P,scenario){
 do.call(rbind,lapply(models,function(m)data.frame(scenario,model=m,cut=unname(cuts[m]),
       as.list(score(y[ids],P[,m],cuts[m])))))
}
test=evaluate(te,pr,"holdout");print(test)
out(test,"holdout")
groups=split(seq_along(te),d$group[te])
groups$all_multi=which(d$fg_any_multi[te]==1)
groups$new_studio=which(!d$studio[te]%in%d$studio[tr])
out(do.call(rbind,lapply(names(groups),function(g){i=groups[[g]];evaluate(te[i],pr[i,],g)})),"groups")
# 固定模型和各自训练阈值，配对抽取同一批游戏；未计及重新训练或选模不确定性。
set.seed(20261224)
contrast=function(i){
 scores=sapply(models,function(m) score(y[te[i]],pr[i,m],cuts[m])[c("AUC","F1","Brier")])
 c(sweep(scores[,-1],1,scores[,1],"-"))
}
delta=contrast(seq_along(te))
boot=replicate(2000,contrast(sample.int(length(te),replace=TRUE)))
ci=t(apply(boot,1,quantile,c(.025,.975)))
out(data.frame(model=rep(models[-1],each=3),metric=rep(c("AUC","F1","Brier"),3),
               change=delta,lower=ci[,1],upper=ci[,2]),"paired_change")
# 用固定 .21 交叉核查模型改善是否仅由分类点所致
out(do.call(rbind,lapply(models,function(m)data.frame(model=m,as.list(score(y[te],pr[,m],.21))))),"same_threshold")
# 额外时间压力测试。未见年份无法使用年份固定效应，全部模型去掉年份，保留原惩罚与阈值。
past=which(d$year<=2019);later=which(d$year>=2020)
pTime=sapply(models,function(m)fit(m,past,later,lambda[m],noYear=TRUE))
time=evaluate(later,pTime,"2020-2024");print(time);out(time,"time_check")
# 根据原开发商字符串分组，复用固定惩罚；仅在原训练集做压力测试
set.seed(20261224)
stud=unique(d$studio[tr])
gf=sample(rep(1:5,length.out=length(stud)))[match(d$studio[tr],stud)]
pg=oof
for(k in 1:5)for(m in models) pg[gf==k,m]=fit(m,tr[gf!=k],tr[gf==k],lambda[m])
out(evaluate(tr,pg,"studio_grouped_oof"),"grouped_cv")
cat("Brier-selected model:",best,"\n")
