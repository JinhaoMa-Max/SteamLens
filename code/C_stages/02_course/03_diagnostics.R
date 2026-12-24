source("00_data.R",encoding="UTF-8")
library(nlme)
# 仅用训练设计矩阵检查冗余。保留细类型，取消重复的类型簇与类型数。
reduced=paste(rich,"-genre_cluster-num_genres")
w=c(clean=reduced,clean_tags=paste(reduced,"+tags"))
check=function(spec){
 x=model.matrix(rhs("share",spec),train)[,-1]
 v=diag(solve(cor(x)))
 data.frame(term=names(v),VIF=as.numeric(v))
}
out(do.call(rbind,lapply(c(full=paste(rich,"+tags"),w),function(a) {v=check(a);v$spec=a;v})),"vif_detail")
# 比较同一组虚拟变量下的 OLS 与两种随机截距模型。连续好评率的预测值只作为排序分数。
lfit=function(yname,r,dd,g){
 f=rhs(yname,r)
 if(g=="ols")return(lm(f,data=dd))
 lme(fixed=f,random=as.formula(paste("~1|",g)),data=dd,method="ML",control=lmeControl(maxIter=100,msMaxIter=100))
}
lpred=function(m,g,tr,te){
 if(g=="ols")return(as.numeric(predict(m,te)))
 seen=te[[g]]%in%tr[[g]]
 ph=as.numeric(predict(m,te,level=0))
 if(any(seen))ph[seen]=as.numeric(predict(m,te[seen,],level=1))
 ph
}
met=function(v,p)c(R2=1-sum((v-p)^2)/sum((v-mean(v))^2),RMSE=sqrt(mean((v-p)^2)),MAE=mean(abs(v-p)))
results=continuous=grouped=data.frame()
allp=data.frame(appid=test$appid)
oofp=data.frame(appid=train$appid)
for(type in names(w)){
 cat(type,"\n")
 f=rhs("high_rating_90",w[type])
 pred=rep(NA_real_,nrow(train))
 for(k in 1:5){
   idx=fold==k
   m=glm(f,data=train[!idx,],family=binomial())
   stopifnot(m$converged,!anyNA(coef(m)))
   pred[idx]=predict(m,train[idx,],type="response")
 }
 mod=glm(f,data=train,family=binomial())
 stopifnot(mod$converged,!anyNA(coef(mod)))
 p=as.numeric(predict(mod,test,type="response"))
 assess=function(name,z,v,grid){
   auc=mean(sapply(1:5,function(k)score(y[tr][fold==k],z[fold==k])["AUC"]))
   cut=grid[which.max(sapply(grid,function(t) score(y[tr],z,t)["F1"]))]
   data.frame(model=name,cvAUC=auc,cvF1=score(y[tr],z,cut)["F1"],cut,as.list(score(y[te],v,cut)))
 }
 id=paste(type,"logit",sep="_")
 results=rbind(results,assess(id,pred,p,1:99/100))
 oofp[[id]]=pred;allp[[id]]=p
 for(g in c("ols","studio","pub")){
  id=paste(type,g,sep="_")
  cat(id,"\n")
  for(yname in c("logreviews","share")){
    model=lfit(yname,w[type],train,g)
    pr=lpred(model,g,train,test)
    stopifnot(all(is.finite(pr)))
    tt=if(g=="ols")coef(summary(model)) else summary(model)$tTable
    row=tt["fg_lang_ge10:fg_any_multi",]
    continuous=rbind(continuous,data.frame(target=yname,model=id,AIC=AIC(model),beta=row[1],p=row[length(row)],as.list(met(test[[yname]],pr))))
    allp[[paste(yname,id,sep="_")]]=pr
    for(known in c(FALSE,TRUE)){
     idx=(test$pub%in%train$pub)==known
     grouped=rbind(grouped,data.frame(target=yname,model=id,pub_known=known,n=sum(idx),as.list(met(test[[yname]][idx],pr[idx]))))
    }
  }
  # 此处 pr 已是连续好评率预测，不应当成“达标概率”。
  for(k in 1:5){
   ix=fold==k
   m=lfit("share",w[type],train[!ix,],g)
   pred[ix]=lpred(m,g,train[!ix,],train[ix,])
  }
  results=rbind(results,assess(id,pred,pr,seq(0,100,.1)))
  oofp[[id]]=pred
 }
}
print(results);print(continuous)
out(results,"adjusted_scores");out(continuous,"adjusted_continuous");out(grouped,"adjusted_groups")
out(allp,"adjusted_predictions");out(oofp,"adjusted_oof")
