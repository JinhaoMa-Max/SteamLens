source("00_data.R",encoding="UTF-8")
library(nlme)
# s9, s11：同一固定效应下分别估计开发商和发行商的随机截距。
# 按完整厂商字符串分组。新厂商没有可借用的训练记录，使用固定效应部分。
fixed=paste(controls,"+fg_lang_ge10*fg_any_multi")
spec=c(main=paste(controls,"+fg_lang_ge10+fg_any_multi"),interaction=fixed,
       linear=poly_rhs[1],quadratic=poly_rhs[2],cubic=poly_rhs[3],attributes=rich,full=paste(rich,"+tags"))
pred=data.frame(appid=test$appid)
metrics=function(v,h){e=v-h;c(R2=1-sum(e^2)/sum((v-mean(v))^2),RMSE=sqrt(mean(e^2)),MAE=mean(abs(e)))}
res=review=diagtab=effects=mixed_info=bygroup=data.frame()
for(target in c("logreviews","share")){
 cat(target,"\n")
 v=test[[target]]
 fits=lapply(spec,function(x)lm(rhs(target,x),data=train))
 # 仅对线性模型做残差诊断。以 Cook 距离 > 4/n 为复核标志，基准数据不删除。
 basefit=fits$interaction
 dist=cooks.distance(basefit); flag=dist>4/nrow(train)
 fits$exclude_cook=lm(formula(basefit),data=train[!flag,])
 fits$drop_top1=lm(formula(basefit),data=train[train$reviews<=quantile(train$reviews,.99),])
 for(g in c("studio","pub")){
   mod=lme(fixed=rhs(target,fixed),random=as.formula(paste("~1|",g)),data=train,method="ML",
            control=lmeControl(maxIter=100,msMaxIter=100))
   fits[[paste0("mixed_",g)]]=mod
   vv=as.numeric(VarCorr(mod)[,"Variance"])
   mixed_info=rbind(mixed_info,data.frame(target,g,levels=length(unique(train[[g]])),
      singleton=sum(table(train[[g]])==1),known=sum(test[[g]]%in%train[[g]]),ICC=vv[1]/sum(vv)))
 }
 for(n in names(fits)){
  m=fits[[n]];mix=inherits(m,"lme")
  if(mix){
    g=sub("mixed_","",n);seen=test[[g]]%in%train[[g]]
    ph=as.numeric(predict(m,test,level=0))
    ph[seen]=as.numeric(predict(m,test[seen,],level=1))
    for(u in c(TRUE,FALSE)){
     j=which(seen==u)
     for(variant in c("ordinary","mixed")){
       vals=if(variant=="mixed")ph else as.numeric(predict(basefit,test))
       bygroup=rbind(bygroup,data.frame(target,g,known=u,variant,n=length(j),as.list(metrics(v[j],vals[j]))))
     }
    }
    tt=summary(m)$tTable
  }else{
    ph=as.numeric(predict(m,test));tt=coef(summary(m))
    stopifnot(!anyNA(coef(m)))
    if(n%in%c("interaction","full","cubic")){
      x=model.matrix(m)[,-1]; vif=diag(solve(cor(x)))
      diagtab=rbind(diagtab,data.frame(target,model=n,cook=sum(cooks.distance(m)>4/nrow(train)),
         large_resid=sum(abs(rstandard(m))>3),leverage=sum(hatvalues(m)>2*length(coef(m))/nrow(train)),
         max_column_vif=max(vif),column=names(which.max(vif)),cor_abs_resid_fit=cor(abs(resid(m)),fitted(m))))
    }
  }
  term="fg_lang_ge10:fg_any_multi"
  if(term%in%rownames(tt)){
    b=tt[term,1];se=tt[term,2];df=if(mix)tt[term,3] else df.residual(m)
    effects=rbind(effects,data.frame(target,model=n,beta=b,se,lower=b-qt(.975,df)*se,upper=b+qt(.975,df)*se,p=tt[term,ncol(tt)]))
  }
  stopifnot(all(is.finite(ph)))
  pred[[paste(target,n,sep="_")]]=ph
  res=rbind(res,data.frame(target,model=n,n=nobs(m),AIC=AIC(m),as.list(metrics(v,ph))))
 }
 # 课堂诊断图：残差、QQ、方差尺度与杠杆值。
 png(paste0("diagnostics_",target,".png"),width=1400,height=1100,res=138)
 par(mfrow=c(2,2),mar=c(4,4,3,1));plot(basefit,which=c(1,2,3,5),sub.caption=target,caption=c("Residuals vs Fitted","Normal Q-Q","Scale-Location","Cook","Residuals vs Leverage"))
 dev.off()
}
print(res);print(mixed_info);print(effects);print(diagtab)
out(diagtab,"diagnostics");out(res,"continuous");out(effects,"interaction");out(mixed_info,"random_intercepts");out(bygroup,"seen_groups")
# s10：泊松回归对原始计数拟合。比较共同的对数尺度和原始尺度，绝不混比两种响应的 AIC。
po=glm(rhs("reviews",fixed),family=poisson(),data=train,control=glm.control(maxit=100))
stopifnot(po$converged)
u=as.numeric(predict(po,test,type="response"))
pred$poisson=u
print(disp<-sum(residuals(po,"pearson")^2)/df.residual(po))
out(data.frame(pearson_dispersion=disp,deviance_per_df=deviance(po)/df.residual(po),observed_min=min(train$reviews)),"dispersion")
for(n in c("logreviews_interaction","logreviews_mixed_studio","logreviews_full","poisson")){
 h=if(n=="poisson")u else expm1(pred[[n]])
 review=rbind(review,data.frame(model=n,scale="count",as.list(metrics(test$reviews,h))),
             data.frame(model=n,scale="log1p",as.list(metrics(test$logreviews,log1p(h)))))
}
print(review);out(review,"poisson_compare");out(pred,"continuous_predictions")
