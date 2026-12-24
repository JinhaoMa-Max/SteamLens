source("00_data.R",encoding="UTF-8")
fit_set=function(dd){
 full=rhs("high_rating_90",paste(rich,"+tags"))
 lower=high_rating_90 ~ fg_lang_ge10 + fg_any_multi
 fit=function(f) glm(f,data=dd,family=binomial(),model=TRUE)
 top=fit(full);start=fit(lower)
 pick=function(dir) step(if(dir=="backward")top else start,
   scope=list(lower=lower,upper=full),trace=0,direction=dir)
 mods=list(M2=fit(base),M3=fit(update(base,.~.+fg_lang_ge10:fg_any_multi)),
    linear=fit(rhs("high_rating_90",poly_rhs[1])),quadratic=fit(rhs("high_rating_90",poly_rhs[2])),
    cubic=fit(rhs("high_rating_90",poly_rhs[3])),attributes=fit(rhs("high_rating_90",rich)),
    full=top,forward=pick("forward"),backward=pick("backward"),both=pick("both"))
 stopifnot(all(sapply(mods,function(m) m$converged && !anyNA(coef(m)))))
 mods
}
predict_all=function(mods,dd)sapply(mods,function(m)as.numeric(predict(m,dd,type="response")))
# 训练集内每折重做三种 step 搜索，测试集不参与选变量或选阈值。
for(k in 1:5){
 cat("Training fold",k,"\n");sel=fold==k
 mods=fit_set(train[!sel,])
 if(k==1)oof=matrix(NA_real_,nrow(train),length(mods),dimnames=list(NULL,names(mods)))
 oof[sel,]=predict_all(mods,train[sel,])
}
stopifnot(all(is.finite(oof)))
mods=fit_set(train)
nm=names(mods)
out(do.call(rbind,lapply(nm,function(j){
 m=mods[[j]];data.frame(model=j,AIC=AIC(m),k=length(coef(m)),formula=paste(deparse(formula(m)),collapse=" "))
})),"logistic_AIC")
for(j in c("forward","backward","both"))out(mods[[j]]$anova,paste0("path_",j))
z=y[tr]
rules=function(p){
 grid=1:99/100
 tab=t(sapply(grid,function(cut)score(z,p,cut)))
 J=tab[,"Recall"]+tab[,"Specificity"]-1
 dist=(1-tab[,"Recall"])^2+(1-tab[,"Specificity"])^2
 c(default=.5,original=.21,F1=grid[which.max(tab[,"F1"])],Youden=grid[which.max(J)],ROC=grid[which.min(dist)],
 equal_cost=grid[which.min(tab[,"FN"]+tab[,"FP"])],miss_cost2=grid[which.min(2*tab[,"FN"]+tab[,"FP"])])
}
cuts=sapply(nm,function(j)rules(oof[,j]))
cv=do.call(rbind,lapply(nm,function(j){
 auc=mean(sapply(1:5,function(k)score(z[fold==k],oof[fold==k,j])["AUC"]))
 data.frame(model=j,meanAUC=auc,cut=cuts["F1",j],as.list(score(z,oof[,j],cuts["F1",j])))
}))
# 首先比较五折平均 AUC，完全并列取较少参数者。
best=as.character(cv$model[order(-cv$meanAUC,sapply(mods,function(m)length(coef(m))))[1]])
print(cv[,1:3]);print(best);out(cv,"logistic_cv")
p=predict_all(mods,test)
source(file.path(root,"code/C_predict.R"),encoding="UTF-8")
stopifnot(max(abs(p[,"M2"]-predict_reputation(test,load_c_model(file.path(root,"models/C_model.rds")))$probability))<1e-9,
          cuts["F1","M2"]==.21,abs(cv$meanAUC[1]-.623997)<1e-5)
tab=do.call(rbind,lapply(nm,function(j) do.call(rbind,lapply(rownames(cuts),function(r){
 u=cuts[r,j];data.frame(model=j,rule=r,cut=u,as.list(score(y[te],p[,j],u)))
}))))
print(subset(tab,rule=="F1"));print(subset(tab,model==best))
out(tab,"thresholds");out(subset(tab,rule=="F1"),"logistic_test")
out(data.frame(appid=train$appid,truth=z,fold,oof),"oof")
out(data.frame(appid=test$appid,truth=y[te],p),"predictions")
out(do.call(rbind,lapply(c("M2",best),function(j) do.call(rbind,lapply(unique(test$group),function(g){
 i=test$group==g;data.frame(model=j,group=g,as.list(score(y[te][i],p[i,j],cuts["F1",j])))
})))),"logistic_groups")
# 用确定的公式在同一训练集重新拟合，避免把逐步搜索环境写入模型文件。
final_formula=as.formula(paste(deparse(formula(mods[[best]])),collapse=" "),env=baseenv())
final_fit=glm(final_formula,data=train,family=binomial(),model=FALSE,y=FALSE)
final_fit$data=NULL
saveRDS(list(name=best,model=final_fit,cuts=cuts[,best]),"selected.rds")
stopifnot(max(abs(predict(readRDS("selected.rds")$model,test,type="response")-p[,best]))<1e-9)
