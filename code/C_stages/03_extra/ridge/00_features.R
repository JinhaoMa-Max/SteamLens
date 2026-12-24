# 仅构造预先指定的输入。多值字段拆为 0/1，缺失单独编码；厂商用整串精确匹配。
flags=function(v,sep,prefix,exclude=character()){
 v[is.na(v)|v==""]="__missing__"
 w=if(sep=="") as.list(v) else strsplit(v,sep,fixed=TRUE)
 w=lapply(w,function(a) setdiff(unique(trimws(a)),exclude))
 tokens=unlist(w); cols=sort(unique(tokens))
 sparseMatrix(i=rep(seq_along(w),lengths(w)),j=match(tokens,cols),x=1,
              dims=c(length(w),length(cols)),dimnames=list(NULL,paste0(prefix,cols)))
}
x0=sparse.model.matrix(base,d)[,-1]
xs=cbind(x0,sparse.model.matrix(~loglangs+I(loglangs^2)+I(loglangs*fg_any_multi)+
        log1p(fg_audio_count)+fg_zh_cn_audio+fg_coop+fg_online_coop+fg_online_pvp+
        num_genres+factor(T_release_month),d)[,-1],
        flags(d$fg_genres,",","genre."),flags(d$fg_languages,"|","lang."))
# 排除明显带口碑或声誉判断的标签，余下标签仍仅供历史分析。
xt=cbind(xs,flags(d$fg_tags5,"|","tag.",c("Great Soundtrack","Classic","Cult Classic","Masterpiece","Well-Written","Award-Winning")))
xx=cbind(xt,flags(d$fg_developers,"","dev."),flags(d$fg_publishers,"","pub."))
rm(xs,xt) # 模型按列名分层
models=c("M2","Structure","Tags","Studio")
features=list(M2=seq_len(ncol(x0)),Structure=which(!grepl("^(tag|dev|pub)\\.",colnames(xx))),
              Tags=which(!grepl("^(dev|pub)\\.",colnames(xx))),Studio=seq_len(ncol(xx)))
stopifnot(nrow(xx)==length(y),!anyNA(xx),length(unique(colnames(xx)))==ncol(xx))
# 最小化负对数似然之和 + lambda/2 * ||beta||^2，截距不惩罚。
# 不标准化二元列，罕见取值自然获得更强收缩。列保留与缩放只看当折训练数据。
fit=function(model,train,valid,lambda=0,noYear=FALSE,save=FALSE){
 cols=features[[model]]
 if(noYear) cols=cols[!grepl("^release_year",colnames(xx)[cols])]
 if(model=="M2"){
   x=cbind(1,as.matrix(xx[,cols]))
   b=glm.fit(x[train,],y[train],family=binomial())$coefficients
   stopifnot(all(is.finite(b)))
   return(drop(plogis(x[valid,]%*%b)))
 }
 freq=colSums(xx[train,cols]!=0)
 cols=cols[freq>=ifelse(grepl("^(dev|pub)\\.",colnames(xx)[cols]),1,5)]
 x=xx[train,cols]; z=y[train]
 scale=pmax(1,sqrt(colSums(x^2))); X=x%*%Diagonal(x=1/scale)
 fun=function(b){
   v=drop(as.numeric(X%*%b[-1]))+b[1]
   sum(pmax(v,0)-z*v+log1p(exp(-abs(v))))+lambda*sum((b[-1]/scale)^2)/2
 }
 grad=function(b){
   r=plogis(as.numeric(X%*%b[-1])+b[1])-z
   c(sum(r),as.numeric(crossprod(X,r))+lambda*b[-1]/scale^2)
 }
 obj=optim(c(qlogis(mean(z)),rep(0,ncol(x))),fun,grad,method="L-BFGS-B",
           control=list(parscale=c(1/sqrt(length(z)),sqrt(1/(1+lambda/scale^2))),factr=1e7,maxit=1500,lmm=20))
 if(obj$convergence!=0)print(list(code=obj$convergence,msg=obj$message,fn=obj$value,grad=max(abs(grad(obj$par))),count=obj$counts))
 stopifnot(obj$convergence==0)
 beta=setNames(obj$par[-1]/scale,colnames(x))
 if(save) saveRDS(list(intercept=obj$par[1],beta=beta,lambda=lambda,model=model,
                       cutoff=cuts[[model]]),paste0(model,"_ridge.rds"))
 plogis(as.numeric(xx[valid,cols]%*%beta)+obj$par[1])
}
