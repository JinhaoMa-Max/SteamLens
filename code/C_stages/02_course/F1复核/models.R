# 从 F1复核 运行。仅使用上层目录的公共预处理，另存全部结果。
suppressPackageStartupMessages(library(nlme))
here=getwd()
setwd("..")
source("00_data.R",encoding="UTF-8")
setwd(here)
core=paste(rich,"-genre_cluster-num_genres")
plus=paste(core,"+price+I(price^2)+same+fg_coop+L+I(L^2)+L:fg_any_multi+voice")
specs=c(price=paste(core,"+tags+price+I(price^2)"),info=paste(plus,"+tags"),broad=paste(plus,"+wide"),no_tags=plus)
prep=function(a,b){
  med=tapply(a$fg_final_usd,a$T_price_bin,median,na.rm=T)
  tab=table(unlist(strsplit(a$fg_tags5,"|",fixed=T)))
  keys=setdiff(names(tab)[tab>=50],c("Classic","Great Soundtrack","Cult Classic","Masterpiece","Well-Written","Award-Winning","Replay Value"))
  transform1=function(x){
    v=x$fg_final_usd
    v[is.na(v)]=med[as.character(x$T_price_bin[is.na(v)])]
    x$price=log1p(v)-1.5
    x$same=as.integer(x$studio==x$pub & x$fg_publishers!="" & x$fg_developers!="")
    x$voice=as.integer(x$fg_audio_count>0)
    x$wide=dummy(x$fg_tags5,"|",keys)
    x
  }
  list(a=transform1(a),b=transform1(b),med=med,keys=keys)
}
# 同一发行商下细分开发团队。未见组合回退到发行商，再回退到固定效应。
predict_lme=function(m,b,nested){
  if(!nested){
    z=as.numeric(predict(m,b,level=1))
    p=as.numeric(predict(m,b,level=0))
    return(ifelse(is.na(z),p,z))
  }
  z=predict(m,b,level=0:2)
  stopifnot(nrow(z)==nrow(b))
  with(z,ifelse(is.na(predict.studio),ifelse(is.na(predict.pub),predict.fixed,predict.pub),predict.studio))
}
# 第12章，离散朴素贝叶斯，二值变量做拉普拉斯平滑，分类字段按多类计数。
bayes=function(a,b){
  enc=function(q)cbind(q$wide,q$genre,q$language,as.matrix(q[,c("fg_any_multi","fg_lang_ge10","fg_online_coop","fg_online_pvp","T_has_demo","platform_mac","platform_linux","early","voice","same")]))
  A=enc(a); B=enc(b)
  stopifnot(all(A%in%0:1),all(B%in%0:1))
  lp=function(u){
    i=a$high_rating_90==u
    pr=(colSums(A[i,,drop=FALSE])+1)/(sum(i)+2)
    v=log(mean(i))+as.numeric(B%*%qlogis(pr))+sum(log1p(-pr))
    for(n in c("T_price_bin","release_year")){
      freq=table(a[[n]][i])
      v=v+log((as.numeric(freq[as.character(b[[n]])])+1)/(sum(i)+length(freq)))
    }
    v
  }
  plogis(lp(1)-lp(0))
}
fit1=function(k,mode,save=FALSE){
  a=if(k==0)train else train[fold!=k,]
  b=if(k==0)test else train[fold==k,]
  q=prep(a,b);a=q$a;b=q$b
  if(mode=="bayes")return(bayes(a,b))
  if(mode=="logistic"){
    m=glm(rhs("high_rating_90",specs["info"]),family=binomial(),data=a)
    stopifnot(m$converged,all(is.finite(coef(m))))
    p=as.numeric(predict(m,b,type="response"))
  }else{
    nested=mode%in%c("nested","odds")
    sp=if(nested)"info" else mode
    a$target=if(mode=="odds")qlogis(pmin(.999,pmax(.001,a$share/100))) else a$share
    f=rhs("target",specs[sp])
    ran=if(nested) ~1|pub/studio else ~1|pub
    m=lme(f,random=ran,data=a,method="ML",control=lmeControl(niterEM=5,maxIter=100,msMaxIter=100))
    m$call$fixed=f; m$call$random=ran
    p=predict_lme(m,b,nested)
    if(mode=="odds")p=100*plogis(p)
  }
  stopifnot(length(p)==nrow(b),all(is.finite(p)))
  if(save)saveRDS(list(fit=m,mode=mode,keys=q$keys,med=q$med),paste0(mode,".rds"))
  p
}
modes=c("nested","odds","broad","info","no_tags","price","logistic","bayes")
job=function(x){
  k=as.integer(x[1]);md=x[2]
  file=paste0("folds/",md,k,".rds")
  p=fit1(k,md)
  saveRDS(p,file)
  paste(k,md,round(mean(p),3))
}
