# 从本文件所在目录运行。读原主表、冻结分组、C 的概率模型，结果仅写入本目录。
suppressPackageStartupMessages(library(Matrix))
options(digits=6)
if (.Platform$OS.type=="windows") invisible(Sys.setlocale("LC_ALL","English_United States.utf8"))
out=function(x,name) write.csv(x,paste0(name,".csv"),row.names=FALSE,fileEncoding="UTF-8")
root=normalizePath("../../../..")
read_orig=function(n) read.csv(file.path(root,"data",paste0(n,".csv")),fileEncoding="UTF-8-BOM")
s=read_orig("A_split")
d=read_orig("Steam_enriched")
d=d[order(d$appid),]
stopifnot(nrow(s)==nrow(d),!anyDuplicated(s$appid),!anyDuplicated(d$appid),setequal(s$appid,d$appid))
s=s[match(d$appid,s$appid),]
stopifnot(all(d$high_rating_90==s$high_rating_90),all(d$reviews==d$total_positive+d$total_negative),
          all(d$high_rating_90==(10*d$total_positive>=9*d$reviews)),all(d$fg_lang_ge10==(d$fg_lang_count>=10)),
          all(d$fg_any_multi==(d$fg_multiplayer|d$fg_coop)))
d$year=d$release_year
d$group=s$group4
d$logreviews=log1p(d$reviews)
d$loglangs=log1p(d$fg_lang_count)
d$studio=ifelse(is.na(d$fg_developers)|d$fg_developers=="",paste0("missing_",d$appid),d$fg_developers)
for(v in c("release_year","genre_cluster","T_price_bin")) d[[v]]=factor(d[[v]])
tr=which(s$split=="train"); te=which(s$split=="test")
stopifnot(length(tr)==5289,length(te)==1325)
y=d$high_rating_90
base=high_rating_90 ~ release_year+genre_cluster+T_price_bin+fg_lang_ge10+fg_any_multi+T_has_demo+platform_mac+platform_linux
score=function(z,p,cut=.21){
 n=length(z);a=sum(z);b=n-a;tp=sum(z & p>=cut); fp=sum(!z & p>=cut)
 c(n=n,pos=a,rate=a/n,AUC=(sum(rank(p)*z)-a*(a+1)/2)/a/b,F1=2*tp/(tp+fp+a),Precision=tp/(tp+fp),Recall=tp/a,TP=tp,FP=fp,FN=a-tp,TN=b-fp,Brier=mean((z-p)^2),meanP=mean(p))}
set.seed(20261222)
strata=with(d[tr,],interaction(high_rating_90,fg_any_multi,fg_lang_ge10,drop=TRUE))
fold=integer(length(tr))
for(idx in split(seq_along(tr),strata)) fold[idx]=sample(rep(1:5,length.out=length(idx)))
