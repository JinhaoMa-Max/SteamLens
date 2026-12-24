# 从本文件所在目录运行。读原主表、冻结分组、C 的概率模型，结果仅写入本目录。

options(digits=6)
if (.Platform$OS.type=="windows") invisible(Sys.setlocale("LC_ALL","English_United States.utf8"))
out=function(x,name) write.csv(x,paste0(name,".csv"),row.names=FALSE,fileEncoding="UTF-8")
root=normalizePath("../../..")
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
 c(n=n,pos=a,rate=a/n,AUC=(sum(rank(p)*z)-a*(a+1)/2)/a/b,F1=2*tp/(tp+fp+a),Precision=tp/(tp+fp),Recall=tp/a,TP=tp,FP=fp,FN=a-tp,TN=b-fp,Specificity=1-fp/b,Accuracy=1-(fp+a-tp)/n)}
set.seed(20261222)
strata=with(d[tr,],interaction(high_rating_90,fg_any_multi,fg_lang_ge10,drop=TRUE))
fold=integer(length(tr))
for(idx in split(seq_along(tr),strata)) fold[idx]=sample(rep(1:5,length.out=length(idx)))

d$pub=ifelse(is.na(d$fg_publishers)|d$fg_publishers=="",paste0("missing_",d$appid),d$fg_publishers)
d$share=100*d$total_positive/d$reviews
d$L=d$loglangs-1.5
d$audio=log1p(d$fg_audio_count)
d$month=factor(d$T_release_month)
d$early=as.integer(!is.na(d$fg_early_access)&d$fg_early_access==1)
d$genre_missing=as.integer(is.na(d$fg_genres)|d$fg_genres=="")
# s9: 多值列表用一组 0/1 虚拟变量表示，按组进出逐步回归。固定常见语种、类型和内容标签。
dummy=function(v,sep,keys){
 v[is.na(v)]=""
 items=strsplit(v,sep,fixed=TRUE)
 a=sapply(keys,function(key)as.numeric(vapply(items,function(z)key%in%z,logical(1))))
 colnames(a)=make.names(keys,unique=TRUE)
 I(a)
}
d$language=dummy(d$fg_languages,"|",c("English","German","French","Spanish - Spain","Russian","Simplified Chinese","Japanese","Italian","Portuguese - Brazil","Korean","Polish","Traditional Chinese","Turkish","Dutch","Ukrainian"))
d$genre=dummy(d$fg_genres,",",c("Indie","Action","Adventure","RPG","Strategy","Simulation","Casual","Sports","Racing"))
d$tags=dummy(d$fg_tags5,"|",c("Action","Adventure","Indie","Casual","Simulation","Strategy","RPG","Puzzle","Anime","Multiplayer","Singleplayer","Horror","Visual Novel","Female Protagonist","Pixel Graphics","Story Rich","Point & Click","Open World","Platformer","VR","2D","Survival","Sports","FPS","Atmospheric","Exploration","Racing","Gore","Management","Violent","First-Person","Sandbox","Arcade","Difficult","Psychological Horror","Sci-fi","Space","Co-op","Early Access","Cute","Action Roguelike","Shooter","Turn-Based","Funny","Zombies","RTS","Shoot 'Em Up","JRPG","Retro","Building","Hack and Slash"))
stopifnot(all(colSums(d$tags[tr,])>0))
# 只用训练集编码及选择。对数语种数平移常数不影响多项式拟合。
controls="release_year+genre_cluster+T_price_bin+T_has_demo+platform_mac+platform_linux"
poly_rhs=c(paste(controls,"+fg_any_multi*L"),paste(controls,"+fg_any_multi*(L+I(L^2))"),
           paste(controls,"+fg_any_multi*(L+I(L^2)+I(L^3))"))
extra="month+num_genres+audio+fg_zh_cn_audio+fg_online_coop+fg_online_pvp+early+genre_missing+language+genre"
rich=paste(controls,"+fg_lang_ge10*fg_any_multi+",extra)
rhs=function(target,text) as.formula(paste(target,"~",text))
train=d[tr,];test=d[te,]
