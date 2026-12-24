source("00_data.R",encoding="UTF-8")
library(nlme);library(ggplot2)
p=read.csv("predictions.csv");a=read.csv("adjusted_predictions.csv")
sco=read.csv("adjusted_scores.csv");o=read.csv("adjusted_oof.csv")
stopifnot(all(p$appid==test$appid),all(a$appid==test$appid),all(o$appid==train$appid))
best=sco$model[which.max(sco$cvAUC)]
stopifnot(best=="clean_tags_pub")
cut=sco$cut[sco$model==best]
newscore=a$share_clean_tags_pub
z=y[te]
stopifnot(abs(score(z,newscore,cut)["AUC"]-sco$AUC[sco$model==best])<1e-8)
# 保存课内扩展模型并读回确认；以预测好评率排序，不是达标概率。
rr=paste(rich,"-genre_cluster-num_genres+tags")
models=list()
for(n in c("share","logreviews")){
 f=rhs(n,rr)
 models[[n]]=lme(f,random=~1|pub,data=train,method="ML")
}
saveRDS(list(models=models,cutoff_on_share=cut,scale="0 to 100, predicted positive review percentage"),"publisher_models.rds")
check=readRDS("publisher_models.rds")
known=test$pub%in%train$pub
for(n in names(models)){
 m=check$models[[n]]
 v0=as.numeric(predict(m,test,level=0))
 v0[known]=as.numeric(predict(m,test[known,],level=1))
 stopifnot(max(abs(v0-a[[paste(n,best,sep="_")]]))<1e-7)
}
by=list(all=seq_along(z),known_pub=which(known),new_pub=which(!known))
by=c(by,split(seq_along(z),test$group))
pr=list(M2=p$M2,logistic=p$forward,OLS=a$share_clean_tags_ols,
        random_no_tags=a$share_clean_pub,random_pub=newscore)
threshold=c(M2=.21,logistic=.24,OLS=sco$cut[sco$model=="clean_tags_ols"],
            random_no_tags=sco$cut[sco$model=="clean_pub"],random_pub=cut)
res=do.call(rbind,lapply(names(by),function(g)do.call(rbind,lapply(names(pr),function(m){
 i=by[[g]];data.frame(group=g,model=m,as.list(score(z[i],pr[[m]][i],threshold[m])))
}))))
out(res,"screen_groups")
print(subset(res,model%in%c("M2","random_pub")))
# s10 ROC：同分合并。以梯形面积复核秩和 AUC。
roc=function(m){
 q=pr[[m]]; idx=order(q,decreasing=TRUE);k=cumsum(rle(q[idx])$lengths)
 x=c(0,cumsum(1-z[idx])[k]/sum(1-z));r=c(0,cumsum(z[idx])[k]/sum(z))
 stopifnot(abs(sum(diff(x)*(r[-1]+r[-length(r)])/2)-score(z,q)["AUC"])<1e-8)
 data.frame(m,x,r)
}
font=intersect(c("Microsoft YaHei","PingFang SC","Noto Sans CJK SC","SimHei"),systemfonts::system_fonts()$family)
font=if(length(font))font[1] else "sans"
cols=c(M2="#788898",logistic="#b05a20",random_pub="#00756b")
dd=do.call(rbind,lapply(names(cols),roc))
op=subset(res,group=="all"&model%in%names(cols))
g=ggplot(dd,aes(x,r,colour=m))+geom_abline(slope=1,intercept=0,linetype=2,colour="#afbdc6")+
 geom_path(linewidth=1.05)+geom_point(data=op,aes(x=1-Specificity,y=Recall,colour=model),size=3.3,show.legend=FALSE)+
 scale_colour_manual(values=cols,breaks=names(cols),labels=paste0(c("原 M2","逐步 Logistic","发行商随机截距"),"   ",sprintf("%.4f",op$AUC[match(names(cols),op$model)])))+
 scale_x_continuous(breaks=seq(0,1,.2),expand=c(.008,0))+scale_y_continuous(breaks=seq(0,1,.2),expand=c(.008,0))+
 labs(x="误报率",y="召回率",colour=NULL,title="高口碑识别  |  同一批 1,325 款测试游戏",
      subtitle="曲线展示全部分类点，圆点为训练集内按 F1 选出的分类点。图例数值为 AUC。",
      caption="发行商模型以预测好评率排序。它无法直接给出好评率达到 90% 的概率。")+
 theme_minimal(base_size=13,base_family=font)+theme(legend.position="bottom",panel.grid.minor=element_blank(),
 plot.title=element_text(colour="#15354b",face="bold",size=18),plot.subtitle=element_text(size=12,colour="#556d80"),
 plot.caption=element_text(hjust=0,colour="#556d80",size=11),plot.margin=margin(15,24,15,15))
ggsave("ROC.png",g,width=8.6,height=5.9,dpi=150,device=ragg::agg_png,bg="white")
print(range(newscore));print(table(newscore>100))
cat("Score and ROC checks passed.\n")
