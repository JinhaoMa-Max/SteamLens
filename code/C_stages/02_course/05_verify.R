source("00_data.R",encoding="UTF-8")
res=read.csv("thresholds.csv")
ps=read.csv("predictions.csv")
o=readRDS("selected.rds")
stopifnot(all(ps$appid==test$appid),max(abs(predict(o$model,test,type="response")-ps[[o$name]]))<1e-8,
          nrow(res)==70,all(res$TP+res$FP+res$FN+res$TN==1325),
          all(res$TP+res$FN==316),max(abs(ps$forward-ps$backward))<1e-8,max(abs(ps$forward-ps$both))<1e-8)
for(i in seq_len(nrow(res))){
 v=score(y[te],ps[[res$model[i]]],res$cut[i])
 stopifnot(max(abs(v-as.numeric(res[i,names(v)])),na.rm=TRUE)<1e-8)
}
s1=read.csv("adjusted_scores.csv");s2=read.csv("adjusted_predictions.csv")
for(i in seq_len(nrow(s1))){
 name=s1$model[i]
 col=if(grepl("logit",name))name else paste0("share_",name)
 v=score(y[te],s2[[col]],s1$cut[i])
 stopifnot(max(abs(v-as.numeric(s1[i,names(v)])))<1e-8)
}
stopifnot(all(file.exists(c("ROC.png","publisher_models.rds","diagnostics_logreviews.png","diagnostics_share.png"))))
cat("All saved scores verified.\n")
