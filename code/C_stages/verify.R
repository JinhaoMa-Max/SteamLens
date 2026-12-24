# 在仓库根目录运行。按 AppID 关联冻结划分与逐款预测，复算指标，不重选阈值。
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", "English_United States.utf8"))
csv <- function(f) read.csv(f, fileEncoding="UTF-8-BOM", stringsAsFactors=FALSE)
evidence <- function(f) csv(file.path("code/C_stages/results", paste0(f,".csv")))
raw <- csv("data/Steam_enriched.csv")
splitA <- csv("data/A_split.csv")
pred <- evidence("extra/predictions")
stopifnot(nrow(raw)==6614, !anyDuplicated(raw$appid), !anyDuplicated(splitA$appid),
          setequal(raw$appid,splitA$appid), nrow(splitA)==6614,
          all(raw$total_positive+raw$total_negative==raw$reviews),
          all(raw$high_rating_90==(10*raw$total_positive>=9*raw$reviews)))
raw <- raw[match(splitA$appid,raw$appid),]
stopifnot(identical(raw$high_rating_90,splitA$high_rating_90))
tr <- raw[splitA$split=="train",]
te <- raw[splitA$split=="test",]
stopifnot(nrow(tr)==5289,nrow(te)==1325,nrow(pred)==1325,!anyDuplicated(pred$appid),
          setequal(te$appid,pred$appid),!any(te$appid%in%tr$appid))
pred <- pred[match(te$appid,pred$appid),]
y <- te$high_rating_90
share <- 100*te$total_positive/te$reviews
stopifnot(all(y==pred$truth),sum(y)==316)
source("code/C_predict.R",encoding="UTF-8")
m2 <- load_c_model("models/C_model.rds")
stopifnot(max(abs(predict_reputation(te,m2)$probability-pred$M2))<1e-8)
# 原始模型与交互项检验。优势比使用训练集上的常规 Wald 区间。
for (v in c("release_year","genre_cluster","T_price_bin")) tr[[v]] <- factor(tr[[v]])
base <- glm(high_rating_90 ~ release_year+genre_cluster+T_price_bin+fg_lang_ge10+
              fg_any_multi+T_has_demo+platform_mac+platform_linux, data=tr,family=binomial())
ix <- update(base,.~.+fg_lang_ge10:fg_any_multi)
p_interaction <- coef(summary(ix))["fg_lang_ge10:fg_any_multi","Pr(>|z|)"]
or <- exp(cbind(OR=coef(base),confint.default(base)))[c("fg_lang_ge10","fg_any_multi"),]
rho <- cor(raw$reviews,raw$total_positive/raw$reviews,method="spearman")
ref <- evidence("extra/test")
locked <- evidence("extra/locked")
course <- evidence("course/test_scores")
stopifnot(locked$model[1]=="gb_cont",abs(p_interaction-.97729937)<1e-6,
          abs(or[1,1]-1.207934)<1e-5,round(rho,4)==.2705)
cuts <- setNames(ref$cut,ref$model)
stopifnot(all.equal(unname(cuts[locked$model]),locked$cut,tolerance=1e-11)==TRUE,
          cuts["broad"]==course$cut[course$model=="broad"&course$rule=="F1"],
          cuts["M2"]==.21)
measure <- function(z,s,cut) {
  P <- sum(z)
  N <- length(z)-P
  take <- s>=cut
  TP <- sum(z==1 & take)
  FP <- sum(z==0 & take)
  c(AUC=(sum(rank(s)*z)-P*(P+1)/2)/(P*N), F1=2*TP/(P+sum(take)),
    Precision=TP/sum(take),Recall=TP/P,TP=TP,FP=FP,FN=P-TP,TN=N-FP)
}
all_scores <- t(vapply(ref$model,function(m) measure(y,pred[[m]],cuts[[m]]),numeric(8)))
stopifnot(max(abs(all_scores-as.matrix(ref[,colnames(all_scores)])))<1e-8)
ids <- c("M2","broad","gb_cont")
stage <- c("初始 Logistic","课内扩展标签混合模型","课外 LightGBM 回归")
results <- all_scores[ids,]
rownames(results) <- stage
take <- sapply(ids,function(m) pred[[m]]>=cuts[[m]])
top <- sapply(c(100L,200L,316L,480L,523L),function(n)
  sapply(ids,function(m)sum(y[order(-pred[[m]],te$appid)[seq_len(n)]])))
dimnames(top) <- list(stage,paste0("前",c(100,200,316,480,523),"款"))
bands <- cut(share,c(0,80,85,88,90,95,101),right=FALSE,
             labels=c("低于80%","80%至不足85%","85%至不足88%","88%至不足90%","90%至不足95%","95%及以上"))
hit_by_band <- cbind(款数=as.integer(table(bands)),sapply(ids,function(m)as.integer(table(bands[take[,m]]))))
dimnames(hit_by_band) <- list(levels(bands),c("款数",stage))
changed <- table(实际=y,课内入选=take[,2],课外入选=take[,3])
stopifnot(all(top[,1]==c(40,63,78)),sum(hit_by_band[1:2,4])==177,
          changed[1,2,1]==98,changed[1,1,2]==67,changed[2,2,1]==30,changed[2,1,2]==18)
paired <- evidence("extra/paired")
stopifnot(all(abs(subset(paired,reference=="broad")$delta-(results[3,"F1"]-results[2,"F1"]))<1e-10))
grp <- evidence("extra/groups")
normname <- function(v) ifelse(is.na(v),"",tolower(trimws(gsub("[[:space:]]+"," ",v))))
pub <- normname(te$fg_publishers)
seen <- pub!="" & pub%in%normname(tr$fg_publishers)
for (g in c("known_pub","new_pub")) {
 i <- seen==(g=="known_pub")
 for(m in ids){
   sel <- subset(grp,group==g&model==m)
   s <- measure(y[i],pred[[m]][i],cuts[[m]])
   stopifnot(nrow(sel)==1,sel$n==sum(i),max(abs(s-as.numeric(sel[1,names(s)])))<1e-7)
 }
}
if(sys.nframe()==0) { print(round(results,4)); print(top); cat("Verified 14 sets of scores and 1,325 held-out games.\n") }
