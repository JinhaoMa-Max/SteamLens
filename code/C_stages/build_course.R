# 从仓库根目录执行 Rscript --vanilla code/C_stages/build_course.R
# 仅重建 broad。不依赖旧 M2、课外模型、测试标签或外部训练目录来确定参数。
repo_dir <- getwd()
setwd("code/C_stages/02_course/F1复核")
source("models.R", encoding="UTF-8")
setwd(repo_dir)
stopifnot(requireNamespace("jsonlite", quietly=TRUE))
oof <- numeric(nrow(train))
for (k in 1:5) {
  message("broad training fold ", k, "/5")
  oof[fold == k] <- fit1(k, "broad")
}
# 用每款训练游戏未参与拟合时取得的分数，估计其真实好评率达 90% 的概率。
cal <- glm(high_rating_90 ~ oof, data=train, family=binomial())
ab <- unname(coef(cal))
grid <- (0:1000)/10
cut <- grid[which.max(vapply(grid, function(x) score(train$high_rating_90, oof, x)["F1"], numeric(1)))]
stopifnot(cal$converged, all(is.finite(ab)), ab[2]>0, cut==81.4,
          abs(score(train$high_rating_90,oof,cut)["F1"]-.505301423810966)<1e-9)
prob <- function(x) plogis(ab[1]+ab[2]*x)
message("broad full training fit")
q <- prep(train, test)
a <- q$a
a$target <- a$share
m <- lme(rhs("target",specs["broad"]), random=~1|pub, data=a, method="ML",
         control=lmeControl(niterEM=5,maxIter=100,msMaxIter=100))
w <- fixef(m)
re <- ranef(m)
pub_names <- unique(train$fg_publishers[!is.na(train$fg_publishers) & nzchar(train$fg_publishers)])
pub <- setNames(re[pub_names,1], pub_names)
lang <- c("English","German","French","Spanish - Spain","Russian","Simplified Chinese",
          "Japanese","Italian","Portuguese - Brazil","Korean","Polish","Traditional Chinese",
          "Turkish","Dutch","Ukrainian")
genres <- c("Indie","Action","Adventure","RPG","Strategy","Simulation","Casual","Sports","Racing")
weights <- function(prefix, keys) setNames(w[paste0(prefix, make.names(keys,unique=TRUE))],keys)
categories <- function(prefix, keys) setNames(c(0,w[paste0(prefix,keys[-1])]),keys)
flags <- c("T_has_demo","platform_mac","platform_linux","fg_any_multi","fg_zh_cn_audio",
           "fg_online_coop","fg_online_pvp","fg_coop")
terms <- c("(Intercept)",flags,"fg_lang_ge10","fg_lang_ge10:fg_any_multi","fg_any_multi:L",
           "early","genre_missing","audio","voice","same","L","I(L^2)","price","I(price^2)")
groups <- list(year=categories("release_year",levels(train$release_year)),
               month=categories("month",levels(train$month)),
               bin=categories("T_price_bin",levels(train$T_price_bin)),
               language=weights("language",lang),genre=weights("genre",genres),
               tag=weights("wide",q$keys),w=w[terms])
stopifnot(length(q$keys)==101, length(unlist(groups))==length(w)+3,
          all(is.finite(unlist(groups))), all(is.finite(pub)), !anyDuplicated(pub_names))
# 八项匹配数只用于覆盖提示。genre_cluster 不进入 broad 的线性预测项。
fields <- c("release_year","genre_cluster","T_price_bin","fg_lang_ge10","fg_any_multi",
            "T_has_demo","platform_mac","platform_linux")
counts <- table(do.call(paste,c(as.list(train[fields]),sep="|")))
examples <- data.frame(release_year=2018L, genre_cluster="action_arcade", T_price_bin="2_10_to_20",
  fg_lang_ge10=0:1, fg_any_multi=1L, T_has_demo=0L, platform_mac=0L, platform_linux=0L,
  T_release_month=6L, fg_final_usd=14.99, fg_coop=0L, fg_online_coop=0L, fg_online_pvp=1L,
  fg_early_access=0L, fg_audio_count=1L, fg_zh_cn_audio=0L, fg_developers="", fg_publishers="",
  fg_genres="Action,Indie", fg_tags5="Action|Multiplayer|Arcade|2D|Shooter",
  fg_languages=c("English|German|French",
    "English|German|French|Spanish - Spain|Russian|Simplified Chinese|Japanese|Italian|Portuguese - Brazil|Korean"))
model <- c(list(version="C-course-broad-v1", freeze="v1.0-20261222", flags=flags,
                score_cut=cut, threshold=prob(cut), calibration=ab,
                publisher=pub, median_usd=setNames(as.numeric(q$med),names(q$med)),
                fields=fields, clusters=levels(train$genre_cluster),
                support=setNames(as.integer(counts),names(counts)), examples=examples),groups)
# 参数定好后才评价。与三阶段报告的逐款原分和入选结果比较。
s_test <- predict_lme(m,q$b,FALSE)
ref <- read.csv("code/C_stages/results/extra/predictions.csv")
stopifnot(!anyDuplicated(ref$appid), setequal(ref$appid,test$appid),
          max(abs(s_test-ref$broad[match(test$appid,ref$appid)]))<1e-8)
p_test <- prob(s_test)
z <- test$high_rating_90
ev <- score(z,p_test,model$threshold)
stopifnot(all((s_test>=cut)==(p_test>=model$threshold)), ev["TP"]==226, ev["FP"]==297)
model$evaluation <- as.list(c(ev, Brier=mean((z-p_test)^2),
                      Brier_constant=mean((z-mean(train$high_rating_90))^2)))
model$overview <- list(n=nrow(d),high=sum(y),reviews_median=median(d$reviews),
  high_low=sum(y==1 & d$reviews<median(d$reviews)),spearman=cor(d$reviews,d$share,method="spearman"))
source("code/C_course.R",encoding="UTF-8")
check <- predict_course(test,model)
stopifnot(max(abs(check$score-s_test))<1e-8, max(abs(check$probability-p_test))<1e-9)
model$expected <- predict_course(examples,model)
print(model$expected,digits=12)
print(unlist(model$evaluation))
saveRDS(model,"models/C_course.rds",version=2)
payload <- model
for (field in c(names(groups),"publisher","median_usd","support"))
  payload[[field]] <- as.list(model[[field]])
js <- jsonlite::toJSON(payload, digits=NA, auto_unbox=TRUE, dataframe="rows")
writeLines(paste0("globalThis.SteamLensCourseData = ",js,";"),"models/C_course_data.js",useBytes=TRUE)
