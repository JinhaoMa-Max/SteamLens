# 仓库全量验算。运行目录为仓库根目录。R、jsonlite 与 Node.js。
source("code/C_course_selftest.R",encoding="UTF-8")
read_utf <- function(path) read.csv(path,fileEncoding="UTF-8-BOM",stringsAsFactors=FALSE)
d <- read_utf("data/Steam_enriched.csv")
split_a <- read_utf("data/A_split.csv")
ref <- read_utf("code/C_stages/results/extra/predictions.csv")[c("appid","truth","broad")]
ids <- split_a$appid[split_a$split=="test"]
stopifnot(!anyDuplicated(d$appid), !anyDuplicated(ids), !anyDuplicated(ref$appid),
          length(ids)==1325, setequal(ids,ref$appid))
rows <- d[match(ref$appid,d$appid),]
inputs <- rows[c(names(plans),"fg_lang_count","fg_zh_cn")]
out <- predict_course(inputs,m)
stopifnot(all(rows$high_rating_90==ref$truth),max(abs(out$score-ref$broad))<1e-8,
          all(out$prediction==(ref$broad>=81.4)),all(out$prediction==(out$probability>=out$threshold)),
          abs(mean((out$probability-ref$truth)^2)-m$evaluation$Brier)<1e-10)
cat("Maximum absolute difference from reported scores:",max(abs(out$score-ref$broad)),"\n")
print(table(Actual=ref$truth,Selected=out$prediction))
print(table(Has_publisher=out$known_publisher))
# 核对 A 的正式映射和补充字段，示例中的价格、配音及在线玩法显式传入。
source("code/A_utils.R",encoding="UTF-8")
form <- map_form_to_model_input(genre_cluster="action_arcade",price_bin="2_10_to_20",
  any_multi=1,lang_ge10=0,release_year=2018,release_month=6,has_demo=0,platform_mac=0,
  platform_linux=0,early_access=0,coop=0,online_coop=0,online_pvp=1,audio_count=1,final_usd=14.99)
augmented <- transform(form,fg_languages="English|German|French",fg_genres="Action,Indie",
  fg_tags5="Action|Multiplayer|Arcade|2D|Shooter",fg_zh_cn_audio=0L)
stopifnot(abs(predict_course(augmented,m)$probability-z$probability[1])<1e-9)
# 仅临时保存模型输入和预期结果，交接包不含训练或测试行。
verify_js <- function() {
  temp <- tempfile(fileext=".json")
  on.exit(unlink(temp))
  jsonlite::write_json(list(inputs=inputs,expected=out),temp,na="null",digits=NA,dataframe="rows")
  stopifnot(system2("node",c("code/C_course_test.js",shQuote(temp)))==0L)
}
verify_js()
