# 从项目根目录加载冻结数据与两个交付模型。每个请求只读一次。
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_ALL","Chinese (Simplified)_China.utf8"))
for (f in c("A_utils","B_predict","C_course"))
  source(paste0("code/", f, ".R"), encoding="UTF-8")
attention <- load_b_model("code/B_attention_model.rds")
course <- load_course_model("models/C_course.rds")

compare_plans <- function(p) {
  stopifnot(is.data.frame(p), nrow(p)==2)
  langs <- strsplit(p$fg_languages, "|", fixed=TRUE)
  p$fg_lang_count <- lengths(langs)
  p$fg_lang_ge10 <- as.integer(lengths(langs)>=10)
  p$fg_zh_cn <- as.integer(vapply(langs, function(x) "Simplified Chinese" %in% x, logical(1)))
  p$T_price_bin <- A_ALLOWED_PRICE_BINS[findInterval(p$fg_final_usd,c(5,10,20,30))+1L]
  reputation <- predict_course(p,course)
  estimates <- predict_attention(p,model=attention)$predictions
  games <- clean_main_data(read.csv(A_MAIN_PATH, fileEncoding="UTF-8", stringsAsFactors=FALSE))
  results <- lapply(1:2,function(i) {
    # 按相同类型、玩法、价格精确查找，保留两个语言组供对照。
    a <- query_similar_games(games, genre_cluster=p$genre_cluster[i],
        fg_any_multi=p$fg_any_multi[i],price_bin=p$T_price_bin[i],relax=FALSE)
    list(n=a$n,status=a$status,message=a$message,groups=a$distribution$by_lang_ge10,
         games=head(a$games[,c("appid","name","release_year","fg_lang_count","reviews","positive_share"),drop=FALSE],12))
  })
  list(plans=p,attention=estimates,reputation=reputation,similar=results)
}

if (sys.nframe()==0L) {
  args <- commandArgs(TRUE)
  result <- tryCatch(compare_plans(jsonlite::read_json(args[1],simplifyVector=TRUE)),
                     error=function(e) list(error=conditionMessage(e)))
  jsonlite::write_json(result,args[2],auto_unbox=TRUE,digits=12,na="null",null="null")
}


