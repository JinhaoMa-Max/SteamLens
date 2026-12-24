# 成员 D 的课内版接口，只需基础 R。工作目录为仓库或交接包根目录。
load_course_model <- function(path="models/C_course.rds") {
  model <- readRDS(path)
  if (!identical(model$version, "C-course-broad-v1")) stop("请使用配套的课内模型参数")
  model
}

predict_course <- function(plans, model) {
  if (!identical(model$version,"C-course-broad-v1")) stop("课内模型版本不匹配")
  if (!is.data.frame(plans) || !nrow(plans) || anyDuplicated(names(plans)))
    stop("请传入每行一套方案、列名唯一的数据框")
  # 不依赖 A 的默认开关或语言组。语种数和分组直接据列表生成，有冗余值时核对。
  required <- setdiff(names(model$examples),c("fg_lang_ge10","fg_publishers","fg_developers","fg_final_usd"))
  missing <- setdiff(required,names(plans))
  if (length(missing)) stop("请补齐字段 ",paste(missing,collapse=", "))
  w <- model$w
  one <- function(i) {
    bad <- function(...) stop(paste0("方案 ",i," · ",...),call.=FALSE)
    val <- function(key) {
      x <- plans[[key]][i]
      if (!length(x) || is.na(x)) return("")
      if (is.logical(x)) x <- as.integer(x)
      trimws(as.character(x))
    }
    number <- function(key,lo=0,hi=1,integer=TRUE) {
      x <- val(key)
      v <- suppressWarnings(as.numeric(x))
      if (!grepl("^[0-9]+([.][0-9]+)?$",x) || !is.finite(v) || v<lo || v>hi ||
          (integer && v!=floor(v))) bad(key," 取值无效，范围 ",lo," 至 ",hi)
      v
    }
    items <- function(key,sep) {
      x <- val(key)
      if (!nzchar(x)) return(character())
      t <- trimws(strsplit(x,sep,fixed=TRUE)[[1]])
      if (endsWith(x,sep) || any(!nzchar(t)) || anyDuplicated(t))
        bad(key," 中有空项或重复项")
      t
    }
    multi_sum <- function(weights,keys) sum(weights[intersect(names(weights),keys)])
    yr <- as.character(number("release_year",2015,2024))
    mo <- as.character(number("T_release_month",1,12))
    bin <- val("T_price_bin")
    cluster <- val("genre_cluster")
    if (!bin %in% names(model$bin)) bad("请核对 T_price_bin")
    if (!cluster %in% model$clusters) bad("请核对 genre_cluster")
    flags <- vapply(model$flags,number,numeric(1))
    multi <- flags[["fg_any_multi"]]
    if (multi==0 && any(flags[c("fg_coop","fg_online_coop","fg_online_pvp")]==1))
      bad("合作或在线玩法与 fg_any_multi 冲突")
    early <- if (nzchar(val("fg_early_access"))) number("fg_early_access") else 0
    langs <- items("fg_languages","|")
    genres <- items("fg_genres",",")
    tags <- items("fg_tags5","|")
    n <- length(langs)
    if (n<1 || n>103 || any(grepl("[,，、；;｜]",langs))) bad("fg_languages 请用 | 分隔 1 至 103 种语言")
    if (length(tags)>5 || any(grepl("[,，、；;｜]",tags))) bad("fg_tags5 请用 | 分隔，最多 5 个标签")
    if (any(grepl("[|，、；;｜]",genres))) bad("fg_genres 请用英文逗号分隔")
    group <- as.integer(n>=10)
    zh <- as.integer("Simplified Chinese" %in% langs)
    for (k in c("fg_lang_count","fg_lang_ge10","fg_zh_cn")) {
      target <- switch(k,fg_lang_count=n,fg_lang_ge10=group,fg_zh_cn=zh)
      if (nzchar(val(k)) && number(k,0,103)!=target) bad(k," 与语言列表不一致")
    }
    audio <- number("fg_audio_count",0,n)
    if (flags[["fg_zh_cn_audio"]]==1 && (!zh || audio==0)) bad("请核对简中配音和语言列表")
    imputed <- !nzchar(val("fg_final_usd"))
    usd <- if (imputed) model$median_usd[[bin]] else number("fg_final_usd",0.49,89.99,FALSE)
    pub <- val("fg_publishers")
    known <- pub %in% names(model$publisher)
    offset <- if (known) model$publisher[[pub]] else 0
    same <- nzchar(pub) && pub==val("fg_developers")
    L <- log1p(n)-1.5
    price <- log1p(usd)-1.5
    features <- c("(Intercept)"=1,flags,fg_lang_ge10=group,"fg_lang_ge10:fg_any_multi"=group*multi,
      "fg_any_multi:L"=multi*L,early=early,genre_missing=!length(genres),audio=log1p(audio),
      voice=audio>0,same=same,L=L,"I(L^2)"=L^2,price=price,"I(price^2)"=price^2)
    score <- sum(features*w[names(features)]) + model$year[[yr]] + model$month[[mo]] +
      model$bin[[bin]] + multi_sum(model$language,langs) + multi_sum(model$genre,genres) +
      multi_sum(model$tag,tags) + offset
    probability <- plogis(model$calibration[1]+model$calibration[2]*score)
    key <- paste(yr,cluster,bin,group,multi,flags[["T_has_demo"]],flags[["platform_mac"]],
                 flags[["platform_linux"]],sep="|")
    count <- if (key %in% names(model$support)) model$support[[key]] else 0L
    data.frame(probability=probability,threshold=model$threshold,prediction=as.integer(score>=model$score_cut),
      score=score,score_cut=model$score_cut,known_publisher=known,matched_n=count,sparse=count<10,
      price_imputed=imputed,out_of_range=score<0 || score>100,lang_count=n,lang_ge10=group)
  }
  do.call(rbind,lapply(seq_len(nrow(plans)),one))
}
