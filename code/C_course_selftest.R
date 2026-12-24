# 从仓库或交接包的根目录运行。只需基础 R。
source("code/C_course.R",encoding="UTF-8")
m <- load_course_model()
plans <- m$examples
z <- predict_course(plans,m)
stopifnot(isTRUE(all.equal(z,m$expected,tolerance=1e-9)),
          identical(z$prediction,c(0L,1L)), identical(z$matched_n,c(32L,8L)),
          isTRUE(z$sparse[2]),!z$sparse[1],all(!z$known_publisher),
          max(abs(z$probability-c(0.248112117606531,0.268191685171465)))<1e-8,
          abs(m$evaluation$AUC-0.761093199182045)<1e-9, abs(m$evaluation$F1-0.538736591179976)<1e-9,
          m$evaluation$TP==226,m$evaluation$FP==297,m$evaluation$FN==90,m$evaluation$TN==712,
          !anyDuplicated(names(m$publisher)), length(m$tag)==101)
bad <- list(transform(plans,release_year=2026L),transform(plans,fg_languages="English||French"),
  transform(plans,fg_languages="English|English|French"),transform(plans,fg_lang_ge10=1L),
  transform(plans,T_price_bin="unknown"),transform(plans,fg_any_multi=0L),
  plans[setdiff(names(plans),"fg_tags5")])
stopifnot(all(vapply(bad,function(x)inherits(try(predict_course(x,m),silent=TRUE),"try-error"),logical(1))))
new <- transform(plans,fg_publishers="Example absent publisher",fg_final_usd=NA_real_)
unknown <- predict_course(new,m)
explicit <- predict_course(transform(plans,fg_final_usd=6.99),m)
self <- predict_course(transform(new,fg_developers="Example absent publisher"),m)
stopifnot(!any(unknown$known_publisher),all(unknown$price_imputed),
          max(abs(unknown$score-explicit$score))<1e-9,
          max(abs(self$score-unknown$score-m$w[["same"]]))<1e-9)
print(z)
cat("R course-runtime tests passed.\n")
