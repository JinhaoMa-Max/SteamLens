# 在项目根目录运行。只拟合 B 三阶段分析中的 Gen2e，应用运行时不需要 lme4。
if (.Platform$OS.type=="windows") invisible(Sys.setlocale("LC_ALL","Chinese (Simplified)_China.utf8"))
source("code/B_utils.R", encoding="UTF-8")
source("code/B_gen2e.R", encoding="UTF-8")
df <- load_frozen_data_b(".")
feat <- build_stage_features(df[df$split=="train",], df[df$split=="test",])
tr <- feat$train
te <- feat$test
fit <- lme4::lmer(b_gen2_formulas(feat)$g2e, data=tr, REML=TRUE,
                  control=lme4::lmerControl(optimizer="bobyqa", optCtrl=list(maxfun=2e5)))
stopifnot(is.null(fit@optinfo$conv$lme4$messages))
beta <- lme4::fixef(fit)
re <- lme4::ranef(fit)$pub_norm
X <- lme4::getME(fit,"X")
resid_var <- sigma(fit)^2
pub_var <- as.numeric(lme4::VarCorr(fit)$pub_norm)
# 随机截距模型的混合模型方程。保留每组的加权设计向量和条件方差以估计区间。
sums <- rowsum(X, tr$pub_norm)[rownames(re),,drop=FALSE]
denom <- sums[,"(Intercept)"] + resid_var/pub_var
model <- list(version="Gen2e", beta=beta, covariance=as.matrix(vcov(fit)),
              offset=setNames(re[,1],rownames(re)), adjustment=sums/denom,
              conditional_var=resid_var/denom, pub_var=pub_var, resid_var=resid_var,
              formula=paste(deparse(formula(fit, fixed.only=TRUE)[[3]],width.cutoff=500),collapse=" "),
              levels=lapply(tr[c("year_f","month_f","genre_f","price_f")],levels),
              spec=feat[c("keep_langs","keep_genres","keep_tags","bin_med","global_usd_med")])
# 先与原生 lmer 和已交付的留出集数据核对，再写入应用模型。
reference <- predict(fit, newdata=te, allow.new.levels=TRUE)
est <- predict_gen2e(te, model, new_plans=FALSE)$log1p_reviews_hat
r2 <- 1-sum((te$log1p_reviews-est)^2)/sum((te$log1p_reviews-mean(te$log1p_reviews))^2)
rmse <- sqrt(mean((te$log1p_reviews-est)^2))
expected <- subset(read.csv("data/B_stages_comparison.csv",fileEncoding="UTF-8"),model_id=="G2e_pub_lmm")
errors <- read.csv("data/B_stages_top_errors.csv",fileEncoding="UTF-8")
diff <- max(abs(est-reference))
cat(sprintf("n=%d  R2=%.9f  RMSE=%.9f  max difference=%.3g\n",length(est),r2,rmse,diff))
stopifnot(length(est)==1325L, diff<1e-8, nrow(expected)==1,
          abs(r2-expected$test_r2_log)<1e-5, abs(rmse-expected$test_rmse_log)<1e-5,
          max(abs(est[match(errors$appid,te$appid)]-errors$pred_g2e))<1e-4)
saveRDS(model, "models/B_gen2e.rds", compress="xz")
