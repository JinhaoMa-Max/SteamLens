# SteamLens C · 运行时只需基础 R。请从仓库根目录加载，或显式传入模型路径。
load_c_model <- function(path = "models/C_model.rds") {
  model <- readRDS(path)
  if (!identical(model$version, "C-M2-v1") || !identical(model$model, "M2") ||
      length(model$weights) != 8L || !is.finite(model$threshold)) {
    stop("C 模型格式不匹配，请同步更新模型与预测函数。")
  }
  model
}

# A 的表单可以包含额外字段。只读取模型约定的八列，按字段名取值。
prepare_reputation <- function(newdata, model = load_c_model()) {
  if (!is.data.frame(newdata) || !nrow(newdata) || anyDuplicated(names(newdata))) {
    stop("请提供非空数据框，列名不能重复。")
  }
  required <- names(model$weights)
  missing <- setdiff(required, names(newdata))
  if (length(missing)) stop("缺少字段：", paste(missing, collapse = ", "))
  x <- as.data.frame(newdata)[required]
  for (field in required) {
    a <- x[[field]]
    if (!(is.factor(a) || is.numeric(a) || is.character(a) || is.logical(a)) ||
        !is.null(dim(a))) stop(field, " 必须是一维输入。")
    if (is.logical(a)) a <- as.integer(a)
    keys <- as.character(a)
    allowed <- names(model$weights[[field]])
    valid <- !is.na(keys) & keys %in% allowed
    if (is.numeric(a)) valid <- valid & is.finite(a) & a == trunc(a)
    if (!all(valid)) {
      stop(field, " 第 ", which(!valid)[1], " 行取值无效。可选值：",
           paste(allowed, collapse = ", "))
    }
    x[[field]] <- keys
  }
  x
}

# M2 为加性 logit 模型。参考水平权重为 0，其他水平权重由 Rmd 的 glm 导出。
predict_reputation <- function(newdata, model = load_c_model()) {
  x <- prepare_reputation(newdata, model)
  eta <- rep(model$intercept, nrow(x))
  for (field in names(x)) {
    eta <- eta + unname(model$weights[[field]][x[[field]]])
  }
  p <- plogis(eta)
  key <- do.call(paste, c(unname(as.list(x)), sep = "|"))
  n <- unname(model$support[key])
  n[is.na(n)] <- 0L
  stopifnot(all(is.finite(p)))
  data.frame(probability = p, threshold = model$threshold,
             prediction = as.integer(p >= model$threshold),
             matched_n = n, sparse = n < model$min_support)
}
