# plumber.R —— 4 个数字输入，强制类型转换 + 兜底，不再 prep()
library(plumber)
library(tidymodels)
#* @get /healthz
#* @serializer json
function() {
  list(status = "ok")
}

`%||%` <- function(x, y) if (is.null(x)) y else x

# 1) 载入模型
final_svm <- readRDS("final_svm.rds")

# 2) 载入元信息（建议提前用 saveRDS 保存；读不到就用兜底）
meta      <- if (file.exists("svm_meta.rds")) readRDS("svm_meta.rds") else list()
outcome   <- meta$outcome   %||% "VO2_peak"
pos_class <- meta$pos_class %||% "0"                           # 你的项目里阳性一般是 "0"
pred_col  <- meta$pred_col  %||% paste0(".pred_", pos_class)   # e.g. ".pred_0"
threshold <- meta$threshold %||% 0.5                           # 没有就用 0.5
fac_lvls  <- meta$fac_levels %||% as.character(1:5)            # FAC 的水平（按你训练时来）

required_vars <- c("FMA","age","FAC","6MWD")                   # 模型用到的4个自变量

# 3) 工具：把 4 个输入转成训练时的类型
# 从 workflow 里取出“训练时预测器的类型模板”
.predict_ptype <- final_svm$pre$mold$blueprint$ptypes$predictors

# 通用：把 newdata 强制转换成 template 的列类型（数值 or 因子/有序因子）
coerce_like <- function(newdata, template) {
  common <- intersect(names(template), names(newdata))
  for (nm in common) {
    tgt <- template[[nm]]
    if (is.factor(tgt)) {
      newdata[[nm]] <- factor(
        as.character(newdata[[nm]]),
        levels  = levels(tgt),
        ordered = is.ordered(tgt)
      )
    } else {
      newdata[[nm]] <- suppressWarnings(as.numeric(newdata[[nm]]))
    }
  }
  # 只保留并按模板列顺序排列
  newdata[, names(template), drop = FALSE]
}

# 根据输入数值先做一个原始 tibble，然后按 ptype 强制转换
coerce_newx <- function(FMA, age, FAC, X6MWD) {
  raw <- tibble::tibble(
    FMA    = FMA,
    age    = age,
    FAC    = FAC,        # 先不转，交给 coerce_like 判定
    `6MWD` = X6MWD
  )
  coerce_like(raw, .predict_ptype)
}


# 4) 仅 4 行输入的端点（Swagger 直接填数字即可）
#* 4 数字输入：FMA, age, FAC, 6MWD
#* @param FMA numeric FMA score
#* @param age numeric Age (years)
#* @param FAC numeric FAC level (1–5)
#* @param X6MWD numeric Six-minute walk distance (m)；Swagger 里用 6MWD 也可
#* @post /predict_simple
function(FMA = NULL, age = NULL, FAC = NULL, X6MWD = NULL, req, res){
  
  # 兼容 Swagger query 键名“6MWD”
  if (is.null(X6MWD) && !is.null(req$args[['6MWD']])) {
    X6MWD <- req$args[['6MWD']]
  }
  
  # 缺失检查
  vals <- list(FMA = FMA, age = age, FAC = FAC, `6MWD` = X6MWD)
  miss <- names(vals)[vapply(vals, is.null, TRUE)]
  if (length(miss) > 0) {
    res$status <- 400
    return(list(error = paste0("Missing fields: ", paste(miss, collapse = ", "))))
  }
  
  # 按训练需要的类型构造 newx
  newx <- try(coerce_newx(FMA, age, FAC, X6MWD), silent = TRUE)
  if (inherits(newx, "try-error")) {
    res$status <- 400
    return(list(error = paste("Bad input:", as.character(newx))))
  }
  
  # 预测（带错误捕获）
  out <- try({
    prob <- predict(final_svm, new_data = newx, type = "prob")[[pred_col]]
    # 负类水平 = 不是阳性的那个
    labs <- levels(predict(final_svm, newx, type = "class")$.pred_class)
    neg  <- setdiff(labs, pos_class)[1]
    cls  <- ifelse(prob >= threshold, pos_class, neg)
    
    list(
      required_vars = required_vars,
      types    = list(FAC_levels = fac_lvls, pos_class = pos_class, pred_col = pred_col),
      threshold = unname(threshold),
      input     = newx,
      prob      = unname(prob),
      class     = unname(cls)
    )
  }, silent = TRUE)
  
  if (inherits(out, "try-error")) {
    res$status <- 500
    return(list(error = as.character(out)))
  }
  out
}



