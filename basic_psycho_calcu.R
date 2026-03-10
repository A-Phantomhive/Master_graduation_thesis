# 反向题转化
reverse_scale <- function(x, scale_points) {
  if (!scale_points %in% 2:100) {
    stop("目前只支持2到100点量表的反向转换")
  }
  max_val <- scale_points
  x_rev <- dplyr::case_when(
    !is.na(x) ~ max_val + 1 - x,
    TRUE ~ NA_real_
  )
  return(x_rev)
}


# 通过起止题目计算克朗巴赫α系数

library(psych)
library(dplyr)


cronbach_range <- function(data, start, end) {
  # 选择列
  if (is.numeric(start) & is.numeric(end)) {
    sub_items <- data[, start:end]
  } else {
    cols <- which(names(data) %in% c(start, end))
    if(length(cols) < 2) stop("列名选择失败，请检查 start/end 是否正确")
    sub_items <- data[, cols[1]:cols[2]]
  }
  
  # 转换为数值型
  sub_items[] <- lapply(sub_items, function(x) {
    if(is.factor(x) | is.character(x)) as.numeric(as.character(x)) else x
  })
  
  # 检查 NA
  if(any(is.na(sub_items))) warning("子集中存在 NA，请注意，这可能影响 α 的计算")
  
  # 计算 Cronbach's α
  a <- psych::alpha(sub_items, check.keys = FALSE)
  
  # 提取题目信息
  item_stats <- as.data.frame(a$item.stats) %>%
    mutate(item = rownames(a$item.stats)) %>%
    select(item, r.drop, alpha.if.deleted)
  
  # 打印总体 α
  cat("\nCronbach's α (标准化) =", round(a$total$std.alpha, 3), "\n\n")
  
  return(item_stats)
}

