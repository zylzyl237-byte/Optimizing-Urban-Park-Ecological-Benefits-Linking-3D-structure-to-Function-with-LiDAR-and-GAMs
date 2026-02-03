# ============================================================
# 按每个响应使用其已选因子，计算每类内相对重要性并画图（每类单独图 + 合并 panel）
# ============================================================
# ---------- 配置区） ----------
file_path <- "C:/Users/Administrator/Desktop/绿博园相关/相关性.xlsx"
sheet_name <- "Sheet3"
output_folder <- "C:/Users/Administrator/Desktop/绿博园相关/相关性/输出_relimp_per_response"

# 因子分组（严格对应 Excel 列名）
horiz_factors <- c("TD", "DBHCV", "GDBH", "CC")     # Horizontal
vert_factors  <- c("THCV", "GTH", "OCA", "MCV")     # Vertical
sp_factors    <- c("SRI", "SHA", "SPS", "PLS")      # Species

classes <- list(Horizontal = horiz_factors,
                Vertical   = vert_factors,
                Species    = sp_factors)

# 为每个响应指定已筛选的 predictor（使用你给出的列表，已修正语法）
selected_predictors_list <- list(
  CSB = c("TD", "GDBH", "CC", "GTH", "OCA", "MCV", "SRI", "SHA", "SPS", "PLS"),
  RIB = c("TD", "CC", "GTH", "OCA", "MCV", "SRI", "SHA", "SPS"),
  DRB = c("TD", "DBHCV", "GDBH", "CC", "OCA", "MCV", "SRI", "SHA", "SPS", "PLS"),
  OPB = c("TD", "GDBH", "CC", "OCA", "MCV", "SRI", "SHA", "SPS"),
  TEB = c("TD", "CC", "OCA", "SRI", "SHA", "SPS")
)

# 响应顺序（绘图 x 轴顺序）
responses <- names(selected_predictors_list)

# RF 参数与阈值
ntree <- 1000
mtry  <- NULL
seed  <- 123
min_samples <- 10    # 若训练数据少于该值则跳过该 response 的建模
label_threshold <- 0.05  # Prop < 5% 则不显示标签（可修改）

# 颜色：为每个 class 指定一个色系（从 RColorBrewer 取色）
# 若需要更多颜色可调整最大颜色数 (max_colors_per_class)
max_colors_per_class <- 12
# ---------- 配置区结束 ----------

# 自动安装并加载必要包
pkgs <- c("readxl","dplyr","ranger","ggplot2","writexl","tidyr","scales","RColorBrewer","cowplot")
for (p in pkgs) if (!requireNamespace(p, quietly = TRUE)) install.packages(p, dependencies = TRUE)
library(readxl); library(dplyr); library(ranger); library(ggplot2)
library(writexl); library(tidyr); library(scales); library(RColorBrewer); library(cowplot)

# 创建输出目录
if (!dir.exists(output_folder)) dir.create(output_folder, recursive = TRUE)

# 读取数据并检查列
df_all <- readxl::read_excel(file_path, sheet = sheet_name)
all_selected_preds <- unique(unlist(selected_predictors_list))
missing_cols <- setdiff(c(all_selected_preds, names(selected_predictors_list)), names(df_all))
# Note: names(selected_predictors_list) are response names, not column names, so skip them
missing_cols <- setdiff(all_selected_preds, names(df_all))
if (length(missing_cols) > 0) stop("数据缺少以下列：", paste(missing_cols, collapse = ", "))

set.seed(seed)

# 结果存放
vi_raw_list <- list()
class_prop_list <- list()

# 循环每个 response
for (resp in responses) {
  sel_preds <- selected_predictors_list[[resp]]
  sel_missing <- setdiff(sel_preds, names(df_all))
  if (length(sel_missing) > 0) {
    warning("响应 ", resp, " 的以下 predictors 在数据中未找到并被忽略: ", paste(sel_missing, collapse = ", "))
    sel_preds <- intersect(sel_preds, names(df_all))
  }
  if (length(sel_preds) == 0) {
    warning("响应 ", resp, " 无有效 predictors，跳过。")
    next
  }
  dat <- df_all %>% select(all_of(c(sel_preds, resp))) %>% na.omit()
  n_obs <- nrow(dat)
  message("Response=", resp, " ; n=", n_obs, " ; predictors used: ", paste(sel_preds, collapse = ", "))
  if (n_obs < min_samples) {
    warning("样本数 < min_samples，跳过训练: ", resp)
    # 仍记录 NA 行以便审查（可选）
    vi_raw_list[[resp]] <- tibble::tibble(Response = resp, Predictor = sel_preds, Importance = NA_real_, n = n_obs)
    next
  }
  # 训练 ranger
  rf <- tryCatch({
    ranger::ranger(as.formula(paste(resp, "~ .")), data = dat, num.trees = ntree,
                   mtry = mtry, importance = "permutation", write.forest = TRUE, seed = seed)
  }, error = function(e) {
    warning("ranger 训练失败（", resp, "）：", e$message)
    return(NULL)
  })
  if (is.null(rf)) next
  vi <- rf$variable.importance
  # 确保每个 sel_pred 都有值（缺失置 0）
  vi_full <- sapply(sel_preds, function(x) ifelse(x %in% names(vi), vi[[x]], 0))
  names(vi_full) <- sel_preds
  vi_abs <- abs(vi_full)
  vi_raw_list[[resp]] <- tibble::tibble(Response = resp, Predictor = names(vi_abs), Importance = as.numeric(vi_abs), n = n_obs)
  
  # 按 class 计算类内归一化占比
  for (cls in names(classes)) {
    preds_in_cls <- intersect(sel_preds, classes[[cls]])
    if (length(preds_in_cls) == 0) next
    vals <- vi_abs[preds_in_cls]
    total <- sum(vals, na.rm = TRUE)
    if (is.na(total) || total == 0) {
      props <- rep(NA_real_, length(vals))
    } else {
      props <- vals / total
    }
    tmp <- tibble::tibble(Class = cls, Response = resp, Predictor = preds_in_cls,
                          Importance = as.numeric(vals), Prop = as.numeric(props), n = n_obs)
    class_prop_list[[length(class_prop_list)+1]] <- tmp
  }
} # end responses

# 合并结果表
vi_raw <- bind_rows(vi_raw_list)
class_prop <- bind_rows(class_prop_list)

# 导出表格
out_xlsx <- file.path(output_folder, "relative_importance_per_response.xlsx")
writexl::write_xlsx(list(variable_importance = vi_raw, class_prop = class_prop), out_xlsx)
message("写出表格 -> ", out_xlsx)

# -------------------- 绘图：每个 class 单独一张图（含该类专属图例） --------------------
# 为每个 class 生成独立颜色映射（基于该类所有出现过的 predictor）
for (cls in names(classes)) {
  df_cls <- class_prop %>% filter(Class == cls)
  if (nrow(df_cls) == 0) {
    message("Class ", cls, " 没有数据，跳过绘图。")
    next
  }
  # predictors to include (unique across responses for this class)
  preds_cls <- unique(df_cls$Predictor)
  n_pred <- length(preds_cls)
  # generate palette for this class (use Brewer palettes; if many predictors, interpolate)
  # choose a palette family per class for visual distinction
  if (cls == "Horizontal") pal_name <- "Blues"    # blue family
  if (cls == "Vertical")   pal_name <- "Greens"   # green family
  if (cls == "Species")    pal_name <- "OrRd"     # orange-red family
  maxpal <- min(max_colors_per_class, max(3, n_pred))
  pal_vals <- colorRampPalette(brewer.pal(min(9, maxpal), pal_name))(n_pred)
  names(pal_vals) <- preds_cls
  
  # Prepare plotting dataframe: ensure Responses order
  plot_df <- df_cls %>% mutate(Response = factor(Response, levels = responses))
  # compute y positions for labels: cumulative sum per Response
  label_df <- plot_df %>%
    group_by(Response) %>%
    arrange(Response, desc(Prop)) %>%
    mutate(ypos = cumsum(replace_na(Prop, 0)) - replace_na(Prop, 0)/2) %>%
    ungroup() %>%
    mutate(label = ifelse(!is.na(Prop) & Prop >= label_threshold, paste0(sprintf("%.1f", 100*Prop), "%"), ""))
  
  # make stacked bar; show legend for this class only (predictors in this class)
  p_cls <- ggplot(plot_df, aes(x = Response, y = Prop, fill = Predictor)) +
    geom_col(position = "stack", width = 0.7, color = "grey30", size = 0.15) +
    scale_fill_manual(values = pal_vals, breaks = preds_cls, labels = preds_cls, na.value = "grey80") +
    scale_y_continuous(labels = percent_format(accuracy = 1), expand = expansion(mult = c(0, 0.05))) +
    labs(title = paste0("Class: ", cls), x = "", y = "Relative importance (within class)", fill = "Predictor") +
    theme_minimal(base_size = 12) +
    theme(
      axis.text.x = element_text(angle = 0, vjust = 0.5),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      legend.position = "right",
      legend.title = element_text(size = 10)
    ) +
    geom_text(data = label_df, aes(x = Response, y = ypos, label = label), size = 3, color = "black")
  
  out_png <- file.path(output_folder, paste0("RelativeImportance_", cls, ".png"))
  out_pdf <- file.path(output_folder, paste0("RelativeImportance_", cls, ".pdf"))
  ggsave(out_png, p_cls, width = 8, height = 4, dpi = 300)
  ggsave(out_pdf, p_cls, width = 8, height = 4)
  message("写出 class 图 -> ", out_png)
}

# -------------------- 合并 faceted 图（无图例，快速整体查看） --------------------
# For combined view, we facet by Class in one row and hide legend (since per-class legends are separate)
if (nrow(class_prop) > 0) {
  # For combined plot, we need a color mapping: we'll map predictors to colors within their class.
  # Build a named vector of colors across (Class, Predictor)
  color_map <- c()
  for (cls in names(classes)) {
    df_cls <- class_prop %>% filter(Class == cls)
    preds_cls <- unique(df_cls$Predictor)
    if (length(preds_cls)==0) next
    # same palette selection as above
    if (cls == "Horizontal") pal_name <- "Blues"
    if (cls == "Vertical")   pal_name <- "Greens"
    if (cls == "Species")    pal_name <- "OrRd"
    pal_vals <- colorRampPalette(brewer.pal(min(9, max_colors_per_class), pal_name))(length(preds_cls))
    names(pal_vals) <- preds_cls
    color_map <- c(color_map, pal_vals)
  }
  # Prepare data for plotting: ensure Response and Class levels
  plot_df_all <- class_prop %>% mutate(Response = factor(Response, levels = responses),
                                       Class = factor(Class, levels = names(classes)))
  # label positions
  label_df_all <- plot_df_all %>%
    group_by(Class, Response) %>%
    arrange(Class, Response, desc(Prop)) %>%
    mutate(ypos = cumsum(replace_na(Prop,0)) - replace_na(Prop,0)/2) %>%
    ungroup() %>%
    mutate(label = ifelse(!is.na(Prop) & Prop >= label_threshold, paste0(sprintf("%.1f", 100*Prop), "%"), ""))
  
  p_combined <- ggplot(plot_df_all, aes(x = Response, y = Prop, fill = Predictor)) +
    geom_col(position = "stack", width = 0.7, color = "grey30", size = 0.15) +
    facet_wrap(~ Class, nrow = 1, scales = "free_x") +
    scale_fill_manual(values = color_map, na.value = "grey80") +
    scale_y_continuous(labels = percent_format(accuracy = 1), expand = expansion(mult = c(0, 0.05))) +
    labs(x = "", y = "Relative importance (within class)") +
    theme_minimal(base_size = 12) +
    theme(
      axis.text.x = element_text(angle = 0),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      strip.background = element_rect(fill = "white"),
      strip.text = element_text(face = "bold"),
      legend.position = "none"
    ) +
    geom_text(data = label_df_all, aes(x = Response, y = ypos, label = label), size = 3, color = "black")
  
  out_combined_png <- file.path(output_folder, "RelativeImportance_all_classes_faceted.png")
  out_combined_pdf <- file.path(output_folder, "RelativeImportance_all_classes_faceted.pdf")
  ggsave(out_combined_png, p_combined, width = 12, height = 4, dpi = 300)
  ggsave(out_combined_pdf, p_combined, width = 12, height = 4)
  message("写出合并 faceted 图 -> ", out_combined_png)
}

# -------------------- 导出 plot 数据与结束 --------------------
write.csv(class_prop, file.path(output_folder, "class_prop_longtable.csv"), row.names = FALSE, fileEncoding = "UTF-8")
write.csv(vi_raw, file.path(output_folder, "variable_importance_raw.csv"), row.names = FALSE, fileEncoding = "UTF-8")

message("全部完成，输出保存在：", output_folder)

