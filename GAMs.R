# =========================
# Updated GAM script
# - CSB: remove outliers by IQR (1.5*IQR) before modelling
# - Remove background grid, add full panel border
# - Only output plots with short ticks (rug + decile ticks)
# Outputs saved to: C:/Users/azuki/Desktop/已完成/GAM_plots_with_ticks
# =========================

# packages
packages <- c("readxl","mgcv","ggplot2","dplyr","tidyr","openxlsx","scales","grid")
new_pkgs <- packages[!(packages %in% installed.packages()[, "Package"])]
if(length(new_pkgs)) install.packages(new_pkgs)
library(readxl); library(mgcv); library(ggplot2)
library(dplyr); library(tidyr); library(openxlsx); library(scales)
library(grid)  # for unit()

# =========================
# User-editable settings
# =========================
out_base <- "C:/Users/azuki/Desktop/已完成"    # 输出根目录
dir.create(out_base, recursive = TRUE, showWarnings = FALSE)

# 仅输出带短线（rug/decile ticks）的图片，目录如下：
out_dir_ticks <- file.path(out_base, "GAM_plots_with_ticks")
dir.create(out_dir_ticks, recursive = TRUE, showWarnings = FALSE)

# 输入文件
file_path <- file.path(out_base, "相关性.xlsx")  # 确认 Excel 文件路径与 sheet 名称存在

# 绘图样式（可修改）：
plot_line_color        <- "#0A66C2"   # 线颜色
plot_ribbon_alpha      <- 0.18        # 置信带透明度
plot_baseline_color    <- "#D62828"   # 基线颜色
plot_line_size         <- 1.05        # 预测线粗细
plot_baseline_size     <- 1.0         # 基线线条粗细
plot_base_font_size    <- 15
plot_title_size        <- 13
plot_subtitle_size     <- 10
plot_axis_title_size   <- 11
plot_axis_text_size    <- 20
plot_axis_ticks_pt     <- 3
plot_annotate_size     <- 10
plot_rug_alpha         <- 0.15
plot_rug_length_npc    <- 0.02        # 短线长度（npc），设小以形成“短线”视觉效果

# 输出图片尺寸
plot_width_ticks <- 7
plot_height_ticks<- 6
plot_dpi         <- 200

# GAM 拟合参数（可修改）
spline_bs   <- "tp"        # 平滑基函数类型（"tp" / "cr" 等）  # 中文注释
spline_k <- 10  # 设置 s(..., k=) 中的 k 值为 10（基函数个数／自由度上限）
# s(..., k = ) 的 k 值；NULL 则使用 mgcv 默认         # k: 基函数个数，上限
gam_method  <- "REML"      # 拟合方法："REML" / "GCV.Cp" / "ML" 等               # 平滑参数选择方法
gam_family  <- gaussian()  # 响应分布：gaussian()/poisson()/binomial() 等         # 家族/链接
gam_select  <- FALSE       # select=TRUE 会对不重要的平滑项增加惩罚（可用于变量选择）  # 是否启用选择惩罚

# =========================
# End user-editable settings
# =========================

# 1. Read data
data <- read_excel(file_path, sheet = "Sheet3")

# 2. Responses and predictors
response_vars <- c("CB","CSB","RIB","DRB","OPB","TEB")
predictors <- c("TD","CC","OCA","MCV","SHA","PLS")

# check columns
missing_cols <- setdiff(c(response_vars, predictors), names(data))
if(length(missing_cols)>0) stop("Missing columns: ", paste(missing_cols, collapse = ", "))

# Prepare result table
result_table <- data.frame(
  Response=character(), Predictor=character(), Smooth_Term=character(),
  EDF=numeric(), P_value=numeric(), R_squared=numeric(),
  Intercept=numeric(), Baseline_Prediction=numeric(),
  Baseline_SE=numeric(), Baseline_LCI=numeric(), Baseline_UCI=numeric(),
  stringsAsFactors = FALSE
)

# 主循环：对每个 response 单独建模（CSB 会先剔除异常值）
for(response in response_vars) {
  # 对 CSB 单独剔除异常值（IQR 1.5*IQR 规则），其他 response 不剔除
  if(response == "CSB") {
    # 计算 IQR 边界（基于原始 CSB 列）
    csb_vals <- data[[response]]
    q1 <- quantile(csb_vals, probs = 0.25, na.rm = TRUE)
    q3 <- quantile(csb_vals, probs = 0.75, na.rm = TRUE)
    iqr <- as.numeric(q3 - q1)
    lower_bound <- as.numeric(q1 - 1.5 * iqr)
    upper_bound <- as.numeric(q3 + 1.5 * iqr)
    # 保留在边界内的数据（去除 NA 以及越界的行）
    data_used <- data %>% filter(!is.na(.data[[response]]) & .data[[response]] >= lower_bound & .data[[response]] <= upper_bound)
    removed_n <- nrow(data) - nrow(data_used)
    message("Response = CSB: removed ", removed_n, " rows as outliers (IQR rule). Kept ", nrow(data_used), " rows.")
  } else {
    data_used <- data
    message("Response = ", response, ": using full data (n = ", nrow(data_used), ").")
  }
  
  # 对 data_used 基于 predictors 重新计算中心化均值并创建 centered 列（以 data_used 为准）
  means_used <- sapply(predictors, function(p) mean(data_used[[p]], na.rm = TRUE))
  names(means_used) <- predictors
  predictors_c <- paste0(predictors, "c")
  # 保证不会重复创建列：若已有则覆盖为基于 data_used 的中心化值
  for(i in seq_along(predictors)) {
    p <- predictors[i]; pc <- predictors_c[i]
    data_used[[pc]] <- data_used[[p]] - means_used[p]    # centered predictor（基于用于建模的数据）
  }
  
  # 构建公式（含指定的 bs 与可选 k）
  s_terms <- if(is.null(spline_k)) {
    paste0("s(", predictors_c, ", bs='", spline_bs, "')")
  } else {
    paste0("s(", predictors_c, ", k=", spline_k, ", bs='", spline_bs, "')")
  }
  form_text <- paste0(response, " ~ ", paste0(s_terms, collapse = " + "))
  form <- as.formula(form_text)
  
  # 拟合 GAM（使用用户在头部设置的参数）
  gam_model <- gam(form, data = data_used, method = gam_method, family = gam_family, select = gam_select)
  ssum <- summary(gam_model)
  r2 <- round(ssum$r.sq, 3)
  
  # 截距（若存在）
  intercept_val <- NA
  if("p.table" %in% names(ssum) && "(Intercept)" %in% rownames(ssum$p.table)) {
    intercept_val <- ssum$p.table["(Intercept)","Estimate"]
  }
  
  # baseline prediction：当所有 centered predictors = 0 时的预测值（即在 data_used 的平均水平）
  newd0 <- as.data.frame(matrix(0, nrow=1, ncol=length(predictors_c)))
  colnames(newd0) <- predictors_c
  pm0 <- predict(gam_model, newdata = newd0, se.fit = TRUE, type = "response")
  base_pred <- as.numeric(pm0$fit); base_se <- as.numeric(pm0$se.fit)
  base_lci <- base_pred - 1.96 * base_se; base_uci <- base_pred + 1.96 * base_se
  
  # 保存 smooth table 统计量
  if(!is.null(ssum$s.table)) {
    for(i in 1:nrow(ssum$s.table)) {
      term <- rownames(ssum$s.table)[i]
      pred_orig <- gsub("^s\\((.*)c\\)$","\\1", term)
      if(identical(pred_orig, term)) pred_orig <- term
      result_table <- rbind(result_table, data.frame(
        Response=response, Predictor=pred_orig, Smooth_Term=term,
        EDF=round(ssum$s.table[i,"edf"],2),
        P_value=signif(ssum$s.table[i,"p-value"],3),
        R_squared=r2, Intercept=intercept_val,
        Baseline_Prediction=base_pred, Baseline_SE=base_se,
        Baseline_LCI=base_lci, Baseline_UCI=base_uci,
        stringsAsFactors = FALSE
      ))
    }
  }
  
  # 对每个 predictor 绘图并仅输出带短线的图（rug + decile ticks）
  for(i in seq_along(predictors)) {
    p <- predictors[i]; pc <- predictors_c[i]
    # observed range（基于 data_used）
    x_min <- min(data_used[[p]], na.rm = TRUE); x_max <- max(data_used[[p]], na.rm = TRUE)
    x_grid <- seq(x_min, x_max, length.out = 250)
    newd <- as.data.frame(matrix(0, nrow=length(x_grid), ncol=length(predictors_c)))
    colnames(newd) <- predictors_c
    newd[[pc]] <- x_grid - means_used[p]
    preds <- predict(gam_model, newdata = newd, se.fit = TRUE, type = "response")
    fit <- preds$fit; se <- preds$se.fit; lci <- fit - 1.96*se; uci <- fit + 1.96*se
    df_plot <- data.frame(x = x_grid, fit = fit, lci = lci, uci = uci)
    
    # 计算 deciles（基于 data_used）
    deciles_raw <- tryCatch(
      quantile(data_used[[p]], probs = seq(0,1,0.1), na.rm = TRUE),
      error = function(e) NA
    )
    if(any(is.na(deciles_raw))) {
      decile_breaks <- pretty(c(x_min,x_max), n = 5)
    } else {
      deciles_unique <- unique(as.numeric(deciles_raw))
      deciles_unique <- round(deciles_unique, digits = 6)
      if(length(deciles_unique) < 2) {
        decile_breaks <- pretty(c(x_min,x_max), n = 5)
      } else {
        decile_breaks <- deciles_unique
      }
    }
    
    # 绘图：去除背景网格，添加面板外框（panel.border），并加入 rug（短线）
    p_gg_ticks <- ggplot(df_plot, aes(x = x, y = fit)) +
      geom_ribbon(aes(ymin = lci, ymax = uci), fill = plot_line_color, alpha = plot_ribbon_alpha, color = NA) +
      geom_line(size = plot_line_size, color = plot_line_color) +
      geom_hline(yintercept = base_pred, linetype = "dashed", color = plot_baseline_color, size = plot_baseline_size, alpha = 0.4) +
      geom_rug(data = data_used, aes_string(x = p), sides = "b", inherit.aes = FALSE, alpha = plot_rug_alpha, length = unit(plot_rug_length_npc, "npc")) +
      labs(
        x = paste0(p, " (original scale)"),
        y = paste0(response, " predicted (RMB)"),
        title = paste0(response, ": effect of ", p, " (others at mean)"),
        subtitle = "Solid line = prediction; shaded = 95% CI\nBottom short ticks = observed data (rug); X ticks = deciles"
      ) +
      scale_x_continuous(breaks = decile_breaks, labels = function(x) format(x, trim = TRUE, scientific = FALSE)) +
      scale_y_continuous(labels = scales::comma) +
      theme_minimal(base_size = plot_base_font_size) +
      theme(
        # 去掉所有网格线
        panel.grid = element_blank(),
        # 添加面板外框（实线，fill 保持空透明）
        panel.border = element_rect(color = "black", fill = NA, size = 0.8),
        plot.title = element_text(size = plot_title_size, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = plot_subtitle_size - 1, hjust = 0.5, color = "gray30"),
        axis.title = element_text(size = plot_axis_title_size),
        axis.text = element_text(size = plot_axis_text_size),
        axis.ticks.length = unit(plot_axis_ticks_pt, "pt")
      ) +
      annotate("text",
               x = x_min + 0.03*(x_max - x_min),
               y = base_pred + 0.03*(max(df_plot$fit, na.rm = TRUE) - min(df_plot$fit, na.rm = TRUE)),
               label = paste0("Baseline = ", round(base_pred,2), " RMB"),
               hjust = 0, vjust = 0, size = plot_annotate_size, color = plot_baseline_color)
    
    out_file_ticks <- file.path(out_dir_ticks, paste0(response, "_", p, "_GAM_predRMB_ticks.png"))
    ggsave(filename = out_file_ticks, plot = p_gg_ticks, width = plot_width_ticks, height = plot_height_ticks, dpi = plot_dpi)
    
    message("Saved plot: ", out_file_ticks)
  }
  
  message("Completed model for response: ", response, " | baseline = ", round(base_pred,3))
}

# 7. Write results CSV
write.csv(result_table, file = file.path(out_base, "GAM_model_stats.csv"), row.names = FALSE)
message("All done. Stats saved to ", file.path(out_base, "GAM_model_stats.csv"), ", plots saved in ", out_dir_ticks, "/")
