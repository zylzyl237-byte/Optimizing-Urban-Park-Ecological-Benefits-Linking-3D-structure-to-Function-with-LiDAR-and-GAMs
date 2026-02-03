# -------------------------------
# 修正版：GAM 拟合 + 新建输出文件夹 + 计算 R2 与 RMSE
# -------------------------------

# ------------- 依赖包 -------------
pkgs <- c("readxl", "dplyr", "tidyr", "mgcv", "ggplot2", "viridis", "patchwork", "rlang")
new.pkgs <- pkgs[!(pkgs %in% installed.packages()[, "Package"])]
if(length(new.pkgs)) install.packages(new.pkgs, dependencies = TRUE)
invisible(lapply(pkgs, require, character.only = TRUE))
# ----------------------------------

# ------------ 参数（按需修改） ------------
file_path <- "C:/Users/Administrator/Desktop/绿博园相关/相关性.xlsx"
sheet_name <- "Sheet3"

grid_n <- 200
contour_bins <- 8
# ------------------------------------------

# ------------- 读取数据 -------------
df <- readxl::read_excel(file_path, sheet = sheet_name) %>%
  dplyr::select(TD, CC, TEB, CB, CSB, DRB, OPB, RIB)
vars <- c("TEB", "CB", "CSB", "DRB", "OPB", "RIB")
# -------------------------------------

# ------------- 新建输出文件夹（时间戳） -------------
ts <- format(Sys.time(), "%Y%m%d_%H%M%S")
out_root <- "C:/Users/Administrator/Desktop/绿博园相关"
out_dir <- file.path(out_root, paste0("GAM_results_", ts))
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
message("输出目录：", out_dir)
# ----------------------------------------------

# ------------- 预测网格（基于原数据范围） -------------
td_range <- range(df$TD, na.rm = TRUE)
cc_range <- range(df$CC, na.rm = TRUE)
grid_df <- expand.grid(
  TD = seq(td_range[1], td_range[2], length.out = grid_n),
  CC = seq(cc_range[1], cc_range[2], length.out = grid_n)
)
# -----------------------------------------------------

# ------------- 准备存放结果 -------------
plot_list <- list()
metrics <- data.frame(variable = character(0), R2 = numeric(0), RMSE = numeric(0), n = integer(0), stringsAsFactors = FALSE)
# -----------------------------------------

for (v in vars) {
  message("Processing: ", v)
  # 子集
  df_sub <- df %>% dplyr::select(TD, CC, !!rlang::sym(v)) %>% tidyr::drop_na()
  colnames(df_sub) <- c("TD", "CC", "Z")
  n_obs <- nrow(df_sub)
  if (n_obs < 10) {
    warning("Not enough data points for ", v, " (n=", n_obs, "), skipping.")
    next
  }
  
  # 拟合 GAM (二维薄板样条)，捕获错误
  gam_fit <- tryCatch(
    mgcv::gam(Z ~ s(TD, CC, bs = "tp"), data = df_sub, method = "REML"),
    error = function(e) {
      warning("GAM failed for ", v, ": ", conditionMessage(e))
      return(NULL)
    }
  )
  if (is.null(gam_fit)) next
  
  # 用训练数据做预测以计算 R2 与 RMSE（训练残差评估）
  preds_train <- tryCatch(predict(gam_fit, newdata = df_sub), error = function(e) rep(NA_real_, n_obs))
  valid_idx <- is.finite(preds_train) & is.finite(df_sub$Z)
  if (sum(valid_idx) < 3) {
    warning("Not enough valid predictions for metric calc for ", v)
    r2_val <- NA_real_; rmse_val <- NA_real_
  } else {
    obs <- df_sub$Z[valid_idx]
    pred <- preds_train[valid_idx]
    # R2: use 1 - SSE/SST (or cor^2); both equivalent if intercept used
    sse <- sum((obs - pred)^2)
    sst <- sum((obs - mean(obs))^2)
    r2_val <- ifelse(sst == 0, NA_real_, 1 - sse / sst)
    # RMSE
    rmse_val <- sqrt(mean((obs - pred)^2))
  }
  
  # 将 R2/RMSE 存入表格
  metrics <- rbind(metrics, data.frame(variable = v, R2 = r2_val, RMSE = rmse_val, n = n_obs, stringsAsFactors = FALSE))
  
  # 在网格上预测（捕获预测错误）
  preds_grid <- tryCatch(predict(gam_fit, newdata = grid_df), error = function(e) { warning("Predict failed for ", v, ": ", conditionMessage(e)); return(NULL) })
  if (is.null(preds_grid)) {
    next
  }
  grid_plot <- grid_df
  grid_plot$Z <- preds_grid
  
  # 若数值误差造成微小负值或 NA，做稳健处理（把 NA 设为 0 并把 <0 截断为 0）
  grid_plot$Z[is.na(grid_plot$Z)] <- 0
  if (any(grid_plot$Z < 0, na.rm = TRUE)) grid_plot$Z[grid_plot$Z < 0] <- 0
  
  # 保存预测网格 CSV 以便检查
  grid_csv <- file.path(out_dir, paste0("pred_grid_", v, ".csv"))
  try(write.csv(grid_plot, grid_csv, row.names = FALSE), silent = TRUE)
  
  # 绘图
  p <- ggplot(grid_plot, aes(x = TD, y = CC, fill = Z)) +
    geom_raster(interpolate = TRUE) +
    geom_contour(aes(z = Z), color = "black", bins = contour_bins, linewidth = 0.3) +
    geom_point(data = df_sub, aes(x = TD, y = CC), inherit.aes = FALSE, pch = 21, size = 1, alpha = 0.6) +
    scale_fill_viridis_c(name = v, option = "D") +
    labs(title = v, x = "TD", y = "CC",
         subtitle = paste0("n=", n_obs, "  R2=", ifelse(is.na(r2_val), "NA", format(r2_val, digits=3)),
                           "  RMSE=", ifelse(is.na(rmse_val), "NA", format(rmse_val, digits=4)))) +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(size = 13, hjust = 0.5),
          plot.subtitle = element_text(size = 10, hjust = 0.5),
          axis.title = element_text(size = 11),
          legend.title = element_text(size = 10))
  
  # 保存单张图
  png_path <- file.path(out_dir, paste0("heat_contour_", v, ".png"))
  try(ggsave(filename = png_path, plot = p, width = 6, height = 5, dpi = 300), silent = TRUE)
  
  plot_list[[v]] <- p
  message("Finished ", v, ": R2=", round(r2_val, 4), " RMSE=", round(rmse_val, 4))
}

# 保存 metrics 表
metrics_path <- file.path(out_dir, "metrics_R2_RMSE.csv")
write.csv(metrics, metrics_path, row.names = FALSE)
message("Metrics saved to: ", metrics_path)

# 合并并保存图（如果存在）
if (length(plot_list) == 0) {
  stop("未生成任何图，无法合并与保存。请检查数据与拟合步骤。")
} else {
  combined <- patchwork::wrap_plots(plot_list, ncol = 3)
  out_png_combined <- file.path(out_dir, "TD_CC_contour_heatmaps_combined.png")
  out_pdf_combined <- file.path(out_dir, "TD_CC_contour_heatmaps_combined.pdf")
  ggplot2::ggsave(out_png_combined, combined, width = 16, height = 9, dpi = 300, bg = "white")
  ggplot2::ggsave(out_pdf_combined, combined, width = 16, height = 9, bg = "white")
  message("已保存合并图：", out_png_combined)
  message("已保存合并 PDF：", out_pdf_combined)
}

