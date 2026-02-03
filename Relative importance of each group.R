# ------------------ 配置区（按需修改） ------------------
file_path <- "C:/Users/Administrator/Desktop/绿博园相关/相关性.xlsx"
sheet_name <- "Sheet3"
output_folder <- "C:/Users/Administrator/Desktop/绿博园相关/相关性/输出_class_contribution"
if(!dir.exists(output_folder)) dir.create(output_folder, recursive=TRUE)

# 三大类变量（确保列名与 Excel 中一致）
horiz_factors <- c("TD", "DBHCV", "GDBH", "CC")
vert_factors  <- c("THCV", "GTH", "OCA", "MCV")
sp_factors    <- c("SRI", "SHA", "SPS", "PLS")
classes <- list(Horizontal = horiz_factors, Vertical = vert_factors, Species = sp_factors)

# 要计算的响应（生态效益）
responses <- c("CSB","CB", "RIB", "DRB", "OPB", "TEB")

# RF 与运行设置
ntree <- 1000
mtry  <- NULL
seed  <- 123
min_samples <- 10   # 少于此样本数将跳过该 response

# Bootstrap 设置（若 B = 0 则不做 bootstrap）
do_bootstrap <- TRUE
B <- 100      # 建议 50-200；越多越稳但越耗时
set.seed(seed)

# 绘图 / 标签阈值
label_threshold <- 0.05   # 若类贡献 < 5% 则图上不显示标签

# ------------------ 依赖包 ------------------
pkgs <- c("readxl","dplyr","ranger","tidyr","writexl","ggplot2","scales")
for(p in pkgs) if(!requireNamespace(p, quietly=TRUE)) install.packages(p, dependencies=TRUE)
library(readxl); library(dplyr); library(ranger); library(tidyr); library(writexl)
library(ggplot2); library(scales)

# ------------------ 读取数据 ------------------
df <- readxl::read_excel(file_path, sheet = sheet_name)

# 检查变量是否存在
all_class_preds <- unique(unlist(classes))
miss <- setdiff(all_class_preds, names(df))
if(length(miss) > 0) stop("缺少以下预测变量列，请检查列名：", paste(miss, collapse = ", "))

# ------------------ 计算函数 ------------------
rsq_calc <- function(y_true, y_pred) { # 若需要 R2，可用
  ok <- !is.na(y_true) & !is.na(y_pred)
  if(sum(ok) < 2) return(NA_real_)
  r <- suppressWarnings(cor(y_true[ok], y_pred[ok]))
  if(is.na(r)) return(NA_real_)
  return(as.numeric(r^2))
}

# ------------------ 主循环：每个 response ------------------
results_class_total <- list()   # store per-response results (mean, CI)
results_vi_raw <- list()        # raw variable importance for debugging

for(resp in responses) {
  message("Processing response: ", resp)
  # 全变量模型使用三类所有变量（intersect with df columns）
  all_preds <- unique(unlist(classes))
  all_preds <- intersect(all_preds, names(df))
  dat <- df %>% dplyr::select(all_of(c(all_preds, resp))) %>% na.omit()
  n_obs <- nrow(dat)
  message("  n = ", n_obs)
  if(n_obs < min_samples) {
    warning("  样本数不足，跳过 ", resp)
    next
  }
  
  # 1) 全变量 RF（一次）以获得变量重要性基线
  rf_all <- ranger::ranger(as.formula(paste(resp, "~ .")), data = dat,
                           num.trees = ntree, mtry = mtry, importance = "permutation", seed = seed)
  vi <- rf_all$variable.importance
  # ensure all_preds in vi (missing -> 0)
  vi_full <- sapply(all_preds, function(x) ifelse(x %in% names(vi), vi[[x]], 0))
  names(vi_full) <- all_preds
  vi_abs <- abs(vi_full)
  # sum per class
  cls_sum <- sapply(names(classes), function(cls) {
    preds <- intersect(classes[[cls]], names(vi_abs))
    if(length(preds) == 0) return(0)
    sum(vi_abs[preds], na.rm = TRUE)
  })
  total_sum <- sum(cls_sum, na.rm = TRUE)
  cls_prop <- if(total_sum>0) cls_sum / total_sum else rep(NA_real_, length(cls_sum))
  res0 <- tibble::tibble(Response = resp, Class = names(cls_prop), ClassImportance = as.numeric(cls_sum), ClassProp = as.numeric(cls_prop), n = n_obs)
  results_vi_raw[[resp]] <- tibble::tibble(Response = resp, Predictor = names(vi_abs), Importance = as.numeric(vi_abs), n = n_obs)
  
  # 2) Bootstrap：重复 B 次重采样拟合 RF，记录每次 class props（来估不确定性）
  if(do_bootstrap && B > 0) {
    message("  Bootstrap B = ", B, " ... (这一步可能较慢)")
    set.seed(seed)
    boot_mat <- matrix(NA_real_, nrow = B, ncol = length(classes))
    colnames(boot_mat) <- names(classes)
    for(b in 1:B) {
      # resample rows with replacement
      idx <- sample(seq_len(n_obs), size = n_obs, replace = TRUE)
      dat_b <- dat[idx, , drop = FALSE]
      # try-catch in case of errors
      rf_b <- tryCatch({
        ranger::ranger(as.formula(paste(resp, "~ .")), data = dat_b,
                       num.trees = ntree, mtry = mtry, importance = "permutation", seed = seed + b)
      }, error = function(e) {
        warning("  bootstrap fit error at b=", b, " : ", e$message)
        return(NULL)
      })
      if(is.null(rf_b)) next
      vi_b <- rf_b$variable.importance
      vi_b_full <- sapply(all_preds, function(x) ifelse(x %in% names(vi_b), vi_b[[x]], 0))
      vi_b_abs <- abs(vi_b_full)
      cls_sum_b <- sapply(names(classes), function(cls) {
        preds <- intersect(classes[[cls]], names(vi_b_abs))
        if(length(preds)==0) return(0)
        sum(vi_b_abs[preds], na.rm = TRUE)
      })
      total_b <- sum(cls_sum_b, na.rm = TRUE)
      if(total_b > 0) {
        boot_mat[b, ] <- cls_sum_b / total_b
      } else {
        boot_mat[b, ] <- NA_real_
      }
    } # end bootstrap loop
    
    # compute mean and 95% CI per class
    class_mean <- apply(boot_mat, 2, function(x) mean(x, na.rm=TRUE))
    class_sd   <- apply(boot_mat, 2, function(x) sd(x, na.rm=TRUE))
    class_ci_lo <- apply(boot_mat, 2, function(x) quantile(x, probs=0.025, na.rm=TRUE))
    class_ci_hi <- apply(boot_mat, 2, function(x) quantile(x, probs=0.975, na.rm=TRUE))
    
    res_boot <- tibble::tibble(Response = resp,
                               Class = names(class_mean),
                               MeanProp = class_mean,
                               SD = class_sd,
                               CI_low = class_ci_lo,
                               CI_high = class_ci_hi,
                               n = n_obs)
    results_class_total[[resp]] <- list(baseline = res0, bootstrap = res_boot, boot_matrix = boot_mat)
  } else {
    # not doing bootstrap -> just store baseline
    results_class_total[[resp]] <- list(baseline = res0, bootstrap = NULL, boot_matrix = NULL)
  }
} # end responses

# ------------------ 导出结果 ------------------
# bind baseline tables
baseline_all <- bind_rows(lapply(results_class_total, function(x) if(!is.null(x$baseline)) x$baseline else NULL))
write_xlsx(list(baseline = baseline_all), path = file.path(output_folder, "class_total_baseline.xlsx"))

# if bootstrap done, combine bootstrap summary
if(do_bootstrap && B > 0) {
  boot_summ_list <- lapply(results_class_total, function(x) if(!is.null(x$bootstrap)) x$bootstrap else NULL)
  boot_summ_df <- bind_rows(boot_summ_list)
  write_xlsx(list(baseline = baseline_all, bootstrap_summary = boot_summ_df),
             path = file.path(output_folder, "class_total_with_bootstrap.xlsx"))
}

# also write raw variable importances
vi_raw_df <- bind_rows(results_vi_raw)
write.csv(vi_raw_df, file.path(output_folder, "variable_importance_raw.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ------------------ 绘图：每个 response 一张条形图（含 bootstrap CI 若可用） ------------------
plots <- list()
for(resp in responses) {
  res_entry <- results_class_total[[resp]]
  if(is.null(res_entry)) next
  base_df <- res_entry$baseline
  if(!is.null(res_entry$bootstrap)) {
    boot_df <- res_entry$bootstrap
    plot_df <- boot_df
    p <- ggplot(plot_df, aes(x = Class, y = MeanProp, fill = Class)) +
      geom_col(width = 0.6, color = "grey30") +
      geom_errorbar(aes(ymin = CI_low, ymax = CI_high), width = 0.2) +
      scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0,1)) +
      labs(title = paste0("Class total contribution - ", resp),
           y = "Class contribution (proportion)", x = "") +
      theme_minimal() +
      theme(legend.position = "none")
  } else {
    plot_df <- base_df
    p <- ggplot(plot_df, aes(x = Class, y = ClassProp, fill = Class)) +
      geom_col(width = 0.6, color = "grey30") +
      scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0,1)) +
      labs(title = paste0("Class total contribution - ", resp),
           y = "Class contribution (proportion)", x = "") +
      theme_minimal() +
      theme(legend.position = "none")
  }
  out_png <- file.path(output_folder, paste0("class_total_", resp, ".png"))
  ggsave(out_png, p, width = 6, height = 4, dpi = 300)
  plots[[resp]] <- p
}

# optionally create a combined multi-panel figure
if(length(plots) > 0) {
  # arrange with cowplot
  if(requireNamespace("cowplot", quietly=TRUE)) {
    library(cowplot)
    combined <- cowplot::plot_grid(plotlist = plots, ncol = length(plots))
    ggsave(file.path(output_folder, "class_total_all_responses.png"), combined, width = 6*length(plots), height = 4, dpi = 300)
  }
}

message("完成。结果与图保存在：", output_folder)
# ------------------ 结束 ------------------

