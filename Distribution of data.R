# Show univariate distributions (single-file outputs) + save XLSX report
# File: C:/Users/Administrator/Desktop/绿博园相关/树种表.xlsx (Sheet1)
# Variables: TreeHeight, DBH, CrownDiame, CrownVolum
# Save this script as show_univariate_single_and_report.R and run in R/RStudio.

# ------------------ CONFIG (edit here if needed) ------------------
file_path <- "C:/Users/Administrator/Desktop/绿博园相关/树种表.xlsx"
sheet_name <- "Sheet1"
vars <- c("TreeHeight", "DBH", "CrownDiame", "CrownVolum")
output_folder <- "C:/Users/Administrator/Desktop/绿博园相关/输出图"  # created automatically if missing
points_sample_size <- 2000  # when showing raw points, maximum sampled points
show_points <- FALSE        # violin: whether to show raw points (default FALSE to keep plots clean)
hist_bins <- 80
plot_width <- 10   # inches for single plots
plot_height <- 7   # inches
plot_dpi <- 300

# Colors
color_main <- "#4A90E2"   # main blue (bars, violins, boxes)
color_trend <- "#BFDDF8"  # lighter blue for trend/density lines (subtle)

# ------------------ CHECK / INSTALL PACKAGES ------------------
required_pkgs <- c("readxl", "dplyr", "ggplot2", "scales", "viridis", "stringr", "openxlsx")
installed_pkgs <- rownames(installed.packages())
missing_pkgs <- setdiff(required_pkgs, installed_pkgs)
if(length(missing_pkgs) > 0){
  message("Installing missing packages: ", paste(missing_pkgs, collapse = ", "))
  install.packages(missing_pkgs, dependencies = TRUE)
}

library(readxl)
library(dplyr)
library(ggplot2)
library(scales)
library(viridis)
library(stringr)
library(openxlsx)

# ------------------ READ DATA ------------------
message("Reading Excel: ", file_path, " -> sheet: ", sheet_name)
df <- tryCatch(
  readxl::read_excel(file_path, sheet = sheet_name),
  error = function(e) stop("Failed to read Excel: ", e$message)
)

# ------------------ BASIC CHECKS ------------------
missing_vars <- setdiff(vars, names(df))
if(length(missing_vars) > 0) stop("Missing columns in Excel: ", paste(missing_vars, collapse = ", "))

# create output folder
if(!dir.exists(output_folder)) dir.create(output_folder, recursive = TRUE)

# ------------------ CLEANING / COLUMN FORMAT CHECK ------------------
convert_to_numeric <- function(x){
  x_chr <- as.character(x)
  x_chr <- str_trim(x_chr)
  x_chr <- str_replace_all(x_chr, "[,，]", "")
  x_chr <- str_replace_all(x_chr, "。", ".")
  x_chr[x_chr == ""] <- NA
  suppressWarnings(as.numeric(x_chr))
}

conversion_report <- list()
for(v in vars){
  original_class <- class(df[[v]])
  n_before <- sum(!is.na(df[[v]]))
  if(!is.numeric(df[[v]])){
    df[[v]] <- convert_to_numeric(df[[v]])
  }
  n_after <- sum(!is.na(df[[v]]))
  nas <- sum(is.na(df[[v]]))
  conversion_report[[v]] <- list(
    original_class = original_class,
    non_na_before = n_before,
    non_na_after = n_after,
    nas = nas
  )
}

message("---- Column format and conversion report ----")
for(v in vars){
  rep <- conversion_report[[v]]
  message(sprintf("%s: original_class=%s, non_na_before=%d, non_na_after=%d, nas=%d",
                  v, paste(rep$original_class, collapse = ","), rep$non_na_before, rep$non_na_after, rep$nas))
}

# ------------------ SUMMARY STATS ------------------
calc_stats_df <- function(x){
  x2 <- x[!is.na(x)]
  if(length(x2) == 0) return(NULL)
  q <- quantile(x2, probs = c(0.01,0.05,0.1,0.25,0.5,0.75,0.9,0.95,0.99))
  data.frame(
    n = length(x2),
    mean = mean(x2),
    sd = sd(x2),
    median = median(x2),
    IQR = IQR(x2),
    min = min(x2),
    max = max(x2),
    q01 = q[1], q05 = q[2], q10 = q[3], q25 = q[4], q50 = q[5], q75 = q[6], q90 = q[7], q95 = q[8], q99 = q[9]
  )
}

# We'll store per-variable stats (after any variable-specific filtering like CrownVolum trimming)
stats_after <- list()
exclusion_info <- list()

# ------------------ PLOTTING FUNCTION (returns ggplot object) ------------------
make_univariate_plot <- function(data, var, bins = hist_bins){
  x <- data[[var]]
  df_plot <- data.frame(x = x)
  df_plot <- df_plot[!is.na(df_plot$x), , drop = FALSE]
  if(nrow(df_plot) == 0){
    warning(var, " all values are NA, skip plotting")
    return(NULL)
  }
  
  # If var is CrownVolum, exclude extreme values (1st and 99th percentiles) before analysis/plotting
  excl_info <- NULL
  if(var == "CrownVolum"){
    p_low <- quantile(df_plot$x, 0.01, na.rm = TRUE)
    p_high <- quantile(df_plot$x, 0.99, na.rm = TRUE)
    excl_info <- list(low = p_low, high = p_high, n_before = nrow(df_plot))
    df_plot <- df_plot %>% filter(x >= p_low & x <= p_high)
    excl_info$n_after <- nrow(df_plot)
  }
  
  # Determine whether to show log version (if strongly right-skewed and mostly positive)
  positive_pct <- sum(df_plot$x > 0) / nrow(df_plot)
  show_log <- positive_pct >= 0.9 && (max(df_plot$x, na.rm = TRUE) / median(df_plot$x, na.rm = TRUE) > 10)
  
  # --- prepare simplified horizontal guide lines (y-axis only) ---
  # For histogram/density the y-axis is density; estimate density to choose nice breaks
  dens_est <- tryCatch(density(df_plot$x, na.rm = TRUE), error = function(e) NULL)
  if(!is.null(dens_est)){
    y_max_dens <- max(dens_est$y, na.rm = TRUE)
    y_breaks_hist <- pretty(c(0, y_max_dens), n = 4)
  } else {
    y_breaks_hist <- scales::pretty_breaks(n = 4)(c(0,1))
  }
  # For box/violin the y-axis is the variable's value
  y_breaks_box <- pretty(range(df_plot$x, na.rm = TRUE), n = 4)
  
  # Histogram + density (with only horizontal guide lines at key breaks)
  p_hist <- ggplot(df_plot, aes(x = x)) +
    geom_histogram(aes(y = ..density..), bins = bins, fill = color_main, color = NA) +
    geom_density(color = color_trend, size = 1, alpha = 0.9) +
    scale_y_continuous(breaks = y_breaks_hist) +
    labs(title = paste0(var, " distribution"), x = var, y = "Density") +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(size = 14, face = "bold"),
          panel.grid = element_blank(),
          axis.title.x = element_text(size = 11),
          axis.title.y = element_text(size = 11)) +
    geom_hline(yintercept = y_breaks_hist, color = "#EFEFEF", size = 0.4)
  
  if(show_log){
    df_pos <- df_plot %>% filter(x > 0) %>% mutate(xlog = log10(x))
    p_hist <- p_hist + geom_density(data = df_pos, aes(x = 10^xlog), linetype = "dashed", color = color_trend)
  }
  
  # Violin + box (with optional sampled points) — simplify guides similarly
  n_points <- nrow(df_plot)
  if(show_points){
    samp_size <- min(points_sample_size, n_points)
    set.seed(123)
    samp <- df_plot %>% sample_n(samp_size)
    p_box <- ggplot(df_plot, aes(x = "", y = x)) +
      geom_violin(fill = color_main, width = 0.6, trim = TRUE) +
      geom_boxplot(width = 0.12, outlier.shape = NA, fill = color_main) +
      geom_jitter(data = samp, aes(x = "", y = x), width = 0.08, alpha = 0.35, size = 0.6) +
      scale_y_continuous(breaks = y_breaks_box) +
      labs(x = "", y = var, title = paste0(var, " violin/box (sampled points)")) +
      theme_minimal(base_size = 12) +
      theme(axis.text.x = element_blank(), axis.ticks.x = element_blank(), plot.title = element_text(size = 12), panel.grid = element_blank()) +
      geom_hline(yintercept = y_breaks_box, color = "#EFEFEF", size = 0.4)
  } else {
    p_box <- ggplot(df_plot, aes(x = "", y = x)) +
      geom_violin(fill = color_main, width = 0.6, trim = TRUE) +
      geom_boxplot(width = 0.12, outlier.shape = NA, fill = color_main) +
      stat_summary(fun = mean, geom = "point", shape = 23, size = 3, fill = "white") +
      stat_summary(fun.data = function(x) {
        r <- quantile(x, probs = c(0.10, 0.90))
        data.frame(y = mean(x), ymin = r[1], ymax = r[2])
      }, geom = "errorbar", width = 0.15, color = "#666666", alpha = 0.8) +
      scale_y_continuous(breaks = y_breaks_box) +
      labs(x = "", y = var, title = paste0(var, " violin/box (no raw points)")) +
      theme_minimal(base_size = 12) +
      theme(axis.text.x = element_blank(), axis.ticks.x = element_blank(), plot.title = element_text(size = 12), panel.grid = element_blank()) +
      geom_hline(yintercept = y_breaks_box, color = "#EFEFEF", size = 0.4)
  }
  
  attr(p_box, "exclusion_info") <- excl_info
  combined <- p_hist / p_box + patchwork::plot_layout(heights = c(2, 1))
  list(plot = combined, excl = excl_info, data_used = df_plot)
}


# ------------------ GENERATE, SAVE SINGLE PLOTS, AND COLLECT STATS ------------------
plot_objects <- list()
now_tag <- format(Sys.time(), "%Y%m%d_%H%M%S")
for(v in vars){
  message("Plotting: ", v)
  res <- make_univariate_plot(df, v)
  if(is.null(res)) next
  # save single plot to file
  out_file <- file.path(output_folder, paste0(v, "_distribution_", now_tag, ".png"))
  ggsave(out_file, res$plot, width = plot_width, height = plot_height, dpi = plot_dpi)
  message("Saved plot: ", out_file)
  # compute stats on the data actually used for the plot
  stats_after[[v]] <- calc_stats_df(res$data_used$x)
  exclusion_info[[v]] <- res$excl
}

# ------------------ WRITE XLSX REPORT ------------------
# Create a workbook with a summary sheet and one sheet per variable (detailed stats)
wb <- createWorkbook()
addWorksheet(wb, "summary")

# summary table: combine stats for all variables into one table (one row per variable)
summary_table <- do.call(rbind, lapply(names(stats_after), function(v){
  s <- stats_after[[v]]
  if(is.null(s)) return(NULL)
  row <- s
  row$variable <- v
  row <- row[c("variable", setdiff(names(row), "variable"))]
  row
}))
if(!is.null(summary_table) && nrow(summary_table) > 0){
  writeData(wb, "summary", summary_table)
} else {
  writeData(wb, "summary", data.frame(message = "No stats available"))
}

# per-variable sheets
for(v in names(stats_after)){
  sheet_name <- substr(v, 1, 31)  # Excel sheet name limit
  addWorksheet(wb, sheet_name)
  writeData(wb, sheet_name, stats_after[[v]])
  # write exclusion note if any
  if(!is.null(exclusion_info[[v]])){
    ex <- exclusion_info[[v]]
    note <- paste0("Note: for variable '", v, "' values outside the 1%-99% percentile (",
                   sprintf("%0.4f", ex$low), " - ", sprintf("%0.4f", ex$high), ") were excluded for plotting; n before=",
                   ex$n_before, ", n after=", ex$n_after)
    writeData(wb, sheet_name, x = note, startRow = nrow(stats_after[[v]]) + 3)
  }
}

# save workbook
report_file <- file.path(output_folder, paste0("univariate_summary_", now_tag, ".xlsx"))
saveWorkbook(wb, report_file, overwrite = TRUE)
message("Saved Excel report: ", report_file)

message("All done. Single plots saved per variable and XLSX report created in output folder.")

# ------------------ END ------------------

