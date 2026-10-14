1.SD-SMD
meta_analysis <- metacont(
n.e = data$n_exp, mean.e = data$mean_exp, sd.e = data$sd_exp, 
n.c = data$n_ctrl, mean.c = data$mean_ctrl, sd.c = data$sd_ctrl, 
studlab = data$study_name, 
data = data, sm = "SMD", # 关键：MD -> SMD 
method.smd = "Hedges", # 常用：Hedges g 
comb.fixed = TRUE,
comb.random = TRUE, 
method.tau = "REML" )
2.森林图
CairoPDF("test-main_infection_SMD.pdf", width = 15, height = 14)
forest(meta_analysis, 
lwd = 1.2, col.line = "black", 
col.study = "#6B58A6", 
col.square = "#6B58A6", 
col.square.lines = NA, 
col.diamond = "#CC6B00", 
col.diamond.lines = "#CC6B00", 
col.label.right = "deepskyblue3", 
col.label.left = "deepskyblue3", 
fontsize = 10, 
plotwidth = "10cm", 
col.summary = "deepskyblue3", 
col.random.ci = "#CC6B00", 
col.fixed.ci = "#CC6B00", 
layout = "BMJ", 
digits.sd = 2, 
digits.se = 2, 
test.overall = TRUE, 
xlab = "SMD" )
dev.off() 
cat("主分析 SMD 森林图已保存：test-main_infection_SMD.pdf\n")
3.漏斗补边图
# 第一部分：安装并加载R包
required_packages <- c("meta", "readxl", "grid", "dplyr", "Cairo", "metafor", "forestplot")
for(pkg in required_packages) {
  if(!require(pkg, character.only = TRUE)) {
    install.packages(pkg, repos = "https://cloud.r-project.org/")
  }
}
lapply(required_packages, library, character.only = TRUE)
# 第二部分：清除环境并读取数据
rm(list = ls())
cat("工作环境已清除！\n")
# 如果你还没有设置工作目录，可以取消下面这一行注释并修改路径
# setwd("C:/Users/86157/Desktop/meta-R")
data <- read_excel("test.xlsx", .name_repair = "minimal")
cat("\n数据读取成功！数据概览：\n")
print(dim(data))
print(names(data))
print(head(data, 3))
# 第三部分：核心Meta分析
# 使用随机效应模型 REML 法，效应量为 SMD / Hedges g
meta_analysis <- metacont(
  n.e = data$n_exp,
  mean.e = data$mean_exp,
  sd.e = data$sd_exp,
  n.c = data$n_ctrl,
  mean.c = data$mean_ctrl,
  sd.c = data$sd_ctrl,
  studlab = data$study_name,
  data = data,
  sm = "SMD",
  method.smd = "Hedges",
  comb.fixed = TRUE,
  comb.random = TRUE,
  method.tau = "REML"
)
cat("\nMeta分析结果：\n")
summary_results <- summary(meta_analysis)
print(summary_results)
# 第四部分：保存原始Meta分析结果
study_data <- data.frame(
  Study = meta_analysis$studlab,
  TE = meta_analysis$TE,
  seTE = meta_analysis$seTE,
  LowerCI = meta_analysis$lower,
  UpperCI = meta_analysis$upper,
  Weight_random = meta_analysis$w.random
)
write.csv(study_data, "test_individual_studies.csv", row.names = FALSE)
heterogeneity_stats <- data.frame(
  tau2 = meta_analysis$tau2,
  tau = meta_analysis$tau,
  H = meta_analysis$H,
  I2_percent = meta_analysis$I2,
  Q_statistic = meta_analysis$Q,
  Q_df = meta_analysis$df.Q,
  Q_pvalue = meta_analysis$pval.Q
)
write.csv(heterogeneity_stats, "test_heterogeneity_stats.csv", row.names = FALSE)
pooled_effect <- data.frame(
  Model = c("Fixed effect", "Random effects"),
  Effect = c(meta_analysis$TE.fixed, meta_analysis$TE.random),
  LowerCI = c(meta_analysis$lower.fixed, meta_analysis$lower.random),
  UpperCI = c(meta_analysis$upper.fixed, meta_analysis$upper.random),
  PValue = c(meta_analysis$pval.fixed, meta_analysis$pval.random),
  tau2 = c(NA, meta_analysis$tau2)
)
write.csv(pooled_effect, "test_pooled_effect.csv", row.names = FALSE)
cat("\n原始Meta分析结果已保存。\n")
# 第五部分：Trim-and-fill 补边分析
trimfill_analysis <- trimfill(meta_analysis)
cat("\nTrim-and-fill补边分析结果：\n")
trimfill_summary <- summary(trimfill_analysis)
print(trimfill_summary)
# 第六部分：保存补边分析结果
trimfill_pooled_effect <- data.frame(
  Model = c("Original random effects", "Trim-and-fill random effects"),
  Effect = c(meta_analysis$TE.random, trimfill_analysis$TE.random),
  LowerCI = c(meta_analysis$lower.random, trimfill_analysis$lower.random),
  UpperCI = c(meta_analysis$upper.random, trimfill_analysis$upper.random),
  PValue = c(meta_analysis$pval.random, trimfill_analysis$pval.random),
  tau2 = c(meta_analysis$tau2, trimfill_analysis$tau2)
)
write.csv(trimfill_pooled_effect, "test_trimfill_pooled_effect.csv", row.names = FALSE)
trimfill_studies <- data.frame(
  Study = trimfill_analysis$studlab,
  TE = trimfill_analysis$TE,
  seTE = trimfill_analysis$seTE,
  LowerCI = trimfill_analysis$lower,
  UpperCI = trimfill_analysis$upper,
  Is_filled = trimfill_analysis$trimfill
)
write.csv(trimfill_studies, "test_trimfill_studies.csv", row.names = FALSE)
cat("\n补边分析结果已保存：\n")
cat("  - test_trimfill_pooled_effect.csv\n")
cat("  - test_trimfill_studies.csv\n")
# 第七部分：绘制补边图 Trim-and-fill funnel plot
draw_trimfill_plot <- function(output_type = "png", filename = "test-trimfill", res = 2400) {
  if(output_type == "png") {
    png(filename, width = 6, height = 4, units = "in", res = res)
  } else if(output_type == "pdf") {
    CairoPDF(filename, width = 6, height = 4)
  } else {
    stop("output_type必须是'png'或'pdf'")
  }
  par(bty = "l")
  
  contour_levels <- c(0.9, 0.95, 0.99)
  funnel(
    trimfill_analysis,
    comb.fixed = FALSE,
    comb.random = TRUE,
    level = 0.95,
    contour = contour_levels,
    col.contour = c("#2B6C9C", "#639ACE", "#A7C7E7"),
    studlab = FALSE,
    pch = 21,
    col = "black",
    bg = ifelse(trimfill_analysis$trimfill, "white", "darkorange"),
    cex = 1.0,
    xlab = "Standardized Mean Difference",
    ylab = "Standard Error"
  )
  # 添加原始随机效应合并值竖线
  abline(v = meta_analysis$TE.random, 
         lty = 2, 
         lwd = 2, 
         col = "#D55E00")
  # 添加补边后随机效应合并值竖线
  abline(v = trimfill_analysis$TE.random, 
         lty = 1, 
         lwd = 2, 
         col = "#0072B2")
  
  # 左上角：显著性轮廓区域图例
  legend(
    "topleft",
    inset = c(0, -0.3),
    legend = c("0.05 < p < 0.1", "0.01 < p < 0.05", "p < 0.01"),
    fill = c("#2B6C9C", "#639ACE", "#A7C7E7"),
    bg = NA,
    bty = "n",
    xpd = TRUE,
    border = NA,
    cex = 0.8,
    text.font = 2
  )
  # 右上角：原始研究、补边研究、合并效应图例
  legend(
    "topright",
    inset = c(0, -0.3),
    xpd = TRUE,
    legend = c(
      "Observed study",
      "Filled study",
      "Original pooled effect",
      "Trim-and-fill pooled effect"
    ),
    pt.bg = c("darkorange", "white", NA, NA),
    col = c("black", "black", "#D55E00", "#0072B2"),
    pch = c(21, 21, NA, NA),
    lty = c(NA, NA, 2, 1),
    lwd = c(NA, NA, 2, 2),
    bty = "n",
    cex = 0.8,
    text.font = 2
  )
  dev.off()
}
# 第八部分：输出PNG和PDF补边图
draw_trimfill_plot("png", "test-trimfill.png", res = 2400)
draw_trimfill_plot("pdf", "test-trimfill.pdf")
cat("\n补边图已生成：\n")
cat("  - test-trimfill.png (2400 DPI高清位图)\n")
cat("  - test-trimfill.pdf (矢量图，适合投稿)\n")
4.艾格检验图
# SMD数据的 Egger 回归检验 + SMD ~ SE 图
# 适用于 meta_analysis 为 sm = "SMD" 的 meta 包结果
library(meta)
library(metafor)
# 如果没有 Cairo 包，也可以不用
# install.packages("Cairo")
if (!requireNamespace("Cairo", quietly = TRUE)) {
  message("未检测到 Cairo 包，PDF 将使用基础 pdf() 设备。")
}
# 第一步：从 meta_analysis 中提取 SMD 和 SE
effect <- meta_analysis$TE      # SMD
se <- meta_analysis$seTE        # 标准误 SE
# 去除缺失值、无限值和非法 SE
dat_egger <- data.frame(
  effect = effect,
  se = se
)
dat_egger <- dat_egger[
  is.finite(dat_egger$effect) &
    is.finite(dat_egger$se) &
    dat_egger$se > 0,
]
effect <- dat_egger$effect
se <- dat_egger$se
cat("纳入 Egger 检验的研究数量：", length(effect), "\n")
if (length(effect) < 3) {
  stop("研究数量太少，无法进行 Egger 回归检验。")
}
# 第二步：拟合随机效应模型
res <- rma(
  yi = effect,
  sei = se,
  method = "REML"
)
cat("\n基础随机效应模型结果：\n")
print(res)
# 第三步：Egger 回归检验
# predictor = 'sei' 表示以标准误 SE 为预测变量
egger_test <- regtest(
  res,
  model = "lm",
  predictor = "sei"
)
cat("\nEgger 回归检验结果：\n")
print(egger_test)
# 第四步：提取 Egger 检验关键结果
# 注意：不要用 egger_test$coef[1]
egger_limit_estimate <- as.numeric(egger_test$est)
egger_p_value <- as.numeric(egger_test$pval)
ci_lower <- as.numeric(egger_test$ci.lb)
ci_upper <- as.numeric(egger_test$ci.ub)
egger_result <- data.frame(
  Test = "Egger regression test",
  Effect_Measure = "SMD",
  Predictor = "Standard Error",
  Limit_Estimate_as_SE_to_0 = egger_limit_estimate,
  CI_Lower = ci_lower,
  CI_Upper = ci_upper,
  P_Value = egger_p_value,
  Number_of_Studies = length(effect)
)

write.csv(
  egger_result,
  file = "egger_test_result_smd.csv",
  row.names = FALSE
)
cat("\nEgger 检验结果已保存：egger_test_result_smd.csv\n")
# 第五步：定义绘图函数
# 横轴：SE
# 纵轴：SMD
# 回归线：SMD ~ SE
draw_egger_plot_smd_se <- function(file_path, is_png = TRUE, res_dpi = 600) {
  
  # ---------- 打开图形设备 ----------
  if (is_png) {
    png(
      filename = file_path,
      width = 6,
      height = 4.5,
      units = "in",
      res = res_dpi,
      type = "cairo"
    )
  } else {
    if (requireNamespace("Cairo", quietly = TRUE)) {
      Cairo::CairoPDF(
        file = file_path,
        width = 6,
        height = 4.5
      )
    } else {
      pdf(
        file = file_path,
        width = 6,
        height = 4.5
      )
    }
  }
  
  # ---------- 保证出错时也关闭设备 ----------
  on.exit(dev.off())
  
  # ---------- 根据 SE 设置点颜色 ----------
  # SE 越小，研究精度越高，颜色越深
  precision <- 1 / se
  
  color_palette <- colorRampPalette(c("lightgreen", "darkgreen"))
  point_colors <- color_palette(length(precision))[rank(precision)]
  
  # ---------- 设置坐标轴范围 ----------
  x_max <- max(se, na.rm = TRUE) * 1.15
  
  y_min <- min(c(effect, ci_lower, ci_upper), na.rm = TRUE)
  y_max <- max(c(effect, ci_lower, ci_upper), na.rm = TRUE)
  y_range <- y_max - y_min
  
  ylim_use <- c(
    y_min - 0.15 * y_range,
    y_max + 0.20 * y_range
  )
  
  # ---------- 图形参数 ----------
  par(
    bty = "l",
    mar = c(5, 5, 4, 2) + 0.1
  )
  
  # ---------- 绘制散点图 ----------
  plot(
    se,
    effect,
    xlab = "Standard Error (SE)",
    ylab = "Effect Size (SMD)",
    pch = 21,
    bg = point_colors,
    col = point_colors,
    cex = 1.4,
    xlim = c(0, x_max),
    ylim = ylim_use,
    main = ""
  )
  
  # ---------- 添加 Egger 回归线 ----------
  egger_lm <- lm(effect ~ se)
  abline(
    egger_lm,
    col = "#448DFC",
    lwd = 2,
    lty = 1
  )
  
  # ---------- 添加 SE = 0 的竖线 ----------
  abline(
    v = 0,
    col = "gray50",
    lty = 3,
    lwd = 1
  )
  
  # ---------- 添加 Limit estimate 及 95% CI ----------
  # 在 x = 0 处显示 Egger 的极限效应估计及置信区间
  
  segments(
    x0 = 0,
    y0 = ci_lower,
    x1 = x_max * 0.06,
    y1 = ci_lower,
    col = "#E95F42",
    lty = 2,
    lwd = 1.5
  )
  
  segments(
    x0 = 0,
    y0 = ci_upper,
    x1 = x_max * 0.06,
    y1 = ci_upper,
    col = "#E95F42",
    lty = 2,
    lwd = 1.5
  )
  
  segments(
    x0 = x_max * 0.06,
    y0 = ci_lower,
    x1 = x_max * 0.06,
    y1 = ci_upper,
    col = "#E95F42",
    lty = 2,
    lwd = 1.5
  )
  
  points(
    x = 0,
    y = egger_limit_estimate,
    pch = 23,
    bg = "#E95F42",
    col = "#E95F42",
    cex = 1.4
  )
  
  # ---------- 添加图例 ----------
  p_text <- ifelse(
    egger_p_value < 0.001,
    paste0("Egger's p = ", formatC(egger_p_value, format = "e", digits = 2)),
    paste0("Egger's p = ", round(egger_p_value, 3))
  )
  
  legend(
    "topright",
    legend = c(
      "Study",
      "Egger regression line",
      "Limit estimate",
      "95% CI of limit estimate",
      p_text
    ),
    pch = c(21, NA, 23, NA, NA),
    pt.bg = c("lightgreen", NA, "#E95F42", NA, NA),
    col = c("darkgreen", "#448DFC", "#E95F42", "#E95F42", "black"),
    lty = c(NA, 1, NA, 2, NA),
    lwd = c(NA, 2, NA, 1.5, NA),
    bty = "n",
    cex = 0.8,
    text.font = 2
  )
}
# 第六步：生成图片
# 注意：只定义函数不会生成图片，必须运行下面两行
draw_egger_plot_smd_se(
  file_path = "egger_plot_smd_se.png",
  is_png = TRUE,
  res_dpi = 600
)
cat("Egger 图 PNG 已保存：egger_plot_smd_se.png\n")
draw_egger_plot_smd_se(
  file_path = "egger_plot_smd_se.pdf",
  is_png = FALSE
)
cat("Egger 图 PDF 已保存：egger_plot_smd_se.pdf\n")
# 第七步：查看图片保存位置
cat("\n当前工作目录：\n")
print(getwd())

5.时间剂量3D图
library(readxl)
library(plotly)
library(htmlwidgets)
library(webshot2)

# =========================
# 1. 读取数据
# =========================

dat <- read_excel("text.xlsx")

# =========================
# 2. 数据格式整理
# =========================

# 保留科学计数法，例如 2.3E-2
to_num <- function(x) {
    x <- as.character(x)
    x <- trimws(x)
    x <- gsub(",", "", x)
    x <- gsub("[^0-9eE+.-]", "", x)
    as.numeric(x)
}

dat$Duration <- to_num(dat$Duration)
dat$Dose <- to_num(dat$Dose)
dat$Control <- to_num(dat$Control)
dat$Treatment <- to_num(dat$Treatment)

dat$Animal <- tolower(trimws(as.character(dat$Animal)))

# 统一动物名称
dat$Animal[dat$Animal == "mouse"] <- "mice"
dat$Animal[dat$Animal == "mouses"] <- "mice"
dat$Animal[dat$Animal == "rat"] <- "rats"
dat$Animal[dat$Animal == "rabbit"] <- "rabbit"

# 计算 Effect
dat$Effect <- (dat$Treatment - dat$Control) / dat$Control * 10

# 检查动物分组
print(table(dat$Animal, useNA = "ifany"))

# 检查是否有异常行
bad_rows <- dat[
    is.na(dat$Dose) |
        is.na(dat$Duration) |
        is.na(dat$Control) |
        is.na(dat$Treatment) |
        is.na(dat$Effect) |
        is.na(dat$Animal),
]

print(bad_rows)

# 删除关键列缺失的行
dat <- dat[
    !is.na(dat$Dose) &
        !is.na(dat$Duration) &
        !is.na(dat$Control) &
        !is.na(dat$Treatment) &
        !is.na(dat$Effect) &
        !is.na(dat$Animal),
]

# =========================
# 3. 坐标范围
# =========================

x_min <- -100
x_max <- max(dat$Dose, na.rm = TRUE) * 1.08

y_min <- 0
y_max <- max(dat$Duration, na.rm = TRUE) * 1.08

z_min <- floor(min(dat$Effect, na.rm = TRUE))
z_max <- 0
z_min <- min(z_min, -6)

# =========================
# 4. 颜色设置
# =========================

cols <- c(
    "rabbit" = "#D62728",
    "mice"   = "#1F5AA6",
    "rats"   = "#39A844"
)

line_cols <- c(
    "rabbit" = "rgba(214,39,40,0.70)",
    "mice"   = "rgba(31,90,166,0.70)",
    "rats"   = "rgba(57,168,68,0.70)"
)

proj_dose_cols <- c(
    "rabbit" = "rgba(214,39,40,0.55)",
    "mice"   = "rgba(31,90,166,0.55)",
    "rats"   = "rgba(57,168,68,0.55)"
)

bottom_cols <- c(
    "rabbit" = "rgba(214,39,40,0.95)",
    "mice"   = "rgba(31,90,166,0.95)",
    "rats"   = "rgba(57,168,68,0.95)"
)

dose_plane_cols <- c(
    "rabbit" = "rgba(214,39,40,0.95)",
    "mice"   = "rgba(31,90,166,0.95)",
    "rats"   = "rgba(57,168,68,0.95)"
)

# =========================
# 5. 大刻度和小刻度
# =========================

# X轴：Dose，只显示 0 及以上，不显示 -100
x_major <- pretty(c(0, x_max), n = 5)
x_major <- x_major[x_major >= 0]

x_minor_step <- diff(x_major)[1] / 2
x_ticks_all <- seq(0, max(x_major), by = x_minor_step)
x_ticks_all <- x_ticks_all[x_ticks_all >= 0 & x_ticks_all <= x_max]

x_ticktext <- ifelse(
    x_ticks_all %in% x_major,
    as.character(x_ticks_all),
    ""
)

# Y轴：Duration
y_major <- pretty(c(y_min, y_max), n = 5)
y_major <- y_major[y_major >= y_min & y_major <= y_max]

y_minor_step <- diff(y_major)[1] / 2
y_ticks_all <- seq(min(y_major), max(y_major), by = y_minor_step)
y_ticks_all <- y_ticks_all[y_ticks_all >= y_min & y_ticks_all <= y_max]

y_ticktext <- ifelse(
    y_ticks_all %in% y_major,
    as.character(y_ticks_all),
    ""
)

# Z轴：Effect
z_major <- pretty(c(z_min, z_max), n = 6)
z_major <- z_major[z_major >= z_min & z_major <= z_max]

z_minor_step <- abs(diff(z_major)[1]) / 2
z_ticks_all <- seq(min(z_major), max(z_major), by = z_minor_step)
z_ticks_all <- z_ticks_all[z_ticks_all >= z_min & z_ticks_all <= z_max]

z_ticktext <- ifelse(
    z_ticks_all %in% z_major,
    as.character(z_ticks_all),
    ""
)

# =========================
# 6. 立方体外边框设置
# =========================

main_edge_color <- "rgb(0,0,0)"
other_edge_color <- "rgb(85,85,85)"

# 所有外边框统一粗细为 8
main_edge_width <- 8
other_edge_width <- 8

# 三个主轴边框
main_edges <- list(
    # Dose 主轴
    list(
        x = c(x_min, x_max),
        y = c(y_min, y_min),
        z = c(z_min, z_min),
        width = main_edge_width
    ),
    
    # Duration 主轴
    list(
        x = c(x_min, x_min),
        y = c(y_min, y_max),
        z = c(z_min, z_min),
        width = main_edge_width
    ),
    
    # Effect 主轴
    list(
        x = c(x_min, x_min),
        y = c(y_min, y_min),
        z = c(z_min, z_max),
        width = main_edge_width
    )
)

# 其余 9 条边框
other_edges <- list(
    list(x = c(x_max, x_max), y = c(y_min, y_max), z = c(z_min, z_min)),
    list(x = c(x_max, x_min), y = c(y_max, y_max), z = c(z_min, z_min)),
    
    list(x = c(x_min, x_max), y = c(y_min, y_min), z = c(z_max, z_max)),
    list(x = c(x_max, x_max), y = c(y_min, y_max), z = c(z_max, z_max)),
    list(x = c(x_max, x_min), y = c(y_max, y_max), z = c(z_max, z_max)),
    list(x = c(x_min, x_min), y = c(y_max, y_min), z = c(z_max, z_max)),
    
    list(x = c(x_max, x_max), y = c(y_min, y_min), z = c(z_min, z_max)),
    list(x = c(x_max, x_max), y = c(y_max, y_max), z = c(z_min, z_max)),
    list(x = c(x_min, x_min), y = c(y_max, y_max), z = c(z_min, z_max))
)

# =========================
# 7. 开始作图
# =========================

p <- plot_ly()

animals <- names(cols)

for (ani in animals) {
    
    df <- dat[dat$Animal == ani, ]
    
    if (nrow(df) == 0) next
    
    # -------------------------
    # 真实数据点到底部 z_min 的竖线
    # -------------------------
    
    for (i in 1:nrow(df)) {
        p <- p %>%
            add_trace(
                type = "scatter3d",
                mode = "lines",
                x = c(df$Dose[i], df$Dose[i]),
                y = c(df$Duration[i], df$Duration[i]),
                z = c(df$Effect[i], z_min),
                line = list(
                    color = line_cols[ani],
                    width = 3
                ),
                showlegend = FALSE,
                hoverinfo = "skip"
            )
    }
    
    # -------------------------
    # 真实数据点到 Dose = -100 平面的投影线
    # -------------------------
    
    for (i in 1:nrow(df)) {
        p <- p %>%
            add_trace(
                type = "scatter3d",
                mode = "lines",
                x = c(df$Dose[i], x_min),
                y = c(df$Duration[i], df$Duration[i]),
                z = c(df$Effect[i], df$Effect[i]),
                line = list(
                    color = proj_dose_cols[ani],
                    width = 3
                ),
                showlegend = FALSE,
                hoverinfo = "skip"
            )
    }
    
    # -------------------------
    # 底部投影点
    # -------------------------
    
    p <- p %>%
        add_trace(
            type = "scatter3d",
            mode = "markers",
            x = df$Dose,
            y = df$Duration,
            z = rep(z_min, nrow(df)),
            marker = list(
                size = 2.5,
                color = bottom_cols[ani],
                symbol = "circle",
                line = list(
                    color = "rgba(0,0,0,0.45)",
                    width = 0.5
                )
            ),
            showlegend = FALSE,
            hoverinfo = "skip"
        )
    
    # -------------------------
    # Dose = -100 平面上的投影点
    # -------------------------
    
    p <- p %>%
        add_trace(
            type = "scatter3d",
            mode = "markers",
            x = rep(x_min, nrow(df)),
            y = df$Duration,
            z = df$Effect,
            marker = list(
                size = 2.5,
                color = dose_plane_cols[ani],
                symbol = "circle",
                line = list(
                    color = "rgba(0,0,0,0.45)",
                    width = 0.5
                )
            ),
            showlegend = FALSE,
            hoverinfo = "skip"
        )
    
    # -------------------------
    # 真实数据点
    # -------------------------
    
    p <- p %>%
        add_trace(
            type = "scatter3d",
            mode = "markers",
            x = df$Dose,
            y = df$Duration,
            z = df$Effect,
            marker = list(
                size = 4,
                color = cols[ani],
                symbol = "circle",
                line = list(
                    color = "black",
                    width = 0.5
                )
            ),
            name = ani,
            showlegend = FALSE,
            hoverinfo = "text",
            text = paste0(
                "Animal: ", df$Animal,
                "<br>Dose: ", df$Dose,
                "<br>Duration: ", df$Duration,
                "<br>Effect: ", round(df$Effect, 2)
            )
        )
    
    # -------------------------
    # 专门用于图例的大圆点
    # 避免 legendonly 导致图例变灰
    # -------------------------
    
    p <- p %>%
        add_trace(
            type = "scatter3d",
            mode = "markers",
            x = x_max + 99999,
            y = y_max + 99999,
            z = z_max + 99999,
            marker = list(
                size = 10,
                color = cols[ani],
                symbol = "circle",
                line = list(
                    color = "black",
                    width = 0.8
                )
            ),
            name = ani,
            showlegend = TRUE,
            hoverinfo = "skip"
        )
}

# =========================
# 8. 添加其余边框
# =========================

for (edge in other_edges) {
    p <- p %>%
        add_trace(
            type = "scatter3d",
            mode = "lines",
            x = edge$x,
            y = edge$y,
            z = edge$z,
            line = list(
                color = other_edge_color,
                width = other_edge_width
            ),
            showlegend = FALSE,
            hoverinfo = "skip"
        )
}

# =========================
# 9. 添加三个主轴边框
# =========================

for (edge in main_edges) {
    p <- p %>%
        add_trace(
            type = "scatter3d",
            mode = "lines",
            x = edge$x,
            y = edge$y,
            z = edge$z,
            line = list(
                color = main_edge_color,
                width = edge$width
            ),
            showlegend = FALSE,
            hoverinfo = "skip"
        )
}

# =========================
# 10. 图形布局
# =========================

p <- p %>%
    layout(
        scene = list(
            xaxis = list(
                title = list(
                    text = "Dose (mg/kg)",
                    font = list(size = 16, color = "black")
                ),
                range = c(x_min, x_max),
                tickmode = "array",
                tickvals = x_ticks_all,
                ticktext = x_ticktext,
                tickfont = list(size = 12, color = "black"),
                showbackground = TRUE,
                backgroundcolor = "rgb(248,248,248)",
                showgrid = TRUE,
                gridcolor = "rgb(190,190,190)",
                gridwidth = 1.1,
                zeroline = TRUE,
                zerolinecolor = "rgb(160,160,160)",
                zerolinewidth = 1,
                showline = FALSE,
                ticks = "outside",
                ticklen = 5,
                tickwidth = 1.2,
                tickcolor = "black"
            ),
            
            yaxis = list(
                title = list(
                    text = "Duration (week)",
                    font = list(size = 16, color = "black")
                ),
                range = c(y_min, y_max),
                tickmode = "array",
                tickvals = y_ticks_all,
                ticktext = y_ticktext,
                tickfont = list(size = 12, color = "black"),
                showbackground = TRUE,
                backgroundcolor = "rgb(248,248,248)",
                showgrid = TRUE,
                gridcolor = "rgb(190,190,190)",
                gridwidth = 1.1,
                zeroline = TRUE,
                zerolinecolor = "rgb(160,160,160)",
                zerolinewidth = 1,
                showline = FALSE,
                ticks = "outside",
                ticklen = 5,
                tickwidth = 1.2,
                tickcolor = "black"
            ),
            
            zaxis = list(
                title = list(
                    text = "Effect",
                    font = list(size = 16, color = "black")
                ),
                range = c(z_min, z_max),
                tickmode = "array",
                tickvals = z_ticks_all,
                ticktext = z_ticktext,
                tickfont = list(size = 12, color = "black"),
                showbackground = TRUE,
                backgroundcolor = "rgb(248,248,248)",
                showgrid = TRUE,
                gridcolor = "rgb(190,190,190)",
                gridwidth = 1.1,
                zeroline = TRUE,
                zerolinecolor = "rgb(160,160,160)",
                zerolinewidth = 1,
                showline = FALSE,
                ticks = "outside",
                ticklen = 5,
                tickwidth = 1.2,
                tickcolor = "black"
            ),
            
            aspectmode = "cube",
            
            camera = list(
                eye = list(x = 1.65, y = 1.65, z = 1.25)
            )
        ),
        
        legend = list(
            x = 0.80,
            y = 0.90,
            xanchor = "left",
            yanchor = "top",
            bgcolor = "rgba(255,255,255,0.85)",
            bordercolor = "rgba(80,80,80,0.65)",
            borderwidth = 1,
            font = list(size = 14, color = "black")
        ),
        
        margin = list(
            l = 0,
            r = 0,
            b = 0,
            t = 0
        ),
        
        paper_bgcolor = "white",
        plot_bgcolor = "white"
    )

# =========================
# 11. 显示图形
# =========================

p

# =========================
# 12. 保存 HTML / PNG / PDF
# =========================

htmlwidgets::saveWidget(
    p,
    file = "3D_effect_projection_box_edges_all_width_8.html",
    selfcontained = TRUE
)

webshot2::webshot(
    "3D_effect_projection_box_edges_all_width_8.html",
    file = "3D_effect_projection_box_edges_all_width_8.png",
    vwidth = 1600,
    vheight = 1400,
    zoom = 2,
    delay = 8
)

webshot2::webshot(
    "3D_effect_projection_box_edges_all_width_8.html",
    file = "3D_effect_projection_box_edges_all_width_8.pdf",
    vwidth = 1600,
    vheight = 1400,
    zoom = 2,
    delay = 8
)


#6.亚组
#6.1物种亚组
# 1.1 清除工作环境
rm(list = ls())
cat("工作环境已清除！\n")
# 1.2 安装并加载所需 R 包
required_packages <- c("meta", "readxl", "grid", "dplyr", "Cairo", "metafor", "forestplot")

for(pkg in required_packages) {
    if(!require(pkg, character.only = TRUE)) {
        install.packages(pkg, repos = "https://cloud.r-project.org/")
    }
}
lapply(required_packages, library, character.only = TRUE)
# 第二部分：读取数据
# 2.1 读取 Excel 数据文件
data <- read_excel("test.xlsx", .name_repair = "minimal")
# 2.2 数据质量检查
cat("\n数据读取成功！数据概览：\n")
print(dim(data))
print(names(data))
print(head(data, 3))
# 2.3 检查必要列是否存在
required_columns <- c(
    "n_exp", "mean_exp", "sd_exp",
    "n_ctrl", "mean_ctrl", "sd_ctrl",
    "study_name", "species"
)
missing_columns <- setdiff(required_columns, names(data))
if(length(missing_columns) > 0) {
    stop(paste("以下必要列在数据中不存在：", paste(missing_columns, collapse = ", ")))
} else {
    cat("\n所有必要列均存在，可以继续分析。\n")
}
cat("\n原始 species 分组情况：\n")
print(table(data$species, useNA = "ifany"))
# 去除 species 前后空格
data$species <- trimws(as.character(data$species))
# 统一大小写，避免 Mice/mice/MICE 导致识别错误
data$species_lower <- tolower(data$species)
# 将 species 统一为 Mice / Rats
data$species_group <- ifelse(data$species_lower %in% c("mice", "mouse"),
                             "Mice",
                             ifelse(data$species_lower %in% c("rats", "rat"),
                                    "Rats",
                                    NA))

data$species_group <- factor(data$species_group,
                             levels = c("Mice", "Rats"))

cat("\n转换后的 species 分组情况：\n")
print(table(data$species_group, useNA = "ifany"))

# 如果存在 NA，停止分析并提示检查 Excel
if(any(is.na(data$species_group))) {
    stop("species_group 中存在 NA。请检查 Excel 中 species 列是否只包含 mice/rats、Mice/Rats、mouse/rat 等写法。")
}
# 第四部分：物种亚组 Meta 分析
# 使用 SMD，Hedges g，随机效应模型 REML
meta_analysis_species <- metacont(
    n.e = data$n_exp,
    mean.e = data$mean_exp,
    sd.e = data$sd_exp,
    n.c = data$n_ctrl,
    mean.c = data$mean_ctrl,
    sd.c = data$sd_ctrl,
    studlab = data$study_name,
    data = data,
    sm = "SMD",
    method.smd = "Hedges",
    byvar = data$species_group,
    comb.fixed = TRUE,
    comb.random = TRUE,
    method.tau = "REML"
)
cat("\n物种亚组 Meta 分析结果：\n")
summary_species <- summary(meta_analysis_species)
print(summary_species)
# 第五部分：保存亚组分析结果
# 5.1 保存 summary 结果为 txt
capture.output(
    summary_species,
    file = "test-subgroup_species_summary_results.txt"
)

cat("物种亚组分析 summary 结果已保存至：test-subgroup_species_summary_results.txt\n")

# 5.2 保存单个研究效应量数据
study_data_species <- data.frame(
    Study = meta_analysis_species$studlab,
    Species = data$species_group,
    TE = meta_analysis_species$TE,
    seTE = meta_analysis_species$seTE,
    LowerCI = meta_analysis_species$lower,
    UpperCI = meta_analysis_species$upper,
    Weight_random = meta_analysis_species$w.random
)

write.csv(
    study_data_species,
    "test-subgroup_species_individual_studies.csv",
    row.names = FALSE
)

cat("单个研究效应量数据已保存至：test-subgroup_species_individual_studies.csv\n")

# 5.3 保存总体异质性统计量
heterogeneity_stats_species <- data.frame(
    tau2 = meta_analysis_species$tau2,
    tau = meta_analysis_species$tau,
    H = meta_analysis_species$H,
    I2 = meta_analysis_species$I2,
    Q_statistic = meta_analysis_species$Q,
    Q_df = meta_analysis_species$df.Q,
    Q_pvalue = meta_analysis_species$pval.Q
)

write.csv(
    heterogeneity_stats_species,
    "test-subgroup_species_heterogeneity_stats.csv",
    row.names = FALSE
)

cat("总体异质性统计量已保存至：test-subgroup_species_heterogeneity_stats.csv\n")
# 5.4 保存总体合并效应量
pooled_effect_species <- data.frame(
    Effect_random = meta_analysis_species$TE.random,
    LowerCI_random = meta_analysis_species$lower.random,
    UpperCI_random = meta_analysis_species$upper.random,
    PValue_random = meta_analysis_species$pval.random,
    tau2 = meta_analysis_species$tau2,
    I2 = meta_analysis_species$I2
)

write.csv(
    pooled_effect_species,
    "test-subgroup_species_pooled_effect.csv",
    row.names = FALSE
)
cat("总体合并效应量已保存至：test-subgroup_species_pooled_effect.csv\n")
# 第六部分：绘制物种亚组森林图
CairoPDF("test-subgroup_species_infection_SMD.pdf", width = 15, height = 14)
forest(meta_analysis_species,
       print.byvar = TRUE,
       test.subgroup = TRUE,
       test.overall = TRUE,
       
       lwd = 1.2,
       col.line = "black",
       col.study = "#6B58A6",
       col.square = "#6B58A6",
       col.square.lines = NA,
       col.diamond = "#CC6B00",
       col.diamond.lines = "#CC6B00",
       col.label.right = "deepskyblue3",
       col.label.left = "deepskyblue3",
       fontsize = 10,
       plotwidth = "10cm",
       col.summary = "deepskyblue3",
       col.random.ci = "#CC6B00",
       col.fixed.ci = "#CC6B00",
       layout = "BMJ",
       digits.sd = 2,
       digits.se = 2,
       xlab = "SMD")
dev.off()

cat("物种亚组分析 SMD 森林图已保存：test-subgroup_species_infection_SMD.pdf\n")
# 第七部分：完成提示
cat("\n全部分析完成！\n")


#6.2治疗时间亚组
# 第一部分：环境准备
# 1.1 清除工作环境
rm(list = ls())
cat("工作环境已清除！\n")
# 1.2 安装并加载所需 R 包
required_packages <- c("meta", "readxl", "grid", "dplyr", "Cairo", "metafor", "forestplot")
for(pkg in required_packages) {
    if(!require(pkg, character.only = TRUE)) {
        install.packages(pkg, repos = "https://cloud.r-project.org/")
    }
}
lapply(required_packages, library, character.only = TRUE)
# 第二部分：读取数据
# 2.1 读取 Excel 数据文件
data <- read_excel("TNFtreatment.xlsx", .name_repair = "minimal")
# 2.2 数据质量检查
cat("\n数据读取成功！数据概览：\n")
print(dim(data))
print(names(data))
print(head(data, 3))
# 2.3 检查必要列是否存在
required_columns <- c(
    "n_exp", "mean_exp", "sd_exp",
    "n_ctrl", "mean_ctrl", "sd_ctrl",
    "study_name", "treatment_time"
)
missing_columns <- setdiff(required_columns, names(data))
if(length(missing_columns) > 0) {
    stop(paste("以下必要列在数据中不存在：", paste(missing_columns, collapse = ", ")))
} else {
    cat("\n所有必要列均存在，可以继续分析。\n")
}
# 第三部分：整理 treatment_time 治疗时间亚组变量
# 支持 weeks / days / h 混合单位
# 分组标准：≥3周 vs ＜3周
# 3周 = 21天
cat("\n原始 treatment_time 情况：\n")
print(data$treatment_time)
print(table(data$treatment_time, useNA = "ifany"))
# 3.1 转换为小写字符，并去除前后空格
data$treatment_time_raw <- trimws(tolower(as.character(data$treatment_time)))
# 3.2 提取数字部分
# 例如：
# "3 weeks" -> 3
# "14 days" -> 14
# "24 h" -> 24
data$treatment_value <- as.numeric(gsub("[^0-9.]", "", data$treatment_time_raw))
# 3.3 根据单位换算为天
# weeks / week / wk / w -> 乘以 7
# days / day / d -> 保持不变
# hours / hour / hrs / hr / h -> 除以 24
data$treatment_days <- ifelse(
    grepl("week|weeks|wk|w", data$treatment_time_raw),
    data$treatment_value * 7,
    ifelse(
        grepl("day|days|d", data$treatment_time_raw),
        data$treatment_value,
        ifelse(
            grepl("hour|hours|hrs|hr|h", data$treatment_time_raw),
            data$treatment_value / 24,
            NA
        )
    )
)
# 3.4 输出换算结果，方便检查
cat("\n治疗时间换算结果，单位为天：\n")
print(data.frame(
    Study = data$study_name,
    treatment_time_original = data$treatment_time,
    treatment_time_raw = data$treatment_time_raw,
    treatment_value = data$treatment_value,
    treatment_days = data$treatment_days
))
# 3.5 检查是否有无法识别的治疗时间
if(any(is.na(data$treatment_days))) {
    cat("\n以下 treatment_time 无法识别，请检查：\n")
    print(data.frame(
        Study = data$study_name,
        treatment_time_original = data$treatment_time,
        treatment_time_raw = data$treatment_time_raw,
        treatment_value = data$treatment_value,
        treatment_days = data$treatment_days
    )[is.na(data$treatment_days), ])
    
    stop("存在无法识别的 treatment_time。请统一写成如 3 weeks、14 days、24 h。")
}
# 3.6 按 21 天进行治疗时间亚组分组
data$treatment_group <- ifelse(data$treatment_days >= 21,
                               "≥3 weeks",
                               "<3 weeks")
data$treatment_group <- factor(data$treatment_group,
                               levels = c("<3 weeks", "≥3 weeks"))
cat("\n治疗时间亚组分组情况：\n")
print(table(data$treatment_group, useNA = "ifany"))
# 第四部分：治疗时间亚组 Meta 分析
# 使用 SMD，Hedges g，随机效应模型 REML
meta_analysis_treatment <- metacont(
    n.e = data$n_exp,
    mean.e = data$mean_exp,
    sd.e = data$sd_exp,
    n.c = data$n_ctrl,
    mean.c = data$mean_ctrl,
    sd.c = data$sd_ctrl,
    studlab = data$study_name,
    data = data,
    sm = "SMD",
    method.smd = "Hedges",
    byvar = data$treatment_group,
    comb.fixed = TRUE,
    comb.random = TRUE,
    method.tau = "REML"
)
cat("\n治疗时间亚组 Meta 分析结果：\n")
summary_treatment <- summary(meta_analysis_treatment)
print(summary_treatment)
# 第五部分：保存治疗时间亚组分析结果
# 5.1 保存 summary 结果为 txt
capture.output(
    summary_treatment,
    file = "test-subgroup_treatment_time_summary_results.txt"
)
cat("治疗时间亚组分析 summary 结果已保存至：test-subgroup_treatment_time_summary_results.txt\n")
# 5.2 保存单个研究效应量数据
study_data_treatment <- data.frame(
    Study = meta_analysis_treatment$studlab,
    Treatment_time_original = data$treatment_time,
    Treatment_days = data$treatment_days,
    Treatment_group = data$treatment_group,
    TE = meta_analysis_treatment$TE,
    seTE = meta_analysis_treatment$seTE,
    LowerCI = meta_analysis_treatment$lower,
    UpperCI = meta_analysis_treatment$upper,
    Weight_random = meta_analysis_treatment$w.random
)
write.csv(
    study_data_treatment,
    "test-subgroup_treatment_time_individual_studies.csv",
    row.names = FALSE
)
cat("单个研究效应量数据已保存至：test-subgroup_treatment_time_individual_studies.csv\n")
# 5.3 保存总体异质性统计量
heterogeneity_stats_treatment <- data.frame(
    tau2 = meta_analysis_treatment$tau2,
    tau = meta_analysis_treatment$tau,
    H = meta_analysis_treatment$H,
    I2 = meta_analysis_treatment$I2,
    Q_statistic = meta_analysis_treatment$Q,
    Q_df = meta_analysis_treatment$df.Q,
    Q_pvalue = meta_analysis_treatment$pval.Q
)
write.csv(
    heterogeneity_stats_treatment,
    "test-subgroup_treatment_time_heterogeneity_stats.csv",
    row.names = FALSE
)
cat("总体异质性统计量已保存至：test-subgroup_treatment_time_heterogeneity_stats.csv\n")
# 5.4 保存总体合并效应量
pooled_effect_treatment <- data.frame(
    Effect_random = meta_analysis_treatment$TE.random,
    LowerCI_random = meta_analysis_treatment$lower.random,
    UpperCI_random = meta_analysis_treatment$upper.random,
    PValue_random = meta_analysis_treatment$pval.random,
    tau2 = meta_analysis_treatment$tau2,
    I2 = meta_analysis_treatment$I2
)
write.csv(
    pooled_effect_treatment,
    "test-subgroup_treatment_time_pooled_effect.csv",
    row.names = FALSE
)
cat("总体合并效应量已保存至：test-subgroup_treatment_time_pooled_effect.csv\n")
# 第六部分：绘制治疗时间亚组森林图
CairoPDF("test-subgroup_treatment_time_infection_SMD.pdf", width = 15, height = 14)
forest(meta_analysis_treatment,
       print.byvar = TRUE,
       test.subgroup = TRUE,
       test.overall = TRUE,
       
       lwd = 1.2,
       col.line = "black",
       col.study = "#6B58A6",
       col.square = "#6B58A6",
       col.square.lines = NA,
       col.diamond = "#CC6B00",
       col.diamond.lines = "#CC6B00",
       col.label.right = "deepskyblue3",
       col.label.left = "deepskyblue3",
       fontsize = 10,
       plotwidth = "10cm",
       col.summary = "deepskyblue3",
       col.random.ci = "#CC6B00",
       col.fixed.ci = "#CC6B00",
       layout = "BMJ",
       digits.sd = 2,
       digits.se = 2,
       xlab = "SMD")
dev.off()
cat("治疗时间亚组分析 SMD 森林图已保存：test-subgroup_treatment_time_infection_SMD.pdf\n")
# 第七部分：完成提示
cat("\n全部分析完成！\n")


#6.3药物剂量亚组
## 连续型数据 Meta 分析：按药物剂量做亚组分析
## 亚组：≥20 mg/kg 和 ＜20 mg/kg
## 1. 清空环境
rm(list = ls())


## 3. 安装并加载必要 R 包
required_packages <- c("readxl", "meta", "metafor", "dplyr")

for (pkg in required_packages) {
    if (!require(pkg, character.only = TRUE)) {
        install.packages(pkg)
        library(pkg, character.only = TRUE)
    }
}

## 4. 读取 Excel 数据
data <- read_excel("ILdose.xlsx")

## 5. 查看数据列名
print(colnames(data))
## 6. 检查必要列是否存在
required_columns <- c(
    "n_exp", "mean_exp", "sd_exp",
    "n_ctrl", "mean_ctrl", "sd_ctrl",
    "study_name", "dose"
)

missing_columns <- setdiff(required_columns, colnames(data))

if (length(missing_columns) > 0) {
    stop(paste("以下必要列在数据中不存在：", paste(missing_columns, collapse = ", ")))
}

## 7. 整理药物剂量数据
## 适用于类似：
## 20 mg/kg
## 10mg/kg
## 30 mg kg-1
## 5
## 25
## 转换为小写字符，并去除前后空格
data$dose_raw <- trimws(tolower(as.character(data$dose)))

## 提取数字部分
## 例如 "20 mg/kg" 提取为 20
data$dose_value <- as.numeric(gsub("[^0-9.]", "", data$dose_raw))

## 检查是否有无法识别的剂量
if (any(is.na(data$dose_value))) {
    warning("以下药物剂量无法识别，请检查 dose 列：")
    print(data[is.na(data$dose_value), c("study_name", "dose")])
}

## 按 20 mg/kg 分组
data$dose_group <- ifelse(
    data$dose_value >= 20,
    "≥20 mg/kg",
    "<20 mg/kg"
)

## 设置亚组顺序
data$dose_group <- factor(
    data$dose_group,
    levels = c("<20 mg/kg", "≥20 mg/kg")
)

## 查看分组情况
print(table(data$dose_group, useNA = "ifany"))

## 8. 删除关键变量缺失的行
data_meta <- data %>%
    filter(
        !is.na(n_exp),
        !is.na(mean_exp),
        !is.na(sd_exp),
        !is.na(n_ctrl),
        !is.na(mean_ctrl),
        !is.na(sd_ctrl),
        !is.na(study_name),
        !is.na(dose_group)
    )

## 检查每组研究数量
print(table(data_meta$dose_group))
## 9. 连续型数据 Meta 分析
## 效应量：SMD，Hedges 校正
## 亚组变量：dose_group
meta_analysis_dose <- metacont(
    n.e = n_exp,
    mean.e = mean_exp,
    sd.e = sd_exp,
    n.c = n_ctrl,
    mean.c = mean_ctrl,
    sd.c = sd_ctrl,
    studlab = study_name,
    data = data_meta,
    sm = "SMD",
    method.smd = "Hedges",
    byvar = dose_group,
    comb.fixed = TRUE,
    comb.random = TRUE,
    method.tau = "REML"
)
## 10. 输出 Meta 分析结果到控制台

print(meta_analysis_dose)
summary(meta_analysis_dose)
## 11. 绘制并保存森林图 PDF
pdf(
    file = "test-subgroup_dose_infection_SMD.pdf",
    width = 16,
    height = 10
)

forest(
    meta_analysis_dose,
    print.byvar = TRUE,
    test.subgroup = TRUE,
    test.overall = TRUE,
    lwd = 1.2,
    col.line = "black",
    col.study = "#6B58A6",
    col.square = "#6B58A6",
    col.square.lines = NA,
    col.diamond = "#CC6B00",
    col.diamond.lines = "#CC6B00",
    col.label.right = "deepskyblue3",
    col.label.left = "deepskyblue3",
    fontsize = 10,
    plotwidth = "10cm",
    col.summary = "deepskyblue3",
    col.random.ci = "#CC6B00",
    col.fixed.ci = "#CC6B00",
    layout = "BMJ",
    digits.sd = 2,
    digits.se = 2,
    xlab = "SMD"
)

dev.off()
## 12. 保存 summary 结果为 txt 文件
sink("test-subgroup_dose_summary_results.txt")
print(meta_analysis_dose)
cat("\n\n================ Summary ================\n\n")
print(summary(meta_analysis_dose))
sink()
## 13. 导出单个研究效应量结果 CSV

individual_results <- data.frame(
    study_name = meta_analysis_dose$studlab,
    dose_group = meta_analysis_dose$byvar,
    TE = meta_analysis_dose$TE,
    seTE = meta_analysis_dose$seTE,
    lower = meta_analysis_dose$lower,
    upper = meta_analysis_dose$upper,
    weight_fixed = meta_analysis_dose$w.fixed,
    weight_random = meta_analysis_dose$w.random
)

write.csv(
    individual_results,
    "test-subgroup_dose_individual_studies.csv",
    row.names = FALSE
)

## 14. 导出异质性统计结果 CSV

heterogeneity_results <- data.frame(
    tau2 = meta_analysis_dose$tau2,
    tau = meta_analysis_dose$tau,
    I2 = meta_analysis_dose$I2,
    H = meta_analysis_dose$H,
    Q = meta_analysis_dose$Q,
    df_Q = meta_analysis_dose$df.Q,
    p_Q = meta_analysis_dose$pval.Q
)

write.csv(
    heterogeneity_results,
    "test-subgroup_dose_heterogeneity_stats.csv",
    row.names = FALSE
)

## 15. 导出合并效应量结果 CSV
pooled_results <- data.frame(
    model = c("Fixed effect", "Random effects"),
    TE = c(meta_analysis_dose$TE.fixed, meta_analysis_dose$TE.random),
    seTE = c(meta_analysis_dose$seTE.fixed, meta_analysis_dose$seTE.random),
    lower = c(meta_analysis_dose$lower.fixed, meta_analysis_dose$lower.random),
    upper = c(meta_analysis_dose$upper.fixed, meta_analysis_dose$upper.random),
    z = c(meta_analysis_dose$zval.fixed, meta_analysis_dose$zval.random),
    p = c(meta_analysis_dose$pval.fixed, meta_analysis_dose$pval.random)
)

write.csv(
    pooled_results,
    "test-subgroup_dose_pooled_effect.csv",
    row.names = FALSE
)
cat("\n分析完成！已生成以下文件：\n")


#6.4建模时间亚组
## 连续型数据 Meta 分析：按建模时间做亚组分析
## 亚组：At least 1 week 和 Less than 1 week
## 1. 清空环境
rm(list = ls())

## 3. 安装并加载必要 R 包
required_packages <- c("readxl", "meta", "metafor", "dplyr")
for (pkg in required_packages) {
    if (!require(pkg, character.only = TRUE)) {
        install.packages(pkg)
        library(pkg, character.only = TRUE)
    }
}
## 4. 读取 Excel 数据
data <- read_excel("TNFmodeling_time.xlsx")
## 5. 查看数据列名
print(colnames(data))
## 6. 检查必要列是否存在
required_columns <- c(
    "n_exp", "mean_exp", "sd_exp",
    "n_ctrl", "mean_ctrl", "sd_ctrl",
    "study_name", "modeling_time"
)

missing_columns <- setdiff(required_columns, colnames(data))

if (length(missing_columns) > 0) {
    stop(paste("以下必要列在数据中不存在：", paste(missing_columns, collapse = ", ")))
}
## 7. 整理建模时间数据
## 适用于类似：
## 1 week
## 2 weeks
## 7 days
## 5 days
## 24 h
## 48 hours
## 1
## 0.5
## 如果只有数字、没有单位，默认按“周”处理
## 转换为小写字符，并去除前后空格
data$modeling_time_raw <- trimws(tolower(as.character(data$modeling_time)))
## 提取数字部分
data$modeling_time_value <- as.numeric(gsub("[^0-9.]", "", data$modeling_time_raw))
## 检查是否有无法识别的建模时间
if (any(is.na(data$modeling_time_value))) {
    warning("以下建模时间无法识别，请检查 modeling_time 列：")
    print(data[is.na(data$modeling_time_value), c("study_name", "modeling_time")])
}
## 将建模时间统一换算为“天”
data$modeling_time_days <- NA
## 周：week / weeks / wk / w
data$modeling_time_days[
    grepl("week|weeks|wk|w", data$modeling_time_raw)
] <- data$modeling_time_value[
    grepl("week|weeks|wk|w", data$modeling_time_raw)
] * 7
## 天：day / days / d
data$modeling_time_days[
    grepl("day|days|d", data$modeling_time_raw)
] <- data$modeling_time_value[
    grepl("day|days|d", data$modeling_time_raw)
]
## 小时：hour / hours / hrs / hr / h
data$modeling_time_days[
    grepl("hour|hours|hrs|hr|h", data$modeling_time_raw)
] <- data$modeling_time_value[
    grepl("hour|hours|hrs|hr|h", data$modeling_time_raw)
] / 24
## 如果只有数字，没有单位，默认按“周”处理
data$modeling_time_days[
    is.na(data$modeling_time_days) & !is.na(data$modeling_time_value)
] <- data$modeling_time_value[
    is.na(data$modeling_time_days) & !is.na(data$modeling_time_value)
] * 7
## 按 1 周分组
## 为避免 PDF 中中文和特殊符号显示不完整，分组名称使用英文
data$modeling_time_group <- ifelse(
    data$modeling_time_days >= 7,
    "At least 1 week",
    "Less than 1 week"
)
## 设置亚组顺序
data$modeling_time_group <- factor(
    data$modeling_time_group,
    levels = c("Less than 1 week", "At least 1 week")
)
## 查看分组情况
print(table(data$modeling_time_group, useNA = "ifany"))
## 导出分组检查表，方便核对每篇文献分到了哪一组
group_check <- data.frame(
    study_name = data$study_name,
    modeling_time = data$modeling_time,
    modeling_time_raw = data$modeling_time_raw,
    modeling_time_value = data$modeling_time_value,
    modeling_time_days = data$modeling_time_days,
    modeling_time_group = data$modeling_time_group
)
write.csv(
    group_check,
    "test-subgroup_modeling_time_group_check.csv",
    row.names = FALSE
)
## 8. 删除关键变量缺失的行
data_meta <- data %>%
    filter(
        !is.na(n_exp),
        !is.na(mean_exp),
        !is.na(sd_exp),
        !is.na(n_ctrl),
        !is.na(mean_ctrl),
        !is.na(sd_ctrl),
        !is.na(study_name),
        !is.na(modeling_time_group)
    )
## 检查每组研究数量
print(table(data_meta$modeling_time_group))
## 9. 连续型数据 Meta 分析
## 效应量：SMD，Hedges 校正
## 亚组变量：modeling_time_group
meta_analysis_modeling_time <- metacont(
    n.e = n_exp,
    mean.e = mean_exp,
    sd.e = sd_exp,
    n.c = n_ctrl,
    mean.c = mean_ctrl,
    sd.c = sd_ctrl,
    studlab = study_name,
    data = data_meta,
    sm = "SMD",
    method.smd = "Hedges",
    byvar = modeling_time_group,
    comb.fixed = TRUE,
    comb.random = TRUE,
    method.tau = "REML"
)
## 10. 输出 Meta 分析结果到控制台
print(meta_analysis_modeling_time)
summary(meta_analysis_modeling_time)
## 11. 绘制并保存森林图 PDF
pdf(
    file = "test-subgroup_modeling_time_infection_SMD.pdf",
    width = 16,
    height = 10
)
forest(
    meta_analysis_modeling_time,
    print.byvar = TRUE,
    test.subgroup = TRUE,
    test.overall = TRUE,
    lwd = 1.2,
    col.line = "black",
    col.study = "#6B58A6",
    col.square = "#6B58A6",
    col.square.lines = NA,
    col.diamond = "#CC6B00",
    col.diamond.lines = "#CC6B00",
    col.label.right = "deepskyblue3",
    col.label.left = "deepskyblue3",
    fontsize = 10,
    plotwidth = "10cm",
    col.summary = "deepskyblue3",
    col.random.ci = "#CC6B00",
    col.fixed.ci = "#CC6B00",
    layout = "BMJ",
    digits.sd = 2,
    digits.se = 2,
    xlab = "SMD"
)
dev.off()
## 12. 保存 summary 结果为 txt 文件
sink("test-subgroup_modeling_time_summary_results.txt")
print(meta_analysis_modeling_time)
cat("\n\n================ Summary ================\n\n")
print(summary(meta_analysis_modeling_time))
sink()
## 13. 导出单个研究效应量结果 CSV
individual_results <- data.frame(
    study_name = meta_analysis_modeling_time$studlab,
    modeling_time_group = meta_analysis_modeling_time$byvar,
    TE = meta_analysis_modeling_time$TE,
    seTE = meta_analysis_modeling_time$seTE,
    lower = meta_analysis_modeling_time$lower,
    upper = meta_analysis_modeling_time$upper,
    weight_fixed = meta_analysis_modeling_time$w.fixed,
    weight_random = meta_analysis_modeling_time$w.random
)

write.csv(
    individual_results,
    "test-subgroup_modeling_time_individual_studies.csv",
    row.names = FALSE
)
## 14. 导出异质性统计结果 CSV
heterogeneity_results <- data.frame(
    tau2 = meta_analysis_modeling_time$tau2,
    tau = meta_analysis_modeling_time$tau,
    I2 = meta_analysis_modeling_time$I2,
    H = meta_analysis_modeling_time$H,
    Q = meta_analysis_modeling_time$Q,
    df_Q = meta_analysis_modeling_time$df.Q,
    p_Q = meta_analysis_modeling_time$pval.Q
)
write.csv(
    heterogeneity_results,
    "test-subgroup_modeling_time_heterogeneity_stats.csv",
    row.names = FALSE
)
## 15. 导出合并效应量结果 CSV
pooled_results <- data.frame(
    model = c("Fixed effect", "Random effects"),
    TE = c(
        meta_analysis_modeling_time$TE.fixed,
        meta_analysis_modeling_time$TE.random
    ),
    seTE = c(
        meta_analysis_modeling_time$seTE.fixed,
        meta_analysis_modeling_time$seTE.random
    ),
    lower = c(
        meta_analysis_modeling_time$lower.fixed,
        meta_analysis_modeling_time$lower.random
    ),
    upper = c(
        meta_analysis_modeling_time$upper.fixed,
        meta_analysis_modeling_time$upper.random
    ),
    z = c(
        meta_analysis_modeling_time$zval.fixed,
        meta_analysis_modeling_time$zval.random
    ),
    p = c(
        meta_analysis_modeling_time$pval.fixed,
        meta_analysis_modeling_time$pval.random
    )
)

write.csv(
    pooled_results,
    "test-subgroup_modeling_time_pooled_effect.csv",
    row.names = FALSE
)
## 16. 完成提示
cat("\n分析完成！已生成以下文件：\n")


#6.5给药方式亚组
## 连续型数据 Meta 分析：按给药方式做亚组分析
## 亚组：By Intragastric 和 By Injection
## 1. 清空环境
rm(list = ls())
## 3. 安装并加载必要 R 包
required_packages <- c("readxl", "meta", "metafor", "dplyr")
for (pkg in required_packages) {
    if (!require(pkg, character.only = TRUE)) {
        install.packages(pkg)
        library(pkg, character.only = TRUE)
    }
}
## 4. 读取 Excel 数据
data <- read_excel("IL6administration.xlsx")
## 5. 查看数据列名
print(colnames(data))
## 6. 检查必要列是否存在
required_columns <- c(
    "n_exp", "mean_exp", "sd_exp",
    "n_ctrl", "mean_ctrl", "sd_ctrl",
    "study_name", "administration"
)
missing_columns <- setdiff(required_columns, colnames(data))
if (length(missing_columns) > 0) {
    stop(paste("以下必要列在数据中不存在：", paste(missing_columns, collapse = ", ")))
}
## 7. 整理给药方式数据
## 适用于类似：
## intragastric
## gavage
## oral
## ig
## injection
## inject
## ip
## i.p.
## intravenous
## iv
## subcutaneous
## sc
data$administration_raw <- trimws(tolower(as.character(data$administration)))
data$administration_group <- NA
## 灌胃 / 口服 / intragastric
data$administration_group[
    grepl("intragastric|gavage|oral|ig|i.g.", data$administration_raw)
] <- "By Intragastric"
## 注射 / injection
data$administration_group[
    grepl("injection|inject|intraperitoneal|ip|i.p.|intravenous|iv|i.v.|subcutaneous|sc|s.c.", data$administration_raw)
] <- "By Injection"
## 检查无法识别的给药方式
if (any(is.na(data$administration_group))) {
    warning("以下给药方式无法识别，请检查 administration 列：")
    print(data[is.na(data$administration_group), c("study_name", "administration")])
}
## 设置亚组顺序
data$administration_group <- factor(
    data$administration_group,
    levels = c("By Intragastric", "By Injection")
)
## 查看分组情况
print(table(data$administration_group, useNA = "ifany"))
## 导出分组检查表，方便核对每篇文献分到了哪一组
group_check <- data.frame(
    study_name = data$study_name,
    administration = data$administration,
    administration_raw = data$administration_raw,
    administration_group = data$administration_group
)
write.csv(
    group_check,
    "test-subgroup_administration_group_check.csv",
    row.names = FALSE
)
## 8. 删除关键变量缺失的行
data_meta <- data %>%
    filter(
        !is.na(n_exp),
        !is.na(mean_exp),
        !is.na(sd_exp),
        !is.na(n_ctrl),
        !is.na(mean_ctrl),
        !is.na(sd_ctrl),
        !is.na(study_name),
        !is.na(administration_group)
    )
## 检查每组研究数量
print(table(data_meta$administration_group))
## 9. 连续型数据 Meta 分析
## 效应量：SMD，Hedges 校正
## 亚组变量：administration_group
meta_analysis_administration <- metacont(
    n.e = n_exp,
    mean.e = mean_exp,
    sd.e = sd_exp,
    n.c = n_ctrl,
    mean.c = mean_ctrl,
    sd.c = sd_ctrl,
    studlab = study_name,
    data = data_meta,
    sm = "SMD",
    method.smd = "Hedges",
    byvar = administration_group,
    comb.fixed = TRUE,
    comb.random = TRUE,
    method.tau = "REML"
)
## 10. 输出 Meta 分析结果到控制台
print(meta_analysis_administration)
summary(meta_analysis_administration)
## 11. 绘制并保存森林图 PDF
pdf(
    file = "test-subgroup_administration_infection_SMD.pdf",
    width = 16,
    height = 10
)
forest(
    meta_analysis_administration,
    print.byvar = TRUE,
    test.subgroup = TRUE,
    test.overall = TRUE,
    lwd = 1.2,
    col.line = "black",
    col.study = "#6B58A6",
    col.square = "#6B58A6",
    col.square.lines = NA,
    col.diamond = "#CC6B00",
    col.diamond.lines = "#CC6B00",
    col.label.right = "deepskyblue3",
    col.label.left = "deepskyblue3",
    fontsize = 10,
    plotwidth = "10cm",
    col.summary = "deepskyblue3",
    col.random.ci = "#CC6B00",
    col.fixed.ci = "#CC6B00",
    layout = "BMJ",
    digits.sd = 2,
    digits.se = 2,
    xlab = "SMD"
)
dev.off()
## 12. 保存 summary 结果为 txt 文件
sink("test-subgroup_administration_summary_results.txt")
print(meta_analysis_administration)
cat("\n\n================ Summary ================\n\n")
print(summary(meta_analysis_administration))
sink()
## 13. 导出单个研究效应量结果 CSV
individual_results <- data.frame(
    study_name = meta_analysis_administration$studlab,
    administration_group = meta_analysis_administration$byvar,
    TE = meta_analysis_administration$TE,
    seTE = meta_analysis_administration$seTE,
    lower = meta_analysis_administration$lower,
    upper = meta_analysis_administration$upper,
    weight_fixed = meta_analysis_administration$w.fixed,
    weight_random = meta_analysis_administration$w.random
)

write.csv(
    individual_results,
    "test-subgroup_administration_individual_studies.csv",
    row.names = FALSE
)
## 14. 导出异质性统计结果 CSV
heterogeneity_results <- data.frame(
    tau2 = meta_analysis_administration$tau2,
    tau = meta_analysis_administration$tau,
    I2 = meta_analysis_administration$I2,
    H = meta_analysis_administration$H,
    Q = meta_analysis_administration$Q,
    df_Q = meta_analysis_administration$df.Q,
    p_Q = meta_analysis_administration$pval.Q
)

write.csv(
    heterogeneity_results,
    "test-subgroup_administration_heterogeneity_stats.csv",
    row.names = FALSE
)
## 15. 导出合并效应量结果 CSV
pooled_results <- data.frame(
    model = c("Fixed effect", "Random effects"),
    TE = c(
        meta_analysis_administration$TE.fixed,
        meta_analysis_administration$TE.random
    ),
    seTE = c(
        meta_analysis_administration$seTE.fixed,
        meta_analysis_administration$seTE.random
    ),
    lower = c(
        meta_analysis_administration$lower.fixed,
        meta_analysis_administration$lower.random
    ),
    upper = c(
        meta_analysis_administration$upper.fixed,
        meta_analysis_administration$upper.random
    ),
    z = c(
        meta_analysis_administration$zval.fixed,
        meta_analysis_administration$zval.random
    ),
    p = c(
        meta_analysis_administration$pval.fixed,
        meta_analysis_administration$pval.random
    )
)

write.csv(
    pooled_results,
    "test-subgroup_administration_pooled_effect.csv",
    row.names = FALSE
)
## 16. 完成提示
cat("\n分析完成！已生成以下文件：\n")



#7.文献质量评价
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)

df <- read_excel("WENXIAN.xlsx")

q_cols <- paste0("Q", 1:10)
stopifnot("Study ID" %in% names(df))
stopifnot(all(q_cols %in% names(df)))

q_labels <- c(
    "Q1"  = "sequence generation",
    "Q2"  = "baseline characteristics",
    "Q3"  = "allocation concealment",
    "Q4"  = "random housing",
    "Q5"  = "blinding of caregivers and researchers",
    "Q6"  = "random outcome assessment",
    "Q7"  = "blinding of outcome assessors",
    "Q8"  = "incomplete outcome data",
    "Q9"  = "selective outcome reporting",
    "Q10" = "other sources of bias"
)

long_df <- df %>%
    select(`Study ID`, all_of(q_cols)) %>%
    pivot_longer(
        cols = all_of(q_cols),
        names_to = "question",
        values_to = "rating"
    ) %>%
    mutate(
        question = factor(question, levels = q_cols, labels = q_labels[q_cols]),
        # ✅ 保证“左→右颜色顺序”为 L(绿)→U(黄)→H(红)
        rating = factor(as.character(rating), levels = c("H", "U", "L"))
    ) %>%
    filter(!is.na(rating))

tab_prop <- long_df %>%
    group_by(question, rating) %>%
    summarise(n = n(), .groups = "drop") %>%
    group_by(question) %>%
    mutate(prop = n / sum(n)) %>%
    ungroup()

# ✅ 更深一点的颜色
rating_colors <- c(
    "L" = "#006400",  # 深绿
    "U" = "#C89A00",  # 深黄（偏橄榄金）
    "H" = "#8B0000"   # 深红
)

# 每段文字颜色（黄底用黑字更清楚）
rating_text_colors <- c(
    "L" = "white",
    "U" = "black",
    "H" = "white"
)

p <- ggplot(tab_prop, aes(x = question, y = prop, fill = rating)) +
    geom_col(
        width = 0.85,
        color = "white",
        linewidth = 0.25
    ) +
    
    # ✅ 每个颜色块显示百分比
    geom_text(
        aes(label = percent(prop, accuracy = 1), color = rating),
        position = position_stack(vjust = 0.5),
        size = 3.3,
        fontface = "bold"
    ) +
    scale_color_manual(values = rating_text_colors, guide = "none") +
    
    coord_flip() +
    
    scale_y_continuous(
        labels = percent_format(accuracy = 1),
        limits = c(0, 1),
        breaks = seq(0, 1, by = 0.25)
    ) +
    scale_fill_manual(
        values = rating_colors,
        drop = FALSE,
        breaks = c("L", "U", "H"),
        labels = c("low risk", "unclear risk", "high risk")  # 图例替换
    ) +
    
    labs(
        x = NULL,
        y = "Percentage of Studies",
        fill = "Risk of bias"
    ) +
    theme_classic(base_size = 12) +
    theme(
        axis.text.y = element_text(size = 11, color = "black"),
        axis.title.y = element_text(size = 13, color = "black"),
        axis.text.x = element_text(size = 11, color = "black"),
        
        legend.position = "bottom",
        legend.title = element_text(size = 12),
        legend.text = element_text(size = 11),
        legend.key = element_rect(color = NA),
        
        axis.ticks.y = element_line(color = "black"),
        axis.line = element_line(color = "black")
    )

print(p)

ggsave(
    "SYRCLE_traffic_light_style_with_percent.pdf",
    plot = p,
    width = 10,
    height = 6,
    units = "in"
)





