# ==============================
# 1. 全局基础配置（统一路径/包加载，不影响统计结果）
# ==============================
# 固定工作路径
setwd("D:/03 iMeta/Editorial/data")

# 批量安装加载所有必需包
load_or_install <- function(pkg) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg, dependencies = TRUE)
    library(pkg, character.only = TRUE)
  }
}
required_packages <- c("ggplot2", "reshape2", "scales", "showtext", "coin", "survival")
invisible(lapply(required_packages, load_or_install))

# 字体配置
if (file.exists("C:/Windows/Fonts/Arial.ttf")) {
  font_add("system_font", "C:/Windows/Fonts/Arial.ttf")
} else if (file.exists("/Library/Fonts/Arial.ttf")) {
  font_add("system_font", "/Library/Fonts/Arial.ttf")
} else {
  font_add("system_font", system.file("fonts", "DejaVuSans.ttf", package = "showtext"))
  message("未找到Arial字体，已使用内置DejaVuSans字体替代")
}
showtext_auto()


# ==============================
# 2. Figure 1C：平台年度浏览量柱状图
# ==============================
# 数据读取与预处理
df_1C <- read.table(
  "Figure 1C.txt", 
  header = TRUE, 
  sep = '\t', 
  stringsAsFactors = FALSE,
  check.names = FALSE
)
colnames(df_1C) <- gsub(" ", "", colnames(df_1C))
original_order_1C <- df_1C$Platform  
df_1C$Platform <- factor(df_1C$Platform, levels = original_order_1C)

# 长格式转换
df_long_1C <- melt(
  df_1C, 
  id.vars = "Platform",
  measure.vars = c("2024", "2025"),
  variable.name = "Year",
  value.name = "Value"
)
df_long_1C$Year <- factor(df_long_1C$Year, levels = c("2024", "2025"))
df_long_1C$Platform_Year <- paste(df_long_1C$Platform, df_long_1C$Year, sep = "_")

# 绘图
platform_colors <- c(
  "WeChat_2024" = "#bcafd5", "WeChat_2025" = "#644e9a",
  "X_2024" = "#b8f4c0", "X_2025" = "#77c284",
  "Bilibili_2024" = "#f4c3bd", "Bilibili_2025" = "#da8273",
  "YouTube_2024" = "#f2e5a5", "YouTube_2025" = "#c0b779"
)
p_1C <- ggplot(df_long_1C, aes(x = Platform, y = Value, fill = Platform_Year)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.7) +
  scale_fill_manual(values = platform_colors) +
  labs(x = "Platform", y = "iMeta article views", fill = "Year") +
  ylim(0, max(df_long_1C$Value) * 1.1) +
  theme_bw() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 14),
    axis.text.x = element_text(angle = 0, hjust = 0.5, size = 11),
    legend.position = "top",
    text = element_text(family = "sans")
  )

# 显示并保存（命名为"Figure 1C.pdf"）
print(p_1C)
ggsave("Figure 1C.pdf", p_1C, width = 10, height = 6, dpi = 300)


# ==============================
# 3. Figure 1D：引用趋势双轴图
# ==============================
# 数据读取与预处理
df_1D <- read.table(
  "Figure 1D.txt", 
  header = TRUE, 
  sep = "\t", 
  stringsAsFactors = FALSE,
  na.strings = ""
)
df_1D$Date <- as.Date(df_1D$Date)

# 绘图参数
yaxis_max <- 200
citations_max <- max(df_1D$Citations, na.rm = TRUE)
scaleFactor <- citations_max / yaxis_max

# 绘图
p_1D <- ggplot(df_1D, aes(x = Date)) +
  # 上升趋势线（累计引用）
  geom_smooth(aes(
    y = Citations / citations_max * yaxis_max,
    color = "Cumulative Citations", fill = "Cumulative Citations", linetype = "Cumulative Citations"
  ), method = "loess", se = TRUE, size = 1.2, alpha = 0.3) +
  # 下降趋势线（百次引用耗时）
  geom_smooth(aes(
    y = Days,
    color = "Days per 100 Citations", fill = "Days per 100 Citations", linetype = "Days per 100 Citations"
  ), method = "loess", se = TRUE, size = 1.2, alpha = 0.3, na.rm = TRUE) +
  # 样式配置
  scale_color_manual(
    name = "Metric",
    values = c("Days per 100 Citations" = "#6e5ba5", "Cumulative Citations" = "#3861ad"),
    limits = c("Days per 100 Citations", "Cumulative Citations")
  ) +
  scale_fill_manual(
    name = "Metric",
    values = c("Days per 100 Citations" = "#6e5ba5", "Cumulative Citations" = "#3861ad"),
    limits = c("Days per 100 Citations", "Cumulative Citations")
  ) +
  scale_linetype_manual(
    name = "Metric",
    values = c("Days per 100 Citations" = "solid", "Cumulative Citations" = "dashed"),
    limits = c("Days per 100 Citations", "Cumulative Citations")
  ) +
  # 双Y轴
  scale_y_continuous(
    "Days per 100 Citations", labels = comma, limits = c(0, yaxis_max),
    sec.axis = sec_axis(~ . * scaleFactor, "Cumulative Citations", labels = comma)
  ) +
  scale_x_date(date_labels = "%Y-%m", date_breaks = "3 months", expand = c(0, 0)) +
  theme_bw(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.minor = element_blank(),
    # 左上图例框
    legend.position = c(0.05, 0.95),
    legend.justification = c(0, 1),
    legend.direction = "vertical",
    legend.title = element_text(size = 11, face = "bold"),
    legend.text = element_text(size = 10),
    legend.key.width = unit(2, "cm"),
    legend.background = element_rect(fill = "white"),
    legend.box.background = element_rect(color = "gray70", linewidth = 0.8),
    legend.margin = margin(8, 8, 8, 8)
  ) +
  guides(color = guide_legend(override.aes = list(alpha = 1)), fill = "none", linetype = "none")

# 显示并保存（命名为"Figure 1D.pdf"）
print(p_1D)
ggsave("Figure 1D.pdf", p_1D, width = 10, height = 6, dpi = 300)


# ==============================
# 4. Figure 1E：View-Citation散点图
# ==============================
# 数据读取与预处理
df_1E <- read.table(
  "Figure 1E.txt", 
  header = TRUE, 
  sep = '\t', 
  stringsAsFactors = FALSE,
  check.names = FALSE,
  na.strings = c("", "NA", "N/A")
)
df_1E$View <- as.numeric(gsub(",", "", df_1E$View))
df_1E$Citation <- as.numeric(gsub(",", "", df_1E$Citation))
df_clean_1E <- na.omit(df_1E[, c("View", "Citation")])
if (nrow(df_clean_1E) < 3) stop("有效样本量仅", nrow(df_clean_1E), "个，至少需要3个样本进行相关性分析！")
message(paste0("数据清理完成，有效样本量：", nrow(df_clean_1E), "个"))

# 统计分析
spearman_test_result_1E <- spearman_test(Citation ~ View, data = df_clean_1E)
z_stat_1E <- as.numeric(statistic(spearman_test_result_1E)) 
n_1E <- nrow(df_clean_1E)
rho_estimate_1E <- round(z_stat_1E / sqrt(n_1E - 1), 3)  
p_value_1E <- round(as.numeric(pvalue(spearman_test_result_1E)), 7) 
# 线性回归与R²计算
lm_model_1E <- lm(Citation ~ View, data = df_clean_1E)
r_squared_1E <- round(summary(lm_model_1E)$r.squared, 3)  

# 绘图
p_1E <- ggplot(df_clean_1E, aes(x = View, y = Citation)) +
  geom_point(color = "#6e5ba5", size = 5, alpha = 0.7, shape = 16) +
  geom_smooth(
    method = "lm", se = TRUE, color = "#3861ad",
    fill = "#3861ad", alpha = 0.2, linewidth = 0.8
  ) +
  # 统计标注
  annotate(
    "text",
    x = min(df_clean_1E$View) + (max(df_clean_1E$View) - min(df_clean_1E$View)) * 0.05,
    y = max(df_clean_1E$Citation) - (max(df_clean_1E$Citation) - min(df_clean_1E$Citation)) * 0.05,
    label = paste("p =", format(p_value_1E, scientific = TRUE, digits = 3), "\nR² =", r_squared_1E),
    hjust = 0, vjust = 1, size = 4.5, family = "system_font"
  ) +
  labs(x = "View", y = "Citation") +
  theme_bw(base_size = 12) +
  theme(
    text = element_text(family = "system_font", color = "#333333"),
    axis.title.x = element_text(size = 12, face = "bold", margin = margin(t = 5)),
    axis.title.y = element_text(size = 12, face = "bold", margin = margin(r = 5)),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "none"
  )

# 显示并保存（命名为"Figure 1E.pdf"）
print(p_1E)
ggsave(
  "Figure 1E.pdf", 
  p_1E,
  width = 6, 
  height = 5,
  device = "pdf",
  dpi = 300,
  bg = "white",
  useDingbats = FALSE
)
message("Figure 1E已保存，Spearman rho = ", rho_estimate_1E, ", P值 = ", p_value_1E, ", R² = ", r_squared_1E)


# ==============================
# 5. Figure 1F：Ratio-Years散点图
# ==============================
# 数据读取与预处理
df_1F <- read.table(
  "Figure 1F.txt", 
  header = TRUE, 
  sep = '\t', 
  stringsAsFactors = FALSE,
  check.names = FALSE,
  na.strings = c("", "NA", "N/A")
)
df_1F$Ratio <- as.numeric(gsub(",", "", df_1F$Ratio))
df_1F$Years <- as.numeric(gsub(",", "", df_1F$Years))
df_clean_1F <- na.omit(df_1F[, c("Ratio", "Years")])
if (nrow(df_clean_1F) < 3) stop("有效样本量仅", nrow(df_clean_1F), "个，至少需要3个样本进行相关性分析！")
message(paste0("数据清理完成，有效样本量：", nrow(df_clean_1F), "个"))

# 统计分析
spearman_test_result_1F <- spearman_test(Years ~ Ratio, data = df_clean_1F)
z_stat_1F <- as.numeric(statistic(spearman_test_result_1F))  
n_1F <- nrow(df_clean_1F)
rho_estimate_1F <- round(z_stat_1F / sqrt(n_1F - 1), 3) 
p_value_1F <- round(as.numeric(pvalue(spearman_test_result_1F)), 3) 
# 线性回归与R²计算
lm_model_1F <- lm(Years ~ Ratio, data = df_clean_1F)
r_squared_1F <- round(summary(lm_model_1F)$r.squared, 3)  

# 绘图
p_1F <- ggplot(df_clean_1F, aes(x = Ratio, y = Years)) +
  geom_point(color = "#6e5ba5", size = 5, alpha = 0.7, shape = 16) +
  geom_smooth(
    method = "lm", se = TRUE, color = "#3861ad",
    fill = "#3861ad", alpha = 0.2, linewidth = 0.8
  ) +
  # 统计标注
  annotate(
    "text",
    x = min(df_clean_1F$Ratio) + (max(df_clean_1F$Ratio) - min(df_clean_1F$Ratio)) * 0.05,
    y = max(df_clean_1F$Years) - (max(df_clean_1F$Years) - min(df_clean_1F$Years)) * 0.05,
    label = paste("p =", format(p_value_1F, scientific = TRUE, digits = 3), "\nR² =", r_squared_1F),
    hjust = 0, vjust = 1, size = 4.5, family = "system_font"
  ) +
  labs(x = "Ratio", y = "Years") +
  theme_bw(base_size = 12) +
  theme(
    text = element_text(family = "system_font", color = "#333333"),
    axis.title.x = element_text(size = 12, face = "bold", margin = margin(t = 5)),
    axis.title.y = element_text(size = 12, face = "bold", margin = margin(r = 5)),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "none"
  )

# 显示并保存（命名为"Figure 1F.pdf"）
print(p_1F)
ggsave(
  "Figure 1F.pdf", 
  p_1F,
  width = 6, 
  height = 5,
  device = "pdf",
  dpi = 300,
  bg = "white",
  useDingbats = FALSE
)
message("Figure 1F已保存，Spearman rho = ", rho_estimate_1F, ", P值 = ", p_value_1F, ", R² = ", r_squared_1F)


# ==============================
# 6. Graphical Abstract：Download-Citation散点图
# ==============================
# 数据读取与预处理
df_ga <- read.table(
  "GraphicalAbstract.txt", 
  header = TRUE, 
  sep = '\t', 
  stringsAsFactors = FALSE
)
df_ga <- na.omit(df_ga[, c("Download", "Citation")])
if(nrow(df_ga) < 2) stop("Insufficient valid samples (need ≥2)")

# 统计分析
cor_result_ga <- cor.test(
  x = df_ga$Download, 
  y = df_ga$Citation, 
  method = "spearman",
  exact = FALSE  
)
lm_model_ga <- lm(Citation ~ Download, data = df_ga)

rho_ga <- round(cor_result_ga$estimate, 3)
p_ga <- signif(cor_result_ga$p.value, 3)  
r2_ga <- round(summary(lm_model_ga)$r.squared, 3)

# 绘图
p_ga <- ggplot(df_ga, aes(x = Download, y = Citation)) +
  geom_point(
    size = 4, color = "#765eb7", alpha = 0.7,
    shape = 21, fill = adjustcolor("#765eb7", 0.3) 
  ) +
  geom_smooth(
    method = "lm", color = "#3d2b66", se = TRUE,
    fill = adjustcolor("#765eb7", 0.2), linewidth = 0.8
  ) +
  # 标题
  labs(
    title = bquote(atop(
      "Downloads vs. Citations (Spearman Correlation)",
      italic(rho) == .(rho_ga) * "," ~ 
        italic(P) == .(p_ga) * "," ~ 
        italic(R)^2 == .(r2_ga)
    )),
    x = "Downloads", y = "Citations"
  ) +
  theme_bw(base_size = 12) +
  theme(
    plot.title = element_text(hjust = 0.5, size = 12, face = "bold"),
    axis.title = element_text(size = 10, face = "bold"),
    panel.grid.minor = element_blank()
  )

# 显示并保存
print(p_ga)
ggsave(
  "Graphical Abstract.pdf", 
  p_ga, 
  width = 6, 
  height = 5, 
  dpi = 300, 
  device = "pdf"
)
message("Graphical Abstract已保存，Spearman rho = ", rho_ga, ", P值 = ", p_ga, ", R² = ", r2_ga)


# ==============================
# 7. 收尾：关闭字体渲染
# ==============================
showtext_auto(FALSE)
message("所有图表已保存完成，文件路径：", getwd())