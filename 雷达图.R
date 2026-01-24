rm(list = ls())
setwd("C:/Users/啦啦啦/Desktop/全球数据2025/全球因子贡献雷达图")

# 加载必要的包
library(tidyverse)
library(readxl)
library(patchwork)
library(extrafont)

# 读入数据
data <- read_excel("雷达图.xlsx")

# 设置分组颜色
group_colors <- c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3")
names(group_colors) <- c("BR", "BP", "FR", "FP")

# 设置变量颜色（7个变量7个颜色）
variable_colors <- c("#E41A1C", "#053061", "#92C5DE", "#4393C3", 
                     "#1A5276", "#B0D4FF", "#4973C1")
names(variable_colors) <- c("Temperature", "Rain", "Soil_physical", "Soil_chemical", 
                            "Nitrogen", "Wind", "Space")

# 定义雷达图绘制函数
create_radar_plot <- function(data, value_col, group_name, group_color) {
  # 数据处理
  n <- nrow(data)
  angles <- (0:(n-1))/n*2*pi
  
  plot_data <- data %>%
    mutate(angle = angles,
           x = sin(angle) * !!sym(value_col),
           y = cos(angle) * !!sym(value_col),
           variable_color = variable_colors[Category])  # 为每个变量分配颜色
  
  # 闭合多边形（只用于连线）
  df_line <- rbind(plot_data, plot_data[1,])
  
  # 刻度环（多边形）- 改为15, 30, 45
  max_value <- 45  # 设置最大值为45
  radii <- c(15, 30, 45)  # 刻度间隔改为15, 30, 45
  
  ring_polygons <- lapply(radii, function(r){
    x <- sin(angles) * r
    y <- cos(angles) * r
    data.frame(
      x = c(x, x[1]),
      y = c(y, y[1]),
      r = r
    )
  }) %>% bind_rows(.id = "ring")
  
  # 刻度线
  df_segments <- plot_data %>% 
    mutate(xend = sin(angle)*max_value,
           yend = cos(angle)*max_value)
  
  # 坐标轴数字标签位置
  axis_labels <- data.frame(
    x = radii,
    y = 0,
    label = radii
  )
  
  # 绘图 - 只连线，不做颜色填充，去掉变量标签
  ggplot() +
    # 多边形刻度环
    geom_polygon(data = ring_polygons, aes(x, y, group = ring),
                 color = "grey70", fill = NA, linetype = "solid", size = 0.5) +
    # 直线刻度
    geom_segment(data = df_segments,
                 aes(x = 0, y = 0, xend = xend, yend = yend),
                 color = "grey70", size = 0.3) +
    # 连线（使用gray70颜色）
    geom_path(data = df_line, aes(x, y), 
              color = "gray70", size = 1) +
    # 数据点（使用变量特定颜色）
    geom_point(data = plot_data, aes(x, y, color = variable_color), 
               size = 4, show.legend = FALSE) +
    # 坐标轴数字
    geom_text(data = axis_labels, aes(x = x, y = y, label = label),
              color = "grey50", size = 3.5, vjust = -0.5,
              fontface = "bold") +
    # 设置颜色标尺
    scale_color_identity() +
    coord_equal() +
    ylim(-max_value * 1.2, max_value * 1.2) +
    xlim(-max_value * 1.2, max_value * 1.2) +
    theme_void() +
    ggtitle(group_name) +
    theme(plot.title = element_text(hjust = 0.5, size = 14, face = "bold", 
                                    color = group_color))
}

# 为每个分组创建雷达图
plots <- list()

for (group in c("BR", "BP", "FR", "FP")) {
  plots[[group]] <- create_radar_plot(data, group, group, group_colors[group])
}

# 组合四个图形
combined_plot <- plots$BR + plots$BP + plots$FR + plots$FP +
  plot_layout(nrow = 2) +
  plot_annotation(
    title = "环境因素贡献度分析",
    subtitle = "刻度间隔: 15, 30, 45",
    theme = theme(
      plot.title = element_text(hjust = 0.5, size = 18, face = "bold"),
      plot.subtitle = element_text(hjust = 0.5, size = 12, color = "gray40")
    )
  )

# 显示图形
print(combined_plot)

# 保存图形
ggsave("radar_15_30_45.png", combined_plot, 
       width = 14, height = 12, dpi = 300, bg = "white")