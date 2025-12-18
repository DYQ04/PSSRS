# 加载必要库
library(ggplot2)
library(dplyr)

# 数据处理



# 排序：p值从小到大，让显著的在图上方
HR_data <- HR_data %>%
  arrange(p) %>%
  mutate(variable = factor(variable, levels = rev(variable)))  # 注意这里用rev

# 绘图
ggplot(HR_data, aes(y = variable)) +
  
  # HR的置信区间
  geom_errorbarh(aes(xmin = Lower, xmax = Upper), height = 0.2, color = "steelblue") +
  
  # HR的点
  geom_point(aes(x = HR), size = 3, color = "steelblue") +
  
  # p值点，使用渐变红色表示显著性
  geom_point(aes(x = -log10(p), color = -log10(p)), shape = 16, size = 3) +
  
  # 添加 p = 0.05 阈值线（对应 -log10(p) ≈ 1.3010）
  geom_vline(xintercept = 0.69897, linetype = "dashed", color = "#BD4146") +
  annotate("text", x = 1.35, y = 1, label = "p = 0.2", hjust = 0, color = "#BD4146", size = 4) +
  
  # 添加 HR = 1 的线（无风险中性线）
  geom_vline(xintercept = 1, linetype = "dashed", color = "steelblue", alpha = 0.5) +
  
  # 设置主轴和副轴
  scale_x_continuous(
    name = "Hazard Ratio (HR)",
    sec.axis = sec_axis(~ ., name = "-log10(p-value)")
  ) +
  
  # 红色渐变色条（根据-log10(p)显著性）
  scale_color_gradientn(colors = c("lightpink", "#BD4146", "darkred")) +
  
  # 图形主题和格式美化
  theme_minimal(base_size = 14) +
  labs(y = NULL, title = "Univariate Cox Regression Results") +
  theme(
    panel.border = element_rect(color = "black", fill = NA, size = 1),
    axis.title.x = element_text(color = "steelblue", size = 12),
    axis.title.x.top = element_text(color = "#BD4146", size = 12),
    plot.title = element_text(hjust = 0.5)
  )


library(writexl)
library(readxl)

file_path <- "C:/Users/86151/Desktop/ML/Plot/Cox_YES/HR_data_mul.xlsx"# 导出
write_xlsx(HR_data, path = file_path)

# 导入
HR_data <- read_xlsx(file_path)

HR_data$p<-as.numeric(HR_data$p)
HR_data$HR<-as.numeric(HR_data$HR)
HR_data$Lower<-as.numeric(HR_data$Lower)
HR_data$Upper<-as.numeric(HR_data$Upper)
