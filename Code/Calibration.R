library(stringr)
library(survival)
library(survminer)
library(rms)
# 导入Excel文件
df <- read_excel("C:/Users/86151/Desktop/ML/0618.xlsx", sheet = 1)
df$OS.time<-as.numeric(df$OS.time)
df<-as.data.frame(df)
df$OS.time <- floor(df$OS.time)  # 向下取整
seed<-1
rf_nodesize<-5
df$ID<-as.factor(df$ID)

# 设置随机种子
set.seed(1)

# 确保数据列的数据类型正确
df$OS <- as.integer(df$OS)
df$Age <- as.numeric(df$Age)

# 计算数据框的总行数
total_rows <- nrow(df)

# 随机划分训练集和验证集
train_index <- sample(1:total_rows, size = floor(0.7 * total_rows))  # 70% 用作训练集
test_index <- setdiff(1:total_rows, train_index)  # 剩下的30%作为验证集

# 创建训练集和验证集数据框
trainset <- df[train_index, ]  # 提取训练集
testset <- df[test_index, ]    # 提取验证集

# 数据标准化
mm <- list(trainset = trainset, testset = testset)


# TCGA作为训练集
est_data <- mm$trainset
val_data_list <- mm
pre_var <- colnames(est_data)[-c(1:3)]
est_dd <- est_data[, c('OS.time', 'OS', pre_var)]
val_dd_list <- lapply(val_data_list, function(x) { x[, c('OS.time', 'OS', pre_var)] })

df$OS.time<-df$OS.time/365
set.seed(seed)
# 重新运行模型和校准
f1 <- cph(formula = Surv(OS.time, OS) ~  Gender + Smoking_Status+FEV1_Real + FEV1_Pre + `FEV1%_Pre` + Age,
          data = df, x = TRUE, y = TRUE, surv = TRUE, time.inc = 1)

# 重新校准，u 设置为 365 代表 1 天
cal1 <- calibrate(f1, cmethod = "KM", method = "boot", u = 1, m = 50, B = 200)

# 重新运行模型和校准
f2 <- cph(formula = Surv(OS.time, OS) ~ Gender + Smoking_Status+FEV1_Real + FEV1_Pre + `FEV1%_Pre` + Age,
          data = df, x = TRUE, y = TRUE, surv = TRUE, time.inc = 3)

# 重新校准，u 设置为 365 代表 1 天
cal2 <- calibrate(f2, cmethod = "KM", method = "boot", u = 3, m = 50, B = 1000)

# 重新运行模型和校准
f3 <- cph(formula = Surv(OS.time, OS) ~  Gender + Smoking_Status+FEV1_Real + FEV1_Pre + `FEV1%_Pre` + Age,
          data = df, x = TRUE, y = TRUE, surv = TRUE, time.inc = 4)

# 重新校准，u 设置为 365 代表 1 天
cal3 <- calibrate(f3, cmethod = "KM", method = "boot", u = 4, m = 50, B = 1000)
# 将各个时间点的校准数据转换为数据框
data1 <- data.frame(
  Time = rep("1-year", nrow(cal1)),
  Predicted = cal1[,"mean.predicted"],
  Observed = cal1[,"KM"]
)

data2 <- data.frame(
  Time = rep("3-year", nrow(cal2)),
  Predicted = cal2[,"mean.predicted"],
  Observed = cal2[,"KM"]
)

data3 <- data.frame(
  Time = rep("5-year", nrow(cal3)),
  Predicted = cal3[,"mean.predicted"],
  Observed = cal3[,"KM"]
)

# 合并所有数据
all_data <- rbind(data1, data2, data3)
library(ggplot2)
library(dplyr)

# 假设我们只选择一部分数据（例如，每隔2行选一个点）
reduced_data <- all_data 

library(dplyr)
reduced_data <- all_data %>% 
  slice(seq(1, n(), by = 4))

ggplot(reduced_data, aes(x = Predicted, y = Observed)) +
  geom_abline(intercept = 0, slope = 1, linewidth = 2, linetype = 3, color = "darkgrey") +
  geom_line(aes(color = Time), linewidth = 1.4) +  # 增加线条的粗细
  scale_color_manual(values = c("#e6b707", "#2166AC", "#B2182B")) + 
  geom_point(aes(shape = Time, fill = Time),
             color = "white", size = 4.8, stroke = 1) +  # 调整点的大小
  scale_shape_manual(values = c(21, 22, 23)) +
  scale_fill_manual(values = c("#e6b707", "#2166AC", "#B2182B")) + 
  labs(title = "Calibration Curves for RSF-Predicted Survival(Whole Dataset)",
       x = "Predicted Probability",
       y = "Observed Probability",
       color = "Time") +
  xlim(0, 1) + ylim(0, 1) +  # 确保坐标轴从 (0, 0) 开始
  expand_limits(x = 0, y = 0) +  # 确保坐标轴从原点(0,0)开始
  theme_classic() + 
  coord_fixed() +
  theme(legend.title = element_text(size = 14),
        legend.text = element_text(size = 12),
        legend.key.size = unit(0.5, "cm"),  # Smaller legend key
        panel.grid.major = element_line(color = "grey", size = 0.5),  # 控制主网格线
        panel.grid.minor = element_line(color = "lightgrey", size = 0.25),  # 控制次网格线
        panel.grid.major.x = element_line(size = 0.5),  # 控制X轴的网格线
        panel.grid.major.y = element_line(size = 0.5),  # 控制Y轴的网格线
        panel.border = element_rect(color = "black", fill = NA, size = 1),
        plot.title = element_text(hjust = 0.5, size = 11))  # 为四周添加黑色边框


