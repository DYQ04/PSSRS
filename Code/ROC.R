# overall
#加载必要的库
library(randomForestSRC)
library(survivalROC)
library(ggplot2)
library(readxl)
df <- read_excel("C:/Users/86151/Desktop/df1.xlsx")
df<-as.data.frame(df)

# 设置随机种子
seed <- 712
set.seed(seed)

# 确保数据列的数据类型正确
df$OS <- as.integer(df$OS)  # 生存状态
df$OS.time <- as.numeric(df$OS.time)  # 生存时间
df$Age <- as.numeric(df$Age)  # 年龄，假设需要的变量

# 计算数据框的总行数
total_rows <- nrow(df)

# 随机划分训练集和验证集
train_index <- sample(1:total_rows, size = floor(0.7 * total_rows))  # 70% 用作训练集
test_index <- setdiff(1:total_rows, train_index)  # 剩下的30%作为验证集

# 创建训练集和验证集数据框
trainset <- df[train_index, ]  # 提取训练集
testset <- df[test_index, ]    # 提取验证集

# TCGA作为训练集
est_data <- df  # 使用整个数据集作为训练集
pre_var <- colnames(est_data)[-c(1:3)]  # 假设前3列是时间、状态和其他非特征列

# 构建生存数据格式
est_dd <- est_data[, c('OS.time', 'OS', pre_var)]

# 设置随机森林模型参数
rf_nodesize <- 5  
fit <- rfsrc(Surv(OS.time, OS) ~ Smoking_Status + Age+PT, data = est_dd, 
             ntree = 1000, nodesize = rf_nodesize,  
             splitrule = 'logrank', 
             importance = TRUE, 
             proximity = TRUE, 
             forest = TRUE, 
             seed = seed)

# 预测生存概率
predicted_probs <- predict(fit, newdata = df)$predicted

# 计算总集的ROC曲线
roc_1yr <- survivalROC(Stime = df$OS.time, status = df$OS, 
                       marker = predicted_probs, predict.time = 1, 
                       method = "NNE", lambda = 0.1)
roc_3yr <- survivalROC(Stime = df$OS.time, status = df$OS, 
                       marker = predicted_probs, predict.time = 3, 
                       method = "NNE", lambda = 0.1)
roc_5yr <- survivalROC(Stime = df$OS.time, status = df$OS, 
                       marker = predicted_probs, predict.time = 5, 
                       method = "NNE", lambda = 0.1)

# 准备ROC数据
roc_data <- data.frame(
  FP = c(roc_1yr$FP, roc_3yr$FP, roc_5yr$FP),
  TP = c(roc_1yr$TP, roc_3yr$TP, roc_5yr$TP),
  Time = factor(rep(c("1 year", "3 years", "5 years"), each = length(roc_1yr$FP)))
)

# 计算AUC
auc_1yr <- round(roc_1yr$AUC, 3)
auc_3yr <- round(roc_3yr$AUC, 3)
auc_5yr <- round(roc_5yr$AUC, 3)

# 对ROC数据进行抽样以减少点的密集度
roc_data_sampled <- roc_data[seq(1, nrow(roc_data), by = 30), ]

# 绘制ROC曲线
p1<-ggplot(roc_data_sampled, aes(x = FP, y = TP, color = Time)) +
  geom_step(size = 1) +  # 使用geom_step生成90度折点的阶梯曲线
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray") +  # 添加对角线参考线
  labs(x = "1 - Specificity (FPR)", y = "Sensitivity (TPR)", 
       title = "ROC Curves for 1, 3, and 5 Year Survival ") +  # 添加标签和标题
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        panel.border = element_rect(color = "black", fill = NA, size = 1)) +  # 添加边框
  scale_color_manual(values = c("#337AB7", "#e6b707", "#DD6E57")) +  # 自定义曲线颜色
  annotate("text", x = 0.4, y = 0.25, label = paste("AUC at 1 year =", auc_1yr), color = "#337AB7", size = 5, hjust = 0) +
  annotate("text", x = 0.4, y = 0.2, label = paste("AUC at 3 years =", auc_3yr), color = "#e6b707", size = 5, hjust = 0) +
  annotate("text", x = 0.4, y = 0.15, label = paste("AUC at 5 years =", auc_5yr), color = "#DD6E57", size = 5, hjust = 0)
p1

#_____________________________________train
# 加载必要的库
library(randomForestSRC)
library(survivalROC)
library(ggplot2)

# 设置随机种子
seed <- 712
set.seed(seed)

# 确保数据列的数据类型正确
df$OS <- as.integer(df$OS)  # 生存状态
df$OS.time <- as.numeric(df$OS.time)  # 生存时间
df$Age <- as.numeric(df$Age)  # 年龄，假设需要的变量

# 计算数据框的总行数
total_rows <- nrow(df)

# 随机划分训练集和验证集
train_index <- sample(1:total_rows, size = floor(0.7 * total_rows))  # 70% 用作训练集
test_index <- setdiff(1:total_rows, train_index)  # 剩下的30%作为验证集

# 创建训练集和验证集数据框
trainset <- df[train_index, ]  # 提取训练集
testset <- df[test_index, ]    # 提取验证集

# TCGA作为训练集
est_data <- trainset  # 使用训练集作为模型训练的数据
pre_var <- colnames(est_data)[-c(1:3)]  # 假设前3列是时间、状态和其他非特征列

# 构建生存数据格式
est_dd <- est_data[, c('OS.time', 'OS', pre_var)]

# 设置随机森林模型参数
rf_nodesize <- 5  
fit <- rfsrc(Surv(OS.time, OS) ~ ., data = est_dd, 
             ntree = 1000, nodesize = rf_nodesize,  
             splitrule = 'logrank', 
             importance = TRUE, 
             proximity = TRUE, 
             forest = TRUE, 
             seed = seed)

# 预测生存概率
predicted_probs_train <- predict(fit, newdata = trainset)$predicted

# 计算训练集的ROC曲线
roc_1yr_train <- survivalROC(Stime = trainset$OS.time, status = trainset$OS, 
                             marker = predicted_probs_train, predict.time = 1, 
                             method = "NNE", lambda = 0.1)
roc_3yr_train <- survivalROC(Stime = trainset$OS.time, status = trainset$OS, 
                             marker = predicted_probs_train, predict.time = 3, 
                             method = "NNE", lambda = 0.1)
roc_5yr_train <- survivalROC(Stime = trainset$OS.time, status = trainset$OS, 
                             marker = predicted_probs_train, predict.time = 5, 
                             method = "NNE", lambda = 0.1)

# 准备ROC数据
roc_data_train <- data.frame(
  FP = c(roc_1yr_train$FP, roc_3yr_train$FP, roc_5yr_train$FP),
  TP = c(roc_1yr_train$TP, roc_3yr_train$TP, roc_5yr_train$TP),
  Time = factor(rep(c("1 year", "3 years", "5 years"), each = length(roc_1yr_train$FP)))
)

# 计算AUC
auc_1yr_train <- round(roc_1yr_train$AUC, 3)
auc_3yr_train <- round(roc_3yr_train$AUC, 3)
auc_5yr_train <- round(roc_5yr_train$AUC, 3)

# 对ROC数据进行抽样以减少点的密集度
roc_data_sampled_train <- roc_data_train[seq(1, nrow(roc_data_train), by = 30), ]
roc_data_sampled_train
# 绘制训练集的ROC曲线
p2<-ggplot(roc_data_sampled_train, aes(x = FP, y = TP, color = Time)) +
  geom_step(size = 1) +  # 使用geom_step生成90度折点的阶梯曲线
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray") +  # 添加对角线参考线
  labs(x = "1 - Specificity (FPR)", y = "Sensitivity (TPR)", 
       title = "ROC Curves for 1, 3, and 5 Year Survival (Training Dataset)") +  # 添加标签和标题
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        panel.border = element_rect(color = "black", fill = NA, size = 1)) +  # 添加边框
  scale_color_manual(values = c("#337AB7", "#e6b707", "#DD6E57")) +  # 自定义曲线颜色
  annotate("text", x = 0.4, y = 0.25, label = paste("AUC at 1 year =", auc_1yr_train), color = "#337AB7", size = 5, hjust = 0) +
  annotate("text", x = 0.4, y = 0.2, label = paste("AUC at 3 years =", auc_3yr_train), color = "#A7CFE4", size = 5, hjust = 0) +
  annotate("text", x = 0.4, y = 0.15, label = paste("AUC at 5 years =", auc_5yr_train), color = "#DD6E57", size = 5, hjust = 0)
p2

#____________________________test
# 加载必要的库
library(randomForestSRC)
library(survivalROC)
library(ggplot2)

# 设置随机种子
seed <- 712
set.seed(seed)

# 确保数据列的数据类型正确
df$OS <- as.integer(df$OS)  # 生存状态
df$OS.time <- as.numeric(df$OS.time)  # 生存时间


# 计算数据框的总行数
total_rows <- nrow(df)

# 随机划分训练集和验证集
train_index <- sample(1:total_rows, size = floor(0.7 * total_rows))  # 70% 用作训练集
test_index <- setdiff(1:total_rows, train_index)  # 剩下的30%作为验证集

# 创建训练集和验证集数据框
trainset <- df[train_index, ]  # 提取训练集
testset <- df[test_index, ]    # 提取验证集

# TCGA作为训练集
est_data <- trainset  # 使用训练集作为模型训练的数据
pre_var <- colnames(est_data)[-c(1:3)]  # 假设前3列是时间、状态和其他非特征列

# 构建生存数据格式
est_dd <- est_data[, c('OS.time', 'OS', pre_var)]

# 设置随机森林模型参数
rf_nodesize <- 5  
fit <- rfsrc(Surv(OS.time, OS) ~ ., data = est_dd, 
             ntree = 1000, nodesize = rf_nodesize,  
             splitrule = 'logrank', 
             importance = TRUE, 
             proximity = TRUE, 
             forest = TRUE, 
             seed = seed)

# 预测生存概率
predicted_probs_test <- predict(fit, newdata = testset)$predicted

# 计算验证集的ROC曲线
roc_1yr_test <- survivalROC(Stime = testset$OS.time, status = testset$OS, 
                            marker = predicted_probs_test, predict.time = 1, 
                            method = "NNE", lambda = 0.1)
roc_3yr_test <- survivalROC(Stime = testset$OS.time, status = testset$OS, 
                            marker = predicted_probs_test, predict.time = 3, 
                            method = "NNE", lambda = 0.1)
roc_5yr_test <- survivalROC(Stime = testset$OS.time, status = testset$OS, 
                            marker = predicted_probs_test, predict.time = 5, 
                            method = "NNE", lambda = 0.1)

# 准备ROC数据
roc_data_test <- data.frame(
  FP = c(roc_1yr_test$FP, roc_3yr_test$FP, roc_5yr_test$FP),
  TP = c(roc_1yr_test$TP, roc_3yr_test$TP, roc_5yr_test$TP),
  Time = factor(rep(c("1 year", "3 years", "5 years"), each = length(roc_1yr_test$FP)))
)

# 计算AUC
auc_1yr_test <- round(roc_1yr_test$AUC, 3)
auc_3yr_test <- round(roc_3yr_test$AUC, 3)
auc_5yr_test <- round(roc_5yr_test$AUC, 3)

# 对ROC数据进行抽样以减少点的密集度
roc_data_sampled_test <- roc_data_test[seq(1, nrow(roc_data_test), by = 5), ]

# 绘制验证集的ROC曲线
p3<-ggplot(roc_data_sampled_test, aes(x = FP, y = TP, color = Time)) +
  geom_step(size = 1) +  # 使用geom_step生成90度折点的阶梯曲线
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "gray") +  # 添加对角线参考线
  labs(x = "1 - Specificity (FPR)", y = "Sensitivity (TPR)", 
       title = "ROC Curves for 1, 3, and 5 Year Survival (Test Dataset)") +  # 添加标签和标题
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5),
        panel.border = element_rect(color = "black", fill = NA, size = 1)) +  # 添加边框
  scale_color_manual(values = c("#337AB7", "#A7CFE4", "#DD6E57")) +  # 自定义曲线颜色
  annotate("text", x = 0.4, y = 0.25, label = paste("AUC at 1 year =", auc_1yr_test), color = "#337AB7", size = 5, hjust = 0) +
  annotate("text", x = 0.4, y = 0.2, label = paste("AUC at 3 years =", auc_3yr_test), color = "#A7CFE4", size = 5, hjust = 0) +
  annotate("text", x = 0.4, y = 0.15, label = paste("AUC at 5 years =", auc_5yr_test), color = "#DD6E57", size = 5, hjust = 0)

p3












