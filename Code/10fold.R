library(randomForestSRC)
library(pROC)
library(ggplot2)
library(caret)
library(survivalROC)
library(ggplot2)
library(timeROC)
# 构建 RF 模型
seed<-712
rf_nodesize<-5
set.seed(712)
df$ID<-NULL
X33<-df
fit <- rfsrc(Surv(OS.time, OS) ~ ., data =X33,
             ntree = 1000, nodesize = rf_nodesize,
             splitrule = 'logrank',
             importance = T,
             proximity = T,
             forest = T,
             seed = seed)
library(caret)
# 5 折交叉验证
cv_folds <- createFolds(X33$OS, k = 5)

auc_values <- numeric(5)
accuracy <- numeric(5)

# 初始化一个空的 ROC 对象列表
roc_list <- list()

# 设置颜色
bioCol <- rainbow(ncol(X33) - 3, 0.4)

# 进行5折交叉验证
for (i in 1:5) {
  # 提取当前 fold 的训练集和测试集索引
  train_idx <- unlist(cv_folds[-i])
  test_idx <- unlist(cv_folds[i])
  test_data <- X33[test_idx, ]
  
  # 在训练集上训练随机森林模型
  cv_model <- rfsrc(Surv(OS.time, OS) ~ ., data = X33[train_idx, ],
                    ntree = 1000, nodesize = rf_nodesize,
                    splitrule = 'logrank',
                    importance = T,
                    proximity = T,
                    forest = T,
                    seed = seed)
  
  # 使用训练好的模型对测试集进行预测
  Risk<- cbind(test_data[, 1:2], RS  = predict(cv_model, newdata = test_data)$predicted)
  # 计算当前 fold 的 ROC 曲线
  ROC_rt <- timeROC(T=test_data$OS.time,
    delta=test_data$OS,marker=Risk$RS,
    cause=1,weighting="marginal",
    times=quantile(test_data$OS.time,probs=seq(0.1,0.9,0.1)),
    iid=TRUE)
  # 将当前 fold 的 ROC 对象存储在列表中
  roc_list[[i]] <- ROC_rt
  print(ROC_rt)
 
}

ROC_rt

# 计算平均 ROC 曲线
mean_fpr <- seq(0, 1, length.out = 101)
mean_tpr <- numeric(101)
upper_tpr <- numeric(101)
lower_tpr <- numeric(101)
aucs <- numeric(5)
for (i in 1:101) {
  tprs <- numeric(5)
  for (j in 1:5) {
    tprs[j] <- approx(roc_list[[j]]$FP[, 2], roc_list[[j]]$TP[, 2], 
                      xout = mean_fpr[i])$y
    aucs[j] <- roc_list[[j]]$AUC[2]
  }
  mean_tpr[i] <- mean(tprs)
  upper_tpr[i] <- mean(tprs) + sd(tprs)
  lower_tpr[i] <- mean(tprs) - sd(tprs)
}
mean_auc <- mean(aucs)
sd_auc <- sd(aucs)

# 定义更加亮丽的颜色
fold_colors <- c( "#F6C63C","#EDA143", "#D96558","#B43970", "#692F7C")

# 绘制所有 ROC 曲线
pdf(file = "五折交叉验证-广泛期.pdf", width = 12, height = 8)
dev.new()
# 绘制第一个 fold 的 ROC 曲线
plot(roc_list[[1]]$FP[, 2], roc_list[[1]]$TP[, 2], 
     type = "l", col = fold_colors[1], lwd = 2,
     main = "Five-fold", xlab = "1-Specificity", ylab = "Sensitivity")

# 在同一张图上绘制其他 fold 的 ROC 曲线
aucText <- paste0("Fold 1 (AUC = ", sprintf("%.3f", roc_list[[1]]$AUC[2]), ")")
for (i in 2:5) {
  lines(roc_list[[i]]$FP[, 2], roc_list[[i]]$TP[, 2], col = fold_colors[i], lwd = 2)
  aucText <- c(aucText, paste0("Fold ", i, " (AUC = ", sprintf("%.3f", roc_list[[i]]$AUC[2]), ")"))
}

# 绘制平均 ROC 曲线及其上下界
polygon(c(mean_fpr, rev(mean_fpr)), c(upper_tpr, rev(lower_tpr)), 
        col = rgb(0.5, 0.5, 0.5, alpha = 0.3), border = NA)
lines(mean_fpr, mean_tpr, col = "#282A62", lwd = 2)
aucText <- c(aucText, paste0("Mean (AUC = ", sprintf("%.3f", mean_auc), " ± ", sprintf("%.3f", sd_auc), ")"))

# 绘制 AUC 为 0.5 的参考线
abline(0, 1, col = "#BD4146", lty = 2, lwd = 2)

# 添加图例
legend("bottomright", aucText, lwd = 2, bty = "n", 
       col = c(fold_colors, "#282A62", "#BD4146", NA))
dev.off()

