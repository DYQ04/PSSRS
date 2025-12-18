#构建 RF 模型
library(randomForestSRC)
library(survival)

library(timeROC)

set.seed(123)
zz<-df
df$ID<-NULL
rf_nodesize<-5
seed<-712
fit <- rfsrc(Surv(OS.time, OS) ~ ., data = zz,
             ntree = 1000, nodesize = 5,
             splitrule = 'logrank',
             importance = T,
             proximity = T,
             forest = T,
             seed = 712)
library(caret)

# 10 折交叉验证
cv_folds <- createFolds(zz$OS, k = 10)

auc_values <- numeric(10)
accuracy <- numeric(10)

# 初始化一个空的 ROC 对象列表
roc_list <- list()

# 设置颜色
bioCol <- rainbow(ncol(zz) - 3, 0.4)

# 进行10折交叉验证
for (i in 1:10) {
  # 提取当前 fold 的训练集和测试集索引
  train_idx <- unlist(cv_folds[-i])
  test_idx <- unlist(cv_folds[i])
  test_data <- zz[test_idx, ]
  
  # 在训练集上训练随机森林模型
  cv_model <- rfsrc(Surv(OS.time, OS) ~ ., data = zz[train_idx, ],
                    ntree = 4000, nodesize = rf_nodesize,
                    splitrule = 'logrank',
                    importance = T,
                    proximity = T,
                    forest = T,
                    seed = seed)
  
  # 使用训练好的模型对测试集进行预测
  Risk<- cbind(test_data[, 1:2], RS  = predict(cv_model, newdata = test_data)$predicted)
  # 计算当前 fold 的 ROC 曲线
  ROC_rt <- timeROC(test_data$OS.time, test_data$OS,  Risk$RS, 
                    cause = 1, weighting = 'marginal', times = 1, ROC = TRUE)
  
  # 将当前 fold 的 ROC 对象存储在列表中
  roc_list[[i]] <- ROC_rt
}

# 计算平均 ROC 曲线
mean_fpr <- seq(0, 1, length.out = 101)
mean_tpr <- numeric(101)
upper_tpr <- numeric(101)
lower_tpr <- numeric(101)
aucs <- numeric(10)
for (i in 1:101) {
  tprs <- numeric(10)
  for (j in 1:10) {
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
fold_colors <- c("#F5E4C8","#F6C63C","#ECC68C","#EDA143", "#D96558","#BD4146","#CBBBC1","#B43970", "#692F7C","#551F33")

# 绘制所有 ROC 曲线
pdf(file = "十折交叉验证.pdf", width = 12, height = 8)
dev.new()
# 绘制第一个 fold 的 ROC 曲线
plot(roc_list[[1]]$FP[, 2], roc_list[[1]]$TP[, 2], 
     type = "l", col = fold_colors[1], lwd = 2,
     main = "Ten-fold", xlab = "1-Specificity", ylab = "Sensitivity")

# 在同一张图上绘制其他 fold 的 ROC 曲线
aucText <- paste0("Fold 1 (AUC = ", sprintf("%.3f", roc_list[[1]]$AUC[2]), ")")
for (i in 2:10) {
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
       col = c(fold_colors, "#282A62", "#BD4146", NA),cex = 0.7)
dev.off()
