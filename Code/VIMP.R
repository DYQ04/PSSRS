df$ID<-NULL

seed<-712
library(ggRandomForests)
rf_nodesize <- 5  
fit <- rfsrc(Surv(OS.time, OS) ~ ., data =df , 
             ntree = 1000, nodesize = 5,  
             splitrule = 'logrank', 
             importance = TRUE, 
             proximity = TRUE, 
             forest = TRUE, 
             seed = seed)


# 提取变量重要性
vimp_result <- vimp(fit)

# 提取重要性值并转换为数据框
vimp_df <- data.frame(Variable = names(vimp_result$importance), Importance = vimp_result$importance)
#1.两种方法的结合
gg_dta <- gg_minimal_vimp(fit)
plot(gg_dta)



ggplot(vimp_df, aes(x = reorder(Variable, Importance), y = Importance)) +
  geom_bar(stat = "identity", fill = "#DD6E57") +  # 使用#DD6E57作为柱状图填充颜色
  coord_flip() + 
  theme_minimal() +
  labs(title = "Variable Importance from RSF", x = "Variables", y = "Importance") +
  theme(
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 14),
    plot.title = element_text(hjust = 0.5),  # 使标题居中
    panel.border = element_rect(color = "black", size = 1, fill = NA)  # 添加实线框
  )



