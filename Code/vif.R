library(car)

# 找出除了ID,OS以外的所有变量
variables <- setdiff(names(df), c("ID", "OS","OS.time"))
# 把所有的变量用+连起来,并创建模型
e <- "Gender + Smoking_Status + Pack_Year + ALC + Age+`Basophil%` + Basophil + FIB + PT + Height + Weight + FEV1_Real + FEV1_Pre + `FEV1%_Pre`"
full_formula <- as.formula(paste("OS ~", e))  # 构建公式

full_formula <- glm(paste("OS ~", e)) #构建函数的时候一定要包含响应变量，其中的符号为“~”
M <- glm(full_formula, data = testset)
vif_values <- vif(M)



vif_data <- data.frame(Variable = names(vif_values), VIF = vif_values)
# 使用 ggplot2 绘制 VIF 值的条形图
vif_data <- data.frame(Variable = names(vif_values), VIF = vif_values)
# 使用 ggplot2 绘制 VIF 值的条形图

ggplot(vif_data, aes(x = reorder(Variable, VIF), y = VIF, fill = VIF)) +
  geom_bar(stat = "identity") +
  coord_flip() +  # 翻转坐标轴：变量名在左边，横条图
  theme_minimal() +
  labs(title = "VIF Values", x = "Variables", y = "Variance Inflation Factor (VIF)") +
  geom_hline(yintercept = 10, linetype = "dashed", color = "red", size = 1) +
  theme(
    axis.text.y = element_text(size = 10),  # y轴（变量名）字体
    axis.text.x = element_text(size = 10),  # x轴（VIF值）字体
    axis.title = element_text(size = 16),
    plot.title = element_text(size = 20)
  )


# 1. 安装并加载必要的包（只需安装一次）
install.packages("writexl")
install.packages("readxl")

library(writexl)
library(readxl)

# 2. 假设你已经有 vif_data 数据框
# 示例：
# vif_data <- data.frame(Variable = names(vif_values), VIF = vif_values)



# 4. 重新从 Excel 文件中读取
vif_data <- read_xlsx("C:\\Users\\86151\\Desktop\\ML\\Plot\\VIF\\vif_data.xlsx")

# 5. 查看导入结果确认
head(vif_data_imported)

# 6. 可选：查看当前工作目录或修改保存路径
# getwd()
# setwd("C:/your/custom/path")  # 如需保存到特定位置
