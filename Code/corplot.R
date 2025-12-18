
library(corrplot)
df$ID<-NULL
df$OS<-NULL
df$OS.time<-NULL
M <- cor(df)# 先默认数据，method=number、
corrplot.mixed(M,tl.pos = "lt",tl.col="black")



library(writexl)

# 假设 M 是你的矩阵
# 转为 data frame，并保留行名为一列
M_df <- as.data.frame(M)
M_df <- cbind(Variable = rownames(M_df), M_df)

# 写入 Excel 文件
write_xlsx(M_df, path = "C:\\Users\\86151\\Desktop\\ML\\Plot\\Parason\\correlation_matrix.xlsx")
