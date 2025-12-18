library(readxl) 

df2<- read_excel("C:/users/86151/Desktop/2.xlsx")
df2$Time<-as.numeric(df3$Time)
df2<-as.data.frame(df2)
# 加载dplyr包
library(dplyr)

# 假设df是你的数据框，smoking_status是变量名


# 设置随机种子
seed<-712
set.seed(712)
library(randomForestSRC)
# 确保数据列的数据类型正确
df$OS <- as.integer(df$OS)
df$age <- as.numeric(df$Age)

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
mm <- lapply(mm, function(x) {
  x[, -c(1:5)] <- scale(x[, -c(1:5)])
  return(x)
})

# TCGA作为训练集
est_data <- mm$trainset
val_data_list <- mm
pre_var <- colnames(est_data)[-c(1:3)]
est_dd <- est_data[, c('OS.time', 'OS', pre_var)]
val_dd_list <- lapply(val_data_list, function(x) { x[, c('OS.time', 'OS', pre_var)] })

df$Gender<-NULL
set.seed(seed)
# 加载rms包
library(rms)


# 创建数据描述对象
dd <- datadist(df)  # df是您的数据框
options(datadist = "dd")  # 设置全局选项

df$OS.time <- df$OS.time / 365


# 使用cph()拟合模型
library(rms)
mul_cox_2 <- cph(Surv(OS.time, OS) ~ CK_MB + DBIL + LDH, 
                 data = df, x = TRUE, y = TRUE, surv = TRUE)

# 定义生存函数
sur <- Survival(mul_cox_2)  # 创建用于计算生存概率的函数
sur1 <- function(x) sur(1, x)   # 1年生存率
sur3 <- function(x) sur(3, x)   # 3年生存率
sur5 <- function(x) sur(4, x)   # 5年生存率

# 创建诺莫图
# 创建诺莫图
nom <- nomogram(mul_cox_2, 
                fun = list(sur1, sur3,sur5),  # 为每个时间点指定生存函数
                fun.at = c(0.05, seq(0.1, 0.9, by = 0.05), 0.95),  # 设置诺莫图上的生存概率点
                funlabel = c("1 year", "3 years","5 years"))  # 设置生存时间标签
library(DynNom)
# 绘制诺莫图
plot(nom)
DynNom(mul_cox_2,df,clevel=0.95)#生成动态列线图
# 绘制诺莫图
plot(nom)




library(regplot)
regplot(mul_cox_2, plots=c("density","boxes"), 
        observation = colon[50,],
        points = T,
        droplines=T,
        title="Survival Nomogram", 
        dencol="#00bdcd",boxcol="#f88421",
        prfail=T,  # For survival models only
        failtime=c(1,3,5), # For survival models only
        #clickable=T
)
install.packages("C:\\Users\\86151\\Desktop\\dy\\regplot_1.1 (1).tar.gz", repos = NULL, type = "source")


regplot(mul_cox_2, plots=c("density","boxes"),###这边可以编辑变量展示的形状
        observation=TRUE, ###是否观察具体的病例，展示病例在列线图中的位置,数字选择第几个病人，不需要的话改为FALSE 
        title="AECOPD Prediction Nomogram",             
        clickable=FALSE, ###是否编辑你的列线图              
        points=TRUE,              
        showP = FALSE,##是否显示P值             
        droopiness=TRUE,              
        dencol="#DD6E57",boxcol="#f88421" ,
        droplines=TRUE,
        failtime=c(1,3,4))


DynNom(mul_cox_2,df,clevel=0.95)#生成动态列线图


# 3.0 导出本地DynNomapp脚本文件

## 0.3 设置导出的文件夹目录，注意完整地址中不可以有中文，否则后面无法正常上传
# 注意文件夹路径的斜杠是双斜杠
output_dir <- choose.dir(default = "D:\\output_dir", caption = "选择导出图片的文件夹目录")
setwd(output_dir)

# 原装代码如下
DNbuilder(model = mul_cox_2, data = df, 
          clevel = 0.95)

# 如对lrm对象处理时出现如下报错：
# 'names'属性的长度[6]必需和矢量的长度[5]一样
# 可尝试改用我们修订后的代替函数DNbuilder_czx_lrm如下
DNbuilder_czx_lrm(model = f_lrm, data = training_dataset, 
                  clevel = 0.95)
