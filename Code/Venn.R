# ---- 依赖 ----
# install.packages("ggvenn")  # 如未安装请先执行
library(ggvenn)
library(ggplot2)

# ---- 1) 四个集合：原始记录（严格按你给的写法）----
Cox_uni <- c(
  "LDH","DBIL","HDL−C","GGT","CK−MB","(CK−MB)/(CK)","Ca","LDL−C",
  "HCY","Glu(venous)","ALT","IMA","a−HBDH"
)

Cox_multi <- c(
  "LDH","Ca","eGFR","Glu(venous)","ALT","Gender","m-AST","HDL-C","CG","GGT",
  "LDH/a-HBDH","CK-MB/CK","CK-MB","DBIL","TP(venous)","HCY"
)

RSF <- c(
  "LDH/a−HBDH","Glu(venous)","GGT","HCY","HDL−C","Age","(CK−MB)/(CK)","AST/ALT",
  "DBIL","TC","ctCO2(B)","ALT","LDL−C","m−AST","CK−MB","AST","a−HBDH","LDH"
)

LASSO <- c(
  "HCY","CK−MB","LDH","GGT","HDL−C","Glu(venous)","DBIL","(CK−MB)/(CK)","LDL−C","TP(venous)"
)

data_raw <- list(RSF = RSF, Cox_uni = Cox_uni, Cox_multi = Cox_multi, LASSO = LASSO)

# ---- 2) 规范化：统一连字符/同义写法，避免因字符不同而交集失败 ----
normalize_terms <- function(x){
  x <- unique(x)
  # 统一各种“−/–”为标准连字符“-”
  x <- gsub("\u2212|\u2013", "-", x, perl = TRUE)
  # 规范分式写法
  x[x %in% c("(CK-MB)/(CK)","(CK−MB)/(CK)")] <- "CK-MB/CK"
  x[x %in% c("CK−MB/CK")] <- "CK-MB/CK"
  # 其它常见同义写法
  x[x %in% c("CK−MB")] <- "CK-MB"
  x[x %in% c("HDL−C")] <- "HDL-C"
  x[x %in% c("LDL−C")] <- "LDL-C"
  x[x %in% c("m−AST")] <- "m-AST"
  x[x %in% c("LDH/a−HBDH")] <- "LDH/a-HBDH"
  x[x %in% c("a−HBDH")] <- "a-HBDH"
  x
}
data <- lapply(data_raw, normalize_terms)

# ---- 3) 绘制四集合 Venn 图（配色可按需调整）----
deepened_fill_colors <- c("#9DAFD1", "#E790C0", "#8ED6A5", "#F7C97F")
label_colors <- c("#00008B", "#8B008B", "#0B6121", "#8B5A00")

p <- ggvenn(
  data,
  label_sep = ",",
  show_percentage = FALSE,
  digits = 1,
  fill_color = deepened_fill_colors,
  fill_alpha = 0.5,
  stroke_linetype = "dashed",
  stroke_alpha = 1,
  stroke_size = 1,
  text_size = 5,
  text_color = "black",
  set_name_size = 5,
  set_name_color = label_colors
) + theme_void()

print(p)
ggsave("4sets_VennDiagram.pdf", plot = p, width = 5, height = 5, device = "pdf")

# ---- 4) 取交集（四者共同变量）并保存 ----
intersect_all4 <- Reduce(intersect, data)
intersect_all4
write.csv(data.frame(feature = intersect_all4), "intersection_all4.csv", row.names = FALSE)

# 如需某些三者或二者交集，可用：
# Reduce(intersect, data[c("RSF","Cox_uni","Cox_multi")])
# intersect(data$RSF, data$LASSO)
