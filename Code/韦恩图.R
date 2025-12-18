# 4.四个集合的韦恩图----------------------------------
library(ggvenn)
library(ggplot2)

# Create sample data
RSF <- c("LDH/a−HBDH", "GLO", "GGT", "eGFR", "HDL−C", "Age", "(CK−MB)/(CK)", "AST/ALT", "DBIL", "TC", "ctCO2(B)", "ALT", "LDL−C", "m−AST", "CK−MB", "AST", "a−HBDH", "LDH")                             # 仅RSF

Cox <- c("CK−MB", "GGT", "HDL−C", "DBIL", "LDH", "IMA", "ALT", "GLO", "eGFR", "Ca", "(CK−MB)/(CK)")                             # 仅Cox


# Combine data into a list
data <- list(RSF = RSF, Cox = Cox)

# Define deepened custom fill colors
deepened_fill_colors <- c ("#9DAFD1", "#E790C0")

# Define label colors (you can adjust these as needed)
label_colors <- c( "#00008B", "#8B008B")  # Dark versions of the fill colors

# Create Venn diagram
ggvenn(
  data,                          # A data.frame or a list as input data.
  #columns = c("Set1", "Set2", "Set3", "Set4"),
  #show_elements = TRUE,         # ggvenn可以显示集合中的元素,似乎只能用逗号或换行符分割，很难排列的好看
  label_sep = ",",               # 显示集合元素的时候，使用的分隔符
  show_percentage = FALSE,       # 是否显示百分比
  digits = 1,                    # The desired number of digits after the decimal point
  fill_color = deepened_fill_colors,
  fill_alpha = 0.5,              # Set transparency for fill colors
  stroke_linetype = "dashed",
  stroke_alpha = 1,
  #stroke_color = "transparent",  # Set custom stroke colors
  stroke_size = 1,               # Increased stroke size for better visibility
  text_size = 5,                 # Set font size for intersection counts
  text_color = "black",          # Set color for intersection counts
  set_name_size = 5,             # Set font size for set names
  set_name_color = label_colors  # Set colors for set name labels
  #auto_scale = TRUE
) +
  #labs(title = "Gene Set Overlap") +  # Add title
  theme_void() +
  theme(plot.title = element_text(hjust = 0.5, size = 16, color = "black"), # Center-align title, set size and color
        plot.background = element_rect(fill = "white", color = NA) # Set background
  )  
ggsave("4Circles_VennDiagram.pdf.pdf", width = 4, height = 4, device = "pdf")
