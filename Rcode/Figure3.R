rm(list = ls())
library(RColorBrewer)
library(ComplexHeatmap)
library(circlize)
library(data.table)
library(dplyr)

load("heatmap_cell.RData")

top_ha <- HeatmapAnnotation(
  Label = sampleList$label,
  #NfL = NFL,
  Gender = sampleList$Gender,
  Race = sampleList$Race,
  col = list(Label = c("Tumor"="#FF8C00", "Normal" = "#f8e7bc"),
             Race = c("A" = "#FF3030","B" = "cornflowerblue","W" = "#7FFF00","NA" = "grey", "PI" = "black" ),
             Gender = c("F" = "#EEA2AD", "M" = "blue"),
             Age = colorRamp2(c(10,50, 90), c("#C1CDC1","#F0FFF0", "#838B83"))),
  Age = anno_barplot(
    sampleList$Age,
    border = FALSE,
    bar_width = 0.2,
    height = unit(1, "cm"),  # <-- reduce this value to make the barplot shorter
    gp = gpar(fill = "Dimgrey", col = "Dimgrey"),
    axis_param = list(side = "right", gp = gpar(fontsize = 8))
  ),
  
  na_col = "black",
  height = unit(4, "cm"),
  annotation_name_gp = gpar(fontsize = 10,fontface = "bold" ),
  show_legend = c("Label" = FALSE,"Gender" = TRUE,"Race" = TRUE,"NFL" = FALSE)
)


#d_test$p = p.adjust(d_test$p)
sig_color <- ifelse(d_test$p < 0.05, "red", "black")
d_test$p = log10(d_test$p)

left_ha <- rowAnnotation(
  annotation_name_gp = gpar(fontsize = 10, fontface = "bold"),
  ` ` = anno_barplot(
    d_test$p,
    border = FALSE,
    bar_width = 0.618,
    width = unit(0.8, "cm"),
    gp = gpar(fill = sig_color, col = sig_color),
    axis_param = list(side = "top", gp = gpar(fontsize = 8))
  ),
  annotation_name = NULL
)


ht <- Heatmap(
  as.matrix(d_matrix), name = "Proportion",
  
  column_split = sampleList$label,
  column_title_gp = gpar(fontsize = 12, font = 2),  ##  fontface:1 = plain, 2 = bold, 3 = italic, 4 = bold italic
  
  row_title_gp = gpar(fontsize = 12, font = 2),  ##  fontface:1 = plain, 2 = bold, 3 = italic, 4 = bold italic
  
  ## color
  ##col = colorRampPalette(c("white","#CDC9C9","khaki1"))(5),
  ## annotation
  top_annotation = top_ha,
  left_annotation = left_ha,
  
  
  ## cluster
  cluster_rows = TRUE, cluster_columns = TRUE,
  # clustering_method_rows = "single",
  # cluster_columns = function(x) fastcluster::hclust(dist(x)),
  
  ## dist fun
  # clustering_distance_columns = function(x) dist(x),
  clustering_distance_columns = function(X) dist(X, method="manhattan"),
  # clustering_distance_columns = function(x) as.dist(1 - cor(t(x), use = "pa",method="sp")),
  
  ## names
  show_row_names = TRUE, row_names_side = "left", row_names_gp  = gpar(fontsize = 12),
  show_column_names = FALSE, column_names_side = "bottom", column_names_rot = 90, column_names_gp  = gpar(fontsize = 8),
  
  
  ## dend
  column_dend_reorder = TRUE,
  # column_dend_height = unit(2, "cm"),
  
  rect_gp = gpar(col="white", lwd=1)
  
)


jpeg("heatmap_cell.jpeg", width =14, height=7, unit="in", res=300)
draw(ht, merge_legend=TRUE, heatmap_legend_side = "right") # annotation_legend_list=list(lgd_test)
dev.off()

