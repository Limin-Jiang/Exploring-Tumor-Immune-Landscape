rm(list = ls())
library(data.table)
library(dplyr)
library(rstatix)
library(ggprism)

load("combine_Tcell.RData")



data_tumor = d_tcell %>%
  filter(label == "Tumor")

stat.test <- data_tumor %>%
  t_test(Shannon ~ project) %>%
  add_significance()%>%
  filter(p.adj < 0.05)%>% 
  add_y_position() 

aa = table(c(stat.test$group1,stat.test$group2)) %>%
  as.data.frame()

types = unique(data_tumor$project)
d2 = data.frame()
for (type_id in types){
  d2 = rbind(d2,
             data.frame(Type = type_id, 
                        mean = mean(data_tumor$Shannon[data_tumor$project == type_id],na.rm = TRUE),
                        sd = sd(data_tumor$Shannon[data_tumor$project == type_id],na.rm = TRUE)))
  
}

d2 = merge(d2,aa,by.x = "Type", by.y = "Var1")


d2$Type <- reorder(d2$Type, d2$mean,decreasing = TRUE)

ggplot(data=d2, aes(x=Type, y=mean,fill = Type)) +
  geom_bar(stat="identity", width = 0.7, alpha = 0.5) +
  geom_errorbar(aes(ymin = mean - sd, ymax = mean + sd), width = 0.2, color = "blue")+
  theme_classic()+
  theme(
    legend.position = "none",
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    panel.grid.major.x = element_line(linetype = "dashed", size = 0.01, color = "Gainsboro"),
    panel.grid.minor.x = element_blank(),
    axis.text.x = element_text(size = 8,color = "black",face = "bold",angle = 90,vjust = 0.3),
    axis.text.y = element_text(size = 10,color = "black"),
    axis.title = element_text(size = 12,face = "bold")
  ) +
  labs(x = "", y = "Shannon index") + 
  coord_cartesian(ylim = c(1.3, 2.5))

path <- paste0("33_cancer_shannon.tiff")
ggsave(path, width =7, height = 2.5)



library(reshape2)
group_levels <- levels(d2$Type)
d3 = stat.test
d3$group2 = stat.test$group1  
d3$group1 = stat.test$group2  
d3 = rbind(d3,stat.test)

d3$group1 <- factor(d3$group1, levels = group_levels)

ggplot(d3, aes(x = group1, y = group2)) +
  geom_text(aes(label = "*"), color = "black")+
  theme_classic()+
  theme(
    legend.position = "none",
    panel.grid.major.y = element_blank(),
    panel.grid.minor.y = element_blank(),
    panel.grid.major.x = element_line(linetype = "dashed", size = 0.01, color = "Gainsboro"),
    panel.grid.minor.x = element_blank(),
    axis.text.x = element_text(size = 8,color = "black",face = "bold",angle = 90,vjust = 0.3),
    axis.text.y = element_text(size = 6,color = "black")
  )

path <- paste0("33_cancer_overlap.tiff")
ggsave(path, width =7, height = 4)



for (ii in 1:nrow(d_sig)){
  subd1 = d_tcell%>%
    filter(project == d_sig$project[ii])
  
  p =  round(d_sig$padj[ii],digits= 4 )
  p = format(p, scientific = FALSE, nsmall = 4)
  p = paste("Adjusted P = ",p,sep = "")
  
  if (p == "Adjusted P = 0.0000"){
    p = "Adjusted P < 0.0001"
  } 
  
  CI = d_sig$X95CI[ii]
  
  #aa = table(subd1$label) %>%
  # as.data.frame()
  #aa_idx = match(subd1$label,aa$Var1)
  #subd1$label = paste0(subd1$label, "(", aa$Freq[aa_idx] ,")")
  
  
  my_colors = c("orangered3","dodgerblue3")
  ggplot(subd1)+
    geom_violin(aes(x = label, y = Shannon, fill = label), trim = FALSE,width = 1,outlier.shape=NA)+
    geom_boxplot(aes(x = label, y = Shannon), width = 0.3,fill = "white",outlier.size = 2,outlier.shape=NA) +
    #scale_y_continuous(limits = c(0.9,2.25),expand = c(0,0))+
    ggtitle(paste0(d_sig$project[ii], "\n",p,"\n95%CI = ",CI ))+
    theme_bw()+
    #theme_classic()+
    theme(#axis.text.x = element_text(size = 14, angle = 30, vjust = 1, hjust = 1,face="bold"),
      plot.title = element_text(size=10,face = "bold",hjust=0),
      axis.ticks.x = element_blank(),
      axis.text.x=element_text(size = 10,face = "bold"),
      axis.title.y = element_text(size = 10,face = "bold"),
      axis.text.y = element_text(size = 10),
      panel.grid = element_blank(),
      panel.border = element_rect(colour = "Gainsboro"),
      plot.margin = margin(0.3,0.1,0.1,0.4,"cm"),
      legend.position="none")+
    labs(x = NULL, y = "Shannon index" )+
    scale_fill_discrete(labels = c("Normal", "Tumor"))+
    scale_fill_manual(values = my_colors) +
    geom_hline(yintercept = median(subd1$Shannon[subd1$label == "Tumor" ]), size = 1, linetype = "dashed",color="dodgerblue3")+
    geom_hline(yintercept = median(subd1$Shannon[subd1$label == "Normal"]), size = 1, linetype = "dashed",color="orangered3")
  
  path <- paste0(d_sig$project[ii],"_TvsN.tiff")
  ggsave(path, width =3, height = 2.5)
  
  
}


