rm(list = ls())
library(dplyr)
library(survival)
library(survminer) 
library(ggplot2)

load("Figure_bar.RData")
colorlist = c("#CD3700","#009ACD")
for (ii in 1:nrow(d1_sig)){
  CellType = d1_sig$CellType[ii]
  Project = d1_sig$project[ii]
  d1 = d_tcell %>%
    filter(project == Project)
  
  d1$Value = d1[,CellType]
  d1$value = d1[,CellType]
  d1 = d1%>%
    filter(!is.na(DSS))
  res.cut <- surv_cutpoint(d1, time = "DSS.time", event = "DSS",
                           variables = c("Value"))
  
  res.cut = summary(res.cut)
  n = res.cut$cutpoint
  n = signif(n,5)
  
  d1$Value[d1$Value <= n] = 0  
  d1$Value[d1$Value > n] = 1
  
  aa = fisher.test(table(d1$Value,d1$DSS))
  p =  round(aa$p.value,digits= 4 )
  p = format(p, scientific = FALSE, nsmall = 4)
  p = paste("p-value = ",p,sep = "")
  
  if (p == "p-value = 0.0000"){
    p = "p-value < 0.0001"
  } 
  
  
  
  d1$DSS[d1$DSS == 1] = "Deceased"
  d1$DSS[d1$DSS == 0] = "Survived"
  types = unique(d1$DSS)
  d2 = data.frame()
  for (type_id in types){
    d2 = rbind(d2,
               data.frame(Type = type_id, 
                          mean = mean(d1$value[d1$DSS == type_id],na.rm = TRUE),
                          sd = sd(d1$value[d1$DSS == type_id],na.rm = TRUE)))
    
  }
  #d2$mean = as.numeric(sprintf("%.2f", d2$mean)) 
  #d2$sd = as.numeric(sprintf("%.2f", d2$sd)) 
  
  ggplot(d2, aes(x = Type, y = mean)) +
    geom_bar(stat = "identity", width = 0.5,fill = colorlist,alpha = 0.5) +
    geom_errorbar(aes(ymin = mean - sd, ymax = mean + sd), width = 0.2, color = "blue") +
    geom_point(data = d1, aes(x = DSS, y = value),position = position_jitter(width = 0.2),color = "black", shape = 25, size = 1.5,fill = "grey") +
    labs(x = "", y = "Cell type Proportion", title = paste0(CellType," for ",Project," (", p, ")")) +
    theme_bw()+
    theme(
      panel.grid.major.y = element_blank(),
      panel.grid.minor.y = element_blank(),
      panel.grid.major.x = element_line(linetype = "dashed", linewidth = 0.01, color = "Gainsboro"),
      panel.grid.minor.x = element_blank(),
      axis.text.x = element_text(size = 10,color = "black",face = "bold"),
      axis.text.y = element_text(size = 8,color = "black"),
      axis.title = element_text(size = 8,face = "bold",color = "black"),
      title = element_text(size = 6,color = "black"),
      legend.background = element_rect(fill = "transparent")) +
    guides(fill = guide_legend(title = NULL), color = guide_legend(title = NULL))
  
  path <- paste0("Bar.plot_",CellType,"_",Project,".tiff")
  ggsave(path, width =3.5, height = 3)
  
  
  
  
}






