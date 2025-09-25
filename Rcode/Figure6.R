rm(list = ls())
library(data.table)
library(dplyr)
library(survival)
library(survminer) 


load("ggsurvplot_DRAW.RData")


for (ii in 1:nrow(d1_sig)){
  CellType = d1_sig$CellType[ii]
  Project = d1_sig$project[ii]
  HR = d1_sig$HR[ii]
  d1 = d_tcell %>%
    filter(project == Project)
  
  d1$Value = d1[,CellType]
  
  res.cut <- surv_cutpoint(d1, time = "DSS.time", event = "DSS",
                           variables = c("Value"))
  
  res.cut = summary(res.cut)
  n = res.cut$cutpoint
  n = signif(n,5)
  
  d1$Value[d1$Value <= n] = 0  
  d1$Value[d1$Value > n] = 1
  
  
  nhigh = sum(d1$Value)
  nlow = length(d1$Value) - nhigh
  
  
  
  
  fit = survfit(Surv(DSS.time, DSS) ~ Value, data = d1)
  p =  round(d1_sig$padj[ii],digits= 4 )
  p = format(p, scientific = FALSE, nsmall = 4)
  p = paste("Adjusted p = ",p,sep = "")
  
  if (p == "Adjusted p = 0.0000"){
    p = "Adjusted p < 0.0001"
  } 
  
  p = paste0(p, " \nHR (95% CI) = ",HR, " \nMedian survival = ", round(median(d1$DSS.time,na.rm = TRUE)))
  
  
  filename = paste0("New_",CellType,"_",Project,".tiff")
  tiff(filename,width =4, height=3, unit="in", res=300)
  ggsurv= ggsurvplot(fit, data = d1,
                     title = paste(Project," ",CellType,sep = ""), 
                     linetype = "dotted",
                     xlab = "Time in days", 
                     pval = FALSE,
                     ylab = "Disease-specific Survival Probability",
                     legend = c(0.8, 0.9), 
                     legend.title = "", 
                     conf.int = F,
                     risk.table = F, 
                     legend.labs = c(paste( "Low",sep = ""),paste("High",sep = "")),
                     #tables.height = 0.2,
                     palette = c("red", "blue"),
                     font.title = c(12,"bold", "black"),
                     font.x = c(12, "black"),
                     font.y = c(12, "black"),
                     font.tickslab = c(9, "plain", "black"),
                     font.legend = c(10, "plain", "black"),
                     tables.theme = theme_cleantable())
  
  ggsurv$plot <- ggsurv$plot+ 
    theme(
      legend.background = element_blank()
    )+
    ggplot2::annotate("text", 
                      x = 0.01*max(d1$DSS.time,na.rm = TRUE), y = 0.1, 
                      label = p, size = 3, hjust = 0)
  
  print(ggsurv)
  
  dev.off()
  
  
  
}






