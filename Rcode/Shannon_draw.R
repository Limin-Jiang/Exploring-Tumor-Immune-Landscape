rm(list = ls())
library(data.table)
library(dplyr)
library(survival)
library(survminer) 
library(phyloseq)

#save(Projectss, d_tcell, file =  "shannon_glm.RData")

load("shannon_glm.RData")
data_all = data.frame()

for (Project in Projectss){
  d1 = d_tcell %>%
    filter(project == Project)%>%
    as.data.frame()
  res=tryCatch(glm(Label ~ Shannon, data = d1, family = binomial() )  , error = function(e) return(NA))
  
  if(!is.na(res[1])){
    s=summary(res)$coefficients
    
    beta <- coef(res)["Shannon"]
    se <- summary(res)$coefficients["Shannon", "Std. Error"]
    
    # Compute 95% confidence interval (Wald)
    lower_95 <- sprintf("%.2f", beta - 1.96 * se)
    upper_95 <- sprintf("%.2f", beta + 1.96 * se)
    beta <- sprintf("%.2f", beta)
    data_all = rbind(data_all,data.frame(
      beta=s[2,1],
      stderr=s[2,2],
      p=s[2,4],
      project = Project,
      `95CI` = paste0(beta," (",lower_95," - ",upper_95,")"),
      Num_Normal = sum(d1$Label == 0),
      Num_Tumor = sum(d1$Label == 1)
    ))
  }
  
  
}



