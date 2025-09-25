rm(list = ls())
library(data.table)
library(dplyr)
library(plyr)
library(survival)
library(phyloseq)

load("sig_results.RData")


data_end = data.frame()
for (projects_id in projects){
  subd1 = data_all %>%
    filter(project == projects_id)
  index =  match(subd1$Mixture,d_sample_all$bcr_patient_barcode)
  for (types in c("DSS")){
    subd1$State = unlist(d_sample_all[index,..types]) 
    timename = paste0(types,".time")
    subd1$Time = unlist(d_sample_all[index,..timename])
    for (ii in 2:34){
      subd1$value = unlist(subd1[,ii])
      #res=tryCatch(coxph(Surv(Time, State) ~ value + race + gender + age, subd1)  , error = function(e) return(NA))
      
      warn_flag <- FALSE
      
      res <- withCallingHandlers(
        tryCatch(
          {
            coxph(Surv(Time, State) ~ value + race + gender + age, subd1)
          },
          error = function(e) {
            return(NA)
          }
        ),
        warning = function(w) {
          message("Caught a warning: ", w$message)
          warn_flag <<- TRUE  # set flag to TRUE
          invokeRestart("muffleWarning")  # optional: suppress warning output
        }
      )
      
      # Check if warning was triggered
      if (warn_flag) {
        cat("Warning occurred during coxph execution.\n")
      }else{
        if(!is.na(res[1])){
          sumfits = summary(res)
          hr <- round(sumfits$coefficients[1, "exp(coef)"],digits= 2 )
          ci_lower <-  round(sumfits$conf.int[1, "lower .95"],digits= 2 )
          ci_upper <-  round(sumfits$conf.int[1, "upper .95"],digits= 2 )
          
          data_end = rbind(data_end,data.frame(
            p = sumfits$coefficients[1, 5],
            coef  = sumfits$coefficients[1, 1],
            exp   = sumfits$coefficients[1, 2],
            se   = sumfits$coefficients[1, 3],
            p_test = sumfits$sctest["pvalue"],
            Type = types,
            project = projects_id,
            n0 = sum(subd1$value==0),
            n1 = sum(subd1$value>0),
            CellType = colnames(subd1)[ii],
            HR = paste0(hr,"(",ci_lower," - ",ci_upper,")")
          ))
          
        }
        
      }
      
    }
    
    
  }
  
}

types = unique(data_end$Type)

data_results = data.frame()
for (types_id in types){
  d1 = data_end%>%
    filter(Type == types_id)
  d1$padj = p.adjust(d1$p,"BH")
  data_results = rbind(data_results,d1)
} 


rownames(data_results) <- NULL
data_results1 = data_results%>%
  filter(padj < 0.05)#%>%
#filter(n1 >10  & n0 >10)



write.csv(data_results1,"sig_results_new.csv",row.names = FALSE)
