rm(list = ls())
library(dplyr)
library(data.table)
library(ggplot2)
library(stargazer)
library(xtable)
library(latex2exp)
library(patchwork)
windowsFonts(palatino=windowsFont("Palatino Linotype"))

set.seed(94)
### Loading in data
setwd("C:/Users/vrc74/OneDrive - University of Cambridge/PhD/Year 3 paper/Analysis/Pilot/Data/")

merged <- readRDS("merged.rds")

merged <- merged[!is.na(recall2)]
# Approval list: those who completed session 2
write.table(merged$id,file = "clipboard",row.names = F,quote = F)


n = nrow(merged)

merged[,task_pay := ifelse(group == "treatment",2,partner_payment*2*partner_task)] # start with task payment

merged[,whichguess := sample(1:2,n,replace = T)]

merged[,error_bench := sample(0:2,n,replace = T)] # the error benchmark

merged[,recall_pay := ifelse(whichguess == 1,abs(recall1-signal)<=error_bench,abs(recall2-signal)<=error_bench)]
merged[,recall_pay := recall_pay*p_belief]

merged[,total_bonus := task_pay + recall_pay]

merged[,sum(total_bonus)]
merged[,mean(total_bonus)]
merged <- merged[total_bonus>0]

merged[,mean(task_pay),group]

write.table(merged[,.(paste0(id,",",total_bonus))],file = "clipboard",row.names = F,quote = F)

bonuses <- merged[,.(id,task_pay,recall_pay,total_bonus)]

saveRDS(bonuses,"pilot bonuses.rds")
