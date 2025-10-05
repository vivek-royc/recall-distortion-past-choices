rm(list = ls())
library(dplyr)
library(data.table)

setwd("C:/Users/vrc74/OneDrive - University of Cambridge/PhD/Year 3 paper/Analysis/Pilot/Data")

s1 <- fread("play s1.csv")
s2 <- fread("play s2.csv")

#### BASIC CLEAN: Removing slider columns --------
s1labels <- s1[1]
s1 <- s1[3:nrow(s1)]

s2labels <- s2[1]
s2 <- s2[3:nrow(s2)]


#### S1 variable coding ----------
oldnames <- c("Duration (in seconds)","Q101","Q678","PROLIFIC_PID","Q168_Page Submit","Q100")
newnames <- c("s1_time","att1","att2","id","task.time","consent")

setnames(s1,oldnames,newnames)

s1[,recall1.time := ifelse(group == "treatment",`Q172_Page Submit`,`Q722_Page Submit`)]
s1[,recall1.conf := ifelse(group == "treatment",Q675_26,Q723_26)]

cols <- names(s1)[!grepl("^Q|s2date|STUDY",names(s1))]
s1 <- s1[,..cols]


#### S2 variable coding ----------
# Attention checks as binary pass/fail
s1[,att1 := att1 == "Strongly disagree"]
s1[,att2 := att2 == "No"]

# Formatting cols as numeric
cols <- grep("recall|task|signal|reload|p_belief|pref|imp|time|senti1|commit|warn|Prog|risk|patienc|partner_n|partner_payment|partner_task",names(s1),value = T)
s1[,(cols) := lapply(.SD,as.numeric),.SDcols = cols]

s1[,belief_treatment := group == "treatment" & task == 1] # Did the participant get the full belief treatment?

saveRDS(s1,file = "s1 clean.rds")
