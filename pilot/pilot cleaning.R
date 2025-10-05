rm(list = ls())
library(dplyr)
library(data.table)

setwd("C:/Users/vrc74/OneDrive - University of Cambridge/PhD/Year 3 paper/Analysis/Pilot/Data/")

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
oldnames <- c("Duration (in seconds)","PROLIFIC_PID","Q103","Q37_1","Q40_1","Q43_1")
newnames <- c("s2_time","id","task_senti","risk","patience","altruism")

setnames(s2,oldnames,newnames)

s2[,recall2.time := ifelse(group == "treatment",`Q117_Page Submit`,`Q381_Page Submit`)]
s2[,recall2.conf := ifelse(group == "treatment",Q112_26,Q382_26)]



# Deleting variables we don't need
cols <- names(s2)[!grepl("^Q|s2date|n_add|STUDY|group",names(s2))]
s2 <- s2[,..cols]

# Getting rid of duplicated variables from S1
dupcols <- names(s2)[names(s2) %in% names(s1)]
keepcols <- dupcols[grepl("^[A-Z]",dupcols)] # Qualtrics default variables
dropcols <- dupcols[!grepl("^[A-Z]|^id",dupcols)] # Embedded variables that are inherited from S1

s2[,(dropcols) := NULL] # Deleting
setnames(s2,keepcols,paste0("s2_",keepcols)) # Adding s2_ as a prefix to Qualtrics default variables

##### Cleaning the merged data -----------

full <- s2[s1,on = "id"] # Making the merged dataset

# Attention checks as binary pass/fail
full[,att1 := att1 == "Strongly disagree"]
full[,att2 := att2 == "No"]

# Making binary measure of sentiment
full[,task_senti1 := grepl("t sat|y sat",task_senti)]# Somewhat or very satisfied

# The reveal treatment
full[,reveal_treat := group == "treatment" & task == 1 & reveal == 1]

# Formatting cols as numeric
cols <- grep("task|reveal|recall|signal|reload|p_belief|pref|imp|time|senti1|commit|warn|Prog|risk|patienc|partner_n|partner_payment|partner_task",names(full),value = T)
full[,(cols) := lapply(.SD,as.numeric),.SDcols = cols]

full[,belief_treatment := group == "treatment" & task == 1] # Did the participant get the full belief treatment?

saveRDS(full,file = "merged.rds")
