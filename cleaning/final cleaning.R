rm(list = ls())
library(dplyr)
library(data.table)

s1 <- fread("data/raw/s1.csv")
s2 <- fread("data/raw/s2.csv")
s2p <- fread("data/raw/Prolific s2.csv")

#### BASIC CLEAN: Removing slider columns --------
s1labels <- s1[1]
s1 <- s1[3:nrow(s1)]

s2labels <- s2[1]
s2 <- s2[3:nrow(s2)]


#### S1 variable coding ----------
oldnames <- c("Duration (in seconds)","Q101","Q678","PROLIFIC_PID","Q168_Page Submit","Q100")
newnames <- c("s1_time","att1","att2","id","task.time","consent")

setnames(s1,oldnames,newnames)

s1[,recall1.time := ifelse(group == "treatment" & task == 1,`Q172_Page Submit`,`Q722_Page Submit`)]
s1[,recall1.conf := ifelse(group == "treatment" & task == 1,Q675_26,Q723_26)]

cols <- names(s1)[!grepl("^Q|s2date|STUDY",names(s1))]
s1 <- s1[,..cols]


#### S2 variable coding ----------
oldnames <- c("Duration (in seconds)","PROLIFIC_PID","Q103","Q37_1","Q40_1","Q43_1")
newnames <- c("s2_time","id","task_senti","risk","patience","altruism")

setnames(s2,oldnames,newnames)

s2[,recall2.time := ifelse(group == "treatment" & task == 1,`Q117_Page Submit`,`Q381_Page Submit`)]
s2[,recall2.conf := ifelse(group == "treatment" & task == 1,Q112_26,Q382_26)]



# Deleting variables we don't need
cols <- names(s2)[!grepl("^Q|s2date|n_add|STUDY|group",names(s2))]
s2 <- s2[,..cols]

# Getting rid of duplicated variables from S1
dupcols <- names(s2)[names(s2) %in% names(s1)]
keepcols <- dupcols[grepl("^[A-Z]",dupcols)] # Qualtrics default variables
dropcols <- dupcols[!grepl("^[A-Z]|^id",dupcols)] # Embedded variables that are inherited from S1

s2[,(dropcols) := NULL] # Deleting
setnames(s2,keepcols,paste0("s2_",keepcols)) # Adding s2_ as a prefix to Qualtrics default variables
s2 <- s2[id != ""]

s2p <- s2p[`Completion code` == "C1JI7Z1L"]


##### Cleaning the merged data -----------

full <- s2[s1,on = "id"] # Making the merged dataset

# Attention checks as binary pass/fail
full[,att1 := att1 == "Strongly disagree"]
full[,att2 := att2 == "No"]

# Making binary measure of sentiment
full[,task_senti1 := grepl("t sat|y sat",task_senti)]# Somewhat or very satisfied

# The reveal treatment
full[,reveal_treatment := group == "treatment" & reveal == 1]

# Formatting cols as numeric
cols <- grep("task$|reveal|recall|signal|reload|p_belief|pref|imp|time|senti1|commit|warn|Prog|altru|risk|patienc|partner_n|partner_payment|partner_task",names(full),value = T)
full[,(cols) := lapply(.SD,as.numeric),.SDcols = cols]

full[,belief_treatment := group == "treatment" & task == 1] # Did the participant get the full belief treatment?

full[,err1 := recall1-signal]
full[,err2 := recall2-signal]

full[!is.na(altruism),s2_finish := altruism != ""]
full[is.na(altruism),s2_finish := F]
full[,s2_manual := s2_finish & !(id %in% s2p$`Participant id`)]

saveRDS(full,file = "data/clean/merged.rds")

# Basic diagnostics
s2p <- fread("data/raw/Prolific s2.csv")

full[s2_finish == T,.N]
full[s2_manual == T,.N]

# Is there anyone who is recorded with an error code on Prolific who actually completed session 2?
full[s2_manual == T & id %in% s2p[`Completion code` != "C1JI7Z1L",`Participant id`]]  # 1 participant who accidentally withdrew consent
s2p[`Participant id` == "634d7398662c6fe8321aa554"]



# Merging with pilot

pilot <- readRDS("pilot/data/merged.rds")

pilot[,err1 := recall1-signal]
pilot[,err2 := recall2-signal]
pilot[,round := "pilot"]
full[,round := "full"]
pilot[!is.na(altruism),s2_finish := altruism != ""]
pilot[is.na(altruism),s2_finish := F]


full_pilot <- rbindlist(list(full,pilot),fill = T)

cols <- grep("task$|reveal|recall|signal|reload|p_belief|pref|imp|time|senti1|commit|warn|Prog|altru|risk|patienc|partner_n|partner_payment|partner_task",names(full),value = T)
full_pilot[,(cols) := lapply(.SD,as.numeric),.SDcols = cols]

### Adding bonuses -----

bonuses <- readRDS("data/clean/full bonuses.rds")

bonusesp <- readRDS("pilot/data/pilot bonuses.rds")

bonuses <- rbindlist(list(bonuses,bonusesp))
rm(bonusesp)
full_pilot <- bonuses[full_pilot,on = .(id)]


# Adding demographic data

demo1 <- fread("data/raw/demo data pilot.csv")
demo2 <- fread("data/raw/demo data final.csv")

demo <- rbindlist(list(demo1,demo2))
rm(demo1,demo2)

demo[,sex := ifelse(Sex %in% c("DATA_EXPIRED","CONSENT_REVOKED"),NA_character_,Sex)]
demo[,emp := ifelse(`Employment status` %in% c("DATA_EXPIRED","CONSENT_REVOKED"),NA_character_,`Employment status`)]
demo[,age := ifelse(Age %in% c("DATA_EXPIRED","CONSENT_REVOKED"),NA_real_,as.numeric(Age))]
demo[,agecat := case_when(age %in% 18:24 ~ "18-24",
                          age %in% 25:34 ~ "25-34",
                          age %in% 35:44 ~ "35-44",
                          age %in% 45:54 ~ "45-54",
                          age %in% 55:64 ~ "55-64",
                          age > 64 ~ "65+",
                          TRUE ~ NA_character_)]

demo[,ethn := ifelse(`Ethnicity simplified` %in% c("DATA_EXPIRED","CONSENT_REVOKED"),NA_character_,`Ethnicity simplified`)]
demo[,id := `Participant id`]
demo <- demo[,.(id,sex,age,agecat,emp,ethn)]
full_pilot <- demo[full_pilot,on = .(id)]


saveRDS(full_pilot,file = "data/clean/merged with pilot.rds")
