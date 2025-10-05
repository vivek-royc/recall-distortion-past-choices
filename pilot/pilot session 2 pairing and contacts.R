rm(list = ls())
library(dplyr)
library(data.table)

setwd("C:/Users/vrc74/OneDrive - University of Cambridge/PhD/Year 3 paper/Analysis/Pilot/Data")

set.seed(94)

s1 <- fread("play s1.csv")
s1c <- fread("play s1 contacts.csv")

s1 <- s1[3:nrow(s1)]

### Marking who will be invited to session 2. The only exclusions are attention fails.

#### S1 variable coding ----------

# Attention checks
s1[,att1 := Q101 %in% c("Strongly disagree","Somewhat disagree")]
s1[,att2 := Q678 == "No"]
s1[,consent := Q100 == "I consent"]

cols <- names(s1)[!grepl("^Q|s2date|STUDY",names(s1))]
s1 <- s1[,..cols]

# Not invited to session 2 if failed both attention checks
s1[,s2_invite := (att1 == T | att2 == T) & consent == T]
s1 <- s1[s2_invite == T]
s1c <- s1c[PROLIFIC_PID %in% s1$PROLIFIC_PID]

#### Pairing people -----
pairs <- s1c[group=="treatment"]
diff <- nrow(s1c[group=="treatment"])-nrow(s1c[group=="control"])
adiff <- abs(diff)
s1c[,two_partners := 0]
s1c[,no_partner := 0]
if(diff > 0){ # tricky case
  partners <- c(s1c[group=="control"]$PROLIFIC_PID,tail(s1c[group=="control"]$PROLIFIC_PID,adiff))
  s1c[group == "control" & PROLIFIC_PID %in% tail(s1c[group=="control"]$PROLIFIC_PID,adiff),two_partners := 1]
}else if(diff < 0){
  partners <- head(s1c[group=="control"]$PROLIFIC_PID,-adiff)
  s1c[group == "control" & !(PROLIFIC_PID %in% head(s1c[group=="control"]$PROLIFIC_PID,-adiff)),no_partner := 1]
}else{
  partners <- s1c[group=="control"]$PROLIFIC_PID
}
pairs[,partner_id := sample(partners,nrow(s1c[group=="treatment"]),replace = F)]
pairs <- pairs[,.(PROLIFIC_PID,partner_id)] # Treatment group
pairs2 <- pairs[,.(PROLIFIC_PID=partner_id,partner_id = PROLIFIC_PID)] # Control group. This one will have duplicate PROLIFIC_PIDs in the T>C case

if(diff > 0){
  # Step 1: Create a row number by 'PROLIFIC_PID'
  pairs2[, rn := rowid(PROLIFIC_PID)]
  # Step 2: Create 'partner2_id' column for the second entry of 'partner_id'
  pairs2[rn == 2, partner2_id := partner_id[2]]
  pairs2[,partner2_id := unique(na.omit(partner2_id)),PROLIFIC_PID]
  # Step 3: Get rid of all duplicate entries
  pairs2 <- pairs2[rn == 1]
}

pairs2[,rn := NULL]

pairs <- rbindlist(list(pairs,pairs2),fill = T)

s1c <- pairs[s1c,on = .(PROLIFIC_PID)]

# Making a dataset where we have partner IDs and actions
partner_actions <- s1[,.(partner_id = PROLIFIC_PID,partner_task = task,partner_signal = as.numeric(signal),partner_n = n_add)]

# Randomly generating payments as promised
partner_actions[,partner_payment := rbinom(n = nrow(partner_actions),
                                           size = 1,
                                           prob = 0.2+partner_signal*0.08)]

partner2_actions <- partner_actions[,.(partner2_id = partner_id,partner2_task = partner_task,
                                       partner2_signal = partner_signal,partner2_n = partner_n,
                                       partner2_payment = partner_payment)]
# Making the S2 contacts list
s2c <- partner_actions[s1c,on = .(partner_id)]
if(diff > 0){
  s2c <- partner2_actions[s2c,on = .(partner2_id)]
}
names(s2c)

s2c[,Email := paste0(ExternalDataReference,"@email.prolific.co")]

write.csv(s2c,file = "play s2 contacts.csv",row.names = F)

### Diagnostic checks

s2c <- fread("play s2 contacts.csv")

s2c[,.N,p_belief]
s2c[,.N,signal][order(signal)]
s2c[,mean(reveal)]
s2c[,.N,group]
s2c[,mean(task),group]

s2c[,.(mean(partner_payment),.N),signal][order(signal)]

s2c[PROLIFIC_PID %in% s2c[duplicated(partner_id),partner_id],two_partners]

