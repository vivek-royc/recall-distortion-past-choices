rm(list = ls())
library(dplyr)
library(data.table)
library(ggplot2)
library(stargazer)
library(xtable)
library(latex2exp)
library(patchwork)
windowsFonts(palatino=windowsFont("Palatino Linotype"))


### Loading in data
setwd("C:/Users/vrc74/OneDrive - University of Cambridge/PhD/Year 3 paper/Data and code/Play 3/")

s1 <- s1("s1.rds")

### Going to simulate all the variables to make a big dataset

# Simulation parameters
n = 1500
task_p_50 = 0.75 # share of treatment group doing the task

maxid <- max(as.numeric(gsub("test","",s1$id)),na.rm = T)
ids <- paste0("test",(maxid+1):(n+maxid))
newdata <- data.table(id = ids)

newdata[,group := rep(c("control","treatment"),n/2)] # Simulating treatment
newdata[,reveal := sample(0:1,n,replace = T)] # Simulating reveal treatment
newdata[,n_add := ifelse(group == "treatment",sample(c(50,200),n,replace = T),50)] # Simulating reveal treatment

# Making a nicer treatment variable
newdata[,signal := ifelse(runif(n)<=0.98,sample(2:8,n,replace = T),sample(c(0:1,9:10),n,replace = T))] # Simulating signal

newdata[,task := rbinom(n,1,task_p_50)] # Simulating task preferences
newdata[group == "control",task := 1]

newdata[,p_belief := sample(c(0.25,0.5,0.75,1,1.25,5),1,prob = c(rep(0.18,5),0.1),replace = T)]

# Simulating recall
newdata[,recall1 := signal + case_when(group == "treatment" & task == 1 ~ ifelse(task == 1,1,-1)+
                                         rnorm(n,mean = 0,sd = 1.5),
                                       TRUE ~ rnorm(n,mean = 0,sd = 1))]
newdata[recall1<0,recall1 := 0]
newdata[recall1>10,recall1 := 10]

# Simulating session 2 recall
newdata[,recall2 := recall1 + case_when(group == "treatment" & task == 1 ~ ifelse(task == 1,1,-1)+
                                         rnorm(n,mean = 0,sd = 2.25),
                                       TRUE ~ rnorm(n,mean = 0,sd = 2))]

newdata[recall2<0,recall2 := 0]
newdata[recall2>10,recall2 := 10]

### Simulating pairs and payments

pairs <- newdata[group=="treatment"]
pairs[,partner_id := sample(newdata[group=="control"]$id,nrow(newdata[group=="control"]),replace = F)]
pairs <- pairs[,.(id,partner_id)]
pairs2 <- pairs[,.(id=partner_id,partner_id = id)]

pairs <- rbindlist(list(pairs,pairs2))

newdata <- newdata[pairs,on = .(id)]

# Making a dataset where we have partner IDs and actions
partner_actions <- newdata[,.(partner_id = id,partner_task = task,partner_signal = as.numeric(signal),partner_n = n_add)]

# Randomly generating payments as promised
partner_actions[,partner_payment := rbinom(n = nrow(partner_actions),
                                           size = 1,
                                           prob = 0.2+partner_signal*0.08)]

# Making the S2 contacts list
newdata <- newdata[partner_actions,on = .(partner_id)]

dt <- rbindlist(list(s1,newdata),fill = T)

saveRDS(dt,"sim data.rds")
### Analysis starts here --------

# Densities of recall by group
plot1 <- ggplot(data = dt,aes(x = recall1-signal,fill = group,colour = group))+
  geom_density(alpha = 0.6)+
  labs(x = "Session 1 recall error",y = "Density",color = "Treatment",fill = "Treatment")+
  scale_y_continuous(limits = c(0,0.5),breaks = c(0.1*(0:4)))+
  scale_x_continuous(limits = c(-7,7),breaks = c(-2*(1:3),0,2*(1:3)))+
  theme_classic(base_family = "palatino")+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),strip.placement = "outside",axis.text.x = element_text(size = 12),
        strip.background = element_blank(),plot.title = element_text())

plot2 <- ggplot(data = dt,aes(x = recall2-signal,fill = group,colour = group))+
  geom_density(alpha = 0.6)+
  labs(x = "Session 2 recall error",y = "Density",color = "Treatment",fill = "Treatment")+
  scale_y_continuous(limits = c(0,0.5),breaks = c(0.1*(0:4)))+
  scale_x_continuous(limits = c(-7,7),breaks = c(-2*(1:3),0,2*(1:3)))+
  theme_classic(base_family = "palatino")+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),strip.placement = "outside",axis.text.x = element_text(size = 12),
        strip.background = element_blank(),plot.title = element_text())

plot_recall <- plot1 + plot2 + plot_layout(axes = "collect",guides = "collect")

ggsave("Figures/recall density.png",plot_recall,device = png)

ggplot(data = dt,aes(x = recall2-recall1,fill = group,colour = group))+
  geom_density(alpha = 0.6)+
  labs(x = "Change in recall over time",y = "Density",color = "Treatment",fill = "Treatment")+
  theme_classic(base_family = "palatino")+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),strip.placement = "outside",axis.text.x = element_text(size = 12),
        strip.background = element_blank(),plot.title = element_text())

ggsave("Figures/recall change.png",plot_recall,device = png)


summary(lm(recall1 ~ signal + treatment,data = dt)) 

# Memory loss
summary(lm(recall2 ~ recall1 + signal + treatment,data = dt)) # This only identifies the effect of the treatment if task_p is not equal to 0.5.
summary(lm(I(recall2-recall1) ~ signal + treatment,data = dt)) # Alternative specification

# Preference implementation
summary(lm(I(recall2-recall1) ~ task_pref*mapping_pos + task_imp*mapping_pos,data = dt)) # Alternative specification

### Tables ------------


### Recall by group ----

# Session 1
x <- dt[,.("$x$" = paste0(round(mean(signal,na.rm =T),1)," (",
                          round(sd(signal,na.rm =T)/sqrt(.N),1),")"),
           "$\\tilde x_1$" = paste0(round(mean(recall1,na.rm =T),1)," (",
                                    round(sd(recall1,na.rm =T)/sqrt(.N),1),")"),
           "$\\tilde x_2$" = paste0(round(mean(recall2,na.rm =T),1)," (",
                                    round(sd(recall2,na.rm =T)/sqrt(.N),1),")"),
           "$\\tilde x_2-\\tilde x_1$" = paste0(round(mean(recall2-recall1,na.rm =T),1)," (",
                                    round(sd(recall2-recall1,na.rm =T)/sqrt(.N),1),")"),
           N = .N),
        .(Treatment = treatment)]

print(xtable(x,caption = "Signal and recall by treatment",
             label = "tab:results1",digits = 1),
      hline.after = c(-1,0,nrow(x)-1,nrow(x)),
      include.rownames = F,
      caption.placement = "top",
      booktabs = T,
      sanitize.text.function = function(x) {x})

# Manually adding p stars
t.test(recall1 ~ treatment, data = dt[treatment != "Hard task"])$p.value
t.test(recall1 ~ treatment, data = dt[treatment != "Easy task"])$p.value

t.test(recall2 ~ treatment, data = dt[treatment != "Hard task"])$p.value
t.test(recall2 ~ treatment, data = dt[treatment != "Easy  task"])$p.value

t.test(recall2)
t.test(I(recall2-recall1) ~ treatment, data = dt[treatment != "Hard task"])$p.value

