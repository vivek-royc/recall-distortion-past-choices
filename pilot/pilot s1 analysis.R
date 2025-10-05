rm(list = ls())
library(dplyr)
library(data.table)
library(ggplot2)
library(stargazer)
library(xtable)
library(lfe)
library(latex2exp)
library(patchwork)
windowsFonts(palatino=windowsFont("Palatino Linotype"))


### Loading in data
setwd("C:/Users/vrc74/OneDrive - University of Cambridge/PhD/Year 3 paper/Analysis/Pilot/")

s1 <- readRDS("Data/s1 clean.rds")

### Going to simulate all the variables to make a big dataset

### Analysis starts here --------

ggplot(data = s1,aes(x = signal,fill = group,colour = group))+
  geom_histogram(alpha = 0.6)+
  labs(x = "Session 1 recall error",y = "Density",color = "Treatment",fill = "Treatment")+
  scale_y_continuous(limits = c(0,0.6),breaks = c(0.1*(0:4)))+
  theme_classic(base_family = "palatino")+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),strip.placement = "outside",axis.text.x = element_text(size = 12),
        strip.background = element_blank(),plot.title = element_text())


# Densities of recall by group
ggplot(data = s1,aes(x = recall1-signal,fill = group,colour = group))+
  geom_density(alpha = 0.6)+
  labs(x = "Session 1 recall error",y = "Density",color = "Treatment",fill = "Treatment")+
  scale_y_continuous(limits = c(0,0.6),breaks = c(0.1*(0:4)))+
  scale_x_continuous(limits = c(-7,7),breaks = c(-2*(1:3),0,2*(1:3)))+
  theme_classic(base_family = "palatino")+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),strip.placement = "outside",axis.text.x = element_text(size = 12),
        strip.background = element_blank(),plot.title = element_text())

ggsave("Figures/recall density.png",plot1,device = png)

summary(felm(I(recall1-signal) ~ group,data = s1))
summary(felm(I(recall1-signal) ~ 1 | 0 | (belief_treatment ~ group),data = s1))

# Memory loss
summary(lm(recall2 ~ recall1 + signal + treatment,data = dt)) # This only identifies the effect of the treatment if task_p is not equal to 0.5.
summary(lm(I(recall2-recall1) ~ signal + treatment,data = dt)) # Alternative specification

# Preference implementation

### Tables ------------

### Share of treatment group doing the task
s1[group == "treatment",mean(task)]
s1[is.na(task),.N]

### Recall by group ----

# Session 1
x <- s1[,.("$x$" = paste0(round(mean(signal,na.rm =T),1)," (",
                          round(sd(signal,na.rm =T)/sqrt(.N),1),")"),
           "$\\tilde x_1$" = paste0(round(mean(recall1,na.rm =T),1)," (",
                                    round(sd(recall1,na.rm =T)/sqrt(.N),1),")"),
           "$\\tilde x_1-x$" = paste0(round(mean(recall1-signal,na.rm =T),1)," (",
                                    round(sd(recall1-signal,na.rm =T)/sqrt(.N),1),")"),
           N = .N),
        .(Group = group)]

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

