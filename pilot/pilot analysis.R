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
setwd("C:/Users/vrc74/OneDrive - University of Cambridge/PhD/Year 3 paper/Analysis/Pilot/")

dt <- readRDS("Data/merged.rds")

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


summary(lm(recall1 ~ signal + group + p_belief,data = dt)) 

# Memory loss
summary(lm(recall2 ~ signal + group*factor(p_belief),data = dt)) # This only identifies the effect of the treatment if task_p is not equal to 0.5.
summary(lm(I(recall2-recall1) ~ group,data = dt)) # Alternative specification
library(lfe)
summary(felm(recall2 ~ signal | 0 | (belief_treatment ~ group),data = dt)) # TOT estimator

# Reveal treatment
summary(lm(recall2 ~ signal + group*reveal,data = dt)) # This only identifies the effect of the treatment if task_p is not equal to 0.5.


# Sentiment
summary(lm(task_senti1 ~ recall2,data = dt[group == "treatment"])) # Alternative specification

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
        .(Treatment = group)]

print(xtable(x,caption = "Signal and recall by treatment",
             label = "tab:results1",digits = 1),
      hline.after = c(-1,0,nrow(x)-1,nrow(x)),
      include.rownames = F,
      caption.placement = "top",
      booktabs = T,
      sanitize.text.function = function(x) {x})

# Manually adding p stars
t.test(I(recall1-signal) ~ group, data = dt)$p.value
t.test(I(recall2-signal) ~ group, data = dt)$p.value
t.test(I(recall2-recall1) ~ group, data = dt)$p.value

