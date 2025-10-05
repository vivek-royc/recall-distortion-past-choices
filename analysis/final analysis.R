rm(list = ls())
library(dplyr)
library(data.table)
library(ggplot2)
library(xtable)
library(lfe)
library(latex2exp)
library(patchwork)
library(quantreg)
library(broom)
library(devtools)
library(stargazer)

### Loading in data
dt <- readRDS("data/clean/merged with pilot.rds")

# Comment this line out if doing descriptive table
dt <- dt[att1 == T & att2 == T]

### Analysis starts here --------

## Descriptive stats table

col1 <- dt[,.("Mean age" = mean(age,na.rm = T),
              "Median age" = median(age,na.rm = T),
              "Std. dev age" = sd(age,na.rm = T),
              "Male" = round(sum(sex == "Female",na.rm = T),0),
              "Ethnicity: white" = round(sum(ethn == "White",na.rm = T),0),
              "Employed" = round(sum(grepl("-|Due",emp),na.rm = T),0),
              "Mean altruism (0-10)" = mean(altruism,na.rm = T),
              "Mean risk (0-10)" = mean(risk,na.rm = T),
              "Mean patience (0-10)" = mean(patience,na.rm = T),
              "Assigned to \\textit{Treatment}" = round(sum(group == "treatment"),0),
              "Assigned to \\textit{Reveal}" = sum(reveal_treatment),
              "Completed optional task in \\textit{Treatment}" = round(sum(task == 1 & group == "treatment"),0),
              "Attended session 2" = round(sum(s2_finish),0),
              "Mean reward" = mean(total_bonus,na.rm = T) + 4.10,
              "Session 1 median duration (s)" = median(s1_time),
              "Session 2 median duration (s)" = median(s2_time,na.rm = T),
              "Failed attention checks" = sum(att1 = F | att2 == F))]

col2 <- dt[,.("Mean age" = "---",
              "Median age" = "---",
              "Std. dev age" = "---",
              "Male" = paste0(round(100*mean(sex == "Female",na.rm = T),1),"%"),
              "Ethnicity: white" = paste0(round(100*mean(ethn == "White",na.rm = T),1),"%"),
              "Employed" = paste0(round(100*mean(grepl("-|Due",emp),na.rm = T),1),"%"),
              "Mean altruism (0-10)" = "---",
              "Mean risk (0-10)" = "---",
              "Mean patience (0-10)" = "---",
              "Assigned to \\textit{Treatment}" = paste0(round(100*mean(group == "treatment"),1),"%"),
              "Assigned to \\textit{Reveal}" = paste0(round(100*sum(reveal_treatment)/sum(group == "treatment")),"%"),
              "Completed optional task in \\textit{Treatment}" = paste0(round(100*sum(task == 1 & group == "treatment")/sum(group == "treatment"),1),"%"),
              "Attended session 2" = paste0(round(100*mean(s2_finish),1),"%"),
              "Mean reward" = "---",
              "Session 1 median duration (s)" = "---",
              "Session 2 median duration (s)" = "---",
              "Failed attention checks" = "0%")]

col3 <- dt[,.("Mean age" = sum(!is.na(age)),
              "Median age" = sum(!is.na(age)),
              "Std. dev age" = sum(!is.na(age)),
              "Male %" = sum(!is.na(age)),
              "Ethnicity: white %" = sum(!is.na(ethn)),
              "Employed" = sum(!is.na(emp)),
              "Mean altruism (0-10)" = sum(!is.na(altruism)),
              "Mean risk (0-10)" = sum(!is.na(altruism)),
              "Mean patience (0-10)" = sum(!is.na(altruism)),
              "Assigned to \\textit{Treatment}" = sum(!is.na(group)),
              "Assigned to \\textit{Reveal}" = sum(group == "treatment"),
              "Chose tasks in \textit{Treatment}" = sum(group == "treatment"),
              "Attended session 2 %" = .N,
              "Mean reward" = sum(!is.na(total_bonus)),
              "Session 1 median duration (s)" = sum(!is.na(s1_time)),
              "Session 2 median duration (s)" = sum(!is.na(s2_time)),
              "Failed attention checks" = .N)]

x <- data.frame("Number" = unlist(col1[1,]),
                "Share" = paste(unlist(col2[1,])),
                "...of total observations" = unlist(col3[1,]))

print.xtable(xtable(x,caption = "Summary statistics",label = "tab:sumstats",digits = 2),caption.placement = "top",booktabs = T)


dt[att1 == F,.N]
dt[att2 == F,.N]

dt <- dt[att1 == T & att2 == T]
### Recall by group ----

# Session 1 table
x1 <- dt[,.("x" = paste0(round(mean(signal,na.rm =T),2)," (",
                          round(sd(signal,na.rm =T)/sqrt(.N),2),")"),
           "$\\tilde x_1$" = paste0(round(mean(recall1,na.rm =T),2)," (",
                                    round(sd(recall1,na.rm =T)/sqrt(.N),2),")"),
           "$|\\tilde x_1-x|$" = paste0(round(mean(abs(err1),na.rm =T),2)," (",
                                        round(sd(abs(err1),na.rm =T)/sqrt(.N),2),")"),
           "$\\tilde x_1-x$" = paste0(round(mean(recall1-signal,na.rm =T),2)," (",
                                        round(sd(recall1-signal,na.rm =T)/sqrt(.N),2),")"),
           N = .N),
        .(Group = group)]

print(xtable(x1,caption = "Signal and recall by treatment --- session 1",
             label = "tab:results1",digits = 2),
      hline.after = c(-1,0,nrow(x1)-1,nrow(x1)),
      include.rownames = F,
      caption.placement = "top",
      booktabs = T,
      sanitize.text.function = function(x) {x})

# Session 2 table
x2 <- dt[!is.na(recall2),.("x" = paste0(round(mean(signal,na.rm =T),2)," (",
                          round(sd(signal,na.rm =T)/sqrt(.N),2),")"),
           "$\\tilde x_2$" = paste0(round(mean(recall2,na.rm =T),2)," (",
                                    round(sd(recall2,na.rm =T)/sqrt(.N),2),")"),
           "$|\\tilde x_2-x|$" = paste0(round(mean(abs(err2),na.rm =T),2)," (",
                                        round(sd(abs(err2),na.rm =T)/sqrt(.N),2),")"),
           "$\\tilde x_2-x$" = paste0(round(mean(recall2-signal,na.rm =T),2)," (",
                                        round(sd(recall2-signal,na.rm =T)/sqrt(.N),2),")"),
           N = .N),
        .(Group = group)]

print(xtable(x2,caption = "Signal and recall by treatment --- session 2",
             label = "tab:results2",digits = 2),
      hline.after = c(-1,0,nrow(x2)-1,nrow(x2)),
      include.rownames = F,
      caption.placement = "top",
      booktabs = T,
      sanitize.text.function = function(x) {x})

dt[,group_full := case_when(group == "control" ~ "Control",
                            group == "treatment" & task == 0 ~ "Non-compliers",
                            TRUE ~ "Compliers")]


### Checking means for compliers and non-compliers (not to report)
x <- dt[,.("$x$" = paste0(round(mean(signal,na.rm =T),2)," (",
                          round(sd(signal,na.rm =T)/sqrt(.N),2),")"),
           "$\\tilde x_1$" = paste0(round(mean(recall1,na.rm =T),2)," (",
                                    round(sd(recall1,na.rm =T)/sqrt(.N),2),")"),
           "$\\tilde x_1-x$" = paste0(round(mean(err1,na.rm =T),2)," (",
                                        round(sd(err1,na.rm =T)/sqrt(.N),2),")"),
           "$\\tilde x_2$" = paste0(round(mean(recall2,na.rm =T),2)," (",
                                    round(sd(recall2,na.rm =T)/sqrt(.N),2),")"),
           "$\\tilde x_2-x$" = paste0(round(mean(err2,na.rm =T),2)," (",
                                        round(sd(err2,na.rm =T)/sqrt(.N),2),")"),
           N = .N),
        .(Group = group_full)]

x

# Densities of recall by group
x <- dt[,.(recall1 = mean(recall1),
           se1 = sd(recall1)/sqrt(.N),
           recall2 = mean(recall2,na.rm = T),
           se2 = sd(recall2,na.rm = T)/sqrt(.N),
           count1 = .N,
           count2 = sum(!is.na(recall2))),signal]
x[signal == 0,c("se1","se2") := list(NA_real_,NA_real_)]

x <- melt(x,
          measure.vars = list(c("recall1","recall2"),c("count1","count2"),c("se1","se2")),
          variable.name = "Session",
          value.name = c("Recall","count","se"))

ggplot(data = x,aes(x = signal,y = Recall,fill = Session))+
  geom_bar(stat = "identity",position = "dodge")+
  scale_fill_manual(values = c("#E03616","#5998C5"))+
  scale_colour_manual(values = c("#E03616","#5998C5"))+
  geom_errorbar(aes(ymin = Recall-qt(0.975, df = count - 1)*se,
                    ymax = Recall+qt(0.975, df = count - 1)*se),
                width = 0.2, position = position_dodge(0.9)) +
  geom_text(aes(x = signal,y = Recall-1.2,label = round(Recall,1),),position = position_dodge(width = 0.9),
            size = 4,family = "palatino",colour = "white")+
  labs(x = "x",y = "Average value of x recalled",color = "Session",fill = "Session")+
  scale_y_continuous(breaks = 0:10)+
  scale_x_continuous(breaks = 0:10)+
  theme_classic(base_family = "Helvetica")+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),strip.placement = "outside",axis.text.x = element_text(size = 12),
        strip.background = element_blank(),plot.title = element_text())

ggsave("figures/recall by x.png",device = png,height = 3,width = 7)

plot1 <- ggplot(data = dt,aes(x = err1,fill = group,colour = group))+
  geom_histogram(alpha = 0.6,stat = "count",position = "identity")+
  labs(x = "Session 1 recall error",y = "Count",color = "Group",fill = "Group")+
  scale_y_continuous(limits = c(0,250))+
  scale_fill_manual(values = c("#E03616","#5998C5"))+
  scale_colour_manual(values = c("#E03616","#5998C5"))+
  # scale_x_discrete(limits = c(-7,7),breaks = c(-2*(1:3),0,2*(1:3)))+
  theme_classic(base_family = "Helvetica")+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),strip.placement = "outside",axis.text.x = element_text(size = 12),
        strip.background = element_blank(),plot.title = element_text())

plot2 <- ggplot(data = dt,aes(x = err2,fill = group,colour = group))+
  geom_histogram(alpha = 0.6,stat = "count",position = "identity")+
  labs(x = "Session 2 recall error",y = "Count",color = "Group",fill = "Group")+
  scale_fill_manual(values = c("#E03616","#5998C5"))+
  scale_colour_manual(values = c("#E03616","#5998C5"))+
  scale_y_continuous(limits = c(0,250))+
    # scale_x_discrete(limits = c(-7,7),breaks = c(-2*(1:3),0,2*(1:3)))+
  theme_classic(base_family = "Helvetica")+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),strip.placement = "outside",axis.text.x = element_text(size = 12),
        strip.background = element_blank(),plot.title = element_text())

plot_recall <- plot1 + plot2 + plot_layout(axes = "collect",guides = "collect")

ggsave("figures/recall density.png",plot_recall,device = png,height = 3,width = 7)

ggplot(data = dt,aes(x = recall2-recall1,fill = group,colour = group))+
  geom_histogram(alpha = 0.6,stat = "count",position = "identity")+
  labs(x = "Change in recall over time",y = "Count",color = "Group",fill = "Group")+
  scale_fill_manual(values = c("#E03616","#5998C5"))+
  scale_colour_manual(values = c("#E03616","#5998C5"))+
    theme_classic(base_family = "Helvetica")+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),strip.placement = "outside",axis.text.x = element_text(size = 12),
        strip.background = element_blank(),plot.title = element_text())

ggsave("figures/recall change.png",plot_recall,device = png,height = 3,width = 7)


## Session 1 recall -----
summary(rec1.1 <- lm(I(recall1) ~ factor(signal) + factor(p_belief) + group,data = dt)) 
summary(rec1.2 <- felm(I(recall1) ~ factor(signal) + factor(p_belief)| 0 | (belief_treatment ~ group),data = dt)) 

stargazer(rec1.1,rec1.2,
          style = "aer",no.space = T,
          dep.var.caption = "",
          title = "OLS regressions for treatment effect on recall in session 1")

summary(rec1.1 <- lm(I(recall1) ~ factor(signal) + factor(p_belief) + group*sex,data = dt)) 


### Variance in session 1
x <- dt[,.("$x$" = round(sd(signal,na.rm =T),2),
           "$\\tilde x_1$" = round(sd(recall1,na.rm =T),2),
           "$\\tilde x_1-x$" = round(sd(err1,na.rm =T),2),
           N = .N),
        .(Treatment = group)]

x <- rbind(x,t(c("$p$-value",round(var.test(signal ~ group,data = dt)$p.value,3),
                 round(var.test(recall1 ~ group,data = dt)$p.value,3),
                 round(var.test(err1 ~ group,data = dt)$p.value,3),"")),use.names = F)

print(xtable(x,caption = "Standard deviation of $x$ and $\\tilde x_1$ by group",
             label = "tab:var1",digits = 2),
      hline.after = c(-1,0,nrow(x)-1,nrow(x)),
      include.rownames = F,
      caption.placement = "top",
      booktabs = T,
      sanitize.text.function = function(x) {x})


## Session 2 recall
summary(rec2.1 <- lm(I(recall2) ~ factor(signal) + factor(p_belief) + group,data = dt)) 
summary(rec2.2 <- felm(I(recall2) ~ factor(signal) + factor(p_belief)| 0 | (belief_treatment ~ group),data = dt)) 
summary(rec2.3 <- felm(I(recall2-recall1) ~ group + factor(p_belief),data = dt)) # Alternative specification
summary(rec2.4 <- felm(I(recall2-recall1) ~ factor(p_belief)| 0 | (belief_treatment ~ group),data = dt)) 
summary(rec2.5 <- felm(recall2 ~ factor(recall1) + factor(signal) + group + factor(p_belief),data = dt)) # Alternative specification
summary(rec2.6 <- felm(recall2 ~ factor(recall1) + factor(signal) + factor(p_belief) | 0 | (belief_treatment ~ group),data = dt)) # Alternative specification

stargazer(rec2.1,rec2.2,rec2.3,rec2.4,rec2.5,rec2.6,
          keep = "p_belief|treatment|Const",
          style = "aer",no.space = T,
          dep.var.caption = "",
          "OLS regressions for treatment effect on recall in session 2",
          column.labels = rep(c("ATE","ATT"),3))

## Session 2 variance 

x <- dt[,.("$\\tilde x_2$" = round(sd(recall2,na.rm =T),2),
           "$\\tilde x_2-x$" = round(sd(err2,na.rm =T),2),
           "$\\tilde x_2-\\tilde x_1$" = round(sd(recall2-recall1,na.rm =T),2),
           N = .N),
        .(Treatment = group)]

x <- rbind(x,t(c("$p$-value",
                 round(var.test(recall2 ~ group,data = dt)$p.value,3),
                 round(var.test(err2 ~ group,data = dt)$p.value,3),
                 round(var.test(recall2-recall1 ~ group,data = dt)$p.value,3),"")),use.names = F)

print(xtable(x,caption = "Standard deviation of $\\tilde x_2$ by group",
             label = "tab:var2",digits = 2),
      hline.after = c(-1,0,nrow(x)-1,nrow(x)),
      include.rownames = F,
      caption.placement = "top",
      booktabs = T,
      sanitize.text.function = function(x) {x})

### Reveal treatment ----

x <- dt[group == "treatment",.("$\\tilde x_1$" = paste0(round(mean(recall1,na.rm =T),1)," (",
                                    round(sd(recall1,na.rm =T)/sqrt(.N),1),")"),
                               "$\\tilde x_2$" = paste0(round(mean(recall2,na.rm =T),1)," (",
                                                        round(sd(recall2,na.rm =T)/sqrt(.N),1),")"),
                               "$\\tilde x_2-\\tilde x_1$" = paste0(round(mean(recall2-recall1,na.rm =T),1)," (",
                                                round(sd(recall2-recall1,na.rm =T)/sqrt(.N),1),")"),
                               "$N$" = .N),
        .(reveal)]

x <- rbind(x,t(c("$p$-value",
                 round(t.test(recall1 ~ reveal,data = dt[group == "treatment"])$p.value,3),
                 round(t.test(recall2 ~ reveal,data = dt[group == "treatment"])$p.value,3),
                 round(t.test(recall2-recall1 ~ reveal,data = dt[group == "treatment"])$p.value,3),"")),use.names = F)


print(xtable(x,caption = "Signal and recall by revelation treatment within treatment group",
             label = "tab:reveal",digits = 1),
      hline.after = c(-1,0,nrow(x)-1,nrow(x)),
      include.rownames = F,
      caption.placement = "top",
      booktabs = T,
      sanitize.text.function = function(x) {x})

## Examining variance

x <- dt[group == "treatment",.("$\\tilde x_1$" = round(sd(recall1,na.rm =T),3),
                               "$\\tilde x_2$" = round(sd(recall2,na.rm =T),3),
                               "$\\tilde x_2-\\tilde x_1$" = round(sd(recall2-recall1,na.rm =T),3),
                               "$N$" = .N),
        .(reveal)]



### Heterogeneous treatment effects --------

set.seed(94)

results_1 <- list()
results_2 <- list()
results_3 <- list()
for(i in 1:2000){
  dt[,recall1c := recall1 + runif(.N,min=0,max=0.999999999)]
  dt[,recall2c := recall2 + runif(.N,min=0,max=0.999999999)]
  
  summary(rq1 <- rq(recall1c ~ signal + factor(p_belief) + group,data = dt,tau = seq(0.1,0.9,by = 0.2))) 
  summary(rq2 <- rq(recall2c ~ signal + factor(p_belief) + group,data = dt,tau = seq(0.1,0.9,by = 0.2))) 
  summary(rq3 <- rq(I(recall2c-recall1c) ~ signal + factor(p_belief) + group,data = dt,tau = seq(0.1,0.9,by = 0.2))) 
  
  results_1[[i]] <- cbind(sapply(summary(rq1),
                             function(x) x$coefficients[["grouptreatment",1]]),
                      sapply(summary(rq1),
                             function(x) x$coefficients[["grouptreatment",2]]),
                      sapply(summary(rq1),
                             function(x) x$coefficients[["grouptreatment",3]]))
  results_2[[i]] <- cbind(sapply(summary(rq2),
                             function(x) x$coefficients[["grouptreatment",1]]),
                      sapply(summary(rq2),
                             function(x) x$coefficients[["grouptreatment",2]]),
                      sapply(summary(rq2),
                             function(x) x$coefficients[["grouptreatment",3]]))
  results_3[[i]] <- cbind(sapply(summary(rq3),
                             function(x) x$coefficients[["grouptreatment",1]]),
                      sapply(summary(rq3),
                             function(x) x$coefficients[["grouptreatment",2]]),
                      sapply(summary(rq3),
                             function(x) x$coefficients[["grouptreatment",3]]))
}


results_1 <- Reduce("+",results_1)/2000
results_2 <- Reduce("+",results_2)/2000
results_3 <- Reduce("+",results_3)/2000

results <- list(results_1,results_2,results_3)

results <- lapply(results,function(x){
  sig <- case_when(x[,1]/x[,2] > qt(0.01/2,df = 1061-8,lower.tail = F) ~ "***",
                   x[,1]/x[,2] > qt(0.05/2,df = 1061-8,lower.tail = F) ~ "**",
                   x[,1]/x[,2] > qt(0.1/2,df = 1061-8,lower.tail = F) ~ "*",
                     TRUE ~ "")

  y <- rep(NA,5)
  for (i in 1:5){
    y[i] <- paste0(round(x[i,1],3),sig," (",round(x[i,2],3),")")
  }
  return(y)
})


# Extracting coefficients from each model

store <- matrix(nrow = 6, ncol = 3)
rownames(store) <- c("$10^{th}$", "$30^{th}$", "$50^{th}$", "$70^{th}$", "$90^{th}$", "N")
colnames(store) <- c("$\\tilde x_1$", "$\\tilde x_2$", "$\\tilde x_2-\\tilde x_1$")

# Filling in the matrix with coefficients
store[1:5, 1] <- results[[1]]
store[1:5, 2] <- results[[2]]
store[1:5, 3] <- results[[3]]

# Adding the number of observations at the bottom of the matrix
store[6, ] <- c(NROW(rq1$model), NROW(rq2$model), NROW(rq3$model))

# Convert the matrix to a data frame for xtable
results_df <- as.data.frame(store)

# Create the LaTeX code for the table
print(xtable(results_df, caption = "Quantile regression estimates of ATEs",
             label = "tab:qreg", digits = 3), 
      include.rownames = TRUE, 
      include.colnames = TRUE, 
      booktabs = TRUE, 
      caption.placement = "top",
      sanitize.text.function = function(x){x},
      sanitize.rownames.function = function(x){x},
      comment = FALSE)


### Charts

# Create a data frame for each matrix
df_results_1 <- data.frame(Percentile = c(10, 30, 50, 70, 90),
                           TreatmentEffect = results_1[, 1],
                           SE = results_1[, 2])
df_results_2 <- data.frame(Percentile = c(10, 30, 50, 70, 90),
                           TreatmentEffect = results_2[, 1],
                           SE = results_2[, 2])
df_results_3 <- data.frame(Percentile = c(10, 30, 50, 70, 90),
                           TreatmentEffect = results_3[, 1],
                           SE = results_3[, 2])

# Create the bar charts
p1 <- ggplot(df_results_1, aes(x = Percentile, y = TreatmentEffect)) +
  geom_bar(stat = "identity", fill = "#E03616") +
  geom_errorbar(aes(ymin = TreatmentEffect - 1.96 * SE,
                    ymax = TreatmentEffect + 1.96 * SE),
                width = 0.2, color = "black") +
  scale_y_continuous(limits = c(-0.2,0.9))+
  labs(x = "Percentile", y = "Treatment effect",
       title = "Session 1 recall")+
  theme_classic(base_family = "Helvetica")+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),strip.placement = "outside",axis.text.x = element_text(size = 12),
        strip.background = element_blank(),plot.title = element_text())


p2 <- ggplot(df_results_2, aes(x = Percentile, y = TreatmentEffect)) +
  geom_bar(stat = "identity", fill = "#5998C5") +
  geom_errorbar(aes(ymin = TreatmentEffect - 1.96 * SE,
                    ymax = TreatmentEffect + 1.96 * SE),
                width = 0.2, color = "black") +
  scale_y_continuous(limits = c(-0.2,0.9))+
  labs(x = "Percentile", y = "Treatment effect",
       title = "Session 2 recall")+
  theme_classic(base_family = "Helvetica")+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),strip.placement = "outside",axis.text.x = element_text(size = 12),
        strip.background = element_blank(),plot.title = element_text())


p3 <- ggplot(df_results_3, aes(x = Percentile, y = TreatmentEffect)) +
  geom_bar(stat = "identity", fill = "#9AE19D") +
  geom_errorbar(aes(ymin = TreatmentEffect - 1.96 * SE,
                    ymax = TreatmentEffect + 1.96 * SE),
                width = 0.2, color = "black") +
  scale_y_continuous(limits = c(-0.2,0.9))+
  labs(x = "Percentile", y = "Treatment effect",
       title = "Change in recall from session 1 to 2")+
  theme_classic(base_family = "Helvetica")+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),strip.placement = "outside",axis.text.x = element_text(size = 12),
        strip.background = element_blank(),plot.title = element_text())


# Arrange the plots side by side
plot_quantile <- p1 + p2 + p3 + plot_layout(axes = "collect_y",guides = "collect",nrow = 2)

ggsave("figures/quantile plot.png",plot_quantile,device = png,height = 6,width = 5)


### Sex ----

summary(g1m <- lm(recall1 ~ factor(signal) + factor(p_belief) + group,data = dt[sex=="Male"])) 
summary(g1f <- lm(recall1 ~ factor(signal) + factor(p_belief) + group,data = dt[sex=="Female"])) 
summary(g1diff <- lm(recall1 ~ factor(signal)*sex + factor(p_belief)*sex + group*sex,data = dt)) 
summary(g2m <- lm(recall2 ~ factor(signal) + factor(p_belief) + group,data = dt[sex=="Male"])) 
summary(g2f <- lm(recall2 ~ factor(signal) + factor(p_belief) + group,data = dt[sex=="Female"])) 
summary(g2diff <- lm(recall2 ~ factor(signal)*sex + factor(p_belief)*sex + group*sex,data = dt)) 
summary(g3m <- lm(I(recall2-recall1) ~ factor(signal) + factor(p_belief) + group,data = dt[sex=="Male"])) 
summary(g3f <- lm(I(recall2-recall1) ~ factor(signal) + factor(p_belief) + group,data = dt[sex=="Female"])) 
summary(g3diff <- lm(I(recall2-recall1) ~ factor(signal)*sex + factor(p_belief)*sex + group*sex,data = dt)) 

coefs <- matrix(NA,2,3)

coefs[,1] <- sapply(list(summary(g1f)$coefficients,
                          summary(g1m)$coefficients),
                     function(x){ paste0(round(x[["grouptreatment",1]],3),
                                        case_when(x[["grouptreatment",4]]<0.01 ~ "***",
                                                  x[["grouptreatment",4]]<0.05 ~ "**",
                                                  x[["grouptreatment",4]]<0.1 ~ "**",
                                                  TRUE ~ ""),
                                        " (",round(x[["grouptreatment",2]],3),")")})

coefs[,2] <- sapply(list(summary(g2f)$coefficients,
                           summary(g2m)$coefficients),
                      function(x){ paste0(round(x[["grouptreatment",1]],3),
                                          case_when(x[["grouptreatment",4]]<0.01 ~ "***",
                                                    x[["grouptreatment",4]]<0.05 ~ "**",
                                                    x[["grouptreatment",4]]<0.1 ~ "**",
                                                    TRUE ~ ""),
                                          " (",round(x[["grouptreatment",2]],3),")")})

coefs[,3] <- sapply(list(summary(g3f)$coefficients,
                           summary(g3m)$coefficients),
                      function(x){ paste0(round(x[["grouptreatment",1]],3),
                                          case_when(x[["grouptreatment",4]]<0.01 ~ "***",
                                                    x[["grouptreatment",4]]<0.05 ~ "**",
                                                    x[["grouptreatment",4]]<0.1 ~ "**",
                                                    TRUE ~ ""),
                                          " (",round(x[["grouptreatment",2]],3),")")})

coefs <- rbind(coefs,
               t(sapply(list(summary(g1diff)$coefficients,
                           summary(g2diff)$coefficients,
                           summary(g3diff)$coefficients),
                           function(x){ paste0(round(-x[["sexMale:grouptreatment",1]],3),
                                          case_when(x[["sexMale:grouptreatment",4]]<0.01 ~ "***",
                                                    x[["sexMale:grouptreatment",4]]<0.05 ~ "**",
                                                    x[["sexMale:grouptreatment",4]]<0.1 ~ "**",
                                                    TRUE ~ ""),
                                          " (",round(x[["sexMale:grouptreatment",2]],3),")")})))

coefs <- rbind(coefs,c(NROW(g1diff$model), NROW(g2diff$model), NROW(g2diff$model)))

# Convert the matrix to a data frame for xtable
coefs <- as.data.frame(coefs)

rownames(coefs) <- c("Female", "Male", "Difference","N")
colnames(coefs) <- c("$\\tilde x_1$", "$\\tilde x_2$", "$\\tilde x_2-\\tilde x_1$")

# Create the LaTeX code for the table
print(xtable(coefs, caption = "Treatment effects by sex",
             label = "tab:regsex", digits = 3), 
      include.rownames = TRUE, 
      include.colnames = TRUE, 
      booktabs = TRUE, 
      caption.placement = "top",
      sanitize.text.function = function(x){x},
      sanitize.rownames.function = function(x){x},
      comment = FALSE)


## ATTs for sex

dt[,inter := belief_treatment*I(sex=="Male")]

summary(g1m <- felm(recall1 ~ factor(signal) + factor(p_belief) | 0 | (belief_treatment ~ group),data = dt[sex=="Male"])) 
summary(g1f <- felm(recall1 ~ factor(signal) + factor(p_belief) | 0 | (belief_treatment ~ group),data = dt[sex=="Female"])) 
summary(g1diff <- felm(recall1 ~ factor(signal)*sex + factor(p_belief)*sex | 0 | (inter|belief_treatment ~ group*sex),data = dt)) 
summary(g2m <- felm(recall2 ~ factor(signal) + factor(p_belief) | 0 | (belief_treatment ~ group),data = dt[sex=="Male"])) 
summary(g2f <- felm(recall2 ~ factor(signal) + factor(p_belief) | 0 | (belief_treatment ~ group),data = dt[sex=="Female"])) 
summary(g2diff <- felm(recall2 ~ factor(signal)*sex + factor(p_belief)*sex | 0 | (inter|belief_treatment ~ group*sex),data = dt)) 
summary(g3m <- felm(I(recall2-recall1) ~ factor(signal) + factor(p_belief) | 0 | (belief_treatment ~ group),data = dt[sex=="Male"])) 
summary(g3f <- felm(I(recall2-recall1) ~ factor(signal) + factor(p_belief) | 0 | (belief_treatment ~ group),data = dt[sex=="Female"])) 
summary(g3diff <- felm(I(recall2-recall1) ~ factor(signal)*sex + factor(p_belief)*sex | 0 | (inter|belief_treatment ~ group*sex),data = dt)) 


coefs <- matrix(NA,2,3)

coefs[,1] <- sapply(list(summary(g1f)$coefficients,
                         summary(g1m)$coefficients),
                    function(x){ paste0(round(x[["`belief_treatment(fit)`",1]],3),
                                        case_when(x[["`belief_treatment(fit)`",4]]<0.01 ~ "***",
                                                  x[["`belief_treatment(fit)`",4]]<0.05 ~ "**",
                                                  x[["`belief_treatment(fit)`",4]]<0.1 ~ "**",
                                                  TRUE ~ ""),
                                        " (",round(x[["`belief_treatment(fit)`",2]],3),")")})

coefs[,2] <- sapply(list(summary(g2f)$coefficients,
                         summary(g2m)$coefficients),
                    function(x){ paste0(round(x[["`belief_treatment(fit)`",1]],3),
                                        case_when(x[["`belief_treatment(fit)`",4]]<0.01 ~ "***",
                                                  x[["`belief_treatment(fit)`",4]]<0.05 ~ "**",
                                                  x[["`belief_treatment(fit)`",4]]<0.1 ~ "**",
                                                  TRUE ~ ""),
                                        " (",round(x[["`belief_treatment(fit)`",2]],3),")")})

coefs[,3] <- sapply(list(summary(g3f)$coefficients,
                         summary(g3m)$coefficients),
                    function(x){ paste0(round(x[["`belief_treatment(fit)`",1]],3),
                                        case_when(x[["`belief_treatment(fit)`",4]]<0.01 ~ "***",
                                                  x[["`belief_treatment(fit)`",4]]<0.05 ~ "**",
                                                  x[["`belief_treatment(fit)`",4]]<0.1 ~ "**",
                                                  TRUE ~ ""),
                                        " (",round(x[["`belief_treatment(fit)`",2]],3),")")})

coefs <- rbind(coefs,
               t(sapply(list(summary(g1diff)$coefficients,
                             summary(g2diff)$coefficients,
                             summary(g3diff)$coefficients),
                        function(x){ paste0(round(-x[["`inter(fit)`",1]],3),
                                            case_when(x[["`inter(fit)`",4]]<0.01 ~ "***",
                                                      x[["`inter(fit)`",4]]<0.05 ~ "**",
                                                      x[["`inter(fit)`",4]]<0.1 ~ "**",
                                                      TRUE ~ ""),
                                            " (",round(x[["`inter(fit)`",2]],3),")")})))

coefs <- rbind(coefs,c(NROW(g1diff$residuals), NROW(g2diff$residuals), NROW(g2diff$residuals)))

# Convert the matrix to a data frame for xtable
coefs <- as.data.frame(coefs)

rownames(coefs) <- c( "Female", "Male", "Difference","N")
colnames(coefs) <- c("$\\tilde x_1$", "$\\tilde x_2$", "$\\tilde x_2-\\tilde x_1$")

# Create the LaTeX code for the table
print(xtable(coefs, caption = "ATTs by sex",
             label = "tab:regsexATT", digits = 3), 
      include.rownames = TRUE, 
      include.colnames = TRUE, 
      booktabs = TRUE, 
      caption.placement = "top",
      sanitize.text.function = function(x){x},
      sanitize.rownames.function = function(x){x},
      comment = FALSE)


### Altruism ----

summary(g1m <- lm(recall1 ~ factor(signal) + factor(p_belief) + group,data = dt[altruism>7])) 
summary(g1f <- lm(recall1 ~ factor(signal) + factor(p_belief) + group,data = dt[altruism<=7])) 
summary(g1diff <- lm(recall1 ~ factor(signal)*I(altruism>7) + factor(p_belief)*I(altruism>7) + group*I(altruism>7),data = dt)) 
summary(g2m <- lm(recall2 ~ factor(signal) + factor(p_belief) + group,data = dt[altruism>7])) 
summary(g2f <- lm(recall2 ~ factor(signal) + factor(p_belief) + group,data = dt[altruism<=7])) 
summary(g2diff <- lm(recall2 ~ factor(signal)*I(altruism>7) + factor(p_belief)*I(altruism>7) + group*I(altruism>7),data = dt)) 
summary(g3m <- lm(I(recall2-recall1) ~ factor(signal) + factor(p_belief) + group,data = dt[altruism>7])) 
summary(g3f <- lm(I(recall2-recall1) ~ factor(signal) + factor(p_belief) + group,data = dt[altruism<=7])) 
summary(g3diff <- lm(I(recall2-recall1) ~ factor(signal)*I(altruism>7) + factor(p_belief)*I(altruism>7) + group*I(altruism>7),data = dt)) 

coefs <- matrix(NA,2,3)

coefs[,1] <- sapply(list(summary(g1f)$coefficients,
                         summary(g1m)$coefficients),
                    function(x){ paste0(round(x[["grouptreatment",1]],3),
                                        case_when(x[["grouptreatment",4]]<0.01 ~ "***",
                                                  x[["grouptreatment",4]]<0.05 ~ "**",
                                                  x[["grouptreatment",4]]<0.1 ~ "**",
                                                  TRUE ~ ""),
                                        " (",round(x[["grouptreatment",2]],3),")")})

coefs[,2] <- sapply(list(summary(g2f)$coefficients,
                         summary(g2m)$coefficients),
                    function(x){ paste0(round(x[["grouptreatment",1]],3),
                                        case_when(x[["grouptreatment",4]]<0.01 ~ "***",
                                                  x[["grouptreatment",4]]<0.05 ~ "**",
                                                  x[["grouptreatment",4]]<0.1 ~ "**",
                                                  TRUE ~ ""),
                                        " (",round(x[["grouptreatment",2]],3),")")})

coefs[,3] <- sapply(list(summary(g3f)$coefficients,
                         summary(g3m)$coefficients),
                    function(x){ paste0(round(x[["grouptreatment",1]],3),
                                        case_when(x[["grouptreatment",4]]<0.01 ~ "***",
                                                  x[["grouptreatment",4]]<0.05 ~ "**",
                                                  x[["grouptreatment",4]]<0.1 ~ "**",
                                                  TRUE ~ ""),
                                        " (",round(x[["grouptreatment",2]],3),")")})

coefs <- rbind(coefs,
               t(sapply(list(summary(g1diff)$coefficients,
                             summary(g2diff)$coefficients,
                             summary(g3diff)$coefficients),
                        function(x){ paste0(round(-x[["I(altruism > 7)TRUE:grouptreatment",1]],3),
                                            case_when(x[["I(altruism > 7)TRUE:grouptreatment",4]]<0.01 ~ "***",
                                                      x[["I(altruism > 7)TRUE:grouptreatment",4]]<0.05 ~ "**",
                                                      x[["I(altruism > 7)TRUE:grouptreatment",4]]<0.1 ~ "**",
                                                      TRUE ~ ""),
                                            " (",round(x[["I(altruism > 7)TRUE:grouptreatment",2]],3),")")})))

coefs <- rbind(coefs,c(NROW(g1diff$residuals), NROW(g2diff$residuals), NROW(g2diff$residuals)))

# Convert the matrix to a data frame for xtable
coefs <- as.data.frame(coefs)

rownames(coefs) <- c( "Avg or below altruism", "Above avg altruism", "Difference","N")
colnames(coefs) <- c("$\\tilde x_1$", "$\\tilde x_2$", "$\\tilde x_2-\\tilde x_1$")

# Create the LaTeX code for the table
print(xtable(coefs, caption = "ATEs by self-reported altruism score",
             label = "tab:regaltruism", digits = 3), 
      include.rownames = TRUE, 
      include.colnames = TRUE, 
      booktabs = TRUE, 
      caption.placement = "top",
      sanitize.text.function = function(x){x},
      sanitize.rownames.function = function(x){x},
      comment = FALSE)


## ATTs for altruism

dt[,inter := belief_treatment*I(altruism>7)]

summary(g1m <- felm(recall1 ~ factor(signal) + factor(p_belief) | 0 | (belief_treatment ~ group),data = dt[altruism>7])) 
summary(g1f <- felm(recall1 ~ factor(signal) + factor(p_belief) | 0 | (belief_treatment ~ group),data = dt[altruism<=7])) 
summary(g1diff <- felm(recall1 ~ factor(signal)*I(altruism>7) + factor(p_belief)*I(altruism>7) | 0 | (inter|belief_treatment ~ group*I(altruism>7)),data = dt)) 
summary(g2m <- felm(recall2 ~ factor(signal) + factor(p_belief) | 0 | (belief_treatment ~ group),data = dt[altruism>7])) 
summary(g2f <- felm(recall2 ~ factor(signal) + factor(p_belief) | 0 | (belief_treatment ~ group),data = dt[altruism<=7])) 
summary(g2diff <- felm(recall2 ~ factor(signal)*I(altruism>7) + factor(p_belief)*I(altruism>7) | 0 | (inter|belief_treatment ~ group*I(altruism>7)),data = dt)) 
summary(g3m <- felm(I(recall2-recall1) ~ factor(signal) + factor(p_belief) | 0 | (belief_treatment ~ group),data = dt[altruism>7])) 
summary(g3f <- felm(I(recall2-recall1) ~ factor(signal) + factor(p_belief) | 0 | (belief_treatment ~ group),data = dt[altruism<=7])) 
summary(g3diff <- felm(I(recall2-recall1) ~ factor(signal)*I(altruism>7) + factor(p_belief)*I(altruism>7) | 0 | (inter|belief_treatment ~ group*I(altruism>7)),data = dt)) 


coefs <- matrix(NA,2,3)

coefs[,1] <- sapply(list(summary(g1f)$coefficients,
                         summary(g1m)$coefficients),
                    function(x){ paste0(round(x[["`belief_treatment(fit)`",1]],3),
                                        case_when(x[["`belief_treatment(fit)`",4]]<0.01 ~ "***",
                                                  x[["`belief_treatment(fit)`",4]]<0.05 ~ "**",
                                                  x[["`belief_treatment(fit)`",4]]<0.1 ~ "**",
                                                  TRUE ~ ""),
                                        " (",round(x[["`belief_treatment(fit)`",2]],3),")")})

coefs[,2] <- sapply(list(summary(g2f)$coefficients,
                         summary(g2m)$coefficients),
                    function(x){ paste0(round(x[["`belief_treatment(fit)`",1]],3),
                                        case_when(x[["`belief_treatment(fit)`",4]]<0.01 ~ "***",
                                                  x[["`belief_treatment(fit)`",4]]<0.05 ~ "**",
                                                  x[["`belief_treatment(fit)`",4]]<0.1 ~ "**",
                                                  TRUE ~ ""),
                                        " (",round(x[["`belief_treatment(fit)`",2]],3),")")})

coefs[,3] <- sapply(list(summary(g3f)$coefficients,
                         summary(g3m)$coefficients),
                    function(x){ paste0(round(x[["`belief_treatment(fit)`",1]],3),
                                        case_when(x[["`belief_treatment(fit)`",4]]<0.01 ~ "***",
                                                  x[["`belief_treatment(fit)`",4]]<0.05 ~ "**",
                                                  x[["`belief_treatment(fit)`",4]]<0.1 ~ "**",
                                                  TRUE ~ ""),
                                        " (",round(x[["`belief_treatment(fit)`",2]],3),")")})

coefs <- rbind(coefs,
               t(sapply(list(summary(g1diff)$coefficients,
                             summary(g2diff)$coefficients,
                             summary(g3diff)$coefficients),
                        function(x){ paste0(round(-x[["`inter(fit)`",1]],3),
                                            case_when(x[["`inter(fit)`",4]]<0.01 ~ "***",
                                                      x[["`inter(fit)`",4]]<0.05 ~ "**",
                                                      x[["`inter(fit)`",4]]<0.1 ~ "**",
                                                      TRUE ~ ""),
                                            " (",round(x[["`inter(fit)`",2]],3),")")})))

coefs <- rbind(coefs,c(NROW(g1diff$residuals), NROW(g2diff$residuals), NROW(g2diff$residuals)))

# Convert the matrix to a data frame for xtable
coefs <- as.data.frame(coefs)

rownames(coefs) <- c( "Avg or below altruism", "Above avg altruism", "Difference","N")
colnames(coefs) <- c("$\\tilde x_1$", "$\\tilde x_2$", "$\\tilde x_2-\\tilde x_1$")

# Create the LaTeX code for the table
print(xtable(coefs, caption = "ATTs by self-reported altruism score",
             label = "tab:regaltruism", digits = 3), 
      include.rownames = TRUE, 
      include.colnames = TRUE, 
      booktabs = TRUE, 
      caption.placement = "top",
      sanitize.text.function = function(x){x},
      sanitize.rownames.function = function(x){x},
      comment = FALSE)


# Recall confidence
summary(conf2 <- lm(recall2.conf ~ I(abs(err2))*group + sex,data=dt))
summary(conf1 <- lm(recall1.conf ~ I(abs(err1))*group + sex,data=dt))

stargazer(conf1,conf2,
          style = "aer",no.space = T,
          dep.var.caption = "",
          dep.var.labels = c("Confidence in $\\tilde x_1$","Confidence in $\\tilde x_2$"),
          title = "Regressions for confidence in recall")

x <- dt[,.(conf1 = mean(recall1.conf,na.rm = T), 
           se1 = sd(recall1.conf,na.rm = T)/sqrt(.N),
           conf2 = mean(recall2.conf,na.rm = T), 
           se2 = sd(recall2.conf,na.rm = T)/sqrt(.N),
           count = .N),
        ,.(Group = group)]

x <- melt(x,measure.vars = list(c("conf1","conf2"),c("se1","se2")),value.name = c("conf","se"),variable.name = "Session")

ggplot(data = x,aes(x = Session,y = conf,fill = Group))+
  geom_bar(stat = "identity",position = "dodge")+
  scale_fill_manual(values = c("#E03616","#5998C5"))+
  scale_colour_manual(values = c("#E03616","#5998C5"))+
  geom_errorbar(aes(ymin = conf-qt(0.975, df = count - 1)*se,
                    ymax = conf+qt(0.975, df = count - 1)*se),
                width = 0.2, position = position_dodge(0.9)) +
  geom_text(aes(x = Session,y = conf-12,label = round(conf,1),),position = position_dodge(width = 0.9),
            size = 4,family = "palatino",colour = "white")+
  labs(x = "Session",y = "Average confidence score (0-100)",color = "Group",fill = "Group")+
  # scale_y_continuous(breaks = 0:10)+
  theme_classic(base_family = "Helvetica")+
  theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),strip.placement = "outside",axis.text.x = element_text(size = 12),
        strip.background = element_blank(),plot.title = element_text())

ggsave("figures/confidence.png",device = png,height = 3,width = 7)



