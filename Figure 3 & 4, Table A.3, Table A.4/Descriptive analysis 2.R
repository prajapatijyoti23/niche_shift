###################################################################
#######################     Growth form      ######################
###################################################################
setwd("D:/Descriptive analysis")
library(Rmisc)
library(ggplot2)
library(grid)
library(tidyverse)
library(shadowtext)
library(RColorBrewer)
library(ggsci)
library(dplyr)
library(magrittr)
library(plyr)
library(ggstatsplot)
library(reshape2)
library(rstatix)
################################################################
#################### Equivalence-Similarity test################
data=read.csv('coue_gf.csv') # read the data
names(data) #get the column names
categories = unique(data$GrowthForm)
categories
eq.test = unique(data$equivalency.test)
eq.test
sim.test = unique(data$similarity.test)
sim.test
results = matrix(nrow=15, ncol = 4)
l=0
m=1
for(i in (1:length(categories))){
  for(j in c(2,1)){
    for(k in c(2,1 )){
      if(j==2 & k==1){
        next
      }else{
        l=l+1
        data.category = subset(data, data$GrowthForm==categories[i])
        data.eq = subset(data.category, data.category$equivalency.test==eq.test[j])
        data.sim = subset(data.eq, data.eq$similarity.test==sim.test[k])
        count = dim(data.sim)[1]
        results[l,2]=eq.test[j]
        results[l,3]=sim.test[k]
        results[l,4]=count
        if(l==m){
          results[l,1]=categories[i]
        }else{
          results[l,1]=""
        }
      }
    }
  }
  m=m+3
}
df.results = as.data.frame(results)
df.results
colnames(df.results) = c("Category", "equivalency.test",	"similarity.test",
                         "Total")
df.results
#write.csv(df.results, 'eq.sim.GrowthForm.csv')
########################################################################
setwd("D:/Descriptive analysis")
GrowthForm=read.csv('coue_gf.csv') # read the data


################### Normality test for D.overlap####################################
####################################################################################
names(GrowthForm)
level1 = unique(GrowthForm[,c('GrowthForm')])
shapiro.ovr = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(GrowthForm[GrowthForm[,c('GrowthForm')]==level1[i],]$D.overlap)
  shapiro.ovr[i]=test$p.value  
  print(shapiro.ovr[i])
}
D.overlap_normality_test = data.frame(GrowthForm=level1, shapiro.ovr.p.value=shapiro.ovr)
D.overlap_normality_test

###### homogeneity of variance (Levene test) test for D overlap########################
#######################################################################################
GrowthForm$GrowthForm = as.factor(GrowthForm$GrowthForm)
leveneTest(D.overlap~GrowthForm,GrowthForm)

# As the test returns a p-value less than 0.05, we reject the null hypothesis
# and conclude that the expansion, stability, unfilling and D.overlap are not normally distributed.
#################################################################################################
#################################################################################################

######## BoxWhisker plot to compare distribution of classes for expansion############
#####################################################################################

library(ggstatsplot)
GrowthForm$GrowthForm <- ordered(GrowthForm$GrowthForm, levels = level1)

jpeg('GrowthForm_expansion.jpeg', width=600, height=650, res=100, pointsize = 15, quality = 250)
ggbetweenstats(
  data = GrowthForm,
  x = GrowthForm,
  y = expansion,
  conf.level = 0.99,
  type = "nonparametric", # ANOVA or Kruskal-Wallis
  plot.type = "box",
  pairwise.comparisons = F,
  pairwise.display = "s",
  centrality.plotting = T,
  bf.message = T, ggsignif.args = list(textsize=2.5)
) + theme(axis.text.x = element_text(angle=60, vjust=1, hjust=1))
dev.off()

###### Normality test for expansion##################################
#####################################################################
names(GrowthForm)
level1 = unique(GrowthForm[,c('GrowthForm')])
shapiro.exp = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(GrowthForm[GrowthForm[,c('GrowthForm')]==level1[i],]$expansion)
  shapiro.exp[i]=test$p.value  
  print(shapiro.exp[i])
}
expansion_normality_test = data.frame(GrowthForm=level1, shapiro.exp.p.value=shapiro.exp)
###### homogeneity of variance (Levene test) test for expansion##################################
#####################################################################
GrowthForm$GrowthForm = as.factor(GrowthForm$GrowthForm)
leveneTest(expansion~GrowthForm,GrowthForm)

library(dplyr)
library(Hmisc)
########### Summary table for expansion########################
###############################################################
ndata = GrowthForm %>% group_by(GrowthForm)%>%
  summarise(N = n(),
            Expansion = mean_cl_normal(expansion)$y,
            sd = sd(expansion, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(expansion)$y-mean_cl_normal(expansion)$ymin)
              
ndata
library(reshape)
#write.csv(ndata,'summary_expansion_GrowthForm.csv')


###### Kruskal-Wallis rank sum test to compare mean values of expansion###############
######################################################################################
kt = kruskal.test(expansion~GrowthForm, data=GrowthForm)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
#write.csv(df, "kt.GrowthForm.expansion.csv")
df
#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####


set.seed(111)
library(rstatix)
library(car)

###### Normality test for stability##################################
#####################################################################
shapiro.stb = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(GrowthForm[GrowthForm[,c('GrowthForm')]==level1[i],]$stability)
  shapiro.stb[i]=test$p.value
  print(shapiro.stb[i])
}
stability_normality_test = data.frame(GrowthForm=level1, shapiro.stb.p.value=shapiro.stb)
###### homogeneity of variance (Levene test) test for stability###################
##################################################################################
GrowthForm$GrowthForm = as.factor(GrowthForm$GrowthForm)
leveneTest(stability~GrowthForm,GrowthForm)

library(dplyr)
library(Hmisc)
########### Summary table for stability########################
###############################################################
ndata = GrowthForm %>% group_by(GrowthForm)%>%
  summarise(N = n(),
            Stability = mean_cl_normal(stability)$y,
            sd = sd(stability, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(stability)$y-mean_cl_normal(stability)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_stability_GrowthForm.csv')


###### Kruskal-Wallis rank sum test to compare mean values of stability###############
######################################################################################
kt = kruskal.test(stability~GrowthForm, data=GrowthForm)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
#write.csv(df, "kt.GrowthForm.stability.csv")
df
#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####

####################### Normality test for unfilling###############################
###################################################################################
shapiro.unf = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(GrowthForm[GrowthForm[,c('GrowthForm')]==level1[i],]$unfilling)
  shapiro.unf[i]=test$p.value
  print(shapiro.unf[i])
}
unfilling_normality_test = data.frame(GrowthForm=level1, shapiro.unf.p.value=shapiro.unf)

################### homogeneity of variance (Levene test) test for unfilling########
####################################################################################
GrowthForm$GrowthForm = as.factor(GrowthForm$GrowthForm)
leveneTest(unfilling~GrowthForm,GrowthForm)
#############################################################################

library(dplyr)
library(Hmisc)
########### Summary table for unfilling########################
###############################################################
ndata = GrowthForm %>% group_by(GrowthForm)%>%
  summarise(N = n(),
            Unfilling = mean_cl_normal(unfilling)$y,
            sd = sd(unfilling, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(unfilling)$y-mean_cl_normal(unfilling)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_unfilling_GrowthForm.csv')


###### Kruskal-Wallis rank sum test to compare mean values of stability###############
######################################################################################
kt = kruskal.test(unfilling~GrowthForm, data=GrowthForm)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
#write.csv(df, "kt.GrowthForm.unfilling.csv")
df
#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####

################### Normality test for D.overlap####################################
####################################################################################
names(GrowthForm)
level1 = unique(GrowthForm[,c('GrowthForm')])
shapiro.ovr = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(GrowthForm[GrowthForm[,c('GrowthForm')]==level1[i],]$D.overlap)
  shapiro.ovr[i]=test$p.value  
  print(shapiro.ovr[i])
}
D.overlap_normality_test = data.frame(GrowthForm=level1, shapiro.ovr.p.value=shapiro.ovr)
D.overlap_normality_test

###### homogeneity of variance (Levene test) test for D overlap########################
#######################################################################################
GrowthForm$GrowthForm = as.factor(GrowthForm$GrowthForm)
leveneTest(D.overlap~GrowthForm,GrowthForm)
#############################################################################
library(dplyr)
library(Hmisc)

########### Summary table for D.overlap########################
###############################################################
ndata = GrowthForm %>% group_by(GrowthForm)%>%
  summarise(N = n(),
            DOverlap = mean_cl_normal(D.overlap)$y,
            sd = sd(D.overlap, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(D.overlap)$y-mean_cl_normal(D.overlap)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_D.overlap_GrowthForm.csv')


###### Kruskal-Wallis rank sum test to compare mean values of stability###############
######################################################################################
kt = kruskal.test(D.overlap~GrowthForm, data=GrowthForm)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
#write.csv(df, "kt.GrowthForm.D.overlap.csv")
df
#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####


###############################################
##########     Duration      ###############
###############################################
setwd("D:/Descriptive analysis")
library(Rmisc)
data=read.csv('coue_duration.csv')
library(ggplot2)
library(grid)
library(tidyverse)
library(shadowtext)
library(RColorBrewer)
library(ggsci)

################################################################
#################### Equivalence-Similarity test################
data=read.csv('coue_duration.csv') # read the data
names(data) #get the column names
categories = unique(data$Duration)
categories
eq.test = unique(data$equivalency.test)
eq.test
sim.test = unique(data$similarity.test)
sim.test
results = matrix(nrow=6, ncol = 4)
l=0
m=1
for(i in (1:length(categories))){
  for(j in c(2,1)){
    for(k in c(2,1 )){
      if(j==2 & k==1){
        next
      }else{
        l=l+1
        data.category = subset(data, data$Duration==categories[i])
        data.eq = subset(data.category, data.category$equivalency.test==eq.test[j])
        data.sim = subset(data.eq, data.eq$similarity.test==sim.test[k])
        count = dim(data.sim)[1]
        results[l,2]=eq.test[j]
        results[l,3]=sim.test[k]
        results[l,4]=count
        if(l==m){
          results[l,1]=categories[i]
        }else{
          results[l,1]=""
        }
      }
    }
  }
  m=m+3
}
df.results = as.data.frame(results)
df.results
colnames(df.results) = c("Category", "equivalency.test",	"similarity.test",
                         "Total")
df.results
#write.csv(df.results, 'eq.sim.duration.csv')
####################################################################
setwd("D:/Descriptive analysis")
Duration=read.csv('coue_duration.csv') # read the data

######## BoxWhisker plot to compare distribution of classes for expansion############
#####################################################################################

library(ggstatsplot)
level1 = unique(Duration[,c('Duration')])
Duration$Duration <- ordered(Duration$Duration, levels = level1)

jpeg('Duration_expansion.jpeg', width=600, height=650, res=100, pointsize = 15, quality = 250)
ggbetweenstats(
  data = Duration,
  x = Duration,
  y = expansion,
  conf.level = 0.99,
  type = "nonparametric", # ANOVA or Kruskal-Wallis
  plot.type = "box",
  pairwise.comparisons = F,
  pairwise.display = "s",
  centrality.plotting = T,
  bf.message = T, ggsignif.args = list(textsize=2.5)
) + theme(axis.text.x = element_text(angle=60, vjust=1, hjust=1))
dev.off()
###################################################################
set.seed(111)
library(rstatix)
library(car)
###### Normality test for expansion##################################
#####################################################################
level1 = unique(Duration[,c('Duration')])
shapiro.exp = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(Duration[Duration[,c('Duration')]==level1[i],]$expansion)
  shapiro.exp[i]=test$p.value  
  print(shapiro.exp[i])
}
expansion_normality_test = data.frame(Duration=level1, shapiro.exp.p.value=shapiro.exp)
###### homogeneity of variance (Levene test) test for expansion##################################
#####################################################################
Duration=read.csv('coue_duration.csv') # read the data
Duration$Duration = as.factor(Duration$Duration)
leveneTest(expansion~Duration,Duration)
########################################################################
library(dplyr)
library(Hmisc)
########### Summary table for expansion########################
###############################################################
ndata = Duration %>% group_by(Duration)%>%
  summarise(N = n(),
            Expansion = mean_cl_normal(expansion)$y,
            sd = sd(expansion, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(expansion)$y-mean_cl_normal(expansion)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_expansion_Duration.csv')


###### Kruskal-Wallis rank sum test to compare mean values of expansion###############
######################################################################################
kt = kruskal.test(expansion~Duration, data=Duration)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
#write.csv(df, "kt.Duration.expansion.csv")
df
#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=Duration, expansion~Duration)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_Duration_expansion.csv')
comparison
###### Normality test for stability##################################
#####################################################################
level1 = unique(Duration[,c('Duration')])
shapiro.exp = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(Duration[Duration[,c('Duration')]==level1[i],]$stability)
  shapiro.stb[i]=test$p.value
  print(shapiro.stb[i])
}
stability_normality_test = data.frame(Duration=level1, shapiro.stb.p.value=shapiro.stb)
###### homogeneity of variance (Levene test) test for stability###################
##################################################################################
Duration=read.csv('coue_duration.csv') # read the data

Duration$Duration = as.factor(Duration$Duration)
leveneTest(stability~Duration,Duration)
##################################################################################

library(dplyr)
library(Hmisc)
########### Summary table for stability########################
###############################################################
ndata = Duration %>% group_by(Duration)%>%
  summarise(N = n(),
            Stability = mean_cl_normal(stability)$y,
            sd = sd(stability, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(stability)$y-mean_cl_normal(stability)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_stability_Duration.csv')


###### Kruskal-Wallis rank sum test to compare mean values of stability###############
######################################################################################
kt = kruskal.test(stability~Duration, data=Duration)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
df
#write.csv(df, "kt.Duration.stability.csv")

#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=Duration, stability~Duration)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_Duration_stability.csv')
comparison
####################### Normality test for unfilling###############################
###################################################################################
shapiro.unf = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(Duration[Duration[,c('Duration')]==level1[i],]$unfilling)
  shapiro.unf[i]=test$p.value
  print(shapiro.unf[i])
}
unfilling_normality_test = data.frame(Duration=level1, shapiro.unf.p.value=shapiro.unf)

################### homogeneity of variance (Levene test) test for unfilling########
####################################################################################
Duration=read.csv('coue_duration.csv') # read the data

Duration$Duration = as.factor(Duration$Duration)
leveneTest(unfilling~Duration,Duration)
#############################################################################

library(dplyr)
library(Hmisc)
########### Summary table for unfilling########################
###############################################################
ndata = Duration %>% group_by(Duration)%>%
  summarise(N = n(),
            Unfilling = mean_cl_normal(unfilling)$y,
            sd = sd(unfilling, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(unfilling)$y-mean_cl_normal(unfilling)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_unfilling_Duration.csv')


###### Kruskal-Wallis rank sum test to compare mean values of stability###############
######################################################################################
kt = kruskal.test(unfilling~Duration, data=Duration)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
#write.csv(df, "kt.Duration.unfilling.csv")
df
#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=Duration, unfilling~Duration)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_Duration_unfilling.csv')
comparison
################### Normality test for D.overlap####################################
####################################################################################
names(Duration)
level1 = unique(Duration[,c('Duration')])
shapiro.ovr = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(Duration[Duration[,c('Duration')]==level1[i],]$D.overlap)
  shapiro.ovr[i]=test$p.value  
  print(shapiro.ovr[i])
}
D.overlap_normality_test = data.frame(Duration=level1, shapiro.ovr.p.value=shapiro.ovr)
D.overlap_normality_test

###### homogeneity of variance (Levene test) test for D overlap########################
#######################################################################################
Duration=read.csv('coue_duration.csv') # read the data

Duration$Duration = as.factor(Duration$Duration)
leveneTest(D.overlap~Duration,Duration)

# As the test returns a p-value less than 0.05, we reject the null hypothesis
# and conclude that the expansion, stability, unfilling and D.overlap are not normally distributed.
#################################################################################################
#################################################################################################

#############################################################################
library(dplyr)
library(Hmisc)

########### Summary table for D.overlap########################
###############################################################

ndata = Duration %>% group_by(Duration)%>%
  summarise(N = n(),
            DOverlap = mean_cl_normal(D.overlap)$y,
            std = stats::sd(D.overlap, na.rm=TRUE),
            se = std/sqrt(N),
            ci = mean_cl_normal(D.overlap)$y-mean_cl_normal(D.overlap)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_D.overlap_Duration.csv')


###### Kruskal-Wallis rank sum test to compare mean values of stability###############
######################################################################################
kt = kruskal.test(D.overlap~Duration, data=Duration)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
df
#write.csv(df, "kt.Duration.D.overlap.csv")

#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=Duration, D.overlap~Duration)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_Duration_D.overlap.csv')
comparison

###########################################################################
################################     Habitat     ##########################
###########################################################################
setwd("D:/Descriptive analysis")
library(Rmisc)
data=read.csv('coue_habitat.csv')
library(ggplot2)
library(grid)
library(tidyverse)
library(shadowtext)
library(RColorBrewer)
library(ggsci)

################################################################
#################### Equivalence-Similarity test################
data=read.csv('coue_habitat.csv') # read the data
names(data) #get the column names
categories = unique(data$habitat.level1)
categories
eq.test = unique(data$equivalency.test)
eq.test
sim.test = unique(data$similarity.test)
sim.test
results = matrix(nrow=15, ncol = 4)
l=0
m=1
for(i in (1:length(categories))){
  for(j in c(2,1)){
    for(k in c(2,1 )){
      if(j==2 & k==1){
        next
      }else{
        l=l+1
        data.category = subset(data, data$habitat.level1==categories[i])
        data.eq = subset(data.category, data.category$equivalency.test==eq.test[j])
        data.sim = subset(data.eq, data.eq$similarity.test==sim.test[k])
        count = dim(data.sim)[1]
        results[l,2]=eq.test[j]
        results[l,3]=sim.test[k]
        results[l,4]=count
        if(l==m){
          results[l,1]=categories[i]
        }else{
          results[l,1]=""
        }
      }
    }
  }
  m=m+3
}
df.results = as.data.frame(results)
df.results
colnames(df.results) = c("Category", "equivalency.test",	"similarity.test",
                         "Total")
df.results
#write.csv(df.results, 'eq.sim.habitat.level1.csv')

#############################################################
setwd("D:/Descriptive analysis")
habitat.level1=read.csv('coue_habitat.csv') # read the data

######## BoxWhisker plot to compare distribution of classes for expansion############
#####################################################################################

library(ggstatsplot)
habitat.level1$habitat.level1 <- ordered(habitat.level1$habitat.level1, levels = level1)

jpeg('habitat.level1_expansion.jpeg', width=600, height=650, res=100, pointsize = 15, quality = 250)
ggbetweenstats(
  data = habitat.level1,
  x = habitat.level1,
  y = expansion,
  conf.level = 0.99,
  type = "nonparametric", # ANOVA or Kruskal-Wallis
  plot.type = "box",
  pairwise.comparisons = F,
  pairwise.display = "s",
  centrality.plotting = T,
  bf.message = T, ggsignif.args = list(textsize=2.5)
) + theme(axis.text.x = element_text(angle=60, vjust=1, hjust=1))
dev.off()

set.seed(111)
library(rstatix)
library(car)
###### Normality test for expansion##################################
#####################################################################
habitat.level1=read.csv('coue_habitat.csv') # read the data
level1 = unique(habitat.level1[,c('habitat.level1')])
shapiro.exp = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(habitat.level1[habitat.level1[,c('habitat.level1')]==level1[i],]$expansion)
  shapiro.exp[i]=test$p.value  
  print(shapiro.exp[i])
}
expansion_normality_test = data.frame(habitat.level1=level1, shapiro.exp.p.value=shapiro.exp)
###### homogeneity of variance (Levene test) test for expansion##################################
#####################################################################
habitat.level1=read.csv('coue_habitat.csv') # read the data
habitat.level1$habitat.level1 = as.factor(habitat.level1$habitat.level1)
leveneTest(expansion~habitat.level1,habitat.level1)
###################################################################
library(dplyr)
library(Hmisc)
########### Summary table for expansion########################
###############################################################
ndata = habitat.level1 %>% group_by(habitat.level1)%>%
  summarise(N = n(),
            Expansion = mean_cl_normal(expansion)$y,
            sd = sd(expansion, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(expansion)$y-mean_cl_normal(expansion)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_expansion_habitat.level1.csv')


###### Kruskal-Wallis rank sum test to compare mean values of expansion###############
######################################################################################
kt = kruskal.test(expansion~habitat.level1, data=habitat.level1)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
#write.csv(df, "kt.habitat.level1.expansion.csv")
df
#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=habitat.level1, expansion~habitat.level1)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_habitat.level1_expansion.csv')
comparison
###### Normality test for stability##################################
#####################################################################
shapiro.stb = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(habitat.level1[habitat.level1[,c('habitat.level1')]==level1[i],]$stability)
  shapiro.stb[i]=test$p.value
  print(shapiro.stb[i])
}
stability_normality_test = data.frame(habitat.level1=level1, shapiro.stb.p.value=shapiro.stb)
###### homogeneity of variance (Levene test) test for stability###################
##################################################################################
habitat.level1=read.csv('coue_habitat.csv') # read the data
habitat.level1$habitat.level1 = as.factor(habitat.level1$habitat.level1)
leveneTest(stability~habitat.level1,habitat.level1)
######################################################################
library(dplyr)
library(Hmisc)
########### Summary table for stability########################
###############################################################
ndata = habitat.level1 %>% group_by(habitat.level1)%>%
  summarise(N = n(),
            Stability = mean_cl_normal(stability)$y,
            sd = sd(stability, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(stability)$y-mean_cl_normal(stability)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_stability_habitat.level1.csv')

###### Kruskal-Wallis rank sum test to compare mean values of stability###############
######################################################################################
kt = kruskal.test(stability~habitat.level1, data=habitat.level1)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
df
#write.csv(df, "kt.habitat.level1.stability.csv")

#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=habitat.level1, stability~habitat.level1)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_habitat.level1_stability.csv')
comparison
####################### Normality test for unfilling###############################
###################################################################################
shapiro.unf = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(habitat.level1[habitat.level1[,c('habitat.level1')]==level1[i],]$unfilling)
  shapiro.unf[i]=test$p.value
  print(shapiro.unf[i])
}
unfilling_normality_test = data.frame(habitat.level1=level1, shapiro.unf.p.value=shapiro.unf)

################### homogeneity of variance (Levene test) test for unfilling########
####################################################################################
habitat.level1=read.csv('coue_habitat.csv') # read the data
habitat.level1$habitat.level1 = as.factor(habitat.level1$habitat.level1)
leveneTest(unfilling~habitat.level1,habitat.level1)
#############################################################################

library(dplyr)
library(Hmisc)
########### Summary table for unfilling########################
###############################################################
ndata = habitat.level1 %>% group_by(habitat.level1)%>%
  summarise(N = n(),
            Unfilling = mean_cl_normal(unfilling)$y,
            sd = sd(unfilling, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(unfilling)$y-mean_cl_normal(unfilling)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_unfilling_habitat.level1.csv')


###### Kruskal-Wallis rank sum test to compare mean values of stability###############
######################################################################################
kt = kruskal.test(unfilling~habitat.level1, data=habitat.level1)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
#write.csv(df, "kt.habitat.level1.unfilling.csv")
df
#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=habitat.level1, unfilling~habitat.level1)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_habitat.level1_unfilling.csv')
comparison
################### Normality test for D.overlap####################################
####################################################################################
names(habitat.level1)
level1 = unique(habitat.level1[,c('habitat.level1')])
shapiro.ovr = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(habitat.level1[habitat.level1[,c('habitat.level1')]==level1[i],]$D.overlap)
  shapiro.ovr[i]=test$p.value  
  print(shapiro.ovr[i])
}
D.overlap_normality_test = data.frame(habitat.level1=level1, shapiro.ovr.p.value=shapiro.ovr)
D.overlap_normality_test

###### homogeneity of variance (Levene test) test for D overlap########################
#######################################################################################
habitat.level1=read.csv('coue_habitat.csv') # read the data
habitat.level1$habitat.level1 = as.factor(habitat.level1$habitat.level1)
leveneTest(D.overlap~habitat.level1,habitat.level1)

# As the test returns a p-value less than 0.05, we reject the null hypothesis
# and conclude that the expansion, stability, unfilling and D.overlap are not normally distributed.
#################################################################################################
#################################################################################################

#############################################################################
library(dplyr)
library(Hmisc)

########### Summary table for D.overlap########################
###############################################################

ndata = habitat.level1 %>% group_by(habitat.level1)%>%
  summarise(N = n(),
            DOverlap = mean_cl_normal(D.overlap)$y,
            std = stats::sd(D.overlap, na.rm=TRUE),
            se = std/sqrt(N),
            ci = mean_cl_normal(D.overlap)$y-mean_cl_normal(D.overlap)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_D.overlap_habitat.level1.csv')


###### Kruskal-Wallis rank sum test to compare mean values of stability###############
######################################################################################
kt = kruskal.test(D.overlap~habitat.level1, data=habitat.level1)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
#write.csv(df, "kt.habitat.level1.D.overlap.csv")
df
#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=habitat.level1, D.overlap~habitat.level1)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_habitat.level1_D.overlap.csv')
comparison

###############################################
##########     Introduction pathways     ###############
###############################################
setwd("D:/Descriptive analysis")
library(Rmisc)
library(ggplot2)
library(grid)
library(tidyverse)
library(shadowtext)
library(RColorBrewer)
library(ggsci)
data=read.csv('coue_ip.csv')

################################################################
#################### Equivalence-Similarity test################
data=read.csv('coue_ip.csv') # read the data
names(data) #get the column names
categories = unique(data$Introduction_pathways)
categories
eq.test = unique(data$equivalency.test)
eq.test
sim.test = unique(data$similarity.test)
sim.test
results = matrix(nrow=12, ncol = 4)
l=0
m=1
for(i in (1:length(categories))){
  for(j in c(2,1)){
    for(k in c(2,1 )){
      if(j==2 & k==1){
        next
      }else{
        l=l+1
        data.category = subset(data, data$Introduction_pathways==categories[i])
        data.eq = subset(data.category, data.category$equivalency.test==eq.test[j])
        data.sim = subset(data.eq, data.eq$similarity.test==sim.test[k])
        count = dim(data.sim)[1]
        results[l,2]=eq.test[j]
        results[l,3]=sim.test[k]
        results[l,4]=count
        if(l==m){
          results[l,1]=categories[i]
        }else{
          results[l,1]=""
        }
      }
    }
  }
  m=m+3
}
df.results = as.data.frame(results)
df.results
colnames(df.results) = c("Category", "equivalency.test",	"similarity.test",
                         "Total")
df.results
#write.csv(df.results, 'eq.sim.Introduction_pathways.csv')

#############################################################
setwd("D:/Descriptive analysis")
Introduction_pathways=read.csv('coue_ip.csv') # read the data

set.seed(111)
library(rstatix)
library(car)
###### Normality test for expansion##################################
#####################################################################
level1 = unique(Introduction_pathways[,c('Introduction_pathways')])
shapiro.exp = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(Introduction_pathways[Introduction_pathways[,c('Introduction_pathways')]==level1[i],]$expansion)
  shapiro.exp[i]=test$p.value  
  print(shapiro.exp[i])
}
expansion_normality_test = data.frame(Introduction_pathways=level1, shapiro.exp.p.value=shapiro.exp)
###### homogeneity of variance (Levene test) test for expansion##################################
#####################################################################
Introduction_pathways=read.csv('coue_ip.csv') # read the data
Introduction_pathways$Introduction_pathways = as.factor(Introduction_pathways$Introduction_pathways)
leveneTest(expansion~Introduction_pathways,Introduction_pathways)
###### Normality test for stability##################################
#####################################################################
shapiro.stb = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(Introduction_pathways[Introduction_pathways[,c('Introduction_pathways')]==level1[i],]$stability)
  shapiro.stb[i]=test$p.value
  print(shapiro.stb[i])
}
stability_normality_test = data.frame(Introduction_pathways=level1, shapiro.stb.p.value=shapiro.stb)
###### homogeneity of variance (Levene test) test for stability###################
##################################################################################
Introduction_pathways$Introduction_pathways = as.factor(Introduction_pathways$Introduction_pathways)
leveneTest(stability~Introduction_pathways,Introduction_pathways)
####################### Normality test for unfilling###############################
###################################################################################
shapiro.unf = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(Introduction_pathways[Introduction_pathways[,c('Introduction_pathways')]==level1[i],]$unfilling)
  shapiro.unf[i]=test$p.value
  print(shapiro.unf[i])
}
unfilling_normality_test = data.frame(Introduction_pathways=level1, shapiro.unf.p.value=shapiro.unf)

################### homogeneity of variance (Levene test) test for unfilling########
####################################################################################
Introduction_pathways$Introduction_pathways = as.factor(Introduction_pathways$Introduction_pathways)
leveneTest(unfilling~Introduction_pathways,Introduction_pathways)
################### Normality test for D.overlap####################################
####################################################################################
names(Introduction_pathways)
level1 = unique(Introduction_pathways[,c('Introduction_pathways')])
shapiro.ovr = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(Introduction_pathways[Introduction_pathways[,c('Introduction_pathways')]==level1[i],]$D.overlap)
  shapiro.ovr[i]=test$p.value  
  print(shapiro.ovr[i])
}
D.overlap_normality_test = data.frame(Introduction_pathways=level1, shapiro.ovr.p.value=shapiro.ovr)
D.overlap_normality_test

###### homogeneity of variance (Levene test) test for D overlap########################
#######################################################################################
Introduction_pathways=read.csv('coue_ip.csv') # read the data
Introduction_pathways$Introduction_pathways = as.factor(Introduction_pathways$Introduction_pathways)
leveneTest(D.overlap~Introduction_pathways,Introduction_pathways)

# As the test returns a p-value less than 0.05, we reject the null hypothesis
# and conclude that the expansion, stability, unfilling and D.overlap are not normally distributed.
#################################################################################################
#################################################################################################

######## BoxWhisker plot to compare distribution of classes for expansion############
#####################################################################################

library(ggstatsplot)
Introduction_pathways$Introduction_pathways <- ordered(Introduction_pathways$Introduction_pathways, levels = level1)

jpeg('Introduction_pathways_expansion.jpeg', width=600, height=650, res=100, pointsize = 15, quality = 250)
ggbetweenstats(
  data = Introduction_pathways,
  x = Introduction_pathways,
  y = expansion,
  conf.level = 0.99,
  type = "nonparametric", # ANOVA or Kruskal-Wallis
  plot.type = "box",
  pairwise.comparisons = F,
  pairwise.display = "s",
  centrality.plotting = T,
  bf.message = T, ggsignif.args = list(textsize=2.5)
) + theme(axis.text.x = element_text(angle=60, vjust=1, hjust=1))
dev.off()
library(dplyr)
library(Hmisc)
########### Summary table for expansion########################
###############################################################
ndata = Introduction_pathways %>% group_by(Introduction_pathways)%>%
  summarise(N = n(),
            Expansion = mean_cl_normal(expansion)$y,
            sd = sd(expansion, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(expansion)$y-mean_cl_normal(expansion)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_expansion_Introduction_pathways.csv')


###### Kruskal-Wallis rank sum test to compare mean values of expansion###############
######################################################################################
kt = kruskal.test(expansion~Introduction_pathways, data=Introduction_pathways)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
#write.csv(df, "kt.Introduction_pathways.expansion.csv")
df
#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=Introduction_pathways, expansion~Introduction_pathways)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_Introduction_pathways_expansion.csv')
comparison
library(dplyr)
library(Hmisc)
########### Summary table for stability########################
###############################################################
ndata = Introduction_pathways %>% group_by(Introduction_pathways)%>%
  summarise(N = n(),
            Stability = mean_cl_normal(stability)$y,
            sd = sd(stability, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(stability)$y-mean_cl_normal(stability)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_stability_Introduction_pathways.csv')


###### Kruskal-Wallis rank sum test to compare mean values of stability###############
######################################################################################
kt = kruskal.test(stability~Introduction_pathways, data=Introduction_pathways)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
df
#write.csv(df, "kt.Introduction_pathways.stability.csv")

#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=Introduction_pathways, stability~Introduction_pathways)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_Introduction_pathways_stability.csv')
comparison
#############################################################################

library(dplyr)
library(Hmisc)
########### Summary table for unfilling########################
###############################################################
ndata = Introduction_pathways %>% group_by(Introduction_pathways)%>%
  summarise(N = n(),
            Unfilling = mean_cl_normal(unfilling)$y,
            sd = sd(unfilling, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(unfilling)$y-mean_cl_normal(unfilling)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_unfilling_Introduction_pathways.csv')


###### Kruskal-Wallis rank sum test to compare mean values of stability###############
######################################################################################
kt = kruskal.test(unfilling~Introduction_pathways, data=Introduction_pathways)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
#write.csv(df, "kt.Introduction_pathways.unfilling.csv")
df
#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=Introduction_pathways, unfilling~Introduction_pathways)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_Introduction_pathways_unfilling.csv')
comparison
#############################################################################
library(dplyr)
library(Hmisc)

########### Summary table for D.overlap########################
###############################################################

ndata = Introduction_pathways %>% group_by(Introduction_pathways)%>%
  summarise(N = n(),
            DOverlap = mean_cl_normal(D.overlap)$y,
            std = stats::sd(D.overlap, na.rm=TRUE),
            se = std/sqrt(N),
            ci = mean_cl_normal(D.overlap)$y-mean_cl_normal(D.overlap)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_D.overlap_Introduction_pathways.csv')


###### Kruskal-Wallis rank sum test to compare mean values of stability###############
######################################################################################
kt = kruskal.test(D.overlap~Introduction_pathways, data=Introduction_pathways)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
#write.csv(df, "kt.Introduction_pathways.D.overlap.csv")
df
#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=Introduction_pathways, D.overlap~Introduction_pathways)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_Introduction_pathways_D.overlap.csv')
comparison

###############################################
##########     Native range     ###############
###############################################
setwd("D:/Descriptive analysis")
library(Rmisc)
data=read.csv('coue_native.csv')
library(ggplot2)
library(grid)
library(tidyverse)
library(shadowtext)
library(RColorBrewer)
library(ggsci)
data=read.csv('coue_native.csv')
################################################################
#################### Equivalence-Similarity test################
data=read.csv('coue_native.csv') # read the data
names(data) #get the column names
categories = unique(data$LEVEL1_NAM)
categories
eq.test = unique(data$equivalency.test)
eq.test
sim.test = unique(data$similarity.test)
sim.test
results = matrix(nrow=24, ncol = 4)
l=0
m=1
for(i in (1:length(categories))){
  for(j in c(2,1)){
    for(k in c(2,1 )){
      if(j==2 & k==1){
        next
      }else{
        l=l+1
        data.category = subset(data, data$LEVEL1_NAM==categories[i])
        data.eq = subset(data.category, data.category$equivalency.test==eq.test[j])
        data.sim = subset(data.eq, data.eq$similarity.test==sim.test[k])
        count = dim(data.sim)[1]
        results[l,2]=eq.test[j]
        results[l,3]=sim.test[k]
        results[l,4]=count
        if(l==m){
          results[l,1]=categories[i]
        }else{
          results[l,1]=""
        }
      }
    }
  }
  m=m+3
}
df.results = as.data.frame(results)
df.results
colnames(df.results) = c("Category", "equivalency.test",	"similarity.test",
                         "Total")
df.results
#write.csv(df.results, 'eq.sim.Native.csv')

#############################################################
setwd("D:/Descriptive analysis")
LEVEL1_NAM=read.csv('coue_native.csv') # read the data

set.seed(111)
library(rstatix)
library(car)
###### Normality test for expansion##################################
#####################################################################
level1 = unique(LEVEL1_NAM[,c('LEVEL1_NAM')])
shapiro.exp = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(LEVEL1_NAM[LEVEL1_NAM[,c('LEVEL1_NAM')]==level1[i],]$expansion)
  shapiro.exp[i]=test$p.value  
  print(shapiro.exp[i])
}
expansion_normality_test = data.frame(LEVEL1_NAM=level1, shapiro.exp.p.value=shapiro.exp)
###### homogeneity of variance (Levene test) test for expansion##################################
#####################################################################
LEVEL1_NAM=read.csv('coue_native.csv') # read the data
LEVEL1_NAM$LEVEL1_NAM = as.factor(LEVEL1_NAM$LEVEL1_NAM)
leveneTest(expansion~LEVEL1_NAM,LEVEL1_NAM)
###### Normality test for stability##################################
#####################################################################
shapiro.stb = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(LEVEL1_NAM[LEVEL1_NAM[,c('LEVEL1_NAM')]==level1[i],]$stability)
  shapiro.stb[i]=test$p.value
  print(shapiro.stb[i])
}
stability_normality_test = data.frame(LEVEL1_NAM=level1, shapiro.stb.p.value=shapiro.stb)
###### homogeneity of variance (Levene test) test for stability###################
##################################################################################
LEVEL1_NAM=read.csv('coue_native.csv') # read the data
LEVEL1_NAM$LEVEL1_NAM = as.factor(LEVEL1_NAM$LEVEL1_NAM)
leveneTest(stability~LEVEL1_NAM,LEVEL1_NAM)
####################### Normality test for unfilling###############################
###################################################################################
shapiro.unf = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(LEVEL1_NAM[LEVEL1_NAM[,c('LEVEL1_NAM')]==level1[i],]$unfilling)
  shapiro.unf[i]=test$p.value
  print(shapiro.unf[i])
}
unfilling_normality_test = data.frame(LEVEL1_NAM=level1, shapiro.unf.p.value=shapiro.unf)

################### homogeneity of variance (Levene test) test for unfilling########
####################################################################################
LEVEL1_NAM=read.csv('coue_native.csv') # read the data
LEVEL1_NAM$LEVEL1_NAM = as.factor(LEVEL1_NAM$LEVEL1_NAM)
leveneTest(unfilling~LEVEL1_NAM,LEVEL1_NAM)
################### Normality test for D.overlap####################################
####################################################################################
names(LEVEL1_NAM)
level1 = unique(LEVEL1_NAM[,c('LEVEL1_NAM')])
shapiro.ovr = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(LEVEL1_NAM[LEVEL1_NAM[,c('LEVEL1_NAM')]==level1[i],]$D.overlap)
  shapiro.ovr[i]=test$p.value  
  print(shapiro.ovr[i])
}
D.overlap_normality_test = data.frame(LEVEL1_NAM=level1, shapiro.ovr.p.value=shapiro.ovr)
D.overlap_normality_test

###### homogeneity of variance (Levene test) test for D overlap########################
#######################################################################################
LEVEL1_NAM=read.csv('coue_native.csv') # read the data
LEVEL1_NAM$LEVEL1_NAM = as.factor(LEVEL1_NAM$LEVEL1_NAM)
leveneTest(D.overlap~LEVEL1_NAM,LEVEL1_NAM)

# As the test returns a p-value less than 0.05, we reject the null hypothesis
# and conclude that the expansion, stability, unfilling and D.overlap are not normally distributed.
#################################################################################################
#################################################################################################

######## BoxWhisker plot to compare distribution of classes for expansion############
#####################################################################################

library(ggstatsplot)
LEVEL1_NAM$LEVEL1_NAM <- ordered(LEVEL1_NAM$LEVEL1_NAM, levels = level1)

jpeg('LEVEL1_NAM_expansion.jpeg', width=600, height=650, res=100, pointsize = 15, quality = 250)
ggbetweenstats(
  data = LEVEL1_NAM,
  x = LEVEL1_NAM,
  y = expansion,
  conf.level = 0.99,
  type = "nonparametric", # ANOVA or Kruskal-Wallis
  plot.type = "box",
  pairwise.comparisons = F,
  pairwise.display = "s",
  centrality.plotting = T,
  bf.message = T, ggsignif.args = list(textsize=2.5)
) + theme(axis.text.x = element_text(angle=60, vjust=1, hjust=1))
dev.off()
library(dplyr)
library(Hmisc)
########### Summary table for expansion########################
###############################################################
ndata = LEVEL1_NAM %>% group_by(LEVEL1_NAM)%>%
  summarise(N = n(),
            Expansion = mean_cl_normal(expansion)$y,
            sd = sd(expansion, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(expansion)$y-mean_cl_normal(expansion)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_expansion_LEVEL1_NAM.csv')


###### Kruskal-Wallis rank sum test to compare mean values of expansion###############
######################################################################################
kt = kruskal.test(expansion~LEVEL1_NAM, data=LEVEL1_NAM)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
#write.csv(df, "kt.LEVEL1_NAM.expansion.csv")
df
#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=LEVEL1_NAM, expansion~LEVEL1_NAM)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_LEVEL1_NAM_expansion.csv')
comparison
library(dplyr)
library(Hmisc)
########### Summary table for stability########################
###############################################################
ndata = LEVEL1_NAM %>% group_by(LEVEL1_NAM)%>%
  summarise(N = n(),
            Stability = mean_cl_normal(stability)$y,
            sd = sd(stability, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(stability)$y-mean_cl_normal(stability)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_stability_LEVEL1_NAM.csv')


###### Kruskal-Wallis rank sum test to compare mean values of stability###############
######################################################################################
kt = kruskal.test(stability~LEVEL1_NAM, data=LEVEL1_NAM)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
df
#write.csv(df, "kt.LEVEL1_NAM.stability.csv")

#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=LEVEL1_NAM, stability~LEVEL1_NAM)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_LEVEL1_NAM_stability.csv')
comparison
#############################################################################

library(dplyr)
library(Hmisc)
########### Summary table for unfilling########################
###############################################################
ndata = LEVEL1_NAM %>% group_by(LEVEL1_NAM)%>%
  summarise(N = n(),
            Unfilling = mean_cl_normal(unfilling)$y,
            sd = sd(unfilling, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(unfilling)$y-mean_cl_normal(unfilling)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_unfilling_LEVEL1_NAM.csv')


###### Kruskal-Wallis rank sum test to compare mean values of stability###############
######################################################################################
kt = kruskal.test(unfilling~LEVEL1_NAM, data=LEVEL1_NAM)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
#write.csv(df, "kt.LEVEL1_NAM.unfilling.csv")
df
#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=LEVEL1_NAM, unfilling~LEVEL1_NAM)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_LEVEL1_NAM_unfilling.csv')
comparison
#############################################################################
library(dplyr)
library(Hmisc)

########### Summary table for D.overlap########################
###############################################################

ndata = LEVEL1_NAM %>% group_by(LEVEL1_NAM)%>%
  summarise(N = n(),
            DOverlap = mean_cl_normal(D.overlap)$y,
            std = stats::sd(D.overlap, na.rm=TRUE),
            se = std/sqrt(N),
            ci = mean_cl_normal(D.overlap)$y-mean_cl_normal(D.overlap)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_D.overlap_LEVEL1_NAM.csv')


###### Kruskal-Wallis rank sum test to compare mean values of stability###############
######################################################################################
kt = kruskal.test(D.overlap~LEVEL1_NAM, data=LEVEL1_NAM)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
#write.csv(df, "kt.LEVEL1_NAM.D.overlap.csv")
df
#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=LEVEL1_NAM, D.overlap~LEVEL1_NAM)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_LEVEL1_NAM_D.overlap.csv')
comparison


###############################################
##########     Naturalized range     ###############
###############################################
setwd("D:/Descriptive analysis")
library(Rmisc)
data=read.csv('coue_naturalized.csv')
library(ggplot2)
library(grid)
library(tidyverse)
library(shadowtext)
library(RColorBrewer)
library(ggsci)

################################################################
#################### Equivalence-Similarity test################
data=read.csv('coue_naturalized.csv') # read the data
names(data) #get the column names
categories = unique(data$LEVEL1_NAM)
categories
eq.test = unique(data$equivalency.test)
eq.test
sim.test = unique(data$similarity.test)
sim.test
results = matrix(nrow=27, ncol = 4)
l=0
m=1
for(i in (1:length(categories))){
  for(j in c(2,1)){
    for(k in c(2,1 )){
      if(j==2 & k==1){
        next
      }else{
        l=l+1
        data.category = subset(data, data$LEVEL1_NAM==categories[i])
        data.eq = subset(data.category, data.category$equivalency.test==eq.test[j])
        data.sim = subset(data.eq, data.eq$similarity.test==sim.test[k])
        count = dim(data.sim)[1]
        results[l,2]=eq.test[j]
        results[l,3]=sim.test[k]
        results[l,4]=count
        if(l==m){
          results[l,1]=categories[i]
        }else{
          results[l,1]=""
        }
      }
    }
  }
  m=m+3
}
df.results = as.data.frame(results)
df.results
colnames(df.results) = c("Category", "equivalency.test",	"similarity.test",
                         "Total")
df.results
#write.csv(df.results, 'eq.sim.Naturalized.csv')

#############################################################




######## BoxWhisker plot to compare distribution of classes for expansion############
#####################################################################################
LEVEL1_NAM=read.csv('coue_naturalized.csv')
library(ggstatsplot)
LEVEL1_NAM$LEVEL1_NAM <- ordered(LEVEL1_NAM$LEVEL1_NAM, levels = level1)

jpeg('LEVEL1_Naturalized_expansion.jpeg', width=600, height=650, res=100, pointsize = 15, quality = 250)
ggbetweenstats(
  data = LEVEL1_NAM,
  x = LEVEL1_NAM,
  y = expansion,
  conf.level = 0.99,
  type = "nonparametric", # ANOVA or Kruskal-Wallis
  plot.type = "box",
  pairwise.comparisons = F,
  pairwise.display = "s",
  centrality.plotting = T,
  bf.message = T, ggsignif.args = list(textsize=2.5)
) + theme(axis.text.x = element_text(angle=60, vjust=1, hjust=1))
dev.off()

########################################################################
library(dplyr)
library(Hmisc)
########### Summary table for expansion########################
###############################################################
LEVEL1_NAM=read.csv('coue_naturalized.csv')
ndata = LEVEL1_NAM %>% group_by(LEVEL1_NAM)%>%
  summarise(N = n(),
            Expansion = mean_cl_normal(expansion)$y,
            sd = sd(expansion, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(expansion)$y-mean_cl_normal(expansion)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_expansion_LEVEL1_naturalized.csv')


###### Kruskal-Wallis rank sum test to compare mean values of expansion###############
######################################################################################
kt = kruskal.test(expansion~LEVEL1_NAM, data=LEVEL1_NAM)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
#write.csv(df, "kt.LEVEL1_naturalized.expansion.csv")
df
#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=LEVEL1_NAM, expansion~LEVEL1_NAM)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_LEVEL1_naturalized_expansion.csv')
comparison
###### Normality test for stability##################################
#####################################################################
shapiro.stb = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(LEVEL1_NAM[LEVEL1_NAM[,c('LEVEL1_NAM')]==level1[i],]$stability)
  shapiro.stb[i]=test$p.value
  print(shapiro.stb[i])
}
stability_normality_test = data.frame(LEVEL1_NAM=level1, shapiro.stb.p.value=shapiro.stb)
###### homogeneity of variance (Levene test) test for stability###################
##################################################################################
LEVEL1_NAM=read.csv('coue_naturalized.csv') # read the data
LEVEL1_NAM$LEVEL1_NAM = as.factor(LEVEL1_NAM$LEVEL1_NAM)
leveneTest(stability~LEVEL1_NAM,LEVEL1_NAM)
####################################################################

library(dplyr)
library(Hmisc)
########### Summary table for stability########################
###############################################################
ndata = LEVEL1_NAM %>% group_by(LEVEL1_NAM)%>%
  summarise(N = n(),
            Stability = mean_cl_normal(stability)$y,
            sd = sd(stability, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(stability)$y-mean_cl_normal(stability)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_stability_LEVEL1_naturalized.csv')


###### Kruskal-Wallis rank sum test to compare mean values of stability###############
######################################################################################
kt = kruskal.test(stability~LEVEL1_NAM, data=LEVEL1_NAM)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
df
#write.csv(df, "kt.LEVEL1_naturalized.stability.csv")

#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=LEVEL1_NAM, stability~LEVEL1_NAM)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_LEVEL1_naturalized_stability.csv')
comparison
####################### Normality test for unfilling###############################
###################################################################################
shapiro.unf = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(LEVEL1_NAM[LEVEL1_NAM[,c('LEVEL1_NAM')]==level1[i],]$unfilling)
  shapiro.unf[i]=test$p.value
  print(shapiro.unf[i])
}
unfilling_normality_test = data.frame(LEVEL1_NAM=level1, shapiro.unf.p.value=shapiro.unf)

################### homogeneity of variance (Levene test) test for unfilling########
####################################################################################
LEVEL1_NAM=read.csv('coue_naturalized.csv') # read the data
LEVEL1_NAM$LEVEL1_NAM = as.factor(LEVEL1_NAM$LEVEL1_NAM)
leveneTest(unfilling~LEVEL1_NAM,LEVEL1_NAM)
#############################################################################

library(dplyr)
library(Hmisc)
########### Summary table for unfilling########################
###############################################################
ndata = LEVEL1_NAM %>% group_by(LEVEL1_NAM)%>%
  summarise(N = n(),
            Unfilling = mean_cl_normal(unfilling)$y,
            sd = sd(unfilling, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(unfilling)$y-mean_cl_normal(unfilling)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_unfilling_LEVEL1_naturalized.csv')


###### Kruskal-Wallis rank sum test to compare mean values of stability###############
######################################################################################
kt = kruskal.test(unfilling~LEVEL1_NAM, data=LEVEL1_NAM)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
#write.csv(df, "kt.LEVEL1_naturalized.unfilling.csv")
df
#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=LEVEL1_NAM, unfilling~LEVEL1_NAM)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_LEVEL1_naturalized_unfilling.csv')
comparison
setwd("D:/Descriptive analysis")
LEVEL1_NAM=read.csv('coue_naturalized.csv') # read the data

set.seed(111)
library(rstatix)
library(car)
###### Normality test for expansion##################################
#####################################################################
level1 = unique(LEVEL1_NAM[,c('LEVEL1_NAM')])
shapiro.exp = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(LEVEL1_NAM[LEVEL1_NAM[,c('LEVEL1_NAM')]==level1[i],]$expansion)
  shapiro.exp[i]=test$p.value  
  print(shapiro.exp[i])
}
expansion_normality_test = data.frame(LEVEL1_NAM=level1, shapiro.exp.p.value=shapiro.exp)
###### homogeneity of variance (Levene test) test for expansion##################################
#####################################################################
LEVEL1_NAM=read.csv('coue_naturalized.csv') # read the data
LEVEL1_NAM$LEVEL1_NAM = as.factor(LEVEL1_NAM$LEVEL1_NAM)
leveneTest(expansion~LEVEL1_NAM,LEVEL1_NAM)
#############################################################################
library(dplyr)
library(Hmisc)

########### Summary table for D.overlap########################
###############################################################

ndata = LEVEL1_NAM %>% group_by(LEVEL1_NAM)%>%
  summarise(N = n(),
            DOverlap = mean_cl_normal(D.overlap)$y,
            std = stats::sd(D.overlap, na.rm=TRUE),
            se = std/sqrt(N),
            ci = mean_cl_normal(D.overlap)$y-mean_cl_normal(D.overlap)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_D.overlap_LEVEL1_naturalized.csv')

################### Normality test for D.overlap####################################
####################################################################################
names(LEVEL1_NAM)
level1 = unique(LEVEL1_NAM[,c('LEVEL1_NAM')])
shapiro.ovr = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(LEVEL1_NAM[LEVEL1_NAM[,c('LEVEL1_NAM')]==level1[i],]$D.overlap)
  shapiro.ovr[i]=test$p.value  
  print(shapiro.ovr[i])
}
D.overlap_normality_test = data.frame(LEVEL1_NAM=level1, shapiro.ovr.p.value=shapiro.ovr)
D.overlap_normality_test

###### homogeneity of variance (Levene test) test for D overlap########################
#######################################################################################
LEVEL1_NAM=read.csv('coue_naturalized.csv') # read the data
LEVEL1_NAM$LEVEL1_NAM = as.factor(LEVEL1_NAM$LEVEL1_NAM)
leveneTest(D.overlap~LEVEL1_NAM,LEVEL1_NAM)

# As the test returns a p-value less than 0.05, we reject the null hypothesis
# and conclude that the expansion, stability, unfilling and D.overlap are not normally distributed.
#################################################################################################
#################################################################################################

###### Kruskal-Wallis rank sum test to compare mean values of stability###############
######################################################################################
kt = kruskal.test(D.overlap~LEVEL1_NAM, data=LEVEL1_NAM)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
#write.csv(df, "kt.LEVEL1_naturalized.D.overlap.csv")
df
#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=LEVEL1_NAM, D.overlap~LEVEL1_NAM)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_LEVEL1_naturalized_D.overlap.csv')
comparison

###############################################
##########     Uses     ###############
###############################################
setwd("D:/Descriptive analysis")
library(Rmisc)
data=read.csv('coue_uses.csv')
library(ggplot2)
library(grid)
library(tidyverse)
library(shadowtext)
library(RColorBrewer)
library(ggsci)
data=read.csv('coue_uses.csv')


################################################################
#################### Equivalence-Similarity test################
data=read.csv('coue_uses.csv') # read the data
names(data) #get the column names
categories = unique(data$Uses.level1)
categories
eq.test = unique(data$equivalency.test)
eq.test
sim.test = unique(data$similarity.test)
sim.test
results = matrix(nrow=36, ncol = 4)
l=0
m=1
for(i in (1:length(categories))){
  for(j in c(2,1)){
    for(k in c(2,1 )){
      if(j==2 & k==1){
        next
      }else{
        l=l+1
        data.category = subset(data, data$Uses.level1==categories[i])
        data.eq = subset(data.category, data.category$equivalency.test==eq.test[j])
        data.sim = subset(data.eq, data.eq$similarity.test==sim.test[k])
        count = dim(data.sim)[1]
        results[l,2]=eq.test[j]
        results[l,3]=sim.test[k]
        results[l,4]=count
        if(l==m){
          results[l,1]=categories[i]
        }else{
          results[l,1]=""
        }
      }
    }
  }
  m=m+3
}
df.results = as.data.frame(results)
df.results
colnames(df.results) = c("Category", "equivalency.test",	"similarity.test",
                         "Total")
df.results
#write.csv(df.results, 'eq.sim.Uses.level1.csv')

#############################################################


######## BoxWhisker plot to compare distribution of classes for expansion############
#####################################################################################

library(ggstatsplot)
Uses.level1$Uses.level1 <- ordered(Uses.level1$Uses.level1, levels = level1)

jpeg('Uses.level1_expansion.jpeg', width=600, height=650, res=100, pointsize = 15, quality = 250)
ggbetweenstats(
  data = Uses.level1,
  x = Uses.level1,
  y = expansion,
  conf.level = 0.99,
  type = "nonparametric", # ANOVA or Kruskal-Wallis
  plot.type = "box",
  pairwise.comparisons = F,
  pairwise.display = "s",
  centrality.plotting = T,
  bf.message = T, ggsignif.args = list(textsize=2.5)
) + theme(axis.text.x = element_text(angle=60, vjust=1, hjust=1))
dev.off()

############################################################################
setwd("D:/Descriptive analysis")
Uses.level1=read.csv('coue_uses.csv') # read the data

set.seed(111)
library(rstatix)
library(car)
###### Normality test for expansion##################################
#####################################################################
level1 = unique(Uses.level1[,c('Uses.level1')])
shapiro.exp = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(Uses.level1[Uses.level1[,c('Uses.level1')]==level1[i],]$expansion)
  shapiro.exp[i]=test$p.value  
  print(shapiro.exp[i])
}
expansion_normality_test = data.frame(Uses.level1=level1, shapiro.exp.p.value=shapiro.exp)
###### homogeneity of variance (Levene test) test for expansion##################################
#####################################################################
Uses.level1=read.csv('coue_uses.csv') # read the data
Uses.level1$Uses.level1 = as.factor(Uses.level1$Uses.level1)
leveneTest(expansion~Uses.level1,Uses.level1)
library(dplyr)
library(Hmisc)
########### Summary table for expansion########################
###############################################################
ndata = Uses.level1 %>% group_by(Uses.level1)%>%
  summarise(N = n(),
            Expansion = mean_cl_normal(expansion)$y,
            sd = sd(expansion, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(expansion)$y-mean_cl_normal(expansion)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_expansion_Uses.level1.csv')


###### Kruskal-Wallis rank sum test to compare mean values of expansion###############
######################################################################################
kt = kruskal.test(expansion~Uses.level1, data=Uses.level1)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
#write.csv(df, "kt.Uses.level1.expansion.csv")
df
#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=Uses.level1, expansion~Uses.level1)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_Uses.level1_expansion.csv')
comparison

###### Normality test for stability##################################
#####################################################################
shapiro.stb = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(Uses.level1[Uses.level1[,c('Uses.level1')]==level1[i],]$stability)
  shapiro.stb[i]=test$p.value
  print(shapiro.stb[i])
}
stability_normality_test = data.frame(Uses.level1=level1, shapiro.stb.p.value=shapiro.stb)
###### homogeneity of variance (Levene test) test for stability###################
##################################################################################
Uses.level1=read.csv('coue_uses.csv') # read the data
Uses.level1$Uses.level1 = as.factor(Uses.level1$Uses.level1)
leveneTest(stability~Uses.level1,Uses.level1)
library(dplyr)
library(Hmisc)
########### Summary table for stability########################
###############################################################
ndata = Uses.level1 %>% group_by(Uses.level1)%>%
  summarise(N = n(),
            Stability = mean_cl_normal(stability)$y,
            sd = sd(stability, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(stability)$y-mean_cl_normal(stability)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_stability_Uses.level1.csv')


###### Kruskal-Wallis rank sum test to compare mean values of stability###############
######################################################################################
kt = kruskal.test(stability~Uses.level1, data=Uses.level1)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
df
#write.csv(df, "kt.Uses.level1.stability.csv")

#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=Uses.level1, stability~Uses.level1)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_Uses.level1_stability.csv')
comparison
####################### Normality test for unfilling###############################
###################################################################################
shapiro.unf = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(Uses.level1[Uses.level1[,c('Uses.level1')]==level1[i],]$unfilling)
  shapiro.unf[i]=test$p.value
  print(shapiro.unf[i])
}
unfilling_normality_test = data.frame(Uses.level1=level1, shapiro.unf.p.value=shapiro.unf)

################### homogeneity of variance (Levene test) test for unfilling########
####################################################################################
Uses.level1=read.csv('coue_uses.csv') # read the data
Uses.level1$Uses.level1 = as.factor(Uses.level1$Uses.level1)
leveneTest(unfilling~Uses.level1,Uses.level1)
#############################################################################

library(dplyr)
library(Hmisc)
########### Summary table for unfilling########################
###############################################################
ndata = Uses.level1 %>% group_by(Uses.level1)%>%
  summarise(N = n(),
            Unfilling = mean_cl_normal(unfilling)$y,
            sd = sd(unfilling, na.rm=T),
            se = sd/sqrt(N),
            ci = mean_cl_normal(unfilling)$y-mean_cl_normal(unfilling)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_unfilling_Uses.level1.csv')


###### Kruskal-Wallis rank sum test to compare mean values of stability###############
######################################################################################
kt = kruskal.test(unfilling~Uses.level1, data=Uses.level1)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
#write.csv(df, "kt.Uses.level1.unfilling.csv")
df
#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=Uses.level1, unfilling~Uses.level1)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_Uses.level1_unfilling.csv')
comparison
################### Normality test for D.overlap####################################
####################################################################################
names(Uses.level1)
level1 = unique(Uses.level1[,c('Uses.level1')])
shapiro.ovr = numeric(length(level1))
for(i in 1:length(level1)){
  test=shapiro.test(Uses.level1[Uses.level1[,c('Uses.level1')]==level1[i],]$D.overlap)
  shapiro.ovr[i]=test$p.value  
  print(shapiro.ovr[i])
}
D.overlap_normality_test = data.frame(Uses.level1=level1, shapiro.ovr.p.value=shapiro.ovr)
D.overlap_normality_test

###### homogeneity of variance (Levene test) test for D overlap########################
#######################################################################################
Uses.level1=read.csv('coue_uses.csv') # read the data
Uses.level1$Uses.level1 = as.factor(Uses.level1$Uses.level1)
leveneTest(D.overlap~Uses.level1,Uses.level1)

# As the test returns a p-value less than 0.05, we reject the null hypothesis
# and conclude that the expansion, stability, unfilling and D.overlap are not normally distributed.
#################################################################################################
#################################################################################################

#############################################################################
library(dplyr)
library(Hmisc)

########### Summary table for D.overlap########################
###############################################################

ndata = Uses.level1 %>% group_by(Uses.level1)%>%
  summarise(N = n(),
            DOverlap = mean_cl_normal(D.overlap)$y,
            std = stats::sd(D.overlap, na.rm=TRUE),
            se = std/sqrt(N),
            ci = mean_cl_normal(D.overlap)$y-mean_cl_normal(D.overlap)$ymin)

ndata
library(reshape)
#write.csv(ndata,'summary_D.overlap_Uses.level1.csv')


###### Kruskal-Wallis rank sum test to compare mean values of stability###############
######################################################################################
kt = kruskal.test(D.overlap~Uses.level1, data=Uses.level1)
df = data.frame("Chi-squared"=kt$statistic, df=kt$parameter, p=kt$p.value)
#write.csv(df, "kt.Uses.level1.D.overlap.csv")
df
#### If p-value < 0.05,################################################## 
#### we conclude that there are significant difference between groups####
pairwise = dunn_test(data=Uses.level1, D.overlap~Uses.level1)
pairwise$Comparison = paste(pairwise$group1,"-",pairwise$group2)
comparison = data.frame(Comparison = pairwise$Comparison, Z = pairwise$statistic, 
                        P.unadj = pairwise$p, P.adj = pairwise$p.adj)
#write.csv(comparison, 'pairwise_Uses.level1_D.overlap.csv')
comparison

