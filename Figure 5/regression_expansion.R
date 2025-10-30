library(vip)
library(ggplot2)
library(caret)
library(xgboost)
#install.packages('rpart',dependencies = TRUE)
#install.packages("rpart",repos="http://cran.rstudio.com/")
library(rpart)
library(ranger)
library(randomForest)
library(plyr)
library(readr)
library(caret)
library(dplyr)
library(glmnet)
library(quantreg)
library(caret)
library(rminer)
library(psych)
setwd("D:/ML analysis")
data2 = read.csv('coue_analysis.csv')
names(data2)
data2 = data2[,c(-1,-2)]
ndata=data2[,c(1:4,29:39)]

data=ndata
names(data)
names(data) <- c("species","expansion","stability","unfilling","GrowthForm",
                 "Duration","PlantHeight","SeedWeight","SLA","Introduction.pathways","MRT",
                 "Nat.Range","Natu.Range","Habitat","Uses")
data[c(2,3,4,7:9,11:15)]=scale(data[c(2,3,4,7:9,11:15)])
data$GrowthForm = ifelse(data$GrowthForm=='Herb',0,(ifelse(data$GrowthForm=='Shrub',1,ifelse(data$GrowthForm=='Vine',2,ifelse(data$GrowthForm=='Tree',3,4)))))
data$Duration = ifelse(data$Duration=='Annual',0,1)



names(data) 
set.seed(111)
#x = sample(1:dim(data2)[1],size=dim(data2)[1], replace=FALSE)


x = sample(1:dim(data)[1],size=dim(data)[1], replace=FALSE)
x
ndata=data[,c(-1,-3,-4)]

#### Gradient Boosting Machine
#### Random Forest
t=1
train = ndata[x[x[-t]],]
test = ndata[x[x[t]],]
set.seed(101)
forest = ranger(expansion~., data=train, importance = "impurity", respect.unordered.factors=TRUE, write.forest=TRUE)
pred_test_forest = predict(forest, data = test)
mse_test_forest[i] = (pred_test_forest$predictions - test$expansion)^2

vip(forest, type='garson')
variable.importance=vip(forest)
# Min-max rescale to 0–100
min_val <- min(variable.importance$data$Importance)
max_val <- max(variable.importance$data$Importance)
variable.importance$data$Importance = 100 * (variable.importance$data$Importance - min_val) / (max_val - min_val)

write.csv(as.data.frame(x=variable.importance$data),"expansion_importance.csv", row.names = FALSE)

library(ggplot2)
library(dplyr)
library(ggsci)
data <- read.csv("expansion_importance.csv")
data = data[order(data$Importance, decreasing = F),]
data
names(data)= c('Variable','Variable.Importance')
data$Variable<-factor(data$Variable,levels = data$Variable)
data = data %>% mutate(Group = ifelse(Variable.Importance>50,'significant','not significant'))
tiff("expansion.tiff", units="in", width=8, height=8, res=300,compression = "none")
plt <- data %>%
  ggplot(aes(y=Variable, x=Variable.Importance,fill=Group)) +
  geom_bar(position="dodge", stat="identity",width = 0.6)+
  ggtitle('Expansion')+
  scale_fill_manual(values = c("cornsilk3","salmon"))+
  xlab('Variable Importance')

plt
plt+
  theme(
    legend.position = "none",
    panel.background = element_rect(fill = "white"),
    panel.grid.major.x = element_line(color = "#A8BAC4", linewidth = 0.3),
    axis.ticks.length = unit(0, "mm"),
    plot.title = element_text(family = "Arial", size = 30,colour = "black",face = "bold"),
    axis.text.y = element_text(family = "Arial", size = 30,colour = "black",face = "bold"),
    axis.text.x = element_text(family = "Arial", size = 30,colour = "black",face = "bold"),
    axis.title.x = element_text(family = "Arial", size = 30,colour = "black",face = "bold"),
    axis.title.y = element_text(family = "Arial", size = 30,colour = "black",face = "bold"))
dev.off()



library(pdp)
library(ggplot2) # for autoplot() generic
library(gridExtra) # for `grid.arrange()`
library(magrittr) # for forward pipe operator `%>%`
library(randomForest)

ndata
p<-forest %>%
  partial(pred.var = "MRT") %>%
  autoplot(rug = FALSE, train = ndata,pdp.color="red",plot.pdp=TRUE)
write.csv(p$data,"expansion_pdp_mrt.csv", row.names = FALSE)
p<-forest %>%
  partial(pred.var = "PlantHeight") %>%
  autoplot(rug = FALSE, train = ndata,pdp.color="red",plot.pdp=TRUE)
write.csv(p$data,"expansion_pdp_plantheight.csv", row.names = FALSE)
p<-forest %>%
  partial(pred.var = "Natu.Range") %>%
  autoplot(rug = FALSE, train = ndata,pdp.color="red",plot.pdp=TRUE)
write.csv(p$data,"expansion_pdp_natu.csv", row.names = FALSE)
p<-forest %>%
  partial(pred.var = "Nat.Range") %>%
  autoplot(rug = FALSE, train = ndata,pdp.color="red",plot.pdp=TRUE)
write.csv(p$data,"expansion_pdp_nat.csv", row.names = FALSE)
p<-forest %>%
  partial(pred.var = "SeedWeight") %>%
  autoplot(rug = FALSE, train = ndata,pdp.color="red",plot.pdp=TRUE)
write.csv(p$data,"expansion_pdp_seedweight.csv", row.names = FALSE)
p<-forest %>%
  partial(pred.var = "SLA") %>%
  autoplot(rug = FALSE, train = ndata,pdp.color="red",plot.pdp=TRUE)
write.csv(p$data,"expansion_pdp_sLA.csv", row.names = FALSE)

data1<-read.csv("expansion_pdp_mrt.csv")
data2<-read.csv("expansion_pdp_natu.csv")
data3<-read.csv("expansion_pdp_nat.csv")
data4<-read.csv("expansion_pdp_plantheight.csv")
data5<-read.csv("expansion_pdp_seedweight.csv")
data6<-read.csv("expansion_pdp_SLA.csv")
tiff("expansion_pdp_mrt.tiff", units="in", width=4, height=4, res=300,compression = "none")
p<-ggplot(data1, aes(x = MRT, y = yhat)) +
  geom_line(color="#E74B35", size=1, alpha=0.9, linetype=1)
p
p1<-p+ggtitle("MRT")
p1+theme(legend.position = "none",
         panel.background = element_rect(fill = "white"),
         panel.grid.major = element_line(color = "#A8BAC4", linewidth = 0.3),
         panel.grid = element_line(color = "#A8BAC4", linewidth = 0.3),
         axis.ticks.length = unit(0, "mm"),
         plot.title = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.text.y = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.text.x = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.title.x = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.title.y = element_text(family = "Arial", size = 20,colour = "black",face = "bold"))
dev.off()

tiff("expansion_pdp_natu.tiff", units="in", width=4, height=4, res=300,compression = "none")
p<-ggplot(data2, aes(x = Natu.Range, y = yhat)) +
  geom_line(color="#E74B35", size=1, alpha=0.9, linetype=1)
p
p1<-p+ggtitle("Naturalized Range")
p1+theme(legend.position = "none",
         panel.background = element_rect(fill = "white"),
         panel.grid.major = element_line(color = "#A8BAC4", linewidth = 0.3),
         panel.grid = element_line(color = "#A8BAC4", linewidth = 0.3),
         axis.ticks.length = unit(0, "mm"),
         plot.title = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.text.y = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.text.x = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.title.x = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.title.y = element_text(family = "Arial", size = 20,colour = "black",face = "bold"))
dev.off()

tiff("expansion_pdp_nat.tiff", units="in", width=4, height=4, res=300,compression = "none")
p<-ggplot(data3, aes(x = Nat.Range, y = yhat)) +
  geom_line(color="#E74B35", size=1, alpha=0.9, linetype=1)
p
p1<-p+ggtitle("Native Range")
p1+theme(legend.position = "none",
         panel.background = element_rect(fill = "white"),
         panel.grid.major = element_line(color = "#A8BAC4", linewidth = 0.3),
         panel.grid = element_line(color = "#A8BAC4", linewidth = 0.3),
         axis.ticks.length = unit(0, "mm"),
         plot.title = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.text.y = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.text.x = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.title.x = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.title.y = element_text(family = "Arial", size = 20,colour = "black",face = "bold"))
dev.off()

tiff("expansion_pdp_plantheight.tiff", units="in", width=4, height=4, res=300,compression = "none")
p<-ggplot(data4, aes(x = PlantHeight, y = yhat)) +
  geom_line(color="#E74B35", size=1, alpha=0.9, linetype=1)
p
p1<-p+ggtitle("Plant Height")
p1+theme(legend.position = "none",
         panel.background = element_rect(fill = "white"),
         panel.grid.major = element_line(color = "#A8BAC4", linewidth = 0.3),
         panel.grid = element_line(color = "#A8BAC4", linewidth = 0.3),
         axis.ticks.length = unit(0, "mm"),
         plot.title = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.text.y = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.text.x = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.title.x = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.title.y = element_text(family = "Arial", size = 20,colour = "black",face = "bold"))
dev.off()

tiff("expansion_pdp_seedweight.tiff", units="in", width=4, height=4, res=300,compression = "none")
p<-ggplot(data5, aes(x = SeedWeight, y = yhat)) +
  geom_line(color="#E74B35", size=1, alpha=0.9, linetype=1)
p
p1<-p+ggtitle("Seed Weight")
p1+theme(legend.position = "none",
         panel.background = element_rect(fill = "white"),
         panel.grid.major = element_line(color = "#A8BAC4", linewidth = 0.3),
         panel.grid = element_line(color = "#A8BAC4", linewidth = 0.3),
         axis.ticks.length = unit(0, "mm"),
         plot.title = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.text.y = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.text.x = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.title.x = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.title.y = element_text(family = "Arial", size = 20,colour = "black",face = "bold"))
dev.off()

tiff("expansion_pdp_SLA.tiff", units="in", width=4, height=4, res=300,compression = "none")
p<-ggplot(data6, aes(x = SLA, y = yhat)) +
  geom_line(color="#E74B35", size=1, alpha=0.9, linetype=1)
p
p1<-p+ggtitle("SLA")
p1+theme(legend.position = "none",
         panel.background = element_rect(fill = "white"),
         panel.grid.major = element_line(color = "#A8BAC4", linewidth = 0.3),
         panel.grid = element_line(color = "#A8BAC4", linewidth = 0.3),
         axis.ticks.length = unit(0, "mm"),
         plot.title = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.text.y = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.text.x = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.title.x = element_text(family = "Arial", size = 20,colour = "black",face = "bold"),
         axis.title.y = element_text(family = "Arial", size = 20,colour = "black",face = "bold"))
dev.off()

##### Random forest
library(pdp)
train = ndata[x[x[-t]],]
test = ndata[x[x[t]],]
set.seed(101)
estimate = numeric(6)
pval = numeric(6)
U_CI = numeric(6)
L_CI = numeric(6)
train = ndata[x[x[-t]],]
test = ndata[x[x[t]],]
set.seed(101)
forest = ranger(expansion~., data=train, importance = "impurity", respect.unordered.factors=TRUE, write.forest=TRUE)
pred_test_forest = predict(forest, data = test)
data
n=500
set.seed(1239)
mat=matrix(data=NA,nrow=n,ncol=6)
pval = matrix(data=NA,nrow=n,ncol=6)
i=1
for (i in (1:n)){
  x = sample(1:dim(ndata)[1],size=dim(ndata)[1], replace=T)
  train = ndata[x,]
  forest = ranger(expansion~., data=train, importance = "impurity", respect.unordered.factors=TRUE, write.forest=TRUE)
  
  
  IP=partial(forest, pred.var = "MRT")
  model = lm(yhat~MRT, data=IP)
  mat[i,1]=model$coefficients[2]
  pval[i,1]=summary(model)$coefficients[2,4]
  IP=partial(forest, pred.var = "Natu.Range")
  model = lm(yhat~Natu.Range, data=IP)
  mat[i,2]=model$coefficients[2]
  pval[i,2]=summary(model)$coefficients[2,4]
  IP=partial(forest, pred.var = "Nat.Range")
  model = lm(yhat~Nat.Range, data=IP)
  mat[i,3]=model$coefficients[2]
  pval[i,3]=summary(model)$coefficients[2,4]
  IP=partial(forest, pred.var = "PlantHeight")
  model = lm(yhat~PlantHeight, data=IP)
  mat[i,4]=model$coefficients[2]
  pval[i,4]=summary(model)$coefficients[2,4]
  IP=partial(forest, pred.var = "SeedWeight")
  model = lm(yhat~SeedWeight, data=IP)
  mat[i,5]=model$coefficients[2]
  pval[i,5]=summary(model)$coefficients[2,4]
  IP=partial(forest, pred.var = "SLA")
  model = lm(yhat~SLA, data=IP)
  mat[i,6]=model$coefficients[2]
  pval[i,6]=summary(model)$coefficients[2,4]
  
  print(i)
}
mat = data.frame(mat)
pval = data.frame(pval)
mat
colnames(mat)=c('estimates','p-value')
mat=na.omit(mat)
pval=na.omit(pval)

 # confidence interval

L_CI[1] = coxed::bca(mat[,1])[1]
U_CI[1] = coxed::bca(mat[,1])[2]


L_CI[2] = coxed::bca(mat[,2])[1]
U_CI[2] = coxed::bca(mat[,2])[2]


L_CI[3] = coxed::bca(mat[,3])[1]
U_CI[3] = coxed::bca(mat[,3])[2]

L_CI[4] = coxed::bca(mat[,4])[1]
U_CI[4] = coxed::bca(mat[,4])[2]
L_CI[5] = coxed::bca(mat[,5])[1]
U_CI[5] = coxed::bca(mat[,5])[2]

L_CI[6] = coxed::bca(mat[,6])[1]
U_CI[6] = coxed::bca(mat[,6])[2]
variables = c('MRT','Natu.Range','Nat.Range','PlantHeigth','SeedWeight','SLA')

quant.pdp = data.frame(variables = variables,
                       estimate = colMeans(mat),
                       pval = colMeans(pval),
                       U_CI = U_CI,
                       L_CI = L_CI)
write.csv(quant.pdp,'expansion_Quantitative_pdp.csv')

