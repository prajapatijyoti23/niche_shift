library(vip)
library(ggplot2)
library(caret)
library(xgboost)
#install.packages('rpart',dependencies = TRUE)
#install.packages("rpart",repos="http://cran.rstudio.com/")
library(rpart)
library(ranger)
library(randomsvm)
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
ndata=data[,c(-1,-2,-3)]

#### Gradient Boosting Machine
#### Random svm
t=1
train = ndata[x[x[-t]],]
test = ndata[x[x[t]],]
lambdas=0.01
library(rminer)
library(caret)

svm = train(unfilling~., data=train, method = "svmLinear")
pred_test_svm = predict(svm, test)
#mse_test_svm[i] = (pred_test_svm - data.matrix(test$unfilling))^2
vip(svm, type='garson')
variable.importance=vip(svm, type='garson')
variable.importance$data$Importance = variable.importance$data$Importance
write.csv(as.data.frame(x=variable.importance$data),"unfilling_importance.csv", row.names = FALSE)

library(ggplot2)
library(dplyr)
library(ggsci)
data <- read.csv("unfilling_importance.csv")
data = data[order(data$Importance, decreasing = F),]
data
names(data)= c('Variable','Variable.Importance')
data$Variable<-factor(data$Variable,levels = data$Variable)
data = data %>% mutate(Group = ifelse(Variable.Importance>50,'significant','not significant'))
tiff("unfilling.tiff", units="in", width=8, height=8, res=300,compression = "none")
plt <- data %>%
  ggplot(aes(y=Variable, x=Variable.Importance,fill=Group)) +
  geom_bar(position="dodge", stat="identity",width = 0.6)+
  ggtitle('unfilling')+
  scale_fill_manual(values = c("cornsilk3","salmon"))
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
library(randomsvm)

ndata
p<-svm %>%
  partial(pred.var = "MRT") %>%
  autoplot(rug = FALSE, train = ndata,pdp.color="red",plot.pdp=TRUE)
write.csv(p$data,"unfilling_pdp_mrt.csv", row.names = FALSE)
p<-svm %>%
  partial(pred.var = "Natu.Range") %>%
  autoplot(rug = FALSE, train = ndata,pdp.color="red",plot.pdp=TRUE)
write.csv(p$data,"unfilling_pdp_natu.csv", row.names = FALSE)

data1<-read.csv("unfilling_pdp_mrt.csv")
data2<-read.csv("unfilling_pdp_natu.csv")


tiff("unfilling_pdp_mrt.tiff", units="in", width=4, height=4, res=300,compression = "none")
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

tiff("unfilling_pdp_natu.tiff", units="in", width=4, height=4, res=300,compression = "none")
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

##### Random svm
library(pdp)
train = ndata[x[x[-t]],]
test = ndata[x[x[t]],]
set.seed(101)
estimate = numeric(4)
pval = numeric(2)
U_CI = numeric(2)
L_CI = numeric(2)
train = ndata[x[x[-t]],]
test = ndata[x[x[t]],]
set.seed(101)
svm = train(unfilling~., data=train, method = "svmLinear")
pred_test_svm = predict(svm, test)
mse_test_svm[i] = (pred_test_svm - data.matrix(test$unfilling))^2
data
n=500
set.seed(1239)
mat=matrix(data=NA,nrow=n,ncol=2)
pval = matrix(data=NA,nrow=n,ncol=2)
i=1
for (i in (1:n)){
  x = sample(1:dim(ndata)[1],size=dim(ndata)[1], replace=T)
  train = ndata[x,]
  lambdas=0.01
  library(rminer)
  library(caret)
  svm = train(unfilling~., data=train, method = "svmLinear")
  IP=partial(svm, pred.var = "MRT")
  model = lm(yhat~MRT, data=IP)
  mat[i,1]=model$coefficients[2]
  pval[i,1]=summary(model)$coefficients[2,4]
  IP=partial(svm, pred.var = "Natu.Range")
  model = lm(yhat~Natu.Range, data=IP)
  mat[i,2]=model$coefficients[2]
  pval[i,2]=summary(model)$coefficients[2,4]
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



variables = c('MRT','Natu.Range')

quant.pdp = data.frame(variables = variables,
                       estimate = colMeans(mat),
                       pval = colMeans(pval),
                       U_CI = U_CI,
                       L_CI = L_CI)
write.csv(quant.pdp,'unfilling_Quantitative_pdp.csv')

# Difference
diff <- IP$yhat[2] - IP$yhat[1]  # Difference in yhat values

# Perform Sign Test
library(BSDA)  # For Sign Test
sign_test <- SIGN.test(x = diff, md = 0, alternative = "two.sided")
sign_test
