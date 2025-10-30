library(ggplot2)
library(viridis)
library(hrbrthemes)
library(dplyr)
library(forcats)
library(RColorBrewer)
setwd('D:/Figure 3')

data<-read.csv("nens_1.csv")

tiff("equsim1.tiff", units="in", width=10, height=10, res=300,compression = "none")
p <- data %>%
  mutate(condition = fct_relevel(condition, 
                            "NSS", "NSNS", "NENS")) %>%
  ggplot(aes(fill=condition, y=variable2, x=species)) +
  #coord_flip()+
  geom_bar(position="fill", stat="identity")+
  scale_fill_manual(values = brewer.pal(n=3,"RdYlBu")) +
  theme_classic()+
  theme(legend.position = "right")+
  theme(legend.title = element_blank())+
  xlab("Proportion of species")+
  ylab("Variables and categories")
p
p+theme(legend.title = element_blank(),
        legend.text = element_text(color="black", size=12),
        axis.title.x = element_text(color="black", size=14, face="bold"),
        axis.title.y = element_text(color="black", size=14, face="bold"),
        axis.text.y = element_text(color="black", size=12),
        axis.text.x = element_text(color="black", size=12))
dev.off()
jpeg("equsim1.jpeg", units="in", width=10, height=10, res=300)
p <- data %>%
  mutate(condition = fct_relevel(condition, 
                                 "NSS", "NSNS", "NENS")) %>%
  ggplot(aes(fill=condition, y=variable2, x=species)) +
  #coord_flip()+
  geom_bar(position="fill", stat="identity")+
  scale_fill_manual(values = brewer.pal(n=3,"RdYlBu")) +
  theme_classic()+
  theme(legend.position = "right")+
  theme(legend.title = element_blank())+
  xlab("Proportion of species")+
  ylab("Variables and categories")
p
p+theme(legend.title = element_blank(),
        legend.text = element_text(color="black", size=12),
        axis.title.x = element_text(color="black", size=14, face="bold"),
        axis.title.y = element_text(color="black", size=14, face="bold"),
        axis.text.y = element_text(color="black", size=12),
        axis.text.x = element_text(color="black", size=12))
dev.off()


