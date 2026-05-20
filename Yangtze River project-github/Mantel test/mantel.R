
library(dplyr)
library(ggplot2)
library(ggcor)
library(circlize)
data<-read.csv("data-mantel.csv",header=T)
B<-B[1:254,]
data<-na.omit(data)
colnames(data)
data<-data[,c(1:27)]
data_wat<-data[,1:19]
data_tox<-data[,20:27]
mantel <- mantel_test(data_tox,data_wat,spec.dist.method="euclidean",
                      spec.select = list(
                        BER=1:1,
                        DDS=2:2,
                        DRR=3:3,
                        HR=4:4,
                        MMR=5:5,
                        NER=6:6,
                        NHEJ=7:7,
                        TLS=8:8
                      )) %>% 
                      
  mutate(rd = cut(r, breaks = c(-Inf, 0.2, 0.4, Inf),
                  labels = c("< 0.2", "0.2 - 0.4", ">= 0.4")),
         pd = cut(p.value, breaks = c(-Inf, 0.01, 0.05, Inf),
                  labels = c("< 0.01", "0.01 - 0.05", ">= 0.05")),
         stars = case_when(
           p.value < 0.001 ~ "***",
           p.value < 0.01  ~ "**",
           p.value < 0.05  ~ "*",
           TRUE            ~ ""))
transparent <- adjustcolor("white", alpha.f = 0)
quickcor(data, type = "upper") +
  geom_tile(width = 1, height = 1)+
  anno_link(aes(colour = mantel$pd, size = rd), data = mantel) +
  scale_fill_gradientn(colours = RColorBrewer::brewer.pal(11, "PRGn")) +
  scale_colour_manual(values = c("#D95F02", "#1B9E77",transparent),
                      breaks = c("< 0.01", "0.01 - 0.05",">= 0.05"),
                      labels = c("< 0.01", "0.01 - 0.05",">= 0.05")) +
  scale_size_manual(values = c(0.5, 1, 2))+
  guides(size = guide_legend(title = "Mantel's r",
                             override.aes = list(colour = "grey35"), 
                             order = 2),
         colour = guide_legend(title = "Mantel's p", 
                               override.aes = list(size = 3), 
                               order = 1),
         fill = guide_colorbar(title = "Pearson's r", order = 3))

