library(pheatmap)
library(lsa)
library(svglite)
library(RColorBrewer)

costest<-read.csv("costest.csv", na.strings = "ND")
costest
df<-as.data.frame(costest)
df
df[is.na(df)] <- 0
df
df<-df[-1]
df
df<-data.matrix(df)
df


heatm<-lsa::cosine(df)
heatm
logheat<-(log(heatm))
logheat
range01 <- function(x){(x-min(x))/(max(x)-min(x))}
t_heat<-range01(logheat)
t_heat
h_plot<-pheatmap(t_heat, cluster_cols = FALSE,
                 cluster_rows = FALSE,col= colorRampPalette(brewer.pal(9, "YlOrRd"))(25), 
                 display_numbers=T, scale = "none", legend = FALSE, fontsize=20)
h_plot
ggsave(file="estimation_map.svg", plot=h_plot, width=10, height=8)
