#NMDS and PERMANOVA analysis of viral communities

coverm_result #a matrix. column: samples, rows: vOTUs, values: RPKM

# PERMANOVA
dist_matrix <- vegdist(t(coverm_result), method = "bray")
adonis_result <- adonis2(dist_matrix ~ group, data = bNMDS)
print(adonis_result)

run_NMDS<-metaMDS(t(coverm_result),distance = "bray", k = 2, trymax = 50)
bNMDS=data.frame(NMDS1=run_NMDS$point[,1],NMDS2=run_NMDS$point[,2])
#Add sample ID and group (UC vs. N) additionally

library(ggplot2)

ggplot(bNMDS, aes(x=NMDS1, y=NMDS2, fill=group)) +
  geom_point(size=4,shape=21,color='black',stroke=0.2)+
  scale_fill_manual(values=c("red","blue"))+
  theme(axis.line = element_line(colour = "black"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),
        panel.background = element_blank(),
        legend.position = "bottom",
        axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))
