###PCA for Serum ionomcis 
install.packages("FactoMineR")
install.packages("factoextra")
library("FactoMineR")
library("factoextra")
library("ggpubr")
library("ggplot2")

data <- dataserum[,c(1:15)]
View(data)
data.pca <- PCA(data[,2:15], graph = FALSE)
fviz_pca_ind(data.pca,
             geom.ind = "point",
             col.ind = data$Region,  
             palette = c("#FAF4FF", "#F1F9E6", "#EDF8F5","#FAF1FA"),
            addEllipses = TRUE,
             legend.title = "Region")

biplot <- fviz_pca_biplot(data.pca, repel = TRUE,
                          
                          col.ind = data$Region, palette = c("#B0D6E9", "#BEA77E", "#D6C6E5","#B46734"),
                         
                          addEllipses = TRUE, label = "var",
                          
                          col.var = "black",
                          legend.title = "Region")

pdf("bioplot.pdf",family = "Times", width = 20, height = 20)
print(biplot)
dev.off()