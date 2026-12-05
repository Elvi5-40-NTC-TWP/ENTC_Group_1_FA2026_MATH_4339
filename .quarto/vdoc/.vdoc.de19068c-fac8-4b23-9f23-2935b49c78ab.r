#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#| output: false
#| echo: false
library(ggplot2)
library(FactoMineR)
library(factoextra)
library(corrplot)
#
#
#
#| echo: false

setwd(this.path::here())

Rice_Dataset <- read.csv("rice_data.csv")
Rice_Dataset$Class <- as.factor(Rice_Dataset$Class)

Rice_Dataset.PC <- prcomp(Rice_Dataset[, -8], scale. = TRUE)
Rice_Dataset.PC.Data <- data.frame(Rice_Dataset.PC$x, Class = Rice_Dataset$Class)

Rice_Dataset.PC.Plot <- ggplot(Rice_Dataset.PC.Data, aes(x = PC1, y = PC2, color = Class)) +
  geom_point(alpha = 1.5) +
  theme_minimal()

Rice.PCA = PCA(Rice_Dataset[,-8], graph = FALSE)
cormat = round(cor(Rice_Dataset[,-8]),2)

#
#
#
#| echo: false

Rice_Dataset.PC.Plot

#
#
#
#| echo: false
screeplot(Rice_Dataset.PC, type = "lines", cex = 2, lwd = 2, cex.lab = 2, cex.axis = 2, cex.main = 2)

#
#
#
#| echo: false
plot(Rice.PCA, choix = "var", cex = 1.5)

#
#
#
#| echo: false
corrplot(cormat, method = "number", type = "upper", number.cex = 1.5, tl.cex = 1.5)


#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
