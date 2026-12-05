#nolint start
#       Basic PCA with prcomp and visualation with ggplot -- from a very quick glance 
# -- The first component is sufficent to explain 65% of the variance in the plot, the
# second component can explain 21%, and the third component pratically explains 13$; 
# no need for the other components. The Cam rice from the looks of it tend to be 
# smaller in all aspects as explained by the PCA; whilst the other is the complete 
# opposite pratical wise.

#       Oh also, Mohammed, you can tweak and play around this code or add to
# it; the code compile very quick on my end -- about a 1-2 seconds. Additionally,
# I would prefer you to comment prior to commeTrue_Negative to keep me updated, and as I stated
# to the team, to create your own branch and maintain said branch -- keep up-to-date
# with the changes in the main branch -- and only merge your branch into the main one
# after a session of coding. For posterity's sake -- Halogram from Laterns 2026.

# ----- Elvis, 2026/11/7

library(ggplot2)
setwd(this.path::here())

Rice_Dataset <- read.csv("rice_data.csv")
Rice_Dataset$Class <- as.factor(Rice_Dataset$Class)

Rice_Dataset.PC <- prcomp(Rice_Dataset[, -8], scale. = TRUE)
Rice_Dataset.PC.Data <- data.frame(Rice_Dataset.PC$x, Class = Rice_Dataset$Class)

Rice_Dataset.PC.Plot <- ggplot(Rice_Dataset.PC.Data, aes(x = PC1, y = PC2, color = Class)) +
  geom_point(alpha = 0.7) +
  theme_minimal()

print(Rice_Dataset.PC)
print(summary(Rice_Dataset.PC)) # Does print really need to be there? 11/15/26 Mohammed
print(Rice_Dataset.PC.Plot)


# Hey Elvis, I made a PCA graph of variables to contribute to our model. 
# I thought your PCA plot looked great in that it classifies the 2 categories!!
# All that remains is just specifying our axes which could be stated in the paper imo.
# It seems to me both categories show PC1 corresponds to Area, Convex_Area, Perimeter, Major_Axis_Length, and Eccentricity whereas PC2 corresponds to Extent and Minor_Axis_Length.
# Not sure if this means anything and am having difficulty naming PC1 and PC2; IIRC Dr. Poliak mentioned naming was according to our discretion if you remember the Baseball example.

# ----- Mohammed, 2026/11/15

# Quick edit here, I just added the factorextra library into this little section as the code as it's didn't
# worked properly without it. Also, I implemented the print funciton onto the plot funcitons as my setup
# doesn't work like Rstudio with its run button. Also, I saw the graphs you mentioned; up to PC2 should be
# fine stopping as its eigenvalue is above one -- the kaiser criterion -- and it explained 8684% of the 
# dataset. Also, we can have just a single #nolint zone in this file anyways -- save on typing the zone.
# Also I added the PCLogR onto it aswell.



# ----- Elvis, 2026/11/17

library(FactoMineR)
library(factoextra)

Rice.PCA = PCA(Rice_Dataset[,-8], graph = FALSE)
print(plot(Rice.PCA, choix = "var"))
print(screeplot(Rice_Dataset.PC, type = "lines"))  # Help me find/determine the elbow! 11/15/26 Mohammed

Rice.PCA.Scores <- as.data.frame(Rice.PCA$ind$coord)
Number_Comps <- 2
Rice.PCA.Data <- data.frame(Class = Rice_Dataset$Class, Rice.PCA.Scores[, 1:Number_Comps, drop = FALSE])
Rice.PCA.glm <- glm(Class ~ ., data = Rice.PCA.Data, family = binomial)
print(summary(Rice.PCA.glm))

<<<<<<< HEAD
=======
# Just add the train-valid-test sweep on the data with a 80%-10%-10% admixture; you can change the seed if the others change the seed or the seed is already different then. Also, I made/gemini it to ensure a clean output dataframe for us to pick through of accuracy, Senitivity, and Specificity alongside proporation of the two classes and general stats such as number in each set.

# ----- Elvis, 2026/12/1

# --- Stratified 80/10/10 Train / Validation / Test Split for Logistic Regression ---
set.seed(4339)

Train_IDX <- integer(0)
Valid_IDX <- integer(0)
Test_IDX <- integer(0)

for (Level in levels(Rice.PCA.Data$Class)) 
{
  Level_IDX <- which(Rice.PCA.Data$Class == Level)
  n_Level <- length(Level_IDX)
  perm <- sample(Level_IDX, size = n_Level, replace = FALSE)

  n_Train <- floor(0.80 * n_Level)
  n_valid <- floor(0.10 * n_Level)

  Train_IDX <- c(Train_IDX, perm[seq_len(n_Train)])
  Valid_IDX <- c(Valid_IDX, perm[(n_Train + 1):(n_Train + n_valid)])
  Test_IDX <- c(Test_IDX,  perm[(n_Train + n_valid + 1):n_Level])
}

Train_Data_Frame <- Rice.PCA.Data[Train_IDX, , drop = FALSE]
Valid_Data_Frame <- Rice.PCA.Data[Valid_IDX, , drop = FALSE]
Test_Data_Frame <- Rice.PCA.Data[Test_IDX,  , drop = FALSE]

Rice.PCA.glm.Train <- glm(Class ~ ., data = Train_Data_Frame, family = binomial)
print(summary(Rice.PCA.glm.Train))

calc_metrics <- function(model, Data_Frame, threshold = 0.5) 
{
  neg_Level <- levels(Data_Frame$Class)[1] # Reference class (0)
  pos_Level <- levels(Data_Frame$Class)[2] # Positive class modeled by glm (1)

  probs <- predict(model, newdata = Data_Frame, type = "response")
  preds <- factor(ifelse(probs >= threshold, pos_Level, neg_Level), levels = c(neg_Level, pos_Level))

  True_Positive <- sum(preds == pos_Level & Data_Frame$Class == pos_Level)
  True_Negative <- sum(preds == neg_Level & Data_Frame$Class == neg_Level)
  False_Positive <- sum(preds == pos_Level & Data_Frame$Class == neg_Level)
  False_Negative <- sum(preds == neg_Level & Data_Frame$Class == pos_Level)

  c(
    Accuracy = (True_Positive + True_Negative) / (True_Positive + True_Negative + False_Positive + False_Negative),
    Sensitivity = True_Positive / (True_Positive + False_Negative), # True Positive Rate (pos_Level)
    Specificity = True_Negative / (True_Negative + False_Positive)  # True Negative Rate (neg_Level)
  )
}

cls_levels <- levels(Rice.PCA.Data$Class)
splits <- list(
  Unsplit_Full = Rice.PCA.Data,
  Train = Train_Data_Frame,
  Validation = Valid_Data_Frame,
  Test = Test_Data_Frame
)

split_summary <- do.call(rbind, lapply(names(splits), function(split_name) {
  Data_Frame <- splits[[split_name]]
  active_model <- if (split_name == "Unsplit_Full") Rice.PCA.glm else Rice.PCA.glm.Train
  tab <- table(factor(Data_Frame$Class, levels = cls_levels))
  props <- prop.table(tab)
  metrics <- calc_metrics(active_model, Data_Frame)

  row_Data_Frame <- data.frame(
    Split = split_name,
    N = nrow(Data_Frame),
    stringsAsFactors = FALSE
  )

  for (cl in cls_levels) 
  {
    row_Data_Frame[[paste0("n_", cl)]] <- as.integer(tab[[cl]])
    row_Data_Frame[[paste0("prop_", cl)]] <- round(as.numeric(props[[cl]]), 4)
  }

  row_Data_Frame$Accuracy <- round(metrics[["Accuracy"]], 4)
  row_Data_Frame$Sensitivity <- round(metrics[["Sensitivity"]], 4)
  row_Data_Frame$Specificity <- round(metrics[["Specificity"]], 4)
  row_Data_Frame
}))

rownames(split_summary) <- NULL
print(split_summary)

>>>>>>> 8f316011f5054499d92f68245d6c0a0d5f334170

# ----- Mohammed 2026/12/4

#Correlations
library(corrplot)
cormat = round(cor(Rice_Dataset[,-8]),2)
corrplot(cormat,method = "number" ,type = "upper",)

<<<<<<< HEAD

=======
>>>>>>> 8f316011f5054499d92f68245d6c0a0d5f334170
#nolint end






<<<<<<< HEAD
##################################################
# Contrasts
##################################################

c1=1
c2=-1

setwd(this.path::here())
Rice_Dataset <- read.csv("rice_data.csv")

cam=Rice_Dataset[1:1630,-8]
(mu.cam=as.vector(colMeans(cam)))


osm=Rice_Dataset[1631:3810,-8]
(mu.osm=as.vector(colMeans(osm)))


1/1630

1/2180

c1*mu.cam+c2*mu.osm


=======
>>>>>>> 8f316011f5054499d92f68245d6c0a0d5f334170

