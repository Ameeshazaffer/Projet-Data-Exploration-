library(FactoMineR)
library(factoextra)
library(tidyr)


donnees <- read.csv("Sleep_health_and_lifestyle_dataset.csv")


donnees$Sleep.Disorder[is.na(donnees$Sleep.Disorder)] <- "None"
donnees$BMI.Category[donnees$BMI.Category == "Normal Weight"] <- "Normal"

donnees <- separate(donnees, Blood.Pressure, into = c("Systolic_BP", "Diastolic_BP"), sep = "/", convert = TRUE)


vars_acp <- donnees[, c("Age", "Sleep.Duration", "Quality.of.Sleep",
                        "Physical.Activity.Level", "Stress.Level", "Heart.Rate",
                        "Daily.Steps", "Systolic_BP", "Diastolic_BP",
                        "Gender", "BMI.Category", "Sleep.Disorder")]


res.pca <- PCA(vars_acp, scale.unit = TRUE, quali.sup = 10:12, graph = FALSE)


fviz_eig(res.pca, addlabels = TRUE)
fviz_pca_var(res.pca, col.var = "contrib", repel = TRUE)
fviz_pca_ind(res.pca, habillage = "Sleep.Disorder", addEllipses = TRUE, label = "none")
