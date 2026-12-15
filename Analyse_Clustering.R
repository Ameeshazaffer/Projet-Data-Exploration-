BDD <- read.csv("Sleep_health_and_lifestyle_dataset.csv", stringsAsFactors = FALSE)
BDD$BMI.Category[BDD$BMI.Category == "Normal Weight"] <- "Normal"

vars_quant <- c("Age", "Sleep.Duration", "Quality.of.Sleep",
                "Physical.Activity.Level", "Stress.Level",
                "Heart.Rate", "Daily.Steps")
BDD_quant <- BDD[, vars_quant]
BDD_norm <- scale(BDD_quant)

set.seed(123)
R2 <- numeric(7)
for (k in 2:7) {
  classif_tmp <- kmeans(BDD_norm, centers = k, nstart = 5)
  R2[k] <- classif_tmp$betweenss / classif_tmp$totss
}

print(round(setNames(R2[2:7] * 100, paste0("k=", 2:7)), 2))

png("fig_clustering_coude.png", width = 800, height = 550, res = 120)
plot(2:7, R2[2:7] * 100, type = "b", pch = 19, lwd = 2, col = "purple",
     xlab = "Nombre de classes k",
     ylab = "Inertie expliquée (%)",
     main = "Méthode du coude : Évolution du R² selon k")
abline(v = 4, lty = 2, col = "red", lwd = 1.5)
dev.off()

k_opt <- 4
set.seed(123)
classif_km <- kmeans(BDD_norm, centers = k_opt, nstart = 5)

R2_final <- classif_km$betweenss / classif_km$totss
cat("R² final (k = 4) :", round(R2_final * 100, 2), "%\n")
print(table(Cluster_Kmeans = classif_km$cluster))

d <- dist(BDD_norm, method = "euclidean")
cah <- hclust(d, method = "ward.D2")

png("fig_clustering_dendrogramme.png", width = 900, height = 550, res = 120)
plot(cah, labels = FALSE, hang = -1,
     main = "Dendrogramme de la CAH",
     xlab = "Individus", ylab = "Hauteur d'agrégation")
rect.hclust(cah, k = k_opt, border = "red")
dev.off()

groupes_cah <- cutree(cah, k = k_opt)
print(table(Cluster_CAH = groupes_cah))
print(table(Kmeans = classif_km$cluster, CAH = groupes_cah))

acp <- prcomp(BDD_quant, scale. = TRUE)
inertie_acp <- (acp$sdev^2 / sum(acp$sdev^2)) * 100

png("fig_clustering_projection_acp.png", width = 850, height = 600, res = 120)
plot(acp$x[, 1], acp$x[, 2],
     col = classif_km$cluster, pch = 19, cex = 0.9,
     xlab = paste0("Axe 1 (", round(inertie_acp[1], 1), " %)"),
     ylab = paste0("Axe 2 (", round(inertie_acp[2], 1), " %)"),
     main = "Répartition des 4 groupes sur le plan de l'ACP")
abline(h = 0, v = 0, lty = 2, col = "grey")
legend("topright", legend = paste("Groupe", 1:k_opt), col = 1:k_opt, pch = 19)
dev.off()

profils_moyens <- aggregate(BDD_quant, by = list(Cluster = classif_km$cluster), FUN = mean)
print(round(profils_moyens, 2))
print(table(Cluster = classif_km$cluster, Trouble_Sommeil = BDD$Sleep.Disorder))
print(table(Cluster = classif_km$cluster, Categorie_IMC = BDD$BMI.Category))
print(table(Cluster = classif_km$cluster, Profession = BDD$Occupation))
