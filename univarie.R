# --- 1. Importation et préparation ---
sleep <- read.csv("Sleep_health_and_lifestyle_dataset.csv")
sleep$Gender <- as.factor(sleep$Gender)
sleep$Occupation <- as.factor(sleep$Occupation)
sleep$BMI.Category <- as.factor(sleep$BMI.Category)
sleep$Sleep.Disorder <- as.factor(ifelse(is.na(sleep$Sleep.Disorder) | sleep$Sleep.Disorder == "",
                                         "None", sleep$Sleep.Disorder))

# --- 2. Variables qualitatives : effectifs, fréquences et graphiques ---
quali_vars <- c("Gender", "Occupation", "BMI.Category", "Sleep.Disorder")

for (v in quali_vars) {
  cat("\n==============================\n")
  cat("Variable qualitative :", v, "\n")
  tab <- table(sleep[[v]])
  print(addmargins(tab))
  print(round(prop.table(tab) * 100, 2))
  
  barplot(tab, main = paste("Répartition de", v),
          ylab = "Effectif", col = "steelblue", las = 2, cex.names = 0.8)
}

# --- 3. Variables quantitatives : indicateurs et graphiques ---
quanti_vars <- c("Age", "Sleep.Duration", "Quality.of.Sleep",
                 "Physical.Activity.Level", "Stress.Level", "Heart.Rate", "Daily.Steps")

for (v in quanti_vars) {
  x <- sleep[[v]]
  q1 <- quantile(x, 0.25)
  q3 <- quantile(x, 0.75)
  iqr_val <- IQR(x)
  borne_inf <- q1 - 1.5 * iqr_val
  borne_sup <- q3 + 1.5 * iqr_val
  outliers <- x[x < borne_inf | x > borne_sup]
  
  cat("\n==============================\n")
  cat("Variable quantitative :", v, "\n")
  print(summary(x))
  cat("Moyenne :", round(mean(x), 2),
      "| Médiane :", round(median(x), 2),
      "| Ecart-type :", round(sd(x), 2),
      "| Variance :", round(var(x), 2), "\n")
  cat("Etendue :", max(x) - min(x),
      "| IQR :", round(iqr_val, 2),
      "| Bornes Tukey : [", round(borne_inf, 2), ";", round(borne_sup, 2), "]\n")
  cat("Valeurs atypiques :", paste(unique(outliers), collapse = ", "), "\n")
  
  par(mfrow = c(1, 2))
  hist(x, main = paste("Histogramme -", v), xlab = v, ylab = "Effectif", col = "skyblue")
  boxplot(x, main = paste("Boxplot -", v), ylab = v, col = "lightgreen")
  points(mean(x), col = "red", pch = 19)
  par(mfrow = c(1, 1))
}
