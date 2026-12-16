dataset <- read.csv("Sleep_health_and_lifestyle_dataset.csv", stringsAsFactors = FALSE)

trouble <- dataset$Sleep.Disorder
trouble[is.na(trouble) | trouble == ""] <- "None"
trouble <- as.factor(trouble)

age <- dataset$Age

boxplot(age ~ trouble,
        main = "Âge selon le trouble du sommeil",
        xlab = "Trouble du sommeil",
        ylab = "Âge (années)",
        col = c("purple", "orange", "yellow"))

modele <- lm(age ~ trouble)
summary(modele)
ANOVA <- anova(modele)
print(ANOVA)

n <- length(age)

var.inter <- ANOVA$`Sum Sq`[1] / n
var.inter

var.intra <- ANOVA$`Sum Sq`[2] / n
var.intra

var.total <- var.inter + var.intra
var.total

rapport <- var.inter / var.total
rapport
