Dataset <- read.table("Sleep_health_and_lifestyle_dataset.csv", header = TRUE, row.names = 1, sep = ",", dec = ".")
Dataset$BMI.Category[Dataset$BMI.Category == "Normal Weight"] = "Normal"

cont = table(Dataset$BMI.Category, Dataset$Sleep.Disorder)
cont
cont.total = addmargins(cont)
cont.total

freq = cont / sum(cont)
freq
freq.tot = addmargins(freq)
print(freq.tot)

prof.lignes = prop.table(cont, 1)
prof.lignes
addmargins(prof.lignes)
apply(prof.lignes, 1, sum)

prof.moy.lignes = freq.tot[4, 1:3]
new.prof.lignes = rbind(prof.lignes, prof.moy.lignes)
new.prof.lignes = as.table(new.prof.lignes)
rownames(new.prof.lignes)[4] = "Profil moyen"
print(new.prof.lignes)
round(new.prof.lignes * 100, 1)

plot(new.prof.lignes, main = "Profils lignes : Trouble du sommeil selon l'IMC", col = heat.colors(3))

prof.col = prop.table(cont, 2)
prof.col
addmargins(prof.col)
apply(prof.col, 2, sum)

prof.moy.col = freq.tot[1:3, 4]
new.prof.col = cbind(prof.col, prof.moy.col)
new.prof.col = as.table(new.prof.col)
colnames(new.prof.col)[4] = "Profil moyen"
print(new.prof.col)
round(new.prof.col * 100, 1)

plot(t(new.prof.col), main = "Profils colonnes : IMC selon le trouble du sommeil", col = heat.colors(3))

resultat = chisq.test(cont)
resultat
resultat$expected
resultat$statistic
resultat$parameter

Dataset$BMI.grp = ifelse(Dataset$BMI.Category == "Normal", "Normal", "Overweight/Obese")
cont.grp = table(Dataset$BMI.grp, Dataset$Sleep.Disorder)
cont.grp

res.grp = chisq.test(cont.grp)
res.grp
res.grp$expected
res.grp$statistic
res.grp$parameter

cont2 = table(Dataset$Gender, Dataset$Sleep.Disorder)
cont2
cont2.total = addmargins(cont2)
cont2.total

freq2 = cont2 / sum(cont2)
freq2
freq2.tot = addmargins(freq2)
print(freq2.tot)

prof2.lignes = prop.table(cont2, 1)
prof2.lignes
addmargins(prof2.lignes)
apply(prof2.lignes, 1, sum)

prof2.moy.lignes = freq2.tot[3, 1:3]
new.prof2.lignes = rbind(prof2.lignes, prof2.moy.lignes)
new.prof2.lignes = as.table(new.prof2.lignes)
rownames(new.prof2.lignes)[3] = "Profil moyen"
print(new.prof2.lignes)
round(new.prof2.lignes * 100, 1)

plot(new.prof2.lignes, main = "Profils lignes : Trouble du sommeil selon le sexe", col = heat.colors(3))

prof2.col = prop.table(cont2, 2)
prof2.col
addmargins(prof2.col)
apply(prof2.col, 2, sum)

prof2.moy.col = freq2.tot[1:2, 4]
new.prof2.col = cbind(prof2.col, prof2.moy.col)
new.prof2.col = as.table(new.prof2.col)
colnames(new.prof2.col)[4] = "Profil moyen"
print(new.prof2.col)
round(new.prof2.col * 100, 1)

plot(t(new.prof2.col), main = "Profils colonnes : Sexe selon le trouble du sommeil", col = heat.colors(2))

resultat2 = chisq.test(cont2)
resultat2
resultat2$expected
resultat2$statistic
resultat2$parameter
