#########################################
### 1. Chargement des bases de données
#########################################

# Packages
library(readxl)
library(dplyr)
library(ggplot2)
library(tidyr)

# Base sinistres
sinistre <- read.table("http://freakonometrics.free.fr/sinistreACT2040.txt", header=TRUE, sep=";")
contrat <- read.table("http://freakonometrics.free.fr/contractACT2040.txt", header=TRUE, sep=";")

# On garde uniquement les garanties "1RC" avec coût > 0
sinistres <- sinistre %>% 
  filter(garantie == "1RC", cout > 0)

# Base fréquence et coût (autres données)
baseFREQ <- read.table("http://freakonometrics.free.fr/baseFREQ.csv", sep=";", header=TRUE, encoding="latin1")
baseCOUT <- read.table("http://freakonometrics.free.fr/baseCOUT.csv", sep=";", header=TRUE, encoding="latin1")

#########################################
### 2. Traitement des données
#########################################

# Nombre de sinistres par contrat
T <- table(sinistres$nocontrat)
nombre1 <- data.frame(nocontrat = as.numeric(names(T)), nbre = as.numeric(T))

# Contrats sans sinistres
T1 <- contrat$nocontrat[!(contrat$nocontrat %in% nombre1$nocontrat)]
nombre2 <- data.frame(nocontrat = T1, nbre = 0)

# Fusion
nombre <- rbind(nombre1, nombre2)
data <- merge(contrat, nombre, by = "nocontrat")

# Vérification valeurs manquantes

summary(data)
sum(is.na(data))

# Traitement des NA si nécessaire
# data <- na.omit(data)

#########################################
### 3. Analyse descriptive
#########################################

# Statistiques globales
summary(data)

# Nombre de sinistres par zone
aggregate(nbre ~ zone, data, mean)

# Histogramme du nombre de sinistres (Distribution suivant une loi de poisson)
ggplot(data, aes(x = nbre)) +
  geom_histogram(binwidth = 1, fill = "skyblue", color = "black") +
  labs(title = "Distribution du nombre de sinistres")

# Boxplot par puissance
ggplot(data, aes(x = as.factor(puissance), y = nbre)) +
  geom_boxplot(fill = "lightgreen") +
  labs(title = "Nombre de sinistres selon la puissance", x = "Puissance", y = "Sinistres")

#########################################
### 4. Modélisation de la fréquence
#########################################

# GLM de Poisson avec offset = log(exposition)
model_freq <- glm(nbre ~ zone + puissance + agevehicule + ageconducteur +
                    bonus + carburant + densite,
                  family = poisson(link = "log"),
                  offset = log(exposition),
                  data = data)

summary(model_freq)

# Prédiction de la fréquence
data$freq_pred <- predict(model_freq, type = "response")

#########################################
### 5. Modélisation de la gravité (facultatif ici)
#########################################

# Exemple rapide (à adapter avec une base jointe coûts sinistres / contrat)
# model_grav <- glm(coutsin ~ age + duree_permis + age_vehicule + sexe + marque_voiture,
#                   family = Gamma(link = "log"),
#                   data = baseCOUT)
# baseCOUT$grav_pred <- predict(model_grav, type = "response")

#########################################
### 6. Prime pure
#########################################

# Exemple uniquement avec prédiction fréquence (Calcul du cout moyen)
data$prime_pure <- data$freq_pred * 500  # on suppose un coût moyen constant de 500€ (à ajuster selon les données de coût)

# Visualisation de la prime pure prédite
ggplot(data, aes(x = prime_pure)) +
  geom_histogram(fill = "tomato", bins = 50) +
  labs(title = "Distribution des primes pures prédites", x = "Prime", y = "Fréquence")

#########################################
### 7. Analyse de performance
#########################################

# Comparaison sinistres réels vs prédits
ggplot(data, aes(x = freq_pred, y = nbre)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Fréquence prédite vs observée")

# Calcul de l'erreur quadratique moyenne
mse <- mean((data$nbre - data$freq_pred)^2)
print(paste("MSE =", round(mse, 4)))
