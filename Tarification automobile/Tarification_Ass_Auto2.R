library(dplyr)
library(ggplot2)
library(MASS)
library(tidyr)

# Chargement des données
sinistre <- read.table("http://freakonometrics.free.fr/sinistreACT2040.txt", header=TRUE, sep=";")
contrat  <- read.table("http://freakonometrics.free.fr/contractACT2040.txt", header=TRUE, sep=";")

# Étape 1 : Préparation des données
sinistres <- sinistre %>%
  filter(garantie == "1RC", cout > 0)

# Nettoyage des variables aberrantes
contrat_clean <- contrat %>%
  filter(bonus >= 20 & bonus <= 100,
         agevehicule >= 0 & agevehicule <= 30,
         ageconducteur >= 18 & ageconducteur <= 99)

# Calcul du nombre de sinistres par contrat
T <- table(sinistres$nocontrat)
nb_sinistres <- data.frame(nocontrat = as.numeric(names(T)), nbsin = as.numeric(T))
nb_sinistres_complet <- full_join(contrat_clean, nb_sinistres, by = "nocontrat") %>%
  mutate(nbsin = replace_na(nbsin, 0))

# Étape 2 : Analyse descriptive
nb_sinistres_complet <- nb_sinistres_complet %>%
  mutate(freq_obs = nbsin / exposition)

# Étape 3 : Modélisation fréquence
model_pois <- glm(
  nbsin ~ zone + puissance + agevehicule + ageconducteur + bonus + carburant + densite,
  family = poisson(link = "log"),
  offset = log(exposition),
  data = nb_sinistres_complet
)

# Test de surdispersion
disp <- deviance(model_pois) / df.residual(model_pois)

# Modèle final fréquence
if (disp > 1.5) {
  model_freq <- glm.nb(
    nbsin ~ zone + puissance + agevehicule + ageconducteur + bonus + carburant + densite + offset(log(exposition)),
    data = nb_sinistres_complet
  )
} else {
  model_freq <- model_pois
}

nb_sinistres_complet$freq_pred <- predict(model_freq, type = "response")

# Étape 4 : Modélisation gravité
# Préparation base sinistres positifs
grav_data <- sinistres %>%
  left_join(contrat_clean, by = "nocontrat") %>%
  filter(cout > 0)

model_grav <- glm(
  cout ~ zone + puissance + agevehicule + ageconducteur + bonus + carburant + densite,
  family = Gamma(link = "log"),
  data = grav_data
)

# Prédiction de la gravité
grav_data$grav_pred <- predict(model_grav, type = "response")

# Moyenne gravité prédite par contrat
gravite_moy <- grav_data %>%
  group_by(nocontrat) %>%
  summarise(grav_pred = mean(grav_pred, na.rm = TRUE))

# Étape 5 : Prime pure
final_df <- nb_sinistres_complet %>%
  left_join(gravite_moy, by = "nocontrat") %>%
  mutate(grav_pred = ifelse(is.na(grav_pred), mean(grav_data$cout, na.rm = TRUE), grav_pred),
         prime_pure = freq_pred * grav_pred)

# Étape 6 : Ajout d’une constante pour sinistres graves
const_graves <- quantile(sinistres$cout, 0.95)  # exemple : 95e percentile
final_df <- final_df %>%
  mutate(prime_technique = prime_pure + const_graves)

# Visualisation
ggplot(final_df, aes(x = prime_technique)) +
  geom_histogram(fill = "darkblue", bins = 40) +
  labs(title = "Distribution des primes techniques")

# Export
write.csv(final_df, "tarif_technique_auto.csv", row.names = FALSE)


