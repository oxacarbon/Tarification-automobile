# 📦 Chargement des packages
library(dplyr)
library(ggplot2)
library(MASS)
library(tidyr)

# 📥 1. Chargement des données
sinistre <- read.table("http://freakonometrics.free.fr/sinistreACT2040.txt", header=TRUE, sep=";")
contrat  <- read.table("http://freakonometrics.free.fr/contractACT2040.txt", header=TRUE, sep=";")

# 📌 2. Préparation : filtrage RC + coût > 0
sinistres <- sinistre %>%
  filter(garantie == "1RC", cout > 0)

# Nettoyage des variables aberrantes
contrat_clean <- contrat %>%
  filter(bonus >= 20 & bonus <= 100,
         agevehicule >= 0 & agevehicule <= 30,
         ageconducteur >= 18 & ageconducteur <= 99)

# Comptage du nombre de sinistres par contrat
nbre_sin <- sinistres %>%
  count(nocontrat, name = "nbsin")

# Fusion avec contrats
base_freq <- full_join(contrat_clean, nbre_sin, by = "nocontrat") %>%
  mutate(nbsin = replace_na(nbsin, 0),
         freq_obs = nbsin / exposition)

# 📊 3. Analyse descriptive
summary(base_freq$freq_obs)
boxplot(base_freq$freq_obs, main = "Fréquence observée")

# 📈 4. Modélisation fréquence (Poisson puis test surdispersion)
model_pois <- glm(
  nbsin ~ zone + puissance + agevehicule + ageconducteur + bonus + carburant + densite,
  offset = log(exposition),
  family = poisson,
  data = base_freq
)

# Test de surdispersion
disp <- deviance(model_pois) / df.residual(model_pois)
cat("Surdispersion :", round(disp, 2), "\n")

if (disp > 1.5) {
  model_freq <- glm.nb(
    nbsin ~ zone + puissance + agevehicule + ageconducteur + bonus + carburant + densite + offset(log(exposition)),
    data = base_freq
  )
} else {
  model_freq <- model_pois
}

# Prédiction fréquence
base_freq$freq_pred <- predict(model_freq, type = "response")

# 📉 5. Modélisation gravité (GLM Gamma)
grav_data <- sinistres %>%
  left_join(contrat_clean, by = "nocontrat")

model_grav <- glm(
  cout ~ zone + puissance + agevehicule + ageconducteur + bonus + carburant + densite,
  family = Gamma(link = "log"),
  data = grav_data
)

# Prédiction gravité
grav_data$grav_pred <- predict(model_grav, type = "response")

# Gravité moyenne prédite par contrat
gravite_moy <- grav_data %>%
  group_by(nocontrat) %>%
  summarise(grav_pred = mean(grav_pred, na.rm = TRUE))

# 📐 6. Prime pure = fréquence * gravité
final_df <- base_freq %>%
  left_join(gravite_moy, by = "nocontrat") %>%
  mutate(grav_pred = ifelse(is.na(grav_pred), mean(grav_data$cout, na.rm = TRUE), grav_pred),
         prime_pure = freq_pred * grav_pred)

# 🔥 7. Ajout constante sinistres graves (ex. 95e percentile)
const_graves <- quantile(sinistres$cout, 0.95)
final_df <- final_df %>%
  mutate(prime_technique = prime_pure + const_graves)

# 📍 8. Visualisation fréquence vs gravité
ggplot(final_df, aes(x = freq_pred, y = grav_pred)) +
  geom_point(alpha = 0.5) +
  labs(title = "Fréquence vs Gravité", x = "Fréquence prédite", y = "Gravité prédite")

# 👥 9. Segmentation et tableau tarifaire simplifié
final_df <- final_df %>%
  mutate(segment = case_when(
    ageconducteur < 30 & densite > 80 ~ "Jeune urbain",
    ageconducteur > 60 & densite < 30 ~ "Senior rural",
    ageconducteur < 30 ~ "Jeune autre",
    ageconducteur > 60 ~ "Senior autre",
    TRUE ~ "Standard"
  ))

tarif_segment <- final_df %>%
  group_by(segment) %>%
  summarise(
    freq_moy = mean(freq_pred),
    grav_moy = mean(grav_pred),
    prime_pure = mean(prime_pure),
    prime_tech = mean(prime_technique)
  )

print(tarif_segment)

# 💾 10. Export CSV si besoin
write.csv(final_df, "tarif_auto_complet.csv", row.names = FALSE)
