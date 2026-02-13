library(aws.s3)
library(dplyr)
library(arrow)
library(ggplot2)

# Pour voir les données stockées dans votre bucket
aws.s3::get_bucket("clesieurensai", region = "")

# Pour lire le fichier stocké complet se nommant stu_qqq.rds
allocine <-
  aws.s3::s3read_using(
    FUN = read_parquet,
    object = "projet_methodologique_3A/Critiques des spectateurs ALLOCINE.parquet",
    bucket = "clesieurensai",
    opts = list("region" = "")
  )

### 1. Distribution des notes attribuées

# Je filtre sur les films qui ont au moins une critique (cela permettra de rendre comparabale avec la moyenne corrigée)
ggplot(data = allocine %>% filter(nombre_total_critiques > 0),
       aes(x = note_spectateur)) +
  geom_histogram(binwidth = 0.5,
                 fill = "dodgerblue",
                 color = "white",
                 alpha = 0.7) +
  geom_density(aes(y = after_stat(count) * 0.5),
               color = "darkred",
               linewidth = 1.2,
               adjust = 3.0,  # Augmente le lissage (défaut = 1)
               kernel = "gaussian") # j'ai pris un modèle gaussien, possibilité de changer de noyau +  
labs(title = "Distribution des notes des spectateurs (films avec critiques)",
     subtitle = "Histogramme (fréquence) et Densité lissée (KDE)",
     x = "Note du spectateur",
     y = "Fréquence") +
  theme_minimal() +
  scale_x_continuous(breaks = seq(0, 5, by = 0.5))

# Une conclusion : je ne retrouve pas la J-shape sur la base de vos données, ce n'est pas un problème, on a une plutôt une S-shaped avec sur-représentation des 4 qui serait une sorte de "norme" de note élevée sur allociné

### 2. On passe au modèle de correction

library(tidyverse)

# 1. Estimer la densité empirique des notes observées
allocine_obs <- density(allocine$note_spectateur)

# 2. Supposer une distribution normale latente (moyenne et écart-type empiriques)
mu <- mean(allocine$note_spectateur)
sigma <- sd(allocine$note_spectateur)

# 3. Calculer la probabilité qu'une note soit observée (supposée proportionnelle à sa densité)
allocine$prob_obs <- dnorm(allocine$note_spectateur, mean = mu, sd = sigma)

# 4. Calculer les ratios de Mills inverses (IMR)
allocine$imr <- dnorm(qnorm(allocine$prob_obs)) / allocine$prob_obs

# 5. Calculer les poids (inverse de la densité empirique)
densite <- density(allocine$note_spectateur, na.rm = TRUE)
# Interpoler la densité aux valeurs de note_spectateur
densite_interpolee <- approx(
  x = densite$x,          # Points x de la densité
  y = densite$y,          # Densité estimée en ces points
  xout = allocine$note_spectateur  # Valeurs réelles des notes
)$y
# Éviter la division par zéro en ajoutant un petit epsilon (0.01)
allocine$poids <- 1 / (densite_interpolee + 0.01)
# Normaliser les poids pour que leur moyenne soit 1
allocine$poids <- allocine$poids / mean(allocine$poids, na.rm = TRUE)

# 6. Normaliser les poids
allocine$poids <- allocine$poids / mean(allocine$poids)

# 7. Modèle linéaire pondéré (avec IMR pour corriger le biais)
model_corrected <- lm(
  note_spectateur ~ imr,  # Seul prédicteur : le ratio de Mills
  data = allocine,
  weights = poids         # Pondération basée sur la densité
)

summary(model_corrected)

### 3. Distribution des notes repondérées

summary(allocine$poids)
hist(allocine$poids, breaks = 50, main = "Distribution des poids")

# Normalisation (min-max) pour limiter l'effet des poids extrêmes
allocine$poids_normalises <- (allocine$poids - min(allocine$poids)) /
  (max(allocine$poids) - min(allocine$poids))

# 3. Graphique avec histogramme pondéré + densité
ggplot(data = allocine %>% filter(nombre_total_critiques > 0),
       aes(x = note_spectateur)) +
  # Histogramme pondéré
  geom_histogram(
    aes(weight = poids_normalises),  # Pondération des comptes
    binwidth = 0.5,
    fill = "dodgerblue",
    color = "white",
    alpha = 0.7
  ) 

