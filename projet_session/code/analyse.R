# ---------------------------------------------------------------------------
# analyse.R : tout le code R du projet de session, extrait de projet.Rmd
# avec knitr::purl(). Il refait l'importation, la préparation des données,
# les modèles et les figures (enregistrées dans images/).
#
# À exécuter depuis le dossier projet_session :
#   setwd("projet_session"); source("code/analyse.R")
#
# Pour le mettre à jour après une modification de projet.Rmd :
#   knitr::purl("projet.Rmd", output = "code/analyse.R", documentation = 1)
# ---------------------------------------------------------------------------

## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(echo = TRUE, message = FALSE, warning = FALSE,
                      fig.align = "center")
library(tidyverse)  # importation, manipulation, graphiques (ggplot2) et dates (lubridate)

# Les analyses ne s'exécutent que si les deux fichiers de données sont présents
donnees_ok <- file.exists("data/eureka.csv") && file.exists("data/trends.csv")

# Palette du projet : sarcelle pour la couverture (X), orange pour l'intérêt (Y)
sarcelle <- "#1B6F6A"
orange   <- "#D9752B"
couleurs <- c("Couverture (Eureka)" = sarcelle,
              "Intérêt pour l'écoanxiété (Google Trends)" = orange)

# Thème commun à toutes les figures
theme_set(
  theme_minimal(base_size = 12) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major = element_line(colour = "#E6E2DA"),
          axis.text = element_text(colour = "#5A5A5A"),
          legend.position = "bottom")
)
dir.create("images", showWarnings = FALSE)  # dossier où les figures sont enregistrées

# Petite fonction pour écrire un résultat dans le texte, ou [à venir] sans données
res <- function(x, chiffres = 2) {
  if (donnees_ok) format(round(x, chiffres), decimal.mark = ",") else "[à venir]"
}


## ----donnees, eval = donnees_ok-----------------------------------------------
# Importer les deux fichiers ; ym() transforme "2016-01" en date
eureka <- read_csv("data/eureka.csv") |> mutate(mois = ym(mois))  # colonnes : mois, n_articles
trends <- read_csv("data/trends.csv", col_types = "cc") |>         # export Google Trends (colonnes « Time » et « Éco-anxiété »)
  rename(mois = 1, trends_eco = 2) |>                              # renomme les deux colonnes
  mutate(mois = ymd(mois),                                         # dates au format 2016-01-01
         trends_eco = parse_number(if_else(trends_eco == "<1", "0", trends_eco))) |>  # « <1 » devient 0
  filter(mois < ymd("2026-01-01"))                                 # période d'analyse : 2016-2025

# Fusionner les deux tableaux par mois et créer les variables d'analyse
d <- eureka |>
  left_join(trends, by = "mois") |>   # une ligne par mois, les deux séries côte à côte
  filter(mois >= ym("2019-07")) |>     # on garde juillet 2019 à décembre 2025
  arrange(mois) |>                     # ordre chronologique
  mutate(
    t           = row_number(),                 # compteur de 1 à 78 : la tendance générale
    mois_cal    = factor(month(mois)),          # mois de l'année : contrôle la saisonnalité
    periode     = if_else(year(mois) <= 2022, "2019-2022", "2023-2025"),
    google_2022 = if_else(mois >= ym("2022-01"), 1, 0),  # changement de collecte de Google en 2022
    couv_lag    = lag(n_articles),              # couverture du mois précédent
    trends_lag  = lag(trends_eco)               # intérêt du mois précédent
  )


## ----descriptives, eval = donnees_ok------------------------------------------
# Statistiques descriptives : moyenne, minimum, maximum et nombre de zéros
d |>
  summarise(across(c(n_articles, trends_eco),
                   list(moy = mean, min = min, max = max, zeros = ~ sum(.x == 0)),
                   .names = "{.col}_{.fn}")) |>
  pivot_longer(everything(), names_to = "statistique", values_to = "valeur") |>
  knitr::kable(digits = 1, caption = "Statistiques descriptives des deux séries")


## ----modeles, eval = donnees_ok-----------------------------------------------
# H1 : la couverture du mois précédent prédit-elle l'intérêt pour l'écoanxiété ?
m1 <- lm(trends_eco ~ couv_lag + trends_lag + t + mois_cal + google_2022, data = d)

# Causalité inverse : l'intérêt du mois précédent prédit-il la couverture ?
m_inv <- lm(n_articles ~ trends_lag + couv_lag + t + mois_cal + google_2022, data = d)

# H2 : l'effet de la couverture change-t-il dans la seconde période ?
m2 <- lm(trends_eco ~ couv_lag * periode + trends_lag + t + mois_cal + google_2022, data = d)

# Tableau des coefficients qui servent à tester les hypothèses
extraire <- function(modele, variable, nom) {
  s <- summary(modele)$coefficients
  tibble(Test = nom, Coefficient = s[variable, "Estimate"],
         `Erreur-type` = s[variable, "Std. Error"], `p` = s[variable, "Pr(>|t|)"])
}

bind_rows(
  extraire(m1,    "couv_lag",                   "H1 : couverture → intérêt"),
  extraire(m_inv, "trends_lag",                 "Inverse : intérêt → couverture"),
  extraire(m2,    "couv_lag:periode2023-2025",  "H2 : changement de l'effet en 2023-2025")
) |>
  knitr::kable(digits = 3, caption = "Coefficients des trois modèles")


## ----figure1, eval = donnees_ok, fig.width = 8, fig.height = 4.5, fig.cap = "Figure 1. Couverture du changement climatique et intérêt pour l'écoanxiété au Canada, juillet 2019 à décembre 2025 (scores standardisés)"----
# Les deux séries dans le temps, standardisées pour partager la même échelle
fig1 <- d |>
  mutate(across(c(n_articles, trends_eco), ~ as.numeric(scale(.x)))) |>
  pivot_longer(c(n_articles, trends_eco), names_to = "serie") |>
  mutate(serie = recode(serie,
                        n_articles = "Couverture (Eureka)",
                        trends_eco = "Intérêt pour l'écoanxiété (Google Trends)")) |>
  ggplot(aes(mois, value, colour = serie)) +
  # repère : changement de collecte de Google en janvier 2022
  geom_vline(xintercept = ym("2022-01"), linetype = "dotted", colour = "#8A8A8A") +
  annotate("text", x = ym("2022-01"), y = Inf, label = "Changement de collecte\nde Google (2022)",
           hjust = -0.05, vjust = 1.2, size = 3.2, colour = "#5A5A5A") +
  # repère : sommet commun de septembre 2019
  annotate("text", x = ym("2019-10"), y = Inf, label = "Sommet Action Climat\n(sept. 2019)",
           hjust = 0, vjust = 1.2, size = 3.2, colour = "#5A5A5A") +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = couleurs) +
  labs(x = NULL, y = "Score standardisé", colour = NULL)

fig1
ggsave("images/figure1.png", fig1, width = 8, height = 4.5, dpi = 150, bg = "white")


## ----figure2, eval = donnees_ok, fig.width = 5, fig.height = 4, fig.cap = "Figure 2. Effet de la couverture du mois précédent selon la période (intervalle de confiance à 95 %)"----
# L'effet de la couverture estimé séparément pour chaque période
effet <- d |>
  group_by(periode) |>
  group_modify(~ {
    m  <- lm(trends_eco ~ couv_lag + trends_lag + t + mois_cal + google_2022, data = .x)
    ic <- confint(m)["couv_lag", ]                 # intervalle de confiance à 95 %
    tibble(coef = unname(coef(m)["couv_lag"]), bas = ic[[1]], haut = ic[[2]])
  })

fig2 <- ggplot(effet, aes(periode, coef)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "#8A8A8A") +
  geom_pointrange(aes(ymin = bas, ymax = haut),    # un point et sa barre d'erreur
                  colour = sarcelle, linewidth = 0.8, size = 0.6) +
  labs(x = NULL, y = "Effet de la couverture du mois précédent")

fig2
ggsave("images/figure2.png", fig2, width = 5, height = 4, dpi = 150, bg = "white")

