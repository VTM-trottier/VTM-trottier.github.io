# ---------------------------------------------------------------------------
# couverture.R : crée une image de couverture (images/couverture.png) et le bandeau
# du haut de la page (images/bandes.png) à partir des données du projet.
#
# Inspiré des « bandes de réchauffement » (warming stripes) : chaque bande
# verticale est un mois, de juillet 2019 à décembre 2025.
#   - en haut : couverture médiatique (Eureka), en sarcelle
#   - en bas  : intérêt pour l'écoanxiété (Google Trends), en orange
# Plus la bande est foncée, plus la valeur du mois est élevée.
#
# À exécuter depuis le dossier projet_session :
#   setwd("projet_session"); source("code/couverture.R")
# ---------------------------------------------------------------------------

library(tidyverse)

# Données (mêmes étapes que dans projet.Rmd)
eureka <- read_csv("data/eureka.csv", show_col_types = FALSE) |> mutate(mois = ym(mois))
trends <- read_csv("data/trends.csv", col_types = "cc") |>
  rename(mois = 1, trends_eco = 2) |>
  mutate(mois = ymd(mois),
         trends_eco = parse_number(if_else(trends_eco == "<1", "0", trends_eco)))
d <- eureka |>
  left_join(trends, by = "mois") |>
  filter(mois >= ym("2019-07"), mois <= ym("2025-12"))

# Chaque série est ramenée entre 0 et 1 pour que l'intensité de la couleur soit comparable
bandes <- d |>
  transmute(mois,
            Couverture = n_articles / max(n_articles),
            Interet    = trends_eco / max(trends_eco)) |>
  pivot_longer(-mois, names_to = "serie", values_to = "valeur")

# Une échelle séquentielle par série : une seule teinte, du clair au foncé
clair <- "#F7F3EC"
bandes <- bandes |>
  mutate(couleur = if_else(
    serie == "Couverture",
    colorRampPalette(c(clair, "#1B6F6A", "#0B3B38"))(101)[round(valeur * 100) + 1],
    colorRampPalette(c(clair, "#D9752B", "#7A3410"))(101)[round(valeur * 100) + 1]
  ))

dessiner_bandes <- function(donnees) {
  ggplot(donnees, aes(x = mois, y = serie, fill = couleur)) +
    geom_tile(width = 31, height = 1) +
    scale_fill_identity() +
    scale_y_discrete(limits = c("Interet", "Couverture"), expand = c(0, 0)) +
    scale_x_date(expand = c(0, 0)) +
    theme_void() +
    theme(plot.margin = margin(0, 0, 0, 0))
}

dir.create("images", showWarnings = FALSE)

# 1. Bandeau mince pour le haut de la page du projet
ggsave("images/bandes.png", dessiner_bandes(bandes),
       width = 16, height = 1.2, dpi = 150, bg = clair)

# 2. Image de couverture (variante de l'aperçu, à partir des mêmes bandes)
couverture <- dessiner_bandes(bandes) +
  annotate("rect", xmin = ym("2020-06"), xmax = ym("2025-01"), ymin = 1.18, ymax = 1.82,
           fill = "white", alpha = 0.93) +
  annotate("text", x = ym("2022-09"), y = 1.62,
           label = "Nouvelles climatiques et éco-anxiété au Canada",
           size = 8.5, fontface = "bold", colour = "#1F2A2A") +
  annotate("text", x = ym("2022-09"), y = 1.42,
           label = "Couverture médiatique (Eureka) et intérêt pour l'écoanxiété (Google Trends), 2019-2025",
           size = 4.6, colour = "#4A4A4A") +
  annotate("text", x = ym("2022-09"), y = 1.27,
           label = "Projet de session · POL-6078 · Vanessa Trottier-Michaud",
           size = 4.2, colour = "#1B6F6A", fontface = "bold")

ggsave("images/couverture.png", couverture, width = 16, height = 9, dpi = 100, bg = clair)
