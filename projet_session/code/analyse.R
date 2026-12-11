# ============================================================
#  Analyse : intérêt pour « Huawei » (Google Trends)
#  Salvador / Costa Rica / Guatemala, 2015-2025
#  Ce script est appelé par projet.Rmd (dossier projet_session)
# ============================================================

library(ggplot2)

# --- 1. Fonction pour lire un fichier CSV exporté de Google Trends ---
# Google Trends ajoute des lignes d'en-tête et écrit "<1" pour les très
# petites valeurs : on garde seulement les lignes de données (AAAA-MM).
lire_trends <- function(fichier, pays) {
  lignes <- readLines(fichier, encoding = "UTF-8", warn = FALSE)
  lignes <- lignes[grepl("^\"?[0-9]{4}-[0-9]{2}", lignes)]
  morceaux <- strsplit(gsub("\"", "", lignes), ",")
  mois   <- sapply(morceaux, `[`, 1)
  valeur <- sapply(morceaux, `[`, 2)
  valeur[valeur == "<1"] <- "0.5"
  data.frame(
    date   = as.Date(paste0(substr(mois, 1, 7), "-01")),
    interet = as.numeric(valeur),
    pays   = pays
  )
}

# --- 2. Lecture des fichiers ---
# Salvador et Guatemala sont obligatoires. Si un fichier costarica.csv
# est ajouté dans data/, il est inclus automatiquement.
donnees <- rbind(
  lire_trends("data/salvador.csv",  "Salvador (a reçu des vaccins chinois)"),
  lire_trends("data/guatemala.csv", "Guatemala (reconnaît Taïwan, aucun vaccin chinois)")
)
if (file.exists("data/costarica.csv")) {
  donnees <- rbind(donnees,
                   lire_trends("data/costarica.csv", "Costa Rica (a refusé les vaccins chinois)"))
}

# --- 3. Périodes : avant la pandémie / après les vaccins ---
donnees$periode <- ifelse(donnees$date < as.Date("2020-01-01"), "Avant (2015-2019)",
                   ifelse(donnees$date >= as.Date("2021-04-01"), "Après (avril 2021-2025)",
                          "Transition (2020-mars 2021)"))

# --- 4. Tableau : moyenne de l'intérêt avant / après, par pays ---
liste_pays <- unique(donnees$pays)
moy_avant <- sapply(liste_pays, function(p)
  mean(donnees$interet[donnees$pays == p & donnees$periode == "Avant (2015-2019)"], na.rm = TRUE))
moy_apres <- sapply(liste_pays, function(p)
  mean(donnees$interet[donnees$pays == p & donnees$periode == "Après (avril 2021-2025)"], na.rm = TRUE))
tableau <- data.frame(
  Pays = liste_pays,
  `Avant (2015-2019)` = round(moy_avant, 1),
  `Après (2021-2025)` = round(moy_apres, 1),
  `Variation (%)` = round(100 * (moy_apres - moy_avant) / moy_avant, 1),
  check.names = FALSE
)

# --- 5. Graphique ---
graphique <- ggplot(donnees, aes(x = date, y = interet, colour = pays)) +
  annotate("rect", xmin = as.Date("2021-03-01"), xmax = as.Date("2021-12-31"),
           ymin = -Inf, ymax = Inf, alpha = 0.12, fill = "red") +
  annotate("text", x = as.Date("2021-08-01"), y = 102, label = "Dons de vaccins\nchinois au Salvador",
           size = 3, vjust = 1) +
  geom_line(alpha = 0.35) +
  geom_smooth(method = "loess", span = 0.3, se = FALSE, linewidth = 1.1) +
  scale_colour_manual(values = c("Salvador (a reçu des vaccins chinois)" = "#0072B2",
                                 "Guatemala (reconnaît Taïwan, aucun vaccin chinois)" = "#009E73",
                                 "Costa Rica (a refusé les vaccins chinois)" = "#E69F00")) +
  labs(title = "Intérêt de recherche pour « Huawei » sur Google, 2015-2025",
       subtitle = "Indice Google Trends (100 = pic de popularité dans chaque pays)",
       x = NULL, y = "Intérêt relatif (0-100)", colour = NULL,
       caption = "Source : Google Trends, données mensuelles. Ligne épaisse = tendance lissée.") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", legend.direction = "vertical")

# --- 6. Sauvegarde de l'image dans le dossier images ---
dir.create("images", showWarnings = FALSE)
ggsave("images/graphique_huawei.png", graphique, width = 9, height = 5.5, dpi = 150, bg = "white")
