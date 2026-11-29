# =============================================================================
#  Prix horaires du gaz naturel sur la Bourse polonaise de l'énergie (TGE)
#  Scraping, nettoyage, analyse exploratoire et visualisation (tidyverse)
# -----------------------------------------------------------------------------
#  Auteur      : Prénom NOM - 1re année Élèves-Ingénieurs en Statistique
#  Source      : https://tge.pl/Statistic-data (page scrapée avec rvest)
#  Exécution   : ouvrir ce fichier dans RStudio puis "Source" (Ctrl+Shift+S)
#  Version R   : 4.1 ou plus (le pipe natif |> est utilisé)
#  Sorties     : data/  (fichiers bruts et nettoyés)  et  figures/ (graphiques)
# =============================================================================


# =============================================================================
# 0. PACKAGES
# =============================================================================
# Liste des packages nécessaires :
#   tidyverse : dplyr (manipulation), tidyr (mise en forme), ggplot2 (graphiques),
#               readr, stringr (texte), lubridate (dates), purrr, tibble
#   rvest     : scraping de pages web (lecture du HTML)
#   readxl    : lecture des fichiers Excel (.xlsx)
#   scales    : mise en forme des axes (milliers, pourcentages)
#   broom     : résultats de tests et régressions sous forme de tableau
paquets <- c("tidyverse", "rvest", "readxl", "scales", "broom")

# On installe seulement les packages absents de l'ordinateur
a_installer <- paquets[!paquets %in% rownames(installed.packages())]
if (length(a_installer) > 0) install.packages(a_installer)

# On charge tous les packages (invisible() masque l'affichage inutile)
invisible(lapply(paquets, library, character.only = TRUE))


# =============================================================================
# 1. PARAMÈTRES (tout ce que l'on peut modifier est ici)
# =============================================================================
URL_PAGE      <- "https://tge.pl/Statistic-data"      # page à scraper
MOTIF_FICHIER <- "ceny_godzinowe_gazu\\.xlsx$"        # nom du fichier cherché (regex)

# Période étudiée : chaque étudiant choisit la sienne, À L'INTÉRIEUR de ce que
# contient le fichier TGE (affiché en section 4 : « Données lues : du ... au ... »)
DATE_DEBUT <- as.Date("2026-09-01")
DATE_FIN   <- as.Date("2026-10-31")

FORCER_TELECHARGEMENT <- FALSE   # TRUE = retélécharger même si le fichier existe déjà


# Dossiers de travail (créés s'ils n'existent pas)
DOSSIER_DATA <- "data"
DOSSIER_FIG  <- "figures"
dir.create(DOSSIER_DATA, showWarnings = FALSE)
dir.create(DOSSIER_FIG,  showWarnings = FALSE)

# Couleurs et thème communs à tous les graphiques (cohérence du poster)
BLEU   <- "#2A78D6"
ORANGE <- "#EB6834"
GRIS   <- "#9A9893"

theme_poster <- theme_minimal(base_size = 14) +
  theme(
    plot.title       = element_text(face = "bold", size = 16),
    plot.subtitle    = element_text(colour = "grey35"),
    panel.grid.minor = element_blank(),
    legend.position  = "bottom"
  )
theme_set(theme_poster)   # appliqué automatiquement à chaque ggplot

# Format français des nombres (espace pour les milliers, virgule décimale)
format_fr <- label_number(big.mark = " ", decimal.mark = ",")



# =============================================================================
# 2. SCRAPING DE LA PAGE TGE
# =============================================================================
# Objectif : lire la page HTML, récupérer tous les liens (<a href="...">),
# garder ceux qui pointent vers des fichiers de données, puis télécharger
# le fichier des prix horaires du gaz.

fichier_local <- file.path(DOSSIER_DATA, "ceny_godzinowe_gazu.xlsx")

# tryCatch : si internet est coupé, on ne plante pas, on renvoie NULL
page <- tryCatch(read_html(URL_PAGE), error = function(e) NULL)

if (!is.null(page)) {
  
  # 2.1 Tous les liens de la page : texte affiché + adresse (attribut href)
  noeuds_liens <- html_elements(page, "a")
  liens <- tibble(
    texte = html_text2(noeuds_liens),             # texte visible du lien
    href  = html_attr(noeuds_liens, "href")       # adresse du lien
  ) |>
    filter(!is.na(href)) |>                                       # liens sans adresse
    filter(str_detect(href, regex("\\.(xlsx|xls|csv|pdf)$", ignore_case = TRUE))) |>
    mutate(url = url_absolute(href, URL_PAGE)) |>                 # adresse complète
    distinct(url, .keep_all = TRUE)                               # pas de doublons
  
  message(nrow(liens), " fichiers de données trouvés sur la page :")
  print(liens |> select(texte, url), n = Inf)
  
  # 2.2 Bonus : la page contient aussi des tableaux HTML (prix « Article 47 »).
  #     html_table() les transforme directement en tibbles.
  tableaux_html <- html_table(page, dec = ",")
  message(length(tableaux_html), " tableau(x) HTML trouvé(s) sur la page")
  
  # 2.3 Téléchargement du fichier des prix horaires du gaz
  url_gaz <- liens |>
    filter(str_detect(url, MOTIF_FICHIER)) |>
    pull(url) |>
    first()
  
  if (is.na(url_gaz)) {
    stop("Lien vers le fichier du gaz introuvable : la page a peut-être changé. ",
         "Regardez le tableau `liens` affiché ci-dessus et adaptez MOTIF_FICHIER.")
  }
  
  if (!file.exists(fichier_local) || FORCER_TELECHARGEMENT) {
    Sys.sleep(1)   # politesse : on n'enchaîne pas les requêtes sur le serveur
    # URLencode() remplace les espaces et accents de l'adresse ; mode = "wb"
    # (binaire) est indispensable sous Windows pour un fichier Excel
    download.file(URLencode(url_gaz), fichier_local, mode = "wb", quiet = TRUE)
    message("Fichier téléchargé : ", fichier_local)
  } else {
    message("Fichier déjà présent, pas de nouveau téléchargement : ", fichier_local)
  }
  
} else if (file.exists(fichier_local)) {
  message("Page inaccessible (pas de connexion ?) : utilisation du fichier local.")
} else {
  stop("Page inaccessible et aucun fichier local : vérifiez votre connexion internet.")
}


# =============================================================================
# 3. LECTURE DU FICHIER EXCEL
# =============================================================================
# Structure du fichier TGE (feuille « ceny ») :
#   - quelques lignes de titre (référence légale « Art. 93 ust. 3 ... ») ;
#   - une ligne d'en-tête : « Godzinowy okres dostawy » (période horaire de
#     livraison) et « Cena godzinowa gazu (PLN/MWh) » (prix horaire du gaz) ;
#   - puis une ligne par heure, la date ET l'heure étant dans la même cellule,
#     par exemple « 01.09.2026 godz. ... ».

# 3.1 Aperçu brut des 30 premières lignes, sans en-tête, pour trouver
#     la ligne qui contient les noms de colonnes
apercu <- suppressMessages(
  read_excel(fichier_local, sheet = 1, col_names = FALSE, n_max = 30)
)
ligne_entete <- which(apply(apercu, 1, function(ligne) {
  any(str_detect(ligne, "okres dostawy"), na.rm = TRUE)
}))[1]
if (is.na(ligne_entete)) {
  stop("Ligne d'en-tête introuvable : ouvrez le fichier Excel pour vérifier sa structure.")
}

# 3.2 Position des deux colonnes utiles dans cette ligne d'en-tête
entete      <- as.character(unlist(apercu[ligne_entete, ]))
col_periode <- which(str_detect(entete, "okres dostawy"))[1]   # date + heure
col_prix    <- which(str_detect(entete, "Cena"))[1]            # prix horaire
message("En-tête trouvé à la ligne ", ligne_entete,
        " ; période = colonne ", col_periode, ", prix = colonne ", col_prix)

# 3.3 Vraie lecture : on saute le titre ET la ligne d'en-tête, et on lit tout
#     en texte (col_types = "text") pour tout contrôler nous-mêmes ensuite
donnees_xlsx <- suppressMessages(
  read_excel(fichier_local, sheet = 1, skip = ligne_entete,
             col_names = FALSE, col_types = "text")
)

brut <- tibble(
  periode    = donnees_xlsx[[col_periode]],
  prix_texte = donnees_xlsx[[col_prix]]
)
print(head(brut, 5))   # à regarder : à quoi ressemble la colonne « periode » ?


# =============================================================================
# 4. SÉPARATION DE LA DATE ET DE L'HEURE
# =============================================================================
# Objectif : un tableau propre avec UNE LIGNE PAR HEURE :
#   date | heure (0-23) | prix   puis la journée gazière (doba)

# Conversion d'un texte en nombre (gère « 315,12 » et « 1 234,5 »)
convertir_nombre <- function(x) {
  x |>
    str_remove_all("\\s") |>          # espaces des milliers
    str_replace(",", ".") |>          # virgule décimale -> point
    as.numeric() |>
    suppressWarnings()                # textes non numériques -> NA
}

gaz_brut <- brut |>
  filter(!is.na(periode)) |>
  mutate(
    # la date : motif jj.mm.aaaa repéré par une expression régulière
    date  = dmy(str_extract(periode, "\\d{2}\\.\\d{2}\\.\\d{4}"), quiet = TRUE),
    # l'heure de début : « 01.09.2026 godz. 06-07 » -> 6
    # str_match() renvoie le morceau capturé entre parenthèses (colonne 2)
    heure = as.integer(str_match(periode, "godz\\.\\s*(\\d{1,2})")[, 2]),
    prix  = convertir_nombre(prix_texte)
  ) |>
  filter(!is.na(date), !is.na(heure)) |>   # retire l'en-tête et les notes
  select(date, heure, prix)

if (nrow(gaz_brut) == 0 || all(is.na(gaz_brut$prix))) {
  stop("Aucune date ou aucun prix reconnu : regardez l'aperçu affiché par print(head(brut)).")
}

# JOURNÉE GAZIÈRE (« doba gazowa ») : en Pologne, la journée gazière D va
# de D à 06h00 jusqu'à D+1 à 06h00. Les heures 00h-05h appartiennent donc
# à la journée gazière de la VEILLE.
gaz_brut <- gaz_brut |>
  mutate(doba = if_else(heure >= 6, date, date - 1))

message("Données lues : ", nrow(gaz_brut), " heures, journées gazières du ",
        format(min(gaz_brut$doba), "%d/%m/%Y"), " au ", format(max(gaz_brut$doba), "%d/%m/%Y"))
print(count(gaz_brut, heure), n = 30)   # contrôle : environ autant de lignes par heure


# =============================================================================
# 5. NETTOYAGE ET CONTRÔLE QUALITÉ
# =============================================================================

# 5.1 Période choisie (sur la journée gazière)
gaz <- gaz_brut |>
  filter(between(doba, DATE_DEBUT, DATE_FIN))
message(nrow(gaz_brut) - nrow(gaz), " heures hors de la période choisie")

# 5.2 Doublons (même jour, même heure). Cas normal : le passage à l'heure
# d'hiver (dernier dimanche d'octobre) crée une heure en double.
doublons <- gaz |> count(date, heure) |> filter(n > 1)
message(nrow(doublons), " heure(s) en double (changement d'heure) : moyenne des deux")
gaz <- gaz |>
  group_by(date, heure, doba) |>
  summarise(prix = mean(prix, na.rm = TRUE), .groups = "drop")

# 5.3 Heures manquantes : on crée la grille complète heure par heure avec
# tidyr::complete() ; une heure absente apparaît alors avec un prix NA.
gaz <- gaz |>
  mutate(date_heure = make_datetime(year(date), month(date), day(date), heure)) |>
  complete(date_heure = seq(min(date_heure), max(date_heure), by = "hour")) |>
  mutate(date  = as.Date(date_heure),
         heure = hour(date_heure),
         doba  = if_else(heure >= 6, date, date - 1))
bilan_manquants <- gaz |>
  summarise(heures_attendues = n(),
            prix_manquants   = sum(is.na(prix)),
            part_manquante   = round(mean(is.na(prix)) * 100, 2))
print(bilan_manquants)
# Choix : on N'IMPUTE PAS les prix manquants (on n'invente pas de données).

# 5.4 DÉCOUVERTE : le prix est-il le même pour les 24 heures d'une journée gazière ?
verif_doba <- gaz |>
  group_by(doba) |>
  summarise(n_prix_differents = n_distinct(prix, na.rm = TRUE), .groups = "drop")
message(sum(verif_doba$n_prix_differents > 1), " journée(s) gazière(s) sur ",
        nrow(verif_doba), " avec plusieurs prix différents")
# Résultat attendu : 0. Le prix publié est UN prix par journée gazière, répété
# sur ses 24 heures. L'unité statistique correcte est donc la JOURNÉE GAZIÈRE :
# analyser les 1 464 heures compterait 24 fois chaque prix et gonflerait n.

# 5.5 Table journalière : une ligne par journée gazière
jours_fr <- c("Lundi", "Mardi", "Mercredi", "Jeudi", "Vendredi", "Samedi", "Dimanche")
journalier <- gaz |>
  filter(!is.na(prix)) |>
  group_by(doba) |>
  summarise(prix     = mean(prix),     # identique sur toutes les heures
            n_heures = n(),            # 24 normalement (23 ou 25 au changement d'heure)
            .groups  = "drop") |>
  arrange(doba) |>
  mutate(
    variation_pct = (prix / lag(prix) - 1) * 100,         # évolution d'un jour à l'autre
    jour_sem      = factor(wday(doba, week_start = 1), levels = 1:7, labels = jours_fr),
    periode       = factor(if_else(wday(doba, week_start = 1) >= 6, "Week-end", "Semaine"),
                           levels = c("Semaine", "Week-end")),
    mois          = floor_date(doba, "month"),
    tendance      = as.numeric(doba - min(doba))          # jours écoulés depuis le début
  )
print(journalier, n = 10)

# 5.6 Valeurs impossibles : un prix nul ou négatif serait une erreur
message(sum(journalier$prix <= 0), " prix nul(s) ou négatif(s)")

# 5.7 Valeurs aberrantes (règle de Tukey) sur les prix ET sur les variations
#     aberrant si x < Q1 - 1,5 x IQR  ou  x > Q3 + 1,5 x IQR
est_aberrant <- function(x) {
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  x < q1 - 1.5 * (q3 - q1) | x > q3 + 1.5 * (q3 - q1)
}
journalier <- journalier |>
  mutate(prix_aberrant = est_aberrant(prix),
         choc          = est_aberrant(variation_pct))   # variation anormale
message(sum(journalier$prix_aberrant, na.rm = TRUE), " prix aberrant(s) ; ",
        sum(journalier$choc, na.rm = TRUE), " choc(s) de prix d'un jour à l'autre")
# Choix : on les CONSERVE. Ce sont de vrais prix de marché, pas des erreurs :
# les supprimer ferait sous-estimer le risque de prix.


# =============================================================================
# 6. STATISTIQUES DESCRIPTIVES (unité : la journée gazière)
# =============================================================================

# Asymétrie (0 pour une loi symétrique) et kurtosis en excès (0 pour une loi normale)
asymetrie      <- function(x) { x <- x[!is.na(x)]; mean((x - mean(x))^3) / sd(x)^3 }
kurtosis_exces <- function(x) { x <- x[!is.na(x)]; mean((x - mean(x))^4) / sd(x)^4 - 3 }

# Fonction de résumé réutilisée pour tous les tableaux
resumer <- function(donnees, var) {
  donnees |>
    summarise(
      n          = sum(!is.na({{ var }})),
      moyenne    = mean({{ var }}, na.rm = TRUE),
      mediane    = median({{ var }}, na.rm = TRUE),
      ecart_type = sd({{ var }}, na.rm = TRUE),
      cv_pct     = ecart_type / abs(moyenne) * 100,     # coefficient de variation
      min        = min({{ var }}, na.rm = TRUE),
      q1         = quantile({{ var }}, 0.25, na.rm = TRUE),
      q3         = quantile({{ var }}, 0.75, na.rm = TRUE),
      max        = max({{ var }}, na.rm = TRUE),
      asymetrie  = asymetrie({{ var }}),
      kurtosis   = kurtosis_exces({{ var }})
    ) |>
    mutate(across(where(is.double), \(v) round(v, 2)))
}
# {{ var }} (« curly-curly ») permet de passer le nom d'une colonne à la fonction

stats_globales   <- resumer(journalier, prix)
stats_variations <- resumer(journalier, variation_pct)
stats_par_mois   <- journalier |> group_by(mois)     |> resumer(prix)
stats_par_jour   <- journalier |> group_by(jour_sem) |> resumer(prix)
stats_periode    <- journalier |> group_by(periode)  |> resumer(prix)

print(stats_globales)
print(stats_variations)
print(stats_par_mois)
print(stats_par_jour)
print(stats_periode)


# =============================================================================
# 7. VISUALISATIONS ggplot2
# =============================================================================
# Chaque graphique est enregistré en PDF (vectoriel, net sur un poster A0)
# et en PNG, dans le dossier figures/.
sauver <- function(graphique, nom, largeur = 12, hauteur = 5.5) {
  ggsave(file.path(DOSSIER_FIG, paste0(nom, ".pdf")), graphique, width = largeur, height = hauteur)
  ggsave(file.path(DOSSIER_FIG, paste0(nom, ".png")), graphique, width = largeur, height = hauteur, dpi = 200)
  print(graphique)
}

sous_titre_periode <- paste0("TGE, journées gazières du ", format(min(journalier$doba), "%d/%m/%Y"),
                             " au ", format(max(journalier$doba), "%d/%m/%Y"))

# ---- Figure 1 : évolution du prix, journée gazière par journée gazière ----
g1 <- ggplot(journalier, aes(x = doba, y = prix)) +
  geom_step(colour = BLEU, linewidth = 0.9) +
  geom_point(aes(colour = periode), size = 2.5) +
  geom_smooth(method = "loess", formula = y ~ x, se = FALSE,
              colour = GRIS, linetype = "dashed", linewidth = 0.8) +
  scale_colour_manual(values = c(Semaine = BLEU, `Week-end` = ORANGE)) +
  scale_y_continuous(labels = format_fr) +
  scale_x_date(date_labels = "%d/%m", date_breaks = "1 week") +
  labs(title = "Évolution du prix du gaz",
       subtitle = paste0(sous_titre_periode, " | tirets : tendance"),
       x = NULL, y = "Prix (PLN/MWh)", colour = NULL)
sauver(g1, "01_serie_temporelle")

# ---- Figure 2 : distribution des prix journaliers ----
g2 <- ggplot(journalier, aes(x = prix)) +
  geom_histogram(aes(y = after_stat(density)), bins = 15,
                 fill = BLEU, colour = "white", alpha = 0.85) +
  geom_density(colour = ORANGE, linewidth = 1) +
  geom_vline(xintercept = stats_globales$moyenne, linetype = "dashed") +
  geom_vline(xintercept = stats_globales$mediane, linetype = "dotted") +
  scale_x_continuous(labels = format_fr) +
  labs(title = "Distribution des prix journaliers",
       subtitle = "Tirets : moyenne ; pointillés : médiane",
       x = "Prix (PLN/MWh)", y = "Densité")
sauver(g2, "02_histogramme", largeur = 9)

# ---- Figure 3 : prix selon le jour de la semaine (boxplot + points) ----
g3 <- ggplot(journalier, aes(x = jour_sem, y = prix, fill = periode)) +
  geom_boxplot(alpha = 0.3, outlier.shape = NA) +   # points déjà tracés par jitter
  geom_jitter(aes(colour = periode), width = 0.15, size = 2) +
  scale_fill_manual(values = c(Semaine = BLEU, `Week-end` = ORANGE)) +
  scale_colour_manual(values = c(Semaine = BLEU, `Week-end` = ORANGE)) +
  scale_y_continuous(labels = format_fr) +
  labs(title = "Le prix dépend-il du jour de la semaine ?",
       subtitle = "Un point = une journée gazière",
       x = NULL, y = "Prix (PLN/MWh)", fill = NULL, colour = NULL)
sauver(g3, "03_boxplot_jour_semaine", largeur = 9)

# ---- Figure 4 : variations d'un jour à l'autre, chocs en évidence ----
g4 <- ggplot(filter(journalier, !is.na(variation_pct)),
             aes(x = doba, y = variation_pct, fill = choc)) +
  geom_col() +
  geom_hline(yintercept = 0, colour = GRIS) +
  scale_fill_manual(values = c(`FALSE` = BLEU, `TRUE` = ORANGE),
                    labels = c(`FALSE` = "variation normale", `TRUE` = "choc (règle de Tukey)")) +
  scale_x_date(date_labels = "%d/%m", date_breaks = "1 week") +
  labs(title = "Variations du prix d'une journée gazière à la suivante",
       x = NULL, y = "Variation (%)", fill = NULL)
sauver(g4, "04_variations_journalieres")

# ---- Figure 5 : diagramme quantile-quantile (normalité) ----
g5 <- ggplot(journalier, aes(sample = prix)) +
  stat_qq(colour = BLEU, size = 2) +
  stat_qq_line(colour = ORANGE, linewidth = 1) +
  labs(title = "Les prix journaliers suivent-ils une loi normale ?",
       subtitle = "Les points s'écartent de la droite si la loi n'est pas normale",
       x = "Quantiles théoriques (loi normale)", y = "Quantiles observés (PLN/MWh)")
sauver(g5, "05_qqplot", largeur = 8)

# ---- Figure 6 : zoom sur 7 jours, heure par heure (la découverte) ----
debut_zoom <- min(gaz$date_heure, na.rm = TRUE)
g6 <- ggplot(filter(gaz, date_heure < debut_zoom + days(7)), aes(x = date_heure, y = prix)) +
  geom_step(colour = BLEU, linewidth = 1) +
  geom_vline(xintercept = seq(floor_date(debut_zoom, "day") + hours(6),
                              by = "1 day", length.out = 8),
             colour = ORANGE, linetype = "dotted") +
  scale_x_datetime(date_labels = "%d/%m %Hh", date_breaks = "1 day") +
  scale_y_continuous(labels = format_fr) +
  labs(title = "Un seul prix par journée gazière",
       subtitle = "Zoom sur 7 jours, heure par heure : le prix ne change qu'à 6h (pointillés orange)",
       x = NULL, y = "Prix (PLN/MWh)")
sauver(g6, "06_zoom_horaire")


# =============================================================================
# 7 bis. TESTS STATISTIQUES ET RÉGRESSION
# =============================================================================

# 7.1 Normalité des prix journaliers (Shapiro-Wilk)
#     H0 : les prix suivent une loi normale
test_normalite <- shapiro.test(journalier$prix)
print(test_normalite)

# 7.2 Le prix est-il différent le week-end ?
#     Test t de Welch (H0 : même moyenne en semaine et le week-end)
#     + test de Wilcoxon, qui ne suppose pas la normalité (plus prudent).
test_t        <- t.test(prix ~ periode, data = journalier)
test_wilcoxon <- wilcox.test(prix ~ periode, data = journalier, exact = FALSE)
print(tidy(test_t))
print(tidy(test_wilcoxon))

# 7.3 Les 7 jours de la semaine ont-ils le même niveau de prix ?
#     Test de Kruskal-Wallis (H0 : même distribution pour les 7 jours)
test_kruskal <- kruskal.test(prix ~ jour_sem, data = journalier)
print(tidy(test_kruskal))
# Attention : les prix de jours consécutifs sont liés (autocorrélation),
# donc les p-values sont un peu trop optimistes. À signaler dans le poster.

# 7.4 Régression linéaire : prix ~ tendance + effet week-end
#     prix_d = b0 + b1 * tendance_d + b2 * weekend_d + erreur_d
modele <- lm(prix ~ tendance + periode, data = journalier)
print(tidy(modele, conf.int = TRUE))     # coefficients, IC à 95 %, p-values
print(glance(modele) |> select(r.squared, adj.r.squared, sigma, p.value, nobs))


# =============================================================================
# 8. EXPORT DES RÉSULTATS
# =============================================================================
write_csv(gaz,              file.path(DOSSIER_DATA, "gaz_horaire_nettoye.csv"))
write_csv(journalier,       file.path(DOSSIER_DATA, "gaz_journalier.csv"))
write_csv(stats_globales,   file.path(DOSSIER_DATA, "stats_globales.csv"))
write_csv(stats_variations, file.path(DOSSIER_DATA, "stats_variations.csv"))
write_csv(stats_par_mois,   file.path(DOSSIER_DATA, "stats_par_mois.csv"))
write_csv(stats_par_jour,   file.path(DOSSIER_DATA, "stats_par_jour.csv"))
write_csv(tidy(modele, conf.int = TRUE), file.path(DOSSIER_DATA, "regression.csv"))


message("Terminé. Données dans '", DOSSIER_DATA, "/', graphiques dans '", DOSSIER_FIG, "/'.")

# Versions de R et des packages utilisées (reproductibilité)
sessionInfo()

