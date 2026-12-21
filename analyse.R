# Dossiers de sortie (créés s'ils n'existent pas)
dir.create("donnees", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)


# ---- 1. PARAMÈTRES --------------------------------------------------

PAYS        <- "TN"     # code ISO du pays : Tunisie
ANNEE_DEBUT <- 2015
ANNEE_FIN   <- 2025

# Le nom à gauche du "=" devient le nom de la colonne
INDICATEURS <- c(
  inflation  = "FP.CPI.TOTL.ZG",     # inflation (prix à la consommation, % annuel)
  chomage    = "SL.UEM.TOTL.ZS",     # chômage total (% de la population active)
  croissance = "NY.GDP.MKTP.KD.ZG"   # croissance du PIB en volume (% annuel)
)


# ---- 2. COLLECTE DES DONNÉES (API) ----------------------------------

fichier_brut <- "donnees/wdi_tunisie_brut.csv"

# tryCatch : si l'API échoue, on renvoie NULL au lieu d'arrêter le script
brut <- tryCatch(
  WDI(country = PAYS, indicator = INDICATEURS,
      start = ANNEE_DEBUT, end = ANNEE_FIN),
  error = function(e) NULL
)

if (!is.null(brut)) {
  write_csv(brut, fichier_brut)                  # sauvegarde pour le mode hors ligne
} else if (file.exists(fichier_brut)) {
  message("Pas d'accès à l'API : lecture de la sauvegarde locale.")
  brut <- read_csv(fichier_brut, show_col_types = FALSE)
} else {
  stop("Téléchargement impossible et aucune sauvegarde locale : vérifie ta connexion Internet.")
}

glimpse(brut)   # CONTRÔLE : colonnes country, iso2c, iso3c, year + les 3 indicateurs


# ---- 3. NETTOYAGE ET PRÉPARATION ------------------------------------

donnees <- brut |>
  select(annee = year, inflation, chomage, croissance) |>   # on garde l'essentiel
  arrange(annee) |>
  mutate(
    # Variable catégorielle : phase économique (utile pour comparer des groupes)
    phase = case_when(
      annee <= 2019 ~ "Avant Covid (2015-2019)",
      annee <= 2021 ~ "Covid (2020-2021)",
      TRUE          ~ "Après Covid (2022-2025)"
    ),
    phase = factor(phase, levels = c("Avant Covid (2015-2019)",
                                     "Covid (2020-2021)",
                                     "Après Covid (2022-2025)"))
  )

print(donnees)   # CONTRÔLE : 11 lignes (2015 à 2025)


# ---- 4. VALEURS MANQUANTES ------------------------------------------

# Nombre de NA par variable
manquants <- donnees |>
  summarise(across(c(inflation, chomage, croissance), ~ sum(is.na(.x))))
print(manquants)

# Années concernées (WDI publie avec du retard : les dernières années sont souvent vides)
donnees |>
  filter(if_any(c(inflation, chomage, croissance), is.na)) |>
  select(annee, inflation, chomage, croissance) |>
  print()

# Choix de traitement :
# - on GARDE les lignes avec NA pour les graphiques (trou dans la courbe)
# - on les retire (na.rm = TRUE) pour les statistiques descriptives
# - on utilise uniquement les années complètes pour les tests et la régression
donnees_completes <- donnees |>
  drop_na(inflation, chomage, croissance)

cat("Années complètes utilisées pour les tests :", nrow(donnees_completes), "\n")


# ---- 5. FORMAT LONG ET VALEURS ABERRANTES ---------------------------

# Format long : une ligne par (année, indicateur) -> pratique pour ggplot2
donnees_long <- donnees |>
  pivot_longer(cols = c(croissance, inflation, chomage),
               names_to = "indicateur", values_to = "valeur") |>
  mutate(indicateur = factor(indicateur,
                             levels = c("croissance", "inflation", "chomage"),
                             labels = c("Croissance du PIB (%)",
                                        "Inflation (%)",
                                        "Chômage (%)")))

# Règle de Tukey : aberrante si hors de [Q1 - 1,5*IQR ; Q3 + 1,5*IQR]
detecter_aberrantes <- function(x) {
  q   <- quantile(x, c(0.25, 0.75), na.rm = TRUE)
  iqr <- q[2] - q[1]
  !is.na(x) & (x < q[1] - 1.5 * iqr | x > q[2] + 1.5 * iqr)
}

donnees_long <- donnees_long |>
  group_by(indicateur) |>
  mutate(aberrante = detecter_aberrantes(valeur)) |>
  ungroup()

# CONTRÔLE : valeurs signalées
donnees_long |>
  filter(aberrante) |>
  select(annee, indicateur, valeur) |>
  print()

# Choix : on NE supprime PAS ces valeurs. Ce ne sont pas des erreurs de mesure
# mais des événements économiques réels (ex. : récession de 2020 liée au Covid,
# pic d'inflation après 2022). Les retirer fausserait l'histoire à raconter.


# ---- 6. STATISTIQUES DESCRIPTIVES -----------------------------------

# 6.1 Sur toute la période
stats_desc <- donnees_long |>
  group_by(indicateur) |>
  summarise(
    n          = sum(!is.na(valeur)),
    moyenne    = mean(valeur, na.rm = TRUE),
    mediane    = median(valeur, na.rm = TRUE),
    ecart_type = sd(valeur, na.rm = TRUE),
    minimum    = min(valeur, na.rm = TRUE),
    q1         = quantile(valeur, 0.25, na.rm = TRUE),
    q3         = quantile(valeur, 0.75, na.rm = TRUE),
    maximum    = max(valeur, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(across(where(is.numeric), ~ round(.x, 2)))

print(stats_desc)

# 6.2 Par phase (avant / pendant / après Covid)
stats_phase <- donnees_long |>
  group_by(indicateur, phase) |>
  summarise(
    n          = sum(!is.na(valeur)),
    moyenne    = mean(valeur, na.rm = TRUE),
    mediane    = median(valeur, na.rm = TRUE),
    ecart_type = sd(valeur, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(across(where(is.numeric), ~ round(.x, 2)))

print(stats_phase)

# Limite à garder en tête : seulement ~11 observations annuelles, donc
# les résultats statistiques sont indicatifs (faible puissance des tests).


# ---- 7. VISUALISATIONS (ggplot2) ------------------------------------

# Palette et thème communs pour un rendu cohérent sur le poster
couleurs_ind <- c("Croissance du PIB (%)" = "#2A9D8F",
                  "Inflation (%)"         = "#E76F51",
                  "Chômage (%)"           = "#264653")

couleurs_phase <- c("Avant Covid (2015-2019)" = "#2A9D8F",
                    "Covid (2020-2021)"       = "#E9C46A",
                    "Après Covid (2022-2025)" = "#E76F51")

theme_set(
  theme_minimal(base_size = 13) +
    theme(plot.title      = element_text(face = "bold"),
          legend.position = "bottom")
)

# --- Graphique 1 : évolution des 3 indicateurs (courbes) ---
g1 <- ggplot(donnees_long, aes(x = annee, y = valeur, color = indicateur)) +
  annotate("rect", xmin = 2019.5, xmax = 2021.5, ymin = -Inf, ymax = Inf,
           fill = "grey40", alpha = 0.12) +                  # zone grisée : Covid
  geom_hline(yintercept = 0, linewidth = 0.3, color = "grey50") +
  geom_line(linewidth = 1, na.rm = TRUE) +
  geom_point(size = 2, na.rm = TRUE) +
  facet_wrap(~ indicateur, ncol = 1, scales = "free_y") +
  scale_color_manual(values = couleurs_ind, guide = "none") +
  scale_x_continuous(breaks = seq(ANNEE_DEBUT, ANNEE_FIN, 2)) +
  labs(title    = "Croissance, inflation et chômage en Tunisie",
       subtitle = "Zone grisée : période Covid (2020-2021)",
       x = NULL, y = "Valeur (%)",
       caption = "Source : Banque mondiale (WDI)")
print(g1)

# --- Graphique 2 : distribution par phase (boîtes à moustaches) ---
g2 <- ggplot(donnees_long, aes(x = phase, y = valeur, fill = indicateur)) +
  geom_boxplot(alpha = 0.6, outlier.shape = NA, na.rm = TRUE) +
  geom_point(position = position_jitter(width = 0.1, seed = 42),
             size = 2, na.rm = TRUE) +
  facet_wrap(~ indicateur, scales = "free_y") +
  scale_fill_manual(values = couleurs_ind, guide = "none") +
  scale_x_discrete(labels = c("Avant\nCovid", "Covid", "Après\nCovid")) +
  labs(title    = "Distribution des indicateurs selon la phase",
       subtitle = "Chaque point est une année",
       x = NULL, y = "Valeur (%)",
       caption = "Source : Banque mondiale (WDI)")
print(g2)

# --- Graphique 3 : loi d'Okun (croissance vs chômage) ---
g3 <- ggplot(donnees_completes, aes(x = croissance, y = chomage)) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE,
              color = "grey30", fill = "grey80") +
  geom_point(aes(color = phase), size = 3) +
  geom_text(aes(label = annee), vjust = -1, size = 3.2) +
  scale_color_manual(values = couleurs_phase, name = NULL) +
  labs(title    = "Croissance et chômage : la loi d'Okun en Tunisie ?",
       subtitle = "Droite de régression linéaire avec intervalle de confiance",
       x = "Croissance du PIB (%)", y = "Chômage (%)",
       caption = "Source : Banque mondiale (WDI)")
print(g3)

# --- Graphique 4 : courbe de Phillips (chômage vs inflation) ---
g4 <- ggplot(donnees_completes, aes(x = chomage, y = inflation)) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE,
              color = "grey30", fill = "grey80") +
  geom_point(aes(color = phase), size = 3) +
  geom_text(aes(label = annee), vjust = -1, size = 3.2) +
  scale_color_manual(values = couleurs_phase, name = NULL) +
  labs(title    = "Chômage et inflation : la courbe de Phillips en Tunisie ?",
       subtitle = "Droite de régression linéaire avec intervalle de confiance",
       x = "Chômage (%)", y = "Inflation (%)",
       caption = "Source : Banque mondiale (WDI)")
print(g4)

# Sauvegarde en haute résolution (réutilisable dans le poster LaTeX)
ggsave("figures/g1_evolution.png", g1, width = 9, height = 8, dpi = 300)
ggsave("figures/g2_phases.png",    g2, width = 10, height = 5, dpi = 300)
ggsave("figures/g3_okun.png",      g3, width = 8, height = 6, dpi = 300)
ggsave("figures/g4_phillips.png",  g4, width = 8, height = 6, dpi = 300)


# ---- 8. ANALYSE STATISTIQUE -----------------------------------------

# Petite fonction : traduit une p-value en phrase
interpreter_p <- function(p, seuil = 0.05) {
  if (is.na(p)) "test impossible"
  else if (p < seuil) "significatif au seuil de 5 %"
  else "non significatif au seuil de 5 %"
}

# 8.1 Matrice de corrélation (Pearson)
matrice_cor <- donnees_completes |>
  select(inflation, chomage, croissance) |>
  cor(method = "pearson")
print(round(matrice_cor, 2))

# 8.2 Tests de corrélation pour chaque paire
tester_correlation <- function(x, y, data) {
  test <- cor.test(data[[x]], data[[y]], method = "pearson")
  tibble(paire      = paste(x, "~", y),
         r          = round(unname(test$estimate), 3),
         p_value    = round(test$p.value, 4),
         conclusion = interpreter_p(test$p.value))
}

resultats_cor <- bind_rows(
  tester_correlation("croissance", "chomage",    donnees_completes),   # Okun
  tester_correlation("chomage",    "inflation",  donnees_completes),   # Phillips
  tester_correlation("croissance", "inflation",  donnees_completes)
)
print(resultats_cor)

# 8.3 Régression linéaire simple : chômage expliqué par la croissance (Okun)
modele <- lm(chomage ~ croissance, data = donnees_completes)
print(summary(modele))
print(confint(modele))   # intervalles de confiance à 95 %

pente   <- unname(coef(modele)["croissance"])
p_pente <- summary(modele)$coefficients["croissance", "Pr(>|t|)"]
r2      <- summary(modele)$r.squared

cat(sprintf(
  "\nINTERPRÉTATION (Okun) : une hausse de 1 point de croissance est associée à une variation de %.2f point de chômage (effet %s). Le modèle explique %.0f %% de la variance (R² = %.2f).\n",
  pente, interpreter_p(p_pente), 100 * r2, r2))

# 8.4 Diagnostic des résidus (le modèle est-il raisonnable ?)
par(mfrow = c(2, 2)); plot(modele); par(mfrow = c(1, 1))
print(shapiro.test(residuals(modele)))   # normalité des résidus (faible puissance si n petit)

# 8.5 L'inflation diffère-t-elle selon la phase ? (test non paramétrique, petit échantillon)
test_kw <- kruskal.test(inflation ~ phase, data = donnees)
print(test_kw)
cat(sprintf("\nINTERPRÉTATION (Kruskal-Wallis) : la différence d'inflation entre les phases est %s (p = %.3f).\n",
            interpreter_p(test_kw$p.value), test_kw$p.value))


# ---- 9. OPTION : COMPARAISON AVEC LE CHÔMAGE DE L'INS ---------------

# Cette section ne s'exécute que si le fichier du scraping INS est présent
if (file.exists("chomage_ins.csv")) {
  
  chomage_ins <- read_csv("chomage_ins.csv", show_col_types = FALSE) |>
    select(annee, chomage_ins = chomage)
  
  comparaison <- donnees |>
    select(annee, chomage_wdi = chomage) |>
    left_join(chomage_ins, by = "annee")
  print(comparaison)
  
  g5 <- comparaison |>
    pivot_longer(-annee, names_to = "source", values_to = "taux") |>
    ggplot(aes(x = annee, y = taux, color = source)) +
    geom_line(linewidth = 1, na.rm = TRUE) +
    geom_point(size = 2, na.rm = TRUE) +
    scale_color_manual(values = c(chomage_wdi = "#264653", chomage_ins = "#E76F51"),
                       labels = c("INS (enquête nationale)", "WDI (estimation OIT)"),
                       name = NULL) +
    labs(title    = "Chômage en Tunisie : INS vs WDI",
         subtitle = "Deux sources, deux méthodes de mesure",
         x = NULL, y = "Chômage (%)")
  print(g5)
  ggsave("figures/g5_ins_vs_wdi.png", g5, width = 8, height = 5, dpi = 300)
  
} else {
  message("chomage_ins.csv introuvable : section 9 ignorée (facultatif).")
}


# ---- 10. EXPORT ET REPRODUCTIBILITÉ ---------------------------------

write_csv(donnees,     "donnees/donnees_nettoyees.csv")
write_csv(stats_desc,  "donnees/stats_descriptives.csv")
write_csv(stats_phase, "donnees/stats_par_phase.csv")

sessionInfo()   # versions de R et des packages utilisés


# ---- 11. EXPORT DES CHIFFRES VERS LE POSTER LATEX --------------------

# Objectif : le poster lit "valeurs.tex" -> aucun chiffre n'est recopié à la main
f <- function(x, d = 2) {                         # formate un nombre à la française
  txt <- formatC(x, format = "f", digits = d)     # arrondit à d décimales
  txt <- gsub(".", "{,}", txt, fixed = TRUE)      # point -> virgule
  gsub("-", "\\ensuremath{-}", txt, fixed = TRUE) # vrai signe moins en LaTeX
}
macro <- function(nom, valeur) paste0("\\newcommand{\\", nom, "}{", valeur, "}")

# Une ligne du tableau descriptif : moyenne, médiane, écart-type, Q1, Q3, min, max
ligne_stats <- function(x) {
  paste(f(mean(x)), f(median(x)), f(sd(x)),
        f(quantile(x, 0.25)), f(quantile(x, 0.75)),
        f(min(x)), f(max(x)), sep = " & ")
}

d <- donnees_completes                              # raccourci
phillips <- lm(inflation ~ chomage, data = d)       # régression de Phillips
okun_sans2020 <- lm(chomage ~ croissance,
                    data = subset(d, annee != 2020)) # test de robustesse sans le Covid

pente <- function(m) unname(coef(m)[2])             # pente d'une régression
pval  <- function(m) summary(m)$coefficients[2, 4]  # p-value de la pente
r2    <- function(m) summary(m)$r.squared           # R carré

# Phrase de verdict, calculée à partir des p-values (jamais écrite à la main)
verdict <- function(m) {
  if (pval(m) < 0.05) "significative au seuil de 5~\\%"
  else if (pval(m) < 0.10) "significative seulement au seuil de 10~\\%"
  else "non significative"
}

writeLines(c(
  macro("nObs", nrow(d)),
  macro("ligneCroi", ligne_stats(d$croissance)),
  macro("ligneInfl", ligne_stats(d$inflation)),
  macro("ligneChom", ligne_stats(d$chomage)),
  macro("penteO",  f(pente(modele))),  macro("constO", f(coef(modele)[1])),
  macro("rdeuxO",  f(r2(modele))),     macro("pO", f(pval(modele), 3)),
  macro("verdictO", verdict(modele)),
  macro("penteOs", f(pente(okun_sans2020))), macro("rdeuxOs", f(r2(okun_sans2020))),
  macro("pOs", f(pval(okun_sans2020), 3)),
  macro("penteP",  f(pente(phillips))), macro("constP", f(coef(phillips)[1])),
  macro("rdeuxP",  f(r2(phillips))),    macro("pP", f(pval(phillips), 3)),
  macro("verdictP", verdict(phillips)),
  macro("pKW", f(test_kw$p.value, 3)),
  macro("pShapiro", f(shapiro.test(residuals(modele))$p.value, 3)),
  macro("infMax", f(max(d$inflation), 1)), macro("anInfMax", d$annee[which.max(d$inflation)]),
  macro("croisMin", f(min(d$croissance), 1)), macro("anCroisMin", d$annee[which.min(d$croissance)])
), "valeurs.tex", useBytes = TRUE)

message("valeurs.tex créé : à envoyer sur Overleaf avec le poster.")
