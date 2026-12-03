# =============================================================================
# 02 - ANALYSE MULTIVARIEE
# Projet : facteurs associes au taux de reponse aux questionnaires
#
# Version portfolio :
# - aucune donnee reelle n'est incluse dans le depot ;
# - le fichier Excel source reste local dans data/ ;
# - une ligne correspond a une observation ;
# - les resultats numeriques restent locaux.
#
# Modele principal :
# Regression logistique multivariee avec :
#   - mode d'envoi ;
#   - jour d'envoi ;
#   - relance.
#
# Les variables bassin et thematiques sont decrites separement :
# leurs modalites rares ne permettent pas de les integrer prudemment
# dans le modele principal avec l'effectif disponible.
# =============================================================================


# ---- 1. Packages -------------------------------------------------------------

packages <- c("readxl", "dplyr", "broom", "tibble")

to_install <- packages[
  !vapply(packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(to_install) > 0) {
  install.packages(to_install)
}

invisible(lapply(packages, library, character.only = TRUE))


# ---- 2. Parametres -----------------------------------------------------------

file_path <- file.path("data", "analyses_Tx rep.xlsx")
sheet_name <- "multi"

if (!file.exists(file_path)) {
  stop(
    "Fichier introuvable : ", file_path,
    "\nPlacez le fichier Excel original dans le dossier local data/."
  )
}

# ---- 3. Importation ----------------------------------------------------------

df_raw <- readxl::read_excel(file_path, sheet = sheet_name)

# Variables utilisees pour construire les variables explicatives.
day_columns <- c(
  "Jour 1 - Lundi",
  "Jour 2 - Mardi",
  "Jour 3 - Mercredi",
  "Jour 4 - Jeudi",
  "Jour 5 - Vendredi",
  "Jour 6-7 - Week-end"
)

basin_columns <- c(
  "bassin departement",
  "bassin région",
  "bassin france",
  "bassin autre"
)

theme_columns <- c(
  "Thème CISP-2 : [A - Général]",
  "Thème CISP-2 : [P - Psychologique]",
  "Thème CISP-2 : [K - Cardiovasculaire]",
  "Thème CISP-2 : [X/Y - Système génital]",
  "Thème CISP-2 : [T - Métabolique, Nutritionnel, Endocrinien ]",
  "Thème CISP-2 : [R - Respiratoire ]",
  "Thème CISP-2 : [Z - Social]",
  "Thème CISP-2 : [W - Grossesse, accouchement et planning familial]",
  "Thème CISP-2 : [D - Système digestif]",
  "Thème CISP-2 : [Enseignement ]",
  "Thème CISP-2 : [L - Ostéoarticulaire]",
  "Thème CISP-2 : [N - Neurologique]",
  "Thème CISP-2 : [S - Peau]",
  "Thème CISP-2 : [B - Sang, système hématopoïétique et immunologique]",
  "Thème CISP-2 : [U - Système urinaire]",
  "Thème CISP-2 : [F - OEil ]",
  "Thème CISP-2 : [Autre]2"
)

required_columns <- c(
  "Type d'envoi : [Mail]",
  day_columns,
  "RELANCE",
  basin_columns,
  "Somme - mediane faible",
  "Somme - mediane haute",
  theme_columns
)

missing_columns <- setdiff(required_columns, names(df_raw))

if (length(missing_columns) > 0) {
  stop(
    "Colonnes absentes de la feuille '", sheet_name, "' :\n",
    paste(missing_columns, collapse = "\n")
  )
}

cat("\nNombre de lignes importees :", nrow(df_raw), "\n")


# ---- 4. Conversion et controles des indicatrices -----------------------------

to_numeric <- function(x) {
  suppressWarnings(as.numeric(as.character(x)))
}

df <- df_raw %>%
  mutate(
    across(all_of(required_columns), to_numeric)
  )

# Les indicatrices doivent contenir uniquement 0, 1 ou NA.
invalid_values <- lapply(required_columns, function(variable) {
  values <- unique(df[[variable]][!is.na(df[[variable]])])
  values[!values %in% c(0, 1)]
})
names(invalid_values) <- required_columns

invalid_variables <- names(invalid_values)[
  lengths(invalid_values) > 0
]

if (length(invalid_variables) > 0) {
  stop(
    "Valeurs differentes de 0/1 detectees dans : ",
    paste(invalid_variables, collapse = ", ")
  )
}

# Controle des indicatrices exclusives : au plus une modalite active par ligne.
check_one_hot <- function(data, columns, label) {
  n_active <- rowSums(data[, columns, drop = FALSE] == 1, na.rm = TRUE)
  
  if (any(n_active > 1)) {
    stop(
      "Plusieurs modalites actives pour '", label,
      "'. Corrigez les donnees avant de poursuivre."
    )
  }
  
  invisible(n_active)
}

n_day_active <- check_one_hot(df, day_columns, "jour")
n_basin_active <- check_one_hot(df, basin_columns, "bassin")

# Une ligne sans jour ou sans bassin est conservee comme manquante
# pour la variable concernee.


# ---- 5. Construction des variables ------------------------------------------

df <- df %>%
  mutate(
    # Variable dependante : 1 = taux eleve ; 0 = taux faible.
    outcome = case_when(
      `Somme - mediane haute` == 1 &
        `Somme - mediane faible` == 0 ~ 1,
      `Somme - mediane faible` == 1 &
        `Somme - mediane haute` == 0 ~ 0,
      TRUE ~ NA_real_
    ),
    
    mode_envoi = case_when(
      `Type d'envoi : [Mail]` == 1 ~ "Mail",
      `Type d'envoi : [Mail]` == 0 ~ "Courrier",
      TRUE ~ NA_character_
    ),
    jour = case_when(
      `Jour 1 - Lundi` == 1 ~ "Lundi",
      `Jour 2 - Mardi` == 1 ~ "Mardi",
      `Jour 3 - Mercredi` == 1 ~ "Mercredi",
      `Jour 4 - Jeudi` == 1 ~ "Jeudi",
      `Jour 5 - Vendredi` == 1 ~ "Vendredi",
      `Jour 6-7 - Week-end` == 1 ~ "Week-end",
      TRUE ~ NA_character_
    ),
    
    relance = case_when(
      RELANCE == 1 ~ "Avec relance",
      RELANCE == 0 ~ "Sans relance",
      TRUE ~ NA_character_
    ),
    
    bassin = case_when(
      `bassin departement` == 1 ~ "Departement",
      `bassin région` == 1 ~ "Region",
      `bassin france` == 1 ~ "France",
      `bassin autre` == 1 ~ "Autre",
      TRUE ~ NA_character_
    )
  )

if (any(
  df$`Somme - mediane faible` == 1 &
  df$`Somme - mediane haute` == 1,
  na.rm = TRUE
)) {
  stop("Certaines observations sont classees simultanement faible et haute.")
}

if (n_distinct(df$outcome[!is.na(df$outcome)]) != 2) {
  stop("La variable outcome ne contient pas les deux categories attendues.")
}


# ---- 6. Tableau descriptif et effectifs --------------------------------------

bilan_donnees <- tibble(
  indicateur = c(
    "Nombre total d'observations",
    "Taux de reponse faible",
    "Taux de reponse eleve",
    "Outcome manquant",
    "Jour manquant",
    "Bassin manquant"
  ),
  effectif = c(
    nrow(df),
    sum(df$outcome == 0, na.rm = TRUE),
    sum(df$outcome == 1, na.rm = TRUE),
    sum(is.na(df$outcome)),
    sum(is.na(df$jour)),
    sum(is.na(df$bassin))
  )
)

cat("\nBilan des donnees :\n")
print(bilan_donnees)


# ---- 7. Description des bassins et des thematiques ---------------------------

# Les bassins sont presentes descriptivement, sans les integrer au modele
# principal en raison des faibles effectifs de certaines modalites.

description_bassin <- df %>%
  filter(!is.na(bassin), !is.na(outcome)) %>%
  count(bassin, outcome, name = "effectif") %>%
  group_by(bassin) %>%
  mutate(
    proportion_dans_bassin = effectif / sum(effectif)
  ) %>%
  ungroup()

cat("\nDescription des bassins selon le niveau de reponse :\n")
print(description_bassin)

# Les thematiques sont des indicatrices non exclusives :
# plusieurs thematiques peuvent etre presentes pour une meme observation.
# Elles ne sont donc pas transformees en categories exclusives.

theme_labels <- c(
  "theme_general" = "A - General",
  "theme_psychologique" = "P - Psychologique",
  "theme_cardio" = "K - Cardiovasculaire",
  "theme_genital" = "X/Y - Systeme genital",
  "theme_metabolique" = "T - Metabolique",
  "theme_respiratoire" = "R - Respiratoire",
  "theme_social" = "Z - Social",
  "theme_grossesse" = "W - Grossesse",
  "theme_digestif" = "D - Systeme digestif",
  "theme_enseignement" = "Enseignement",
  "theme_osteoarticulaire" = "L - Osteoarticulaire",
  "theme_neurologique" = "N - Neurologique",
  "theme_peau" = "S - Peau",
  "theme_sang" = "B - Sang",
  "theme_urinaire" = "U - Urinaire",
  "theme_oeil" = "F - Oeil",
  "theme_autre" = "Autre"
)

theme_data <- as.data.frame(
  lapply(df[theme_columns], function(x) x)
)

names(theme_data) <- names(theme_labels)

description_themes <- tibble(
  thematique = unname(theme_labels),
  effectif = vapply(
    theme_data,
    function(x) sum(x == 1, na.rm = TRUE),
    numeric(1)
  )
) %>%
  arrange(desc(effectif))

cat("\nEffectifs des thematiques (plusieurs themes possibles par observation) :\n")
print(description_themes)


# ---- 8. Preparation de l'echantillon du modele -------------------------------

# Les references sont choisies explicitement afin de faciliter
# l'interpretation des odds ratios.
df_model <- df %>%
  mutate(
    mode_envoi = factor(
      mode_envoi,
      levels = c("Courrier", "Mail")
    ),
    jour = factor(
      jour,
      levels = c(
        "Mercredi", "Lundi", "Mardi",
        "Jeudi", "Vendredi", "Week-end"
      )
    ),
    relance = factor(
      relance,
      levels = c("Avec relance", "Sans relance")
    )
  )

predictors <- c("mode_envoi", "jour", "relance")

model_data <- df_model %>%
  select(outcome, all_of(predictors)) %>%
  filter(complete.cases(.))

if (nrow(model_data) == 0) {
  stop("Aucune observation complete pour le modele.")
}

if (n_distinct(model_data$outcome) < 2) {
  stop("Le modele ne contient pas les deux categories de outcome.")
}

cat(
  "\nNombre d'observations utilisees dans le modele : ",
  nrow(model_data), "\n",
  sep = ""
)

cat("\nDistribution de outcome dans l'echantillon du modele :\n")
print(table(model_data$outcome))

cat("\nEffectifs par variable explicative :\n")
print(lapply(model_data[predictors], table, useNA = "ifany"))


# ---- 9. Regression logistique multivariee ------------------------------------

# Le modele estime l'association de chaque variable avec la probabilite
# d'appartenir au groupe de taux de reponse eleve, toutes choses egales
# par ailleurs parmi les variables incluses.

model_multivarie <- glm(
  outcome ~ mode_envoi + jour + relance,
  data = model_data,
  family = binomial(link = "logit")
)

if (!isTRUE(model_multivarie$converged)) {
  warning("Le modele logistique n'a pas converge.")
}

if (any(!is.finite(coef(model_multivarie)))) {
  warning(
    "Au moins un coefficient est non fini : verifier une eventuelle separation."
  )
}


# ---- 10. Test global du modele -----------------------------------------------

# Comparaison du modele avec un modele nul (intercept seul).
model_null <- glm(
  outcome ~ 1,
  data = model_data,
  family = binomial(link = "logit")
)

test_global <- anova(
  model_null,
  model_multivarie,
  test = "Chisq"
)


# ---- 11. Odds ratios et intervalles de confiance -----------------------------

results_multivarie <- broom::tidy(
  model_multivarie,
  conf.int = TRUE,
  exponentiate = TRUE
) %>%
  filter(term != "(Intercept)") %>%
  transmute(
    variable = term,
    odds_ratio = estimate,
    ic95_bas = conf.low,
    ic95_haut = conf.high,
    p_value = p.value
  )

cat("\nResume du modele multivarie :\n")
print(summary(model_multivarie))

cat("\nTest global du modele :\n")
print(test_global)

cat("\nOdds ratios et intervalles de confiance a 95 % :\n")
print(results_multivarie)


# ---- 12. Diagnostics simples -------------------------------------------------

cat("\nConvergence du modele :", model_multivarie$converged, "\n")

cat(
  "\nNombre de probabilites estimees tres proches de 0 ou 1 : ",
  sum(fitted(model_multivarie) < 0.01 |
        fitted(model_multivarie) > 0.99),
  "\n",
  sep = ""
)

cat("\nReferences utilisees :\n")
cat("- Mode d'envoi : Courrier\n")
cat("- Jour : Mercredi\n")
cat("- Relance : Avec relance\n")

# ---- 13. Export local optionnel ----------------------------------------------

# Les exports sont desactives par defaut.
# Decommenter uniquement si vous souhaitez conserver les resultats localement.
#
# dir.create("output", showWarnings = FALSE)
# write.csv(
#   results_multivarie,
#   "output/resultats_modele_multivarie.csv",
#   row.names = FALSE
# )
# write.csv(
#   description_themes,
#   "output/description_thematiques.csv",
#   row.names = FALSE
# )

# ---- 14. Limites methodologiques ---------------------------------------------

# 1. La regression logistique suppose l'independance des observations.
# 2. La variable outcome est binaire : la dichotomisation peut faire perdre
#    de l'information par rapport au taux de reponse continu.
# 3. Le modele ajuste uniquement les variables mode_envoi, jour et relance.
# 4. Les bassins et thematiques sont decrits separement en raison de modalites
#    peu representees ; leurs effets ne sont donc pas ajustes dans ce modele.
# 5. Les odds ratios expriment des rapports de cotes, pas des differences
#    directes de probabilite.
# 6. Une association statistique ne demontre pas une relation causale.
# 7. Verifier l'unite d'observation et l'absence de mesures repetees avant
#    de retenir l'hypothese d'independance.
# =============================================================================