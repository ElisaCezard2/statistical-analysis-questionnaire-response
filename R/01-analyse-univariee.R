
# =============================================================================
# 01 - ANALYSE UNIVARIEE
# Projet : facteurs associes au taux de reponse aux questionnaires
#
# Objectifs :
# - Decrire les observations selon les variables explicatives ;
# - Etudier les associations entre les variables explicatives et le resultat ;
# - Realiser des regressions logistiques univariees ;
# - Identifier les variables associees a un resultat eleve.
#
# Version portfolio :
# - Aucune donnee individuelle n'est incluse dans le depot ;
# - Le fichier Excel reste local et ne doit pas etre publie ;
# - Les resultats sont calcules a l'execution et ne sont pas ecrits en dur.
#
# Pour executer ce script :
# 1. Placer le fichier Excel original dans le dossier local "data/".
# 2. Verifier le nom du fichier et le nom de la feuille.
# 3. Executer le script depuis la racine du projet.
# =============================================================================


# ---- 1. Packages -------------------------------------------------------------

packages <- c(
  "readxl",
  "dplyr",
  "purrr",
  "broom",
  "tibble"
)

to_install <- packages[
  !vapply(packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(to_install) > 0) {
  install.packages(to_install)
}

invisible(
  lapply(packages, library, character.only = TRUE)
)


# ---- 2. Parametres ------------------------------------------------------------

# Le fichier source n'est pas fourni sur GitHub.
file_path <- file.path("data", "analyses_Tx rep.xlsx")
sheet_name <- "Table1"

if (!file.exists(file_path)) {
  stop(
    "Fichier introuvable : ", file_path,
    "\nPlacez le fichier Excel original dans le dossier local data/."
  )
}


# ---- 3. Importation des donnees ----------------------------------------------

data_raw <- readxl::read_excel(
  file_path,
  sheet = sheet_name
)

# Colonnes necessaires a l'analyse.
required_cols <- c(
  "mediane faible",
  "mediane haute",
  "Type d'envoi : [Mail]",
  "RELANCE",
  "bassin departement",
  "bassin région",
  "bassin france",
  "bassin autre",
  "Jour 1 - Lundi",
  "Jour 2 - Mardi",
  "Jour 3 - Mercredi",
  "Jour 4 - Jeudi",
  "Jour 5 - Vendredi",
  "Jour 6-7 - Week-end"
)

missing_cols <- setdiff(required_cols, names(data_raw))

if (length(missing_cols) > 0) {
  stop(
    "Colonnes absentes du fichier : ",
    paste(missing_cols, collapse = ", ")
  )
}


# ---- 4. Preparation des variables --------------------------------------------

# Conversion des indicatrices en valeurs numeriques.
as_binary <- function(x) {
  suppressWarnings(as.numeric(as.character(x)))
}

data <- data_raw %>%
  mutate(
    across(all_of(required_cols), as_binary),
    
    # Variable resultat :
    # 0 = resultat faible
    # 1 = resultat eleve
    # Les observations sans categorie sont conservees comme NA.
    outcome = case_when(
      `mediane haute` == 1 ~ 1,
      `mediane faible` == 1 ~ 0,
      TRUE ~ NA_real_
    ),
    
    outcome_label = factor(
      outcome,
      levels = c(0, 1),
      labels = c("Faible", "Eleve")
    ),
    
    # Mode d'envoi.
    mode_envoi = case_when(
      `Type d'envoi : [Mail]` == 1 ~ "Mail",
      `Type d'envoi : [Mail]` == 0 ~ "Courrier",
      TRUE ~ NA_character_
    ),
    
    # Presence ou absence d'une relance.
    relance = case_when(
      RELANCE == 1 ~ "Avec relance",
      RELANCE == 0 ~ "Sans relance",
      TRUE ~ NA_character_
    ),
    
    # Bassin geographique.
    bassin = case_when(
      `bassin departement` == 1 ~ "Departement",
      `bassin région` == 1 ~ "Region",
      `bassin france` == 1 ~ "France",
      `bassin autre` == 1 ~ "Autre",
      TRUE ~ NA_character_
    ),
    
    # Jour d'envoi.
    jour = case_when(
      `Jour 1 - Lundi` == 1 ~ "Lundi",
      `Jour 2 - Mardi` == 1 ~ "Mardi",
      `Jour 3 - Mercredi` == 1 ~ "Mercredi",
      `Jour 4 - Jeudi` == 1 ~ "Jeudi",
      `Jour 5 - Vendredi` == 1 ~ "Vendredi",
      `Jour 6-7 - Week-end` == 1 ~ "Week-end",
      TRUE ~ NA_character_
    )
  ) %>%
  mutate(
    mode_envoi = factor(
      mode_envoi,
      levels = c("Courrier", "Mail")
    ),
    
    jour = factor(
      jour,
      levels = c(
        "Jeudi",
        "Lundi",
        "Mardi",
        "Mercredi",
        "Vendredi",
        "Week-end"
      )
    ),
    
    relance = factor(
      relance,
      levels = c("Avec relance", "Sans relance")
    ),
    
    bassin = factor(
      bassin,
      levels = c(
        "Departement",
        "Region",
        "France",
        "Autre"
      )
    )
  )


# ---- 5. Verification des variables -------------------------------------------

# Verification de la construction de la variable resultat.
if (all(is.na(data$outcome))) {
  stop(
    "La variable resultat n'a pas pu etre construite. ",
    "Verifiez les colonnes de mediane."
  )
}

if (any(
  data_raw$`mediane faible` == 1 &
  data_raw$`mediane haute` == 1,
  na.rm = TRUE
)) {
  stop(
    "Certaines observations sont classees simultanement ",
    "dans les categories faible et elevee."
  )
}

# Verification de l'exclusivite des bassins geographiques.
colonnes_bassin <- c(
  "bassin departement",
  "bassin région",
  "bassin france",
  "bassin autre"
)

nb_bassins <- rowSums(
  as.data.frame(data[colonnes_bassin]),
  na.rm = TRUE
)

if (any(nb_bassins > 1)) {
  stop(
    "Certaines observations possedent plusieurs bassins geographiques."
  )
}

# Bilan general des observations.
bilan_donnees <- tibble(
  indicateur = c(
    "Nombre total d'observations",
    "Resultat faible",
    "Resultat eleve",
    "Resultat manquant"
  ),
  effectif = c(
    nrow(data),
    sum(data$outcome == 0, na.rm = TRUE),
    sum(data$outcome == 1, na.rm = TRUE),
    sum(is.na(data$outcome))
  )
)


# ---- 6. Fonctions d'analyse ---------------------------------------------------

# Test d'association :
# - Chi-deux si les effectifs theoriques sont suffisants ;
# - Fisher dans le cas contraire.
association_test <- function(variable, data) {
  
  d <- data %>%
    select(outcome_label, all_of(variable)) %>%
    filter(complete.cases(.))
  
  tab <- table(
    d[[variable]],
    d$outcome_label
  )
  
  if (
    nrow(tab) < 2 ||
    ncol(tab) < 2 ||
    nrow(d) == 0
  ) {
    return(
      tibble(
        variable = variable,
        methode = NA_character_,
        p_value = NA_real_,
        n = nrow(d)
      )
    )
  }
  
  chi <- suppressWarnings(
    chisq.test(tab, correct = FALSE)
  )
  
  if (all(chi$expected >= 5)) {
    
    tibble(
      variable = variable,
      methode = "Chi-deux",
      p_value = chi$p.value,
      n = nrow(d)
    )
    
  } else {
    
    fisher_result <- tryCatch(
      fisher.test(
        tab,
        simulate.p.value = any(dim(tab) > 2),
        B = 10000
      ),
      error = function(e) NULL
    )
    
    tibble(
      variable = variable,
      methode = if (is.null(fisher_result)) {
        "Fisher non estime"
      } else {
        "Fisher"
      },
      p_value = if (is.null(fisher_result)) {
        NA_real_
      } else {
        fisher_result$p.value
      },
      n = nrow(d)
    )
  }
}


# Regression logistique univariee.
# L'evenement modelise est un resultat eleve (outcome = 1).
univariate_logistic <- function(variable, data) {
  
  d <- data %>%
    select(outcome, all_of(variable)) %>%
    filter(complete.cases(.)) %>%
    mutate(
      across(all_of(variable), droplevels)
    )
  
  if (
    nrow(d) == 0 ||
    n_distinct(d[[variable]]) < 2 ||
    n_distinct(d$outcome) < 2
  ) {
    return(
      tibble(
        variable = variable,
        terme = NA_character_,
        odds_ratio = NA_real_,
        ic95_bas = NA_real_,
        ic95_haut = NA_real_,
        p_value = NA_real_,
        n = nrow(d)
      )
    )
  }
  
  modele <- tryCatch(
    glm(
      reformulate(variable, response = "outcome"),
      data = d,
      family = binomial()
    ),
    error = function(e) NULL
  )
  
  if (is.null(modele)) {
    return(
      tibble(
        variable = variable,
        terme = NA_character_,
        odds_ratio = NA_real_,
        ic95_bas = NA_real_,
        ic95_haut = NA_real_,
        p_value = NA_real_,
        n = nrow(d)
      )
    )
  }
  
  broom::tidy(
    modele,
    conf.int = TRUE,
    exponentiate = TRUE
  ) %>%
    filter(term != "(Intercept)") %>%
    transmute(
      variable = variable,
      terme = term,
      odds_ratio = estimate,
      ic95_bas = conf.low,
      ic95_haut = conf.high,
      p_value = p.value,
      n = stats::nobs(modele)
    )
}


# ---- 7. Analyses descriptives ------------------------------------------------

variables <- c(
  "mode_envoi",
  "jour",
  "relance",
  "bassin"
)

# Effectifs par modalite et categorie de resultat.
descriptifs <- purrr::map_dfr(
  variables,
  function(v) {
    
    data %>%
      filter(
        !is.na(.data[[v]]),
        !is.na(outcome_label)
      ) %>%
      count(
        modalite = .data[[v]],
        outcome_label,
        name = "effectif"
      ) %>%
      mutate(
        variable = v,
        .before = 1
      )
  }
)


# ---- 8. Bilan des donnees manquantes -----------------------------------------

bilan_manquants <- purrr::map_dfr(
  variables,
  function(v) {
    
    tibble(
      variable = v,
      observations_utilisables = sum(
        complete.cases(data[, c(v, "outcome_label")])
      ),
      observations_exclues = sum(
        !complete.cases(data[, c(v, "outcome_label")])
      )
    )
  }
)


# ---- 9. Tests d'association --------------------------------------------------

tests_association <- purrr::map_dfr(
  variables,
  association_test,
  data = data
)


# ---- 10. Regressions logistiques univariees ---------------------------------

# Les regressions sont limitees aux variables disposant d'effectifs
# suffisants pour une estimation classique.
#
# Le bassin geographique est exclu de cette etape :
# les categories Region, France et Autre sont tres peu representees,
# ce qui peut conduire a des estimations instables.
variables_logistiques <- c(
  "mode_envoi",
  "jour",
  "relance"
)

resultats_logistiques <- purrr::map_dfr(
  variables_logistiques,
  univariate_logistic,
  data = data
)


# ---- 11. Affichage des resultats ---------------------------------------------

cat("\n============================================\n")
cat("BILAN GENERAL DES DONNEES\n")
cat("============================================\n")
print(bilan_donnees)

cat("\n============================================\n")
cat("DESCRIPTION DES OBSERVATIONS\n")
cat("============================================\n")
print(descriptifs)

cat("\n============================================\n")
cat("BILAN DES DONNEES MANQUANTES\n")
cat("============================================\n")
print(bilan_manquants)

cat("\n============================================\n")
cat("TESTS D'ASSOCIATION\n")
cat("============================================\n")
print(tests_association)

cat("\n============================================\n")
cat("REGRESSIONS LOGISTIQUES UNIVARIEES\n")
cat("============================================\n")
print(resultats_logistiques)


# ---- 12. Export local facultatif ---------------------------------------------

# Les resultats numeriques ne doivent pas etre publies sans autorisation.
# Pour un usage personnel, creer un dossier output/ local et l'exclure de Git.
#
# write.csv(
#   descriptifs,
#   "output/descriptifs.csv",
#   row.names = FALSE
# )
#
# write.csv(
#   tests_association,
#   "output/tests_association.csv",
#   row.names = FALSE
# )
#
# write.csv(
#   resultats_logistiques,
#   "output/modeles_univaries.csv",
#   row.names = FALSE
# )


# ---- 13. Rappel d'interpretation ---------------------------------------------

# Un odds ratio (OR) > 1 indique des odds plus elevees d'obtenir
# un resultat eleve par rapport a la modalite de reference.
#
# Un OR < 1 indique des odds plus faibles.
#
# Un intervalle de confiance a 95 % contenant 1 ne met pas en evidence
# une association statistiquement significative au seuil de 5 %.
#
# Les resultats correspondent a des associations statistiques :
# ils ne permettent pas, a eux seuls, de conclure a une causalite.
#
# Les observations incompletes sont exclues uniquement des analyses
# necessitant les variables concernees.