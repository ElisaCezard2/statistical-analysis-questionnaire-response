# =============================================================================
# 03 - VISUALISATIONS
# Projet : facteurs associes au taux de reponse aux questionnaires
#
# Objectifs :
# - Visualiser la repartition du resultat faible / eleve ;
# - Comparer le resultat selon le mode d'envoi, le jour, la relance et le bassin ;
# - Enregistrer les graphiques dans le dossier local "figures/".
#
# Confidentialite :
# - Le fichier Excel source reste local dans data/ ;
# - Les graphiques issus des donnees reelles ne doivent pas etre publies
#   sans autorisation.
#
# Execution :
# - Executer ce script depuis la racine du projet.
# =============================================================================


# ---- 1. Packages -------------------------------------------------------------

packages <- c("readxl", "dplyr", "ggplot2", "scales")

to_install <- packages[
  !vapply(packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(to_install) > 0) {
  install.packages(to_install)
}

invisible(lapply(packages, library, character.only = TRUE))


# ---- 2. Parametres -----------------------------------------------------------

file_path <- file.path("data", "analyses_Tx rep.xlsx")
sheet_name <- "Table1"
output_dir <- "figures"

if (!file.exists(file_path)) {
  stop(
    "Fichier introuvable : ", file_path,
    "\nPlacez le fichier Excel original dans le dossier local data/."
  )
}

dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)


# ---- 3. Importation ----------------------------------------------------------

data_raw <- readxl::read_excel(file_path, sheet = sheet_name)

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
    "Colonnes absentes de la feuille '", sheet_name, "' :\n",
    paste(missing_cols, collapse = "\n")
  )
}


# ---- 4. Preparation des variables --------------------------------------------

as_binary <- function(x) {
  suppressWarnings(as.numeric(as.character(x)))
}

data <- data_raw %>%
  mutate(
    across(all_of(required_cols), as_binary),

    outcome = case_when(
      `mediane faible` == 1 & `mediane haute` == 0 ~ 0,
      `mediane haute` == 1 & `mediane faible` == 0 ~ 1,
      TRUE ~ NA_real_
    ),

    outcome_label = factor(
      outcome,
      levels = c(0, 1),
      labels = c("Faible", "Eleve")
    ),

    mode_envoi = case_when(
      `Type d'envoi : [Mail]` == 1 ~ "Mail",
      `Type d'envoi : [Mail]` == 0 ~ "Courrier",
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

    mode_envoi = factor(mode_envoi, levels = c("Courrier", "Mail")),
    jour = factor(
      jour,
      levels = c("Lundi", "Mardi", "Mercredi", "Jeudi", "Vendredi", "Week-end")
    ),
    relance = factor(relance, levels = c("Avec relance", "Sans relance")),
    bassin = factor(
      bassin,
      levels = c("Departement", "Region", "France", "Autre")
    )
  )

if (any(
  data_raw$`mediane faible` == 1 &
    data_raw$`mediane haute` == 1,
  na.rm = TRUE
)) {
  stop(
    "Certaines observations sont classees simultanement faible et elevee. ",
    "Verifiez la construction de la variable resultat."
  )
}

cat("Nombre total de lignes :", nrow(data), "\n")
cat("Resultat faible :", sum(data$outcome == 0, na.rm = TRUE), "\n")
cat("Resultat eleve :", sum(data$outcome == 1, na.rm = TRUE), "\n")
cat("Resultat manquant :", sum(is.na(data$outcome)), "\n")


# ---- 5. Fonction de creation des graphiques ----------------------------------

plot_outcome_by <- function(data, variable, titre, nom_fichier) {

  plot_data <- data %>%
    filter(
      !is.na(.data[[variable]]),
      !is.na(outcome_label)
    ) %>%
    count(
      modalite = .data[[variable]],
      outcome_label,
      name = "effectif"
    ) %>%
    group_by(modalite) %>%
    mutate(
      proportion = effectif / sum(effectif)
    ) %>%
    ungroup()

  if (nrow(plot_data) == 0) {
    warning("Aucune donnee disponible pour : ", variable)
    return(NULL)
  }

  p <- ggplot(
    plot_data,
    aes(x = modalite, y = proportion, fill = outcome_label)
  ) +
    geom_col(width = 0.72, position = "stack") +
    geom_text(
      aes(label = scales::percent(proportion, accuracy = 1)),
      position = position_stack(vjust = 0.5),
      size = 3.5
    ) +
    scale_y_continuous(
      labels = scales::label_percent(),
      limits = c(0, 1),
      expand = expansion(mult = c(0, 0))
    ) +
    scale_fill_discrete(name = "Niveau de reponse") +
    labs(
      title = titre,
      subtitle = "Repartition faible / eleve au sein de chaque modalite",
      x = NULL,
      y = "Pourcentage"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(
        face = "bold",
        color = "black"
      ),
      plot.subtitle = element_text(color = "gray30"),
      axis.text = element_text(color = "black"),
      axis.title = element_text(color = "black"),
      axis.text.x = element_text(
        angle = 20,
        hjust = 1,
        color = "black"
      ),
      legend.text = element_text(color = "black"),
      legend.title = element_text(color = "black"),
      legend.position = "bottom",
      plot.background = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA)
    )

  ggsave(
    filename = file.path(output_dir, nom_fichier),
    plot = p,
    width = 8,
    height = 5,
    dpi = 300
  )

  p
}


# ---- 6. Graphique global -----------------------------------------------------

global_data <- data %>%
  filter(!is.na(outcome_label)) %>%
  count(outcome_label) %>%
  mutate(proportion = n / sum(n))

p_global <- ggplot(
  global_data,
  aes(x = outcome_label, y = proportion, fill = outcome_label)
) +
  geom_col(width = 0.65, show.legend = FALSE) +
  geom_text(
    aes(label = paste0(n, " (", scales::percent(proportion, accuracy = 0.1), ")")),
    vjust = -0.5,
    size = 4
  ) +
  scale_y_continuous(
    labels = scales::label_percent(),
    limits = c(0, max(global_data$proportion) * 1.2),
    expand = expansion(mult = c(0, 0))
  ) +
  labs(
    title = "Repartition du niveau de reponse",
    x = "Niveau de reponse",
    y = "Part des observations"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", color = "black"),
    axis.text = element_text(color = "black"),
    axis.title = element_text(color = "black"),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA)
  )

ggsave(
  file.path(output_dir, "01-repartition-globale.png"),
  p_global,
  width = 7,
  height = 5,
  dpi = 300
)


# ---- 7. Graphiques par variable explicative ----------------------------------

p_mode <- plot_outcome_by(
  data, "mode_envoi",
  "Niveau de reponse selon le mode d'envoi",
  "02-niveau-selon-mode-envoi.png"
)

p_jour <- plot_outcome_by(
  data, "jour",
  "Niveau de reponse selon le jour d'envoi",
  "03-niveau-selon-jour.png"
)

p_relance <- plot_outcome_by(
  data, "relance",
  "Niveau de reponse selon la presence d'une relance",
  "04-niveau-selon-relance.png"
)

p_bassin <- plot_outcome_by(
  data, "bassin",
  "Niveau de reponse selon le bassin geographique",
  "05-niveau-selon-bassin.png"
)


# ---- 8. Affichage ------------------------------------------------------------

print(p_global)
if (!is.null(p_mode)) print(p_mode)
if (!is.null(p_jour)) print(p_jour)
if (!is.null(p_relance)) print(p_relance)
if (!is.null(p_bassin)) print(p_bassin)

cat(
  "\nGraphiques enregistres dans le dossier : ",
  output_dir,
  "\n",
  sep = ""
)

# =============================================================================
# Note d'interpretation :
# Les barres representent des proportions au sein de chaque modalite.
# Elles ne representent pas des probabilites ajustees par un modele.
# Les effectifs peuvent varier selon les variables en raison des donnees
# manquantes. Les associations observees ne demontrent pas une causalite.
# =============================================================================
