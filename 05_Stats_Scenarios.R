# ==============================================================================
# MÉMOIRE - Reconnexion des patches de pâturage
# Hungarian Grey Cattle
# Parc national Neusiedler See-Seewinkel, Autriche
#
# ÉTAPE 5 / 5
# ANALYSE FINALE, TRAITEMENT STATISTIQUE ET VALIDATION DES RESULTATS
#
# SCRIPTS PRECEDENTS :
#   01 -> préparation des données et définition des paires
#   02 -> construction de la surface de coût
#   03 -> calcul des chemins de moindre coût
#   04 -> raffinement selon les transitions entre exploitations
#
# OBJECTIFS DE CE SCRIPT :
#
# 1. Construire une table maître finale des résultats.
#
# 3. Produire les statistiques descriptives des chemins.
#    IMPORTANT :
#    L'itinéraire :
#       18 -> 52 -> 53 -> 54 -> 9 -> 55 -> 11 -> 17
#    est considéré comme UNE SEULE connexion :
#       18 -> 17
#
# 4. Comparer les longueurs des chemins avec la distance directe
#    entre les patches de départ et d'arrivée.
#
# 5. Analyser les relations entre les principaux indicateurs des chemins.
#
# 6. Tester la sensibilité des chemins au paramètre de pénalité
#    lié aux transitions entre exploitations agricoles.
#
# 9. Comparer quantitativement les chemins avant et après le raffinement
#    agricole.
#
# 12. Produire les tableaux statistiques finaux destinés à l'analyse
#     et au mémoire.
#
# 13. Produire les cartes finales de synthèse.
#
# NE SONT PAS TRAITES DANS CE SCRIPT :
#   - point 7
#   - point 8
#   - point 10
#
# IMPORTANT :
# - Les chemins ordinaires ne sont PAS recalculés ici.
# - Les chemins du Script 03 sont déjà disponibles dans chemins_finaux.
# - Les chemins raffinés sont déjà disponibles dans chemins_finaux_raffines.
# - Le recalcul n'intervient que dans l'analyse de sensibilité du point 6.
# ==============================================================================



# ==============================================================================
# 0. INSTALLATION DES PACKAGES
# ==============================================================================

# A exécuter UNE SEULE FOIS si nécessaire.
#
# install.packages("sf")
# install.packages("terra")
# install.packages("dplyr")
# install.packages("ggplot2")
# install.packages("igraph")
# install.packages("leastcostpath")


# ==============================================================================
# 1. CHARGEMENT DES LIBRAIRIES
# ==============================================================================

library(sf)
library(terra)
library(dplyr)
library(ggplot2)
library(igraph)
library(leastcostpath)
library(tidyr)


# ==============================================================================
# 2. CONFIGURATION GENERALE
# ==============================================================================

CRS_PROJET <- 31287

DOSSIER_DONNEES <- "~/Desktop/Data_POM"

DOSSIER_SORTIE_ETAPE5 <- file.path(
  DOSSIER_DONNEES,
  "Resultats_Etape5_Analyse_Finale"
)

if (!dir.exists(DOSSIER_SORTIE_ETAPE5)) {
  
  dir.create(
    DOSSIER_SORTIE_ETAPE5,
    recursive = TRUE
  )
  
}



# ==============================================================================
# 3. VERIFICATION DES OBJETS NECESSAIRES
# ==============================================================================

cat("\n")
cat("====================================================\n")
cat("ETAPE 5 - ANALYSE FINALE DES RESULTATS\n")
cat("====================================================\n\n")


objets_necessaires <- c(
  
  "paires_patches",
  "patches",
  
  "grille_cout",
  
  "chemins_finaux",
  "resultats_statistiques",
  
  "chemins_finaux_raffines",
  
  "resultats_fermes_avant",
  "resultats_fermes_apres",
  "comparaison_fermes",
  
  "parcelles_invekos_modele"
  
)


objets_manquants <- objets_necessaires[
  !objets_necessaires %in% ls()
]


if (length(objets_manquants) > 0) {
  
  stop(
    
    "ERREUR : les objets suivants sont absents de l'environnement R :\n\n",
    
    paste(
      objets_manquants,
      collapse = ", "
    ),
    
    "\n\n",
    
    "Le Script 05 doit être exécuté après les Scripts 01 -> 02 -> 03 -> 04, ",
    "dans la même session R."
    
  )
  
}



# ==============================================================================
# 4. VERIFICATIONS STRUCTURELLES
# ==============================================================================

cat("====================================================\n")
cat("VERIFICATIONS DES DONNEES D'ENTREE\n")
cat("====================================================\n\n")


# ------------------------------------------------------------------------------
# 4.1 Nombre de paires
# ------------------------------------------------------------------------------

nombre_paires <- nrow(
  paires_patches
)


cat(
  "Nombre de paires présentes dans paires_patches : ",
  nombre_paires,
  "\n",
  sep = ""
)


if (nombre_paires == 0) {
  
  stop(
    "ERREUR : aucune paire n'est présente dans paires_patches."
  )
  
}



# ------------------------------------------------------------------------------
# 4.2 Nombre de chemins du Script 03
# ------------------------------------------------------------------------------

if (
  !inherits(
    chemins_finaux,
    "sf"
  )
) {
  
  stop(
    "ERREUR : chemins_finaux doit être un objet sf."
  )
  
}


nombre_chemins_initial <- nrow(
  chemins_finaux
)


cat(
  "Nombre de chemins issus du Script 03 : ",
  nombre_chemins_initial,
  "\n",
  sep = ""
)


if (nombre_chemins_initial != nombre_paires) {
  
  stop(
    "ERREUR : le nombre de chemins du Script 03 (",
    nombre_chemins_initial,
    ") ne correspond pas au nombre de paires (",
    nombre_paires,
    ")."
  )
  
}



# ------------------------------------------------------------------------------
# 4.3 Nombre de chemins raffinés
# ------------------------------------------------------------------------------

if (
  !inherits(
    chemins_finaux_raffines,
    "sf"
  )
) {
  
  stop(
    "ERREUR : chemins_finaux_raffines doit être un objet sf."
  )
  
}


nombre_chemins_raffines <- nrow(
  chemins_finaux_raffines
)


cat(
  "Nombre de chemins raffinés issus du Script 04 : ",
  nombre_chemins_raffines,
  "\n\n",
  sep = ""
)


if (nombre_chemins_raffines != nombre_paires) {
  
  stop(
    "ERREUR : le nombre de chemins raffinés (",
    nombre_chemins_raffines,
    ") ne correspond pas au nombre de paires (",
    nombre_paires,
    ")."
  )
  
}



# ------------------------------------------------------------------------------
# 4.4 Vérification des identifiants
# ------------------------------------------------------------------------------

if (!all(c("patch_a", "patch_b") %in% names(chemins_finaux))) {
  
  stop(
    "ERREUR : les colonnes patch_a et/ou patch_b sont absentes de chemins_finaux."
  )
  
}


if (!all(c("patch_a", "patch_b") %in% names(chemins_finaux_raffines))) {
  
  stop(
    "ERREUR : les colonnes patch_a et/ou patch_b sont absentes de ",
    "chemins_finaux_raffines."
  )
  
}


cat(
  "Structure des couches de chemins : OK\n\n"
)



# ==============================================================================
# 5. DEFINITION DE L'ITINERAIRE SPECIAL 18 -> 17
# ==============================================================================

# ------------------------------------------------------------------------------
# L'itinéraire suivant est considéré comme UNE SEULE connexion :
#
# 18 -> 52 -> 53 -> 54 -> 9 -> 55 -> 11 -> 17
#
# Il est donc résumé dans les statistiques finales sous :
#
# 18 -> 17
#
# Les sept segments restent néanmoins disponibles dans les couches spatiales
# originales et pourront toujours être visualisés séparément si nécessaire.
# ------------------------------------------------------------------------------


itineraire_18_17 <- c(
  18,
  52,
  53,
  54,
  9,
  55,
  11,
  17
)


paires_speciales_18_17 <- data.frame(
  
  ordre = 1:(length(itineraire_18_17) - 1),
  
  patch_a = itineraire_18_17[
    -length(itineraire_18_17)
  ],
  
  patch_b = itineraire_18_17[
    -1
  ]
  
)


cat("====================================================\n")
cat("ITINERAIRE SPECIAL 18 -> 17\n")
cat("====================================================\n\n")


cat(
  "Itinéraire retenu : ",
  paste(
    itineraire_18_17,
    collapse = " -> "
  ),
  "\n\n",
  sep = ""
)


cat(
  "Nombre de segments composant cet itinéraire : ",
  nrow(paires_speciales_18_17),
  "\n\n",
  sep = ""
)



# ==============================================================================
# 6. FONCTION D'IDENTIFICATION DES SEGMENTS D'UN ITINERAIRE
# ==============================================================================

identifier_segments_itineraire <- function(
    donnees,
    sequence_patches
) {
  
  resultats <- data.frame()
  
  for (i in seq_len(length(sequence_patches) - 1)) {
    
    id_a <- sequence_patches[i]
    id_b <- sequence_patches[i + 1]
    
    indice <- which(
      donnees$patch_a == id_a &
        donnees$patch_b == id_b
    )
    
    if (length(indice) != 1) {
      
      stop(
        "ERREUR : impossible d'identifier exactement un segment ",
        id_a,
        " -> ",
        id_b,
        ". ",
        "Nombre de correspondances trouvées : ",
        length(indice)
      )
      
    }
    
    resultats <- rbind(
      resultats,
      donnees[indice, , drop = FALSE]
    )
    
  }
  
  return(resultats)
  
}



# ==============================================================================
# 7. TABLE DES RESULTATS INITIAUX DU SCRIPT 03
# ==============================================================================

cat("====================================================\n")
cat("RESULTATS INITIAUX DES CHEMINS\n")
cat("====================================================\n\n")


# On utilise directement resultats_statistiques créé par le Script 03.

stats_initiales <- resultats_statistiques


# Harmonisation des noms.

if ("patch_A" %in% names(stats_initiales)) {
  
  stats_initiales <- stats_initiales %>%
    rename(
      patch_a = patch_A
    )
  
}


if ("patch_B" %in% names(stats_initiales)) {
  
  stats_initiales <- stats_initiales %>%
    rename(
      patch_b = patch_B
    )
  
}


# Vérification.

colonnes_stats_attendues <- c(
  "patch_a",
  "patch_b",
  "nombre_cellules",
  "longueur_m",
  "cout_accumule",
  "cout_moyen",
  "cout_min",
  "cout_max"
)


colonnes_absentes <- setdiff(
  colonnes_stats_attendues,
  names(stats_initiales)
)


if (length(colonnes_absentes) > 0) {
  
  stop(
    "ERREUR : les colonnes suivantes sont absentes de resultats_statistiques : ",
    paste(
      colonnes_absentes,
      collapse = ", "
    )
  )
  
}


cat(
  "Nombre de lignes statistiques initiales : ",
  nrow(stats_initiales),
  "\n\n",
  sep = ""
)



# ==============================================================================
# 8. TABLE DES RESULTATS AGRICOLES DU SCRIPT 04
# ==============================================================================

cat("====================================================\n")
cat("RESULTATS AGRICOLES\n")
cat("====================================================\n\n")


stats_fermes_avant <- resultats_fermes_avant %>%
  
  select(
    patch_a,
    patch_b,
    nombre_parcelles_avant = nombre_parcelles,
    nombre_fermes_avant = nombre_fermes_distinctes,
    liste_fermes_avant = liste_fermes
  )


stats_fermes_apres <- resultats_fermes_apres %>%
  
  select(
    patch_a,
    patch_b,
    nombre_parcelles_apres = nombre_parcelles,
    nombre_fermes_apres = nombre_fermes_distinctes,
    liste_fermes_apres = liste_fermes
  )



# ==============================================================================
# 9. CONSTRUCTION DE LA TABLE MAITRE PAR SEGMENT
# ==============================================================================

cat("====================================================\n")
cat("CONSTRUCTION DE LA TABLE MAITRE\n")
cat("====================================================\n\n")


table_maitre_segments <- stats_initiales %>%
  
  left_join(
    stats_fermes_avant,
    by = c(
      "patch_a",
      "patch_b"
    )
  ) %>%
  
  left_join(
    stats_fermes_apres,
    by = c(
      "patch_a",
      "patch_b"
    )
  ) %>%
  
  mutate(
    
    difference_fermes =
      nombre_fermes_apres -
      nombre_fermes_avant,
    
    difference_parcelles =
      nombre_parcelles_apres -
      nombre_parcelles_avant
    
  )


cat(
  "Table maître construite pour ",
  nrow(table_maitre_segments),
  " segments.\n\n",
  sep = ""
)



# ==============================================================================
# 10. CONSTRUCTION DES STATISTIQUES DU CHEMIN 18 -> 17
# ==============================================================================

cat("====================================================\n")
cat("AGREGATION DE L'ITINERAIRE 18 -> 17\n")
cat("====================================================\n\n")


segments_18_17 <- identifier_segments_itineraire(
  table_maitre_segments,
  itineraire_18_17
)


# ------------------------------------------------------------------------------
# 10.1 Longueur totale
# ------------------------------------------------------------------------------

longueur_18_17 <- sum(
  segments_18_17$longueur_m,
  na.rm = TRUE
)


# ------------------------------------------------------------------------------
# 10.2 Coût cumulé total
# ------------------------------------------------------------------------------

cout_accumule_18_17 <- sum(
  segments_18_17$cout_accumule,
  na.rm = TRUE
)


# ------------------------------------------------------------------------------
# 10.3 Nombre total de cellules
# ------------------------------------------------------------------------------

nombre_cellules_18_17 <- sum(
  segments_18_17$nombre_cellules,
  na.rm = TRUE
)


# ------------------------------------------------------------------------------
# 10.4 Coût moyen pondéré par le nombre de cellules
# ------------------------------------------------------------------------------

cout_moyen_18_17 <- weighted.mean(
  
  segments_18_17$cout_moyen,
  
  w = segments_18_17$nombre_cellules,
  
  na.rm = TRUE
  
)


# ------------------------------------------------------------------------------
# 10.5 Coût minimal et maximal
# ------------------------------------------------------------------------------

cout_min_18_17 <- min(
  segments_18_17$cout_min,
  na.rm = TRUE
)


cout_max_18_17 <- max(
  segments_18_17$cout_max,
  na.rm = TRUE
)



# ------------------------------------------------------------------------------
# 10.6 Nombre de parcelles agricoles
# ------------------------------------------------------------------------------

# Pour cet indicateur, on additionne les valeurs des sept segments.
#
# IMPORTANT :
# Il s'agit du nombre de parcelles traversées par les segments.
# Une même parcelle pouvant potentiellement être rencontrée par plusieurs
# segments, cet indicateur est volontairement appelé :
# "nombre_parcelles_segments".
#
# On ne prétend pas ici calculer un nombre de parcelles UNIQUES sur l'ensemble
# de l'itinéraire sans refaire une intersection spatiale globale.

nombre_parcelles_18_17 <- sum(
  segments_18_17$nombre_parcelles_avant,
  na.rm = TRUE
)


nombre_fermes_18_17 <- {
  
  toutes_fermes <- unlist(
    strsplit(
      segments_18_17$liste_fermes_avant,
      split = " \\| "
    )
  )
  
  toutes_fermes <- toutes_fermes[
    !is.na(toutes_fermes) &
      toutes_fermes != ""
  ]
  
  length(
    unique(
      toutes_fermes
    )
  )
  
}



# Même calcul après raffinement.

nombre_parcelles_18_17_apres <- sum(
  segments_18_17$nombre_parcelles_apres,
  na.rm = TRUE
)


nombre_fermes_18_17_apres <- {
  
  toutes_fermes <- unlist(
    strsplit(
      segments_18_17$liste_fermes_apres,
      split = " \\| "
    )
  )
  
  toutes_fermes <- toutes_fermes[
    !is.na(toutes_fermes) &
      toutes_fermes != ""
  ]
  
  length(
    unique(
      toutes_fermes
    )
  )
  
}



# ------------------------------------------------------------------------------
# 10.7 Création de la ligne unique 18 -> 17
# ------------------------------------------------------------------------------

ligne_18_17 <- data.frame(
  
  connexion = "18 -> 17",
  
  type_connexion = "itineraire_multi_segments",
  
  itineraire =
    paste(
      itineraire_18_17,
      collapse = " -> "
    ),
  
  patch_a = 18,
  
  patch_b = 17,
  
  nombre_segments = nrow(
    segments_18_17
  ),
  
  nombre_cellules =
    nombre_cellules_18_17,
  
  longueur_m =
    longueur_18_17,
  
  longueur_km =
    longueur_18_17 / 1000,
  
  cout_accumule =
    cout_accumule_18_17,
  
  cout_moyen =
    cout_moyen_18_17,
  
  cout_min =
    cout_min_18_17,
  
  cout_max =
    cout_max_18_17,
  
  nombre_parcelles_avant =
    nombre_parcelles_18_17,
  
  nombre_fermes_avant =
    nombre_fermes_18_17,
  
  nombre_parcelles_apres =
    nombre_parcelles_18_17_apres,
  
  nombre_fermes_apres =
    nombre_fermes_18_17_apres,
  
  difference_fermes =
    nombre_fermes_18_17_apres -
    nombre_fermes_18_17,
  
  stringsAsFactors = FALSE
  
)


cat("Statistiques du trajet 18 -> 17 :\n\n")

print(
  ligne_18_17
)

cat("\n")



# ==============================================================================
# 11. CREATION DE LA TABLE FINALE DES CONNEXIONS
# ==============================================================================

# ------------------------------------------------------------------------------
# Pour éviter de compter séparément les sept segments du nouvel itinéraire,
# ils sont retirés de la table des connexions classiques.
#
# Puis la ligne unique 18 -> 17 est ajoutée.
# ------------------------------------------------------------------------------


table_connexions_classiques <- table_maitre_segments %>%
  
  filter(
    
    !(patch_a %in% itineraire_18_17[-length(itineraire_18_17)] &
        patch_b %in% itineraire_18_17[-1])
    
  ) %>%
  
  mutate(
    
    connexion =
      paste(
        patch_a,
        patch_b,
        sep = " -> "
      ),
    
    type_connexion =
      "connexion_directe",
    
    itineraire =
      paste(
        patch_a,
        patch_b,
        sep = " -> "
      ),
    
    longueur_km =
      longueur_m / 1000
    
  )



# ------------------------------------------------------------------------------
# Ajout de la connexion 18 -> 17
# ------------------------------------------------------------------------------

table_connexions_finales <- bind_rows(
  
  table_connexions_classiques,
  
  ligne_18_17
  
)


# ------------------------------------------------------------------------------
# Vérification du nombre final de connexions analytiques
# ------------------------------------------------------------------------------

nombre_connexions_finales <- nrow(
  table_connexions_finales
)


cat("====================================================\n")
cat("NOMBRE FINAL DE CONNEXIONS ANALYSEES\n")
cat("====================================================\n\n")


cat(
  "Nombre de connexions classiques : ",
  nrow(table_connexions_classiques),
  "\n",
  sep = ""
)


cat(
  "Nombre de connexions finales après regroupement de 18 -> 17 : ",
  nombre_connexions_finales,
  "\n\n",
  sep = ""
)



# ==============================================================================
# 12. STATISTIQUES DESCRIPTIVES
# ==============================================================================

cat("====================================================\n")
cat("STATISTIQUES DESCRIPTIVES\n")
cat("====================================================\n\n")


# ------------------------------------------------------------------------------
# Fonction générique
# ------------------------------------------------------------------------------

resume_statistique <- function(
    x
) {
  
  x <- x[
    is.finite(x)
  ]
  
  if (length(x) == 0) {
    
    return(
      data.frame(
        n = 0,
        moyenne = NA_real_,
        mediane = NA_real_,
        ecart_type = NA_real_,
        minimum = NA_real_,
        Q1 = NA_real_,
        Q3 = NA_real_,
        maximum = NA_real_
      )
    )
    
  }
  
  data.frame(
    
    n =
      length(x),
    
    moyenne =
      mean(x),
    
    mediane =
      median(x),
    
    ecart_type =
      ifelse(
        length(x) > 1,
        sd(x),
        NA_real_
      ),
    
    minimum =
      min(x),
    
    Q1 =
      as.numeric(
        quantile(
          x,
          0.25
        )
      ),
    
    Q3 =
      as.numeric(
        quantile(
          x,
          0.75
        )
      ),
    
    maximum =
      max(x)
    
  )
  
}



# ------------------------------------------------------------------------------
# Statistiques par variable
# ------------------------------------------------------------------------------

statistiques_descriptives <- bind_rows(
  
  cbind(
    indicateur = "Longueur du chemin (m)",
    resume_statistique(
      table_connexions_finales$longueur_m
    )
  ),
  
  cbind(
    indicateur = "Longueur du chemin (km)",
    resume_statistique(
      table_connexions_finales$longueur_km
    )
  ),
  
  cbind(
    indicateur = "Coût cumulé",
    resume_statistique(
      table_connexions_finales$cout_accumule
    )
  ),
  
  cbind(
    indicateur = "Coût moyen",
    resume_statistique(
      table_connexions_finales$cout_moyen
    )
  ),
  
  cbind(
    indicateur = "Nombre de parcelles avant raffinement",
    resume_statistique(
      table_connexions_finales$nombre_parcelles_avant
    )
  ),
  
  cbind(
    indicateur = "Nombre de fermes avant raffinement",
    resume_statistique(
      table_connexions_finales$nombre_fermes_avant
    )
  ),
  
  cbind(
    indicateur = "Nombre de parcelles après raffinement",
    resume_statistique(
      table_connexions_finales$nombre_parcelles_apres
    )
  ),
  
  cbind(
    indicateur = "Nombre de fermes après raffinement",
    resume_statistique(
      table_connexions_finales$nombre_fermes_apres
    )
    
  )
  
)


print(
  statistiques_descriptives
)

cat("\n")



# ==============================================================================
# 13. DISTANCE DIRECTE ENTRE LES PATCHES
# ==============================================================================

cat("====================================================\n")
cat("COMPARAISON AVEC LA DISTANCE DIRECTE\n")
cat("====================================================\n\n")


# ------------------------------------------------------------------------------
# Pour les connexions classiques :
#
# distance directe = distance minimale entre les géométries des deux patches.
#
# Ce n'est PAS le chemin géométriquement réalisable sur le réseau.
# C'est uniquement une référence géométrique permettant d'identifier
# les détours imposés par les contraintes du territoire.
# ------------------------------------------------------------------------------


calculer_distance_directe <- function(
    id_a,
    id_b
) {
  
  patch_a <- patches[
    patches$patch_id == id_a,
  ]
  
  patch_b <- patches[
    patches$patch_id == id_b,
  ]
  
  if (nrow(patch_a) != 1) {
    
    stop(
      "ERREUR : patch ",
      id_a,
      " introuvable ou présent plusieurs fois."
    )
    
  }
  
  if (nrow(patch_b) != 1) {
    
    stop(
      "ERREUR : patch ",
      id_b,
      " introuvable ou présent plusieurs fois."
    )
    
  }
  
  distance <- as.numeric(
    st_distance(
      patch_a,
      patch_b
    )
  )
  
  return(
    distance
  )
  
}



# ------------------------------------------------------------------------------
# Calcul pour les connexions classiques
# ------------------------------------------------------------------------------

distances_directes <- sapply(
  
  seq_len(
    nrow(table_connexions_classiques)
  ),
  
  function(i) {
    
    calculer_distance_directe(
      
      table_connexions_classiques$patch_a[i],
      
      table_connexions_classiques$patch_b[i]
      
    )
    
  }
  
)


table_connexions_classiques$distance_directe_m <-
  distances_directes


table_connexions_classiques$ratio_detour <-
  table_connexions_classiques$longueur_m /
  table_connexions_classiques$distance_directe_m



# ------------------------------------------------------------------------------
# Distance directe pour 18 -> 17
# ------------------------------------------------------------------------------

distance_directe_18_17 <- calculer_distance_directe(
  18,
  17
)


ligne_18_17$distance_directe_m <-
  distance_directe_18_17


ligne_18_17$ratio_detour <-
  longueur_18_17 /
  distance_directe_18_17



# ------------------------------------------------------------------------------
# Table finale mise à jour
# ------------------------------------------------------------------------------

table_connexions_finales <- bind_rows(
  
  table_connexions_classiques,
  
  ligne_18_17
  
)


cat(
  "Distance directe 18 -> 17 : ",
  round(
    distance_directe_18_17,
    2
  ),
  " m\n",
  sep = ""
)


cat(
  "Longueur totale de l'itinéraire 18 -> 17 : ",
  round(
    longueur_18_17,
    2
  ),
  " m\n",
  sep = ""
)


cat(
  "Ratio de détour 18 -> 17 : ",
  round(
    ligne_18_17$ratio_detour,
    3
  ),
  "\n\n",
  sep = ""
)



# ==============================================================================
# 14. STATISTIQUES DU RATIO DE DETOUR
# ==============================================================================

statistiques_detour <- resume_statistique(
  table_connexions_finales$ratio_detour
)


print(
  statistiques_detour
)

cat("\n")



# ==============================================================================
# 15. ANALYSE DES RELATIONS ENTRE LES INDICATEURS
# ==============================================================================

cat("====================================================\n")
cat("ANALYSE DES RELATIONS ENTRE INDICATEURS\n")
cat("====================================================\n\n")


# ------------------------------------------------------------------------------
# Matrice des corrélations
#
# ATTENTION :
# Ces corrélations sont exploratoires.
#
# Elles ne démontrent PAS de relation causale.
#
# De plus, les chemins peuvent partager des secteurs spatiaux ou des patches.
# Les observations ne doivent donc pas être considérées comme totalement
# indépendantes.
# ------------------------------------------------------------------------------


variables_correlation <- table_connexions_finales %>%
  
  select(
    
    longueur_m,
    
    cout_accumule,
    
    cout_moyen,
    
    nombre_parcelles_avant,
    
    nombre_fermes_avant,
    
    nombre_parcelles_apres,
    
    nombre_fermes_apres,
    
    ratio_detour
    
  )


matrice_correlations <- cor(
  
  variables_correlation,
  
  use = "pairwise.complete.obs",
  
  method = "spearman"
  
)


cat(
  "Matrice de corrélation de Spearman :\n\n"
)


print(
  round(
    matrice_correlations,
    3
  )
)


cat("\n")



# ==============================================================================
# 16. COMPARAISON AVANT / APRES RAFFINEMENT AGRICOLE
# ==============================================================================

cat("====================================================\n")
cat("COMPARAISON AVANT / APRES RAFFINEMENT\n")
cat("====================================================\n\n")


# ------------------------------------------------------------------------------
# La comparaison_fermes du Script 04 porte directement sur le nombre
# d'exploitations.
#
# Ici, on complète cette analyse avec les nombres de parcelles.
# ------------------------------------------------------------------------------


comparaison_avant_apres <- table_connexions_finales %>%
  
  mutate(
    
    difference_parcelles =
      nombre_parcelles_apres -
      nombre_parcelles_avant,
    
    difference_fermes =
      nombre_fermes_apres -
      nombre_fermes_avant,
    
    variation_relative_fermes_pct =
      ifelse(
        
        nombre_fermes_avant > 0,
        
        100 *
          difference_fermes /
          nombre_fermes_avant,
        
        NA_real_
        
      ),
    
    variation_relative_parcelles_pct =
      ifelse(
        
        nombre_parcelles_avant > 0,
        
        100 *
          difference_parcelles /
          nombre_parcelles_avant,
        
        NA_real_
        
      )
    
  )


print(
  comparaison_avant_apres
)

cat("\n")



# ==============================================================================
# 17. RESUME GLOBAL AVANT / APRES
# ==============================================================================


resume_avant_apres <- data.frame(
  
  indicateur = c(
    
    "Nombre de parcelles",
    
    "Nombre de fermes"
    
  ),
  
  moyenne_avant = c(
    
    mean(
      table_connexions_finales$nombre_parcelles_avant,
      na.rm = TRUE
    ),
    
    mean(
      table_connexions_finales$nombre_fermes_avant,
      na.rm = TRUE
    )
    
  ),
  
  mediane_avant = c(
    
    median(
      table_connexions_finales$nombre_parcelles_avant,
      na.rm = TRUE
    ),
    
    median(
      table_connexions_finales$nombre_fermes_avant,
      na.rm = TRUE
    )
    
  ),
  
  moyenne_apres = c(
    
    mean(
      table_connexions_finales$nombre_parcelles_apres,
      na.rm = TRUE
    ),
    
    mean(
      table_connexions_finales$nombre_fermes_apres,
      na.rm = TRUE
    )
    
  ),
  
  mediane_apres = c(
    
    median(
      table_connexions_finales$nombre_parcelles_apres,
      na.rm = TRUE
    ),
    
    median(
      table_connexions_finales$nombre_fermes_apres,
      na.rm = TRUE
    )
    
  )
  
)


print(
  resume_avant_apres
)

cat("\n")



# ==============================================================================
# 18. ANALYSE DE SENSIBILITE DU PARAMETRE AGRICOLE
# ==============================================================================

cat("====================================================\n")
cat("ANALYSE DE SENSIBILITE - PENALITE AGRICOLE\n")
cat("====================================================\n\n")


# ------------------------------------------------------------------------------
# IMPORTANT
#
# Le Script 04 définit :
#
# PENALITE_CHANGEMENT_FERME <- 0.5
#
# comme paramètre de sensibilité.
#
# Nous testons ici plusieurs valeurs autour de cette valeur de référence.
#
# Le but n'est pas de déterminer une "meilleure" valeur.
#
# Le but est d'observer la stabilité spatiale des chemins lorsque l'importance
# de la contrainte liée aux transitions entre exploitations varie.
#
# ------------------------------------------------------------------------------
#
# Valeurs testées :
#
# 0    = aucune pénalité supplémentaire
# 0.25 = pénalité faible
# 0.50 = valeur utilisée dans le Script 04
# 1.00 = pénalité plus forte
# 2.00 = pénalité très forte
#
# Ces valeurs constituent des scénarios de sensibilité et non des estimations
# empiriques d'un coût économique réel.
# ------------------------------------------------------------------------------


VALEURS_PENALITE <- c(
  0,
  0.25,
  0.5,
  1,
  2
)


cat(
  "Valeurs testées : ",
  paste(
    VALEURS_PENALITE,
    collapse = ", "
  ),
  "\n\n",
  sep = ""
)

# ==============================================================================
# 18.5 FONCTION UTILITAIRE DU SCRIPT 03
# ==============================================================================
#
# Cette fonction est reprise exactement du Script 03.
#
# Elle est utilisée ici uniquement pour recalculer les chemins
# dans les différents scénarios de sensibilité.
#
# Le Script 05 ne relance donc pas le Script 03 dans son ensemble.
# Il réutilise uniquement sa fonction de calcul du chemin.
# ==============================================================================

calculer_chemin_moindre_cout <- function(
    
  cellule_depart,
  
  cellule_arrivee,
  
  grille_cout,
  
  cm_graph
  
) {
  
  # --------------------------------------------------------------------------
  # VERIFICATION DES CELLULES
  # --------------------------------------------------------------------------
  
  valeurs_grille <- terra::values(
    grille_cout,
    mat = FALSE
  )
  
  
  valeur_depart <- valeurs_grille[
    cellule_depart
  ]
  
  
  valeur_arrivee <- valeurs_grille[
    cellule_arrivee
  ]
  
  
  if (
    length(cellule_depart) != 1 ||
    is.na(cellule_depart) ||
    cellule_depart < 1 ||
    cellule_depart > terra::ncell(grille_cout)
  ) {
    
    stop(
      "ERREUR : numéro de cellule de départ invalide : ",
      cellule_depart
    )
    
  }
  
  
  if (
    length(valeur_depart) != 1 ||
    is.na(valeur_depart) ||
    !is.finite(valeur_depart) ||
    valeur_depart <= 0
  ) {
    
    stop(
      "ERREUR : la cellule de départ ",
      cellule_depart,
      " possède une valeur invalide ou interdite : ",
      valeur_depart
    )
    
  }
  
  
  if (
    length(cellule_arrivee) != 1 ||
    is.na(cellule_arrivee) ||
    cellule_arrivee < 1 ||
    cellule_arrivee > terra::ncell(grille_cout)
  ) {
    
    stop(
      "ERREUR : numéro de cellule d'arrivée invalide : ",
      cellule_arrivee
    )
    
  }
  
  
  if (
    length(valeur_arrivee) != 1 ||
    is.na(valeur_arrivee) ||
    !is.finite(valeur_arrivee) ||
    valeur_arrivee <= 0
  ) {
    
    stop(
      "ERREUR : la cellule d'arrivée ",
      cellule_arrivee,
      " possède une valeur invalide ou interdite : ",
      valeur_arrivee
    )
    
  }
  
  
  # --------------------------------------------------------------------------
  # VERIFICATION DE LA CORRESPONDANCE CELLULE / GRAPHE
  # --------------------------------------------------------------------------
  
  nombre_sommets <- igraph::vcount(
    cm_graph
  )
  
  
  if (
    cellule_depart < 1 ||
    cellule_depart > nombre_sommets
  ) {
    
    stop(
      "ERREUR : la cellule de départ ",
      cellule_depart,
      " n'existe pas dans le graphe. ",
      "Le graphe contient seulement ",
      nombre_sommets,
      " sommets."
    )
    
  }
  
  
  if (
    cellule_arrivee < 1 ||
    cellule_arrivee > nombre_sommets
  ) {
    
    stop(
      "ERREUR : la cellule d'arrivée ",
      cellule_arrivee,
      " n'existe pas dans le graphe. ",
      "Le graphe contient seulement ",
      nombre_sommets,
      " sommets."
    )
    
  }
  
  
  # --------------------------------------------------------------------------
  # CALCUL DU CHEMIN
  # --------------------------------------------------------------------------
  
  resultat_chemin <- igraph::shortest_paths(
    
    graph = cm_graph,
    
    from = cellule_depart,
    
    to = cellule_arrivee,
    
    mode = "out",
    
    weights = igraph::E(cm_graph)$weight,
    
    output = "vpath"
    
  )
  
  
  cellules_chemin <- as.integer(
    resultat_chemin$vpath[[1]]
  )
  
  
  if (length(cellules_chemin) == 0) {
    
    stop(
      "ERREUR : aucun chemin n'a été trouvé entre les cellules ",
      cellule_depart,
      " et ",
      cellule_arrivee,
      "."
    )
    
  }
  
  
  # --------------------------------------------------------------------------
  # VALEURS DE COUT DU CHEMIN
  # --------------------------------------------------------------------------
  
  valeurs_chemin <- valeurs_grille[
    cellules_chemin
  ]
  
  
  # --------------------------------------------------------------------------
  # COORDONNEES DES CELLULES
  # --------------------------------------------------------------------------
  
  coordonnees_chemin <- terra::xyFromCell(
    
    grille_cout,
    
    cellules_chemin
    
  )
  
  
  # --------------------------------------------------------------------------
  # CREATION DE LA GEOMETRIE
  # --------------------------------------------------------------------------
  
  geometrie_chemin <- sf::st_linestring(
    
    coordonnees_chemin
    
  )
  
  
  # --------------------------------------------------------------------------
  # CALCUL DU COUT ACCUMULE
  # --------------------------------------------------------------------------
  
  cout_accumule <- as.numeric(
    
    igraph::distances(
      
      graph = cm_graph,
      
      v = cellule_depart,
      
      to = cellule_arrivee,
      
      mode = "out",
      
      weights = igraph::E(cm_graph)$weight,
      
      algorithm = "dijkstra"
      
    )[1, 1]
    
  )
  
  
  # --------------------------------------------------------------------------
  # RESULTAT
  # --------------------------------------------------------------------------
  
  return(
    
    list(
      
      cellules = cellules_chemin,
      
      valeurs_cout = valeurs_chemin,
      
      geometrie = geometrie_chemin,
      
      cout_accumule = cout_accumule
      
    )
    
  )
  
}

# ==============================================================================
# 19. CREATION DE LA FONCTION DE RECALCUL DES CHEMINS POUR UN SCENARIO
# ==============================================================================

calculer_chemins_sensibilite <- function(
    penalite_test,
    grille_cout_initiale,
    raster_frontieres,
    resultats_points,
    paires_patches,
    NOMBRE_VOISINS,
    CRS_PROJET
) {
  
  
  # --------------------------------------------------------------------------
  # 19.1 Construction de la nouvelle grille de coût
  # --------------------------------------------------------------------------
  
  penalite_scenario <- terra::ifel(
    
    raster_frontieres == 1,
    
    penalite_test,
    
    0
    
  )
  
  
  penalite_scenario <- terra::mask(
    
    penalite_scenario,
    
    grille_cout_initiale
    
  )
  
  
  grille_cout_scenario <- (
    
    grille_cout_initiale +
      penalite_scenario
    
  )
  
  
  grille_cout_scenario <- terra::mask(
    
    grille_cout_scenario,
    
    grille_cout_initiale
    
  )
  
  
  # --------------------------------------------------------------------------
  # 19.2 Conductance
  # --------------------------------------------------------------------------
  
  grille_conductance_scenario <- terra::ifel(
    
    !is.na(
      grille_cout_scenario
    ),
    
    1 / grille_cout_scenario,
    
    NA
    
  )
  
  
  # --------------------------------------------------------------------------
  # 19.3 Matrice de conductance
  # --------------------------------------------------------------------------
  
  surface_conductance_scenario <- leastcostpath::create_cs(
    
    x =
      grille_conductance_scenario,
    
    neighbours =
      NOMBRE_VOISINS
    
  )
  
  
  # --------------------------------------------------------------------------
  # 19.4 Graphe
  # --------------------------------------------------------------------------
  
  cm_graph_scenario <- igraph::graph_from_adjacency_matrix(
    
    surface_conductance_scenario$conductanceMatrix,
    
    mode = "directed",
    
    weighted = TRUE
    
  )
  
  
  igraph::E(
    cm_graph_scenario
  )$weight <-
    
    1 /
    igraph::E(
      cm_graph_scenario
    )$weight
  
  
  
  
  
  # --------------------------------------------------------------------------
  # 19.6 Calcul des chemins
  # --------------------------------------------------------------------------
  
  resultats_scenario <- vector(
    "list",
    nrow(paires_patches)
  )
  
  
  for (i in seq_len(nrow(paires_patches))) {
    
    id_a <- paires_patches$patch_a[i]
    
    id_b <- paires_patches$patch_b[i]
    
    
    cellule_depart <-
      resultats_points$cellule_depart[i]
    
    cellule_arrivee <-
      resultats_points$cellule_arrivee[i]
    
    
    resultat_chemin <- calculer_chemin_moindre_cout(
      
      cellule_depart =
        cellule_depart,
      
      cellule_arrivee =
        cellule_arrivee,
      
      grille_cout =
        grille_cout_scenario,
      
      cm_graph =
        cm_graph_scenario
      
    )
    
    
    if (is.null(resultat_chemin)) {
      
      stop(
        
        "ERREUR : aucun chemin trouvé pour le scénario ",
        penalite_test,
        " et la paire ",
        id_a,
        " -> ",
        id_b
        
      )
      
    }
    
    
    longueur_m <- as.numeric(
      
      st_length(
        
        st_sfc(
          
          resultat_chemin$geometrie,
          
          crs = CRS_PROJET
          
        )
        
      )
      
    )
    
    
    valeurs_cout <- resultat_chemin$valeurs_cout
    
    
    resultats_scenario[[i]] <- data.frame(
      
      penalite_ferme =
        penalite_test,
      
      patch_a =
        id_a,
      
      patch_b =
        id_b,
      
      nombre_cellules =
        length(
          resultat_chemin$cellules
        ),
      
      longueur_m =
        longueur_m,
      
      cout_accumule =
        resultat_chemin$cout_accumule,
      
      cout_moyen =
        mean(
          valeurs_cout
        ),
      
      cout_min =
        min(
          valeurs_cout
        ),
      
      cout_max =
        max(
          valeurs_cout
        )
      
    )
    
  }
  
  
  resultats_scenario <- bind_rows(
    resultats_scenario
  )
  
  
  return(
    
    list(
      
      grille_cout =
        grille_cout_scenario,
      
      resultats =
        resultats_scenario
      
    )
    
  )
  
}



# ==============================================================================
# 20. VERIFICATION DU RASTER DES FRONTIERES AGRICOLES
# ==============================================================================

if (
  !"raster_frontieres_fermes" %in% ls()
) {
  
  # Le Script 04 sauvegarde le raster mais, normalement, l'objet existe
  # toujours dans la même session R.
  #
  # Si l'objet n'est plus disponible, on tente de le recharger.
  
  fichier_frontieres_fermes <- file.path(
    
    DOSSIER_DONNEES,
    
    "Resultats_Etape4_Fermes",
    
    "frontieres_entre_exploitations.tif"
    
  )
  
  
  if (
    !file.exists(
      fichier_frontieres_fermes
    )
  ) {
    
    stop(
      
      "ERREUR : raster_frontieres_fermes est absent de la session R ",
      "et le fichier sauvegardé n'a pas été trouvé :\n",
      
      fichier_frontieres_fermes
      
    )
    
  }
  
  
  raster_frontieres_fermes <- terra::rast(
    fichier_frontieres_fermes
  )
  
}



# ==============================================================================
# 21. EXECUTION DES SCENARIOS DE SENSIBILITE
# ==============================================================================

resultats_sensibilite <- list()


for (
  penalite_test in VALEURS_PENALITE
) {
  
  
  cat(
    "Calcul du scénario avec pénalité = ",
    penalite_test,
    "\n",
    sep = ""
  )
  
  
  resultat_scenario <- calculer_chemins_sensibilite(
    
    penalite_test =
      penalite_test,
    
    grille_cout_initiale =
      grille_cout,
    
    raster_frontieres =
      raster_frontieres_fermes,
    
    resultats_points =
      resultats_points,
    
    paires_patches =
      paires_patches,
    
    NOMBRE_VOISINS =
      NOMBRE_VOISINS,
    
    CRS_PROJET =
      CRS_PROJET
    
  )
  
  
  resultats_sensibilite[[
    
    as.character(
      penalite_test
    )
    
  ]] <- resultat_scenario
  
  
  cat(
    "Scénario terminé.\n\n"
  )
  
}



# ==============================================================================
# 22. TABLEAU GLOBAL DE SENSIBILITE
# ==============================================================================

table_sensibilite_segments <- bind_rows(
  
  lapply(
    
    resultats_sensibilite,
    
    function(x) {
      
      x$resultats
      
    }
    
  )
  
)


cat("====================================================\n")
cat("RESULTATS DE LA SENSIBILITE\n")
cat("====================================================\n\n")


print(
  table_sensibilite_segments
)

cat("\n")



# ==============================================================================
# 23. SENSIBILITE SPECIFIQUE A L'ITINERAIRE 18 -> 17
# ==============================================================================

resultats_sensibilite_18_17 <- list()


for (
  penalite_test in VALEURS_PENALITE
) {
  
  
  donnees_scenario <- table_sensibilite_segments %>%
    
    filter(
      penalite_ferme == penalite_test
    )
  
  
  segments_scenario <- identifier_segments_itineraire(
    
    donnees_scenario,
    
    itineraire_18_17
    
  )
  
  
  resultats_sensibilite_18_17[[
    
    as.character(
      penalite_test
    )
    
  ]] <- data.frame(
    
    penalite_ferme =
      penalite_test,
    
    longueur_m =
      sum(
        segments_scenario$longueur_m,
        na.rm = TRUE
      ),
    
    longueur_km =
      sum(
        segments_scenario$longueur_m,
        na.rm = TRUE
      ) / 1000,
    
    cout_accumule =
      sum(
        segments_scenario$cout_accumule,
        na.rm = TRUE
      ),
    
    nombre_cellules =
      sum(
        segments_scenario$nombre_cellules,
        na.rm = TRUE
      ),
    
    cout_moyen =
      weighted.mean(
        
        segments_scenario$cout_moyen,
        
        w =
          segments_scenario$nombre_cellules,
        
        na.rm = TRUE
        
      )
    
  )
  
}


table_sensibilite_18_17 <- bind_rows(
  
  resultats_sensibilite_18_17
  
)


cat(
  "Sensibilité de l'itinéraire 18 -> 17 :\n\n"
)


print(
  table_sensibilite_18_17
)

cat("\n")



# ==============================================================================
# 24. STABILITE DES LONGUEURS DES CHEMINS
# ==============================================================================

# ------------------------------------------------------------------------------
# Pour chaque paire, on compare la longueur du chemin selon les scénarios.
#
# Cette analyse permet d'identifier les connexions dont la longueur varie
# lorsque l'importance de la pénalité agricole augmente.
# ------------------------------------------------------------------------------


stabilite_longueur <- table_sensibilite_segments %>%
  
  group_by(
    patch_a,
    patch_b
  ) %>%
  
  summarise(
    
    longueur_min =
      min(
        longueur_m,
        na.rm = TRUE
      ),
    
    longueur_max =
      max(
        longueur_m,
        na.rm = TRUE
      ),
    
    amplitude_m =
      longueur_max -
      longueur_min,
    
    .groups = "drop"
    
  )


print(
  stabilite_longueur
)

cat("\n")



# ==============================================================================
# 25. COMPARAISON DU SCENARIO DE REFERENCE
# ==============================================================================

# ------------------------------------------------------------------------------
# Le scénario 0.5 correspond à la valeur utilisée dans le Script 04.
# ------------------------------------------------------------------------------


scenario_reference <- table_sensibilite_segments %>%
  
  filter(
    penalite_ferme == 0.5
  )


if (nrow(scenario_reference) == 0) {
  
  warning(
    "ATTENTION : aucun résultat trouvé pour la pénalité de référence 0.5."
  )
  
}



# ==============================================================================
# 26. CREATION DES TABLEAUX DE SORTIE
# ==============================================================================

cat("====================================================\n")
cat("SAUVEGARDE DES RESULTATS\n")
cat("====================================================\n\n")


# ------------------------------------------------------------------------------
# 26.1 Table maître
# ------------------------------------------------------------------------------

fichier_table_maitre <- file.path(
  
  DOSSIER_SORTIE_ETAPE5,
  
  "table_maitre_resultats_par_segment.csv"
  
)


write.csv(
  
  table_maitre_segments,
  
  fichier_table_maitre,
  
  row.names = FALSE
  
)



# ------------------------------------------------------------------------------
# 26.2 Table finale des connexions
# ------------------------------------------------------------------------------

fichier_connexions_finales <- file.path(
  
  DOSSIER_SORTIE_ETAPE5,
  
  "table_connexions_finales.csv"
  
)


write.csv(
  
  table_connexions_finales,
  
  fichier_connexions_finales,
  
  row.names = FALSE
  
)



# ------------------------------------------------------------------------------
# 26.3 Statistiques descriptives
# ------------------------------------------------------------------------------

fichier_statistiques_descriptives <- file.path(
  
  DOSSIER_SORTIE_ETAPE5,
  
  "statistiques_descriptives.csv"
  
)


write.csv(
  
  statistiques_descriptives,
  
  fichier_statistiques_descriptives,
  
  row.names = FALSE
  
)



# ------------------------------------------------------------------------------
# 26.4 Corrélations
# ------------------------------------------------------------------------------

fichier_correlations <- file.path(
  
  DOSSIER_SORTIE_ETAPE5,
  
  "matrice_correlations_spearman.csv"
  
)


write.csv(
  
  matrice_correlations,
  
  fichier_correlations
  
)



# ------------------------------------------------------------------------------
# 26.5 Comparaison avant / après
# ------------------------------------------------------------------------------

fichier_avant_apres <- file.path(
  
  DOSSIER_SORTIE_ETAPE5,
  
  "comparaison_avant_apres_raffinement.csv"
  
)


write.csv(
  
  comparaison_avant_apres,
  
  fichier_avant_apres,
  
  row.names = FALSE
  
)



# ------------------------------------------------------------------------------
# 26.6 Résumé avant / après
# ------------------------------------------------------------------------------

fichier_resume_avant_apres <- file.path(
  
  DOSSIER_SORTIE_ETAPE5,
  
  "resume_statistique_avant_apres.csv"
  
)


write.csv(
  
  resume_avant_apres,
  
  fichier_resume_avant_apres,
  
  row.names = FALSE
  
)



# ------------------------------------------------------------------------------
# 26.7 Sensibilité
# ------------------------------------------------------------------------------

fichier_sensibilite <- file.path(
  
  DOSSIER_SORTIE_ETAPE5,
  
  "analyse_sensibilite_penalite_fermes.csv"
  
)


write.csv(
  
  table_sensibilite_segments,
  
  fichier_sensibilite,
  
  row.names = FALSE
  
)



# ------------------------------------------------------------------------------
# 26.8 Sensibilité 18 -> 17
# ------------------------------------------------------------------------------

fichier_sensibilite_18_17 <- file.path(
  
  DOSSIER_SORTIE_ETAPE5,
  
  "analyse_sensibilite_18_17.csv"
  
)


write.csv(
  
  table_sensibilite_18_17,
  
  fichier_sensibilite_18_17,
  
  row.names = FALSE
  
)



# ------------------------------------------------------------------------------
# 26.9 Stabilité des longueurs
# ------------------------------------------------------------------------------

fichier_stabilite <- file.path(
  
  DOSSIER_SORTIE_ETAPE5,
  
  "stabilite_longueur_chemins.csv"
  
)


write.csv(
  
  stabilite_longueur,
  
  fichier_stabilite,
  
  row.names = FALSE
  
)



cat(
  "Tableaux statistiques sauvegardés dans :\n",
  DOSSIER_SORTIE_ETAPE5,
  "\n\n"
)



# ==============================================================================
# 27. CARTE 1 - RESEAU FINAL DES CONNEXIONS
# ==============================================================================

cat("====================================================\n")
cat("CARTE DU RESEAU FINAL\n")
cat("====================================================\n\n")


# ------------------------------------------------------------------------------
# Les sept segments du nouvel itinéraire restent spatialement visibles.
#
# On conserve donc chemins_finaux_raffines pour la représentation spatiale.
# ------------------------------------------------------------------------------


carte_reseau <- ggplot() +
  
  geom_sf(
    
    data =
      parcelles_invekos_modele,
    
    fill =
      NA,
    
    color =
      "grey70",
    
    linewidth =
      0.1
    
  ) +
  
  geom_sf(
    
    data =
      patches,
    
    fill =
      NA,
    
    color =
      "black",
    
    linewidth =
      0.4
    
  ) +
  
  geom_sf(
    
    data =
      chemins_finaux_raffines,
    
    color =
      "red",
    
    linewidth =
      0.8
    
  ) +
  
  labs(
    
    title =
      "Réseau final des chemins de reconnexion",
    
    subtitle =
      paste0(
        "Chemins raffinés selon les transitions entre exploitations"
      )
    
  ) +
  
  theme_minimal()


print(
  carte_reseau
)



# ------------------------------------------------------------------------------
# Sauvegarde
# ------------------------------------------------------------------------------

fichier_carte_reseau <- file.path(
  
  DOSSIER_SORTIE_ETAPE5,
  
  "carte_reseau_final.png"
  
)


ggsave(
  
  filename =
    fichier_carte_reseau,
  
  plot =
    carte_reseau,
  
  width =
    10,
  
  height =
    8,
  
  dpi =
    300
  
)



# ==============================================================================
# 28. CARTE 2 - CHEMINS SYMBOLISES PAR LEUR LONGUEUR
# ==============================================================================

# ------------------------------------------------------------------------------
# Cette carte reste au niveau des segments existants.
#
# L'itinéraire 18 -> 17 est donc visuellement composé des sept segments.
# Les statistiques, elles, le considèrent comme une seule connexion.
# ------------------------------------------------------------------------------


chemins_raffines_carte <- chemins_finaux_raffines %>%
  
  mutate(
    
    connexion =
      paste(
        patch_a,
        patch_b,
        sep = " -> "
      )
    
  )


carte_longueur <- ggplot() +
  
  geom_sf(
    
    data =
      parcelles_invekos_modele,
    
    fill =
      NA,
    
    color =
      "grey80",
    
    linewidth =
      0.1
    
  ) +
  
  geom_sf(
    
    data =
      patches,
    
    fill =
      NA,
    
    color =
      "black",
    
    linewidth =
      0.4
    
  ) +
  
  geom_sf(
    
    data =
      chemins_raffines_carte,
    
    aes(
      linewidth =
        cout_accumule
    )
    
  ) +
  
  labs(
    
    title =
      "Chemins raffinés et coût accumulé",
    
    linewidth =
      "Coût accumulé"
    
  ) +
  
  theme_minimal()


print(
  carte_longueur
)


fichier_carte_cout <- file.path(
  
  DOSSIER_SORTIE_ETAPE5,
  
  "carte_chemins_cout_accumule.png"
  
)


ggsave(
  
  filename =
    fichier_carte_cout,
  
  plot =
    carte_longueur,
  
  width =
    10,
  
  height =
    8,
  
  dpi =
    300
  
)



# ==============================================================================
# 29. CARTE 3 - MISE EN EVIDENCE DE L'ITINERAIRE 18 -> 17
# ==============================================================================

# ------------------------------------------------------------------------------
# On sélectionne les sept segments constituant :
#
# 18 -> 52 -> 53 -> 54 -> 9 -> 55 -> 11 -> 17
#
# mais on les représente comme un seul itinéraire visuel.
# ------------------------------------------------------------------------------


segments_18_17_sf <- chemins_finaux_raffines %>%
  
  filter(
    
    patch_a %in%
      itineraire_18_17[-length(itineraire_18_17)] &
      
      patch_b %in%
      itineraire_18_17[-1]
    
  )


carte_18_17 <- ggplot() +
  
  geom_sf(
    
    data =
      parcelles_invekos_modele,
    
    fill =
      NA,
    
    color =
      "grey80",
    
    linewidth =
      0.1
    
  ) +
  
  geom_sf(
    
    data =
      patches,
    
    fill =
      NA,
    
    color =
      "black",
    
    linewidth =
      0.4
    
  ) +
  
  geom_sf(
    
    data =
      chemins_finaux_raffines,
    
    color =
      "grey70",
    
    linewidth =
      0.4
    
  ) +
  
  geom_sf(
    
    data =
      segments_18_17_sf,
    
    color =
      "blue",
    
    linewidth =
      1.2
    
  ) +
  
  labs(
    
    title =
      "Itinéraire 18 -> 17",
    
    subtitle =
      "18 -> 52 -> 53 -> 54 -> 9 -> 55 -> 11 -> 17"
    
  ) +
  
  theme_minimal()


print(
  carte_18_17
)


fichier_carte_18_17 <- file.path(
  
  DOSSIER_SORTIE_ETAPE5,
  
  "carte_itineraire_18_17.png"
  
)


ggsave(
  
  filename =
    fichier_carte_18_17,
  
  plot =
    carte_18_17,
  
  width =
    10,
  
  height =
    8,
  
  dpi =
    300
  
)



# ==============================================================================
# 30. GRAPHIQUES STATISTIQUES
# ==============================================================================

# ------------------------------------------------------------------------------
# 30.1 Longueur des connexions
# ------------------------------------------------------------------------------

graphique_longueurs <- ggplot(
  
  table_connexions_finales,
  
  aes(
    
    x =
      reorder(
        connexion,
        longueur_m
      ),
    
    y =
      longueur_m
    
  )
  
) +
  
  geom_col() +
  
  coord_flip() +
  
  labs(
    
    title =
      "Longueur des connexions",
    
    x =
      "Connexion",
    
    y =
      "Longueur (m)"
    
  ) +
  
  theme_minimal()


print(
  graphique_longueurs
)


ggsave(
  
  file.path(
    DOSSIER_SORTIE_ETAPE5,
    "graphique_longueurs_connexions.png"
  ),
  
  graphique_longueurs,
  
  width =
    10,
  
  height =
    8,
  
  dpi =
    300
  
)



# ------------------------------------------------------------------------------
# 30.2 Coût cumulé
# ------------------------------------------------------------------------------

graphique_couts <- ggplot(
  
  table_connexions_finales,
  
  aes(
    
    x =
      reorder(
        connexion,
        cout_accumule
      ),
    
    y =
      cout_accumule
    
  )
  
) +
  
  geom_col() +
  
  coord_flip() +
  
  labs(
    
    title =
      "Coût accumulé des connexions",
    
    x =
      "Connexion",
    
    y =
      "Coût accumulé"
    
  ) +
  
  theme_minimal()


print(
  graphique_couts
)


ggsave(
  
  file.path(
    DOSSIER_SORTIE_ETAPE5,
    "graphique_cout_accumule.png"
  ),
  
  graphique_couts,
  
  width =
    10,
  
  height =
    8,
  
  dpi =
    300
  
)



# ------------------------------------------------------------------------------
# 30.3 Nombre d'exploitations avant / après
# ------------------------------------------------------------------------------

donnees_graphique_fermes <- table_connexions_finales %>%
  
  select(
    
    connexion,
    
    nombre_fermes_avant,
    
    nombre_fermes_apres
    
  ) %>%
  
  tidyr::pivot_longer(
    
    cols =
      c(
        nombre_fermes_avant,
        nombre_fermes_apres
      ),
    
    names_to =
      "periode",
    
    values_to =
      "nombre_fermes"
    
  )


graphique_fermes <- ggplot(
  
  donnees_graphique_fermes,
  
  aes(
    
    x =
      connexion,
    
    y =
      nombre_fermes,
    
    fill =
      periode
    
  )
  
) +
  
  geom_col(
    position = "dodge"
  ) +
  
  coord_flip() +
  
  labs(
    
    title =
      "Nombre d'exploitations agricoles associées aux connexions",
    
    x =
      "Connexion",
    
    y =
      "Nombre d'exploitations",
    
    fill =
      "Situation"
    
  ) +
  
  theme_minimal()


print(
  graphique_fermes
)


ggsave(
  
  file.path(
    DOSSIER_SORTIE_ETAPE5,
    "graphique_fermes_avant_apres.png"
  ),
  
  graphique_fermes,
  
  width =
    10,
  
  height =
    8,
  
  dpi =
    300
  
)



# ==============================================================================
# 31. SAUVEGARDE DE L'ITINERAIRE 18 -> 17 COMME COUCHE UNIQUE
# ==============================================================================

# ------------------------------------------------------------------------------
# IMPORTANT :
#
# Les sept segments sont combinés uniquement pour créer une représentation
# spatiale unique de l'itinéraire 18 -> 17.
#
# Cette opération ne modifie PAS les chemins originaux.
# ------------------------------------------------------------------------------


geometries_18_17 <- st_geometry(
  segments_18_17_sf
)


itineraire_18_17_geom <- st_combine(
  geometries_18_17
)


itineraire_18_17_geom <- st_line_merge(
  itineraire_18_17_geom
)


itineraire_18_17_sf <- st_sf(
  
  connexion =
    "18 -> 17",
  
  itineraire =
    paste(
      itineraire_18_17,
      collapse = " -> "
    ),
  
  longueur_m =
    longueur_18_17,
  
  longueur_km =
    longueur_18_17 / 1000,
  
  cout_accumule =
    cout_accumule_18_17,
  
  cout_moyen =
    cout_moyen_18_17,
  
  nombre_segments =
    nrow(segments_18_17_sf),
  
  geometry =
    itineraire_18_17_geom
  
)



fichier_itineraire_18_17 <- file.path(
  
  DOSSIER_SORTIE_ETAPE5,
  
  "itineraire_18_17.gpkg"
  
)


if (
  file.exists(
    fichier_itineraire_18_17
  )
) {
  
  file.remove(
    fichier_itineraire_18_17
  )
  
}


st_write(
  
  itineraire_18_17_sf,
  
  fichier_itineraire_18_17,
  
  layer =
    "itineraire_18_17",
  
  quiet =
    TRUE
  
)



# ==============================================================================
# 32. RESUME FINAL DANS LA CONSOLE
# ==============================================================================

cat("\n")
cat("====================================================\n")
cat("ETAPE 5 TERMINEE\n")
cat("====================================================\n\n")


cat(
  "Nombre de connexions analysées : ",
  nrow(table_connexions_finales),
  "\n",
  sep = ""
)


cat(
  "Nombre de segments spatiaux conservés : ",
  nrow(chemins_finaux_raffines),
  "\n",
  sep = ""
)


cat(
  "Itinéraire spécial traité comme une seule connexion : ",
  paste(
    itineraire_18_17,
    collapse = " -> "
  ),
  "\n",
  sep = ""
)


cat(
  "\nLongueur totale 18 -> 17 : ",
  round(
    longueur_18_17,
    2
  ),
  " m\n",
  sep = ""
)


cat(
  "Coût cumulé 18 -> 17 : ",
  round(
    cout_accumule_18_17,
    4
  ),
  "\n",
  sep = ""
)


cat(
  "Nombre de fermes distinctes avant raffinement sur 18 -> 17 : ",
  nombre_fermes_18_17,
  "\n",
  sep = ""
)


cat(
  "Nombre de fermes distinctes après raffinement sur 18 -> 17 : ",
  nombre_fermes_18_17_apres,
  "\n\n",
  sep = ""
)


cat(
  "Tous les résultats ont été sauvegardés dans :\n",
  DOSSIER_SORTIE_ETAPE5,
  "\n\n"
)


cat("====================================================\n")
cat("FIN DU SCRIPT 05\n")
cat("====================================================\n")