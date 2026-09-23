# ============================================================
# FILTRAGE DES OCCURRENCES A17_SPEC_B
# ============================================================
# Objectif :
# 1. Lire uniquement la couche de points a17_pt_spec
# 2. Exclure les géométries polygonales
# 3. Garder uniquement les points situés dans la ZOI
# 4. Garder uniquement les 17 espèces ciblées
# 5. Exporter le résultat dans un nouveau GeoPackage
#
# Colonne contenant le nom de l'espèce : nameori
# CRS du projet : EPSG:31287
# ============================================================


# ------------------------------------------------------------
# 1. Packages
# ------------------------------------------------------------

library(sf)
library(dplyr)


# ------------------------------------------------------------
# 2. Paramètres
# ------------------------------------------------------------

CRS_PROJET <- 31287

DOSSIER_DONNEES <- path.expand("~/Desktop/Data_POM")

# Données d'occurrences
FICHIER_OCCURRENCES <- file.path(
  DOSSIER_DONNEES,
  "a17_spec_B.gpkg"
)

COUCHE_OCCURRENCES <- "a17_pt_spec"

# Zone d'étude
FICHIER_ZOI <- file.path(
  DOSSIER_DONNEES,
  "ZOI.shp"
)

# Fichier de sortie
FICHIER_SORTIE <- file.path(
  DOSSIER_DONNEES,
  "a17_spec_B_filtre.gpkg"
)

COUCHE_SORTIE <- "a17_pt_spec_filtre"


# ------------------------------------------------------------
# 3. Espèces à conserver
# ------------------------------------------------------------

especes_cibles <- c(
  "Bombina bombina",
  "Bombina variegata",
  "Bufotes viridis",
  "Hyla arborea",
  "Mustela eversmanni",
  "Mustela putorius",
  "Myotis blythii",
  "Myotis emarginatus",
  "Myotis nattereri",
  "Nyctalus noctula",
  "Pipistrellus pipistrellus",
  "Plecotus austriacus",
  "Rana arvalis",
  "Rhinolophus ferrumequinum",
  "Rhinolophus hipposideros",
  "Spermophilus citellus",
  "Triturus dobrogicus"
)


# ------------------------------------------------------------
# 4. Vérification des fichiers d'entrée
# ------------------------------------------------------------

if (!file.exists(FICHIER_OCCURRENCES)) {
  stop(
    "ERREUR : le fichier d'occurrences est introuvable :\n",
    FICHIER_OCCURRENCES
  )
}

if (!file.exists(FICHIER_ZOI)) {
  stop(
    "ERREUR : le fichier de zone d'étude est introuvable :\n",
    FICHIER_ZOI
  )
}


# ------------------------------------------------------------
# 5. Lecture des données
# ------------------------------------------------------------

cat("Lecture des occurrences...\n")

occurrences <- st_read(
  FICHIER_OCCURRENCES,
  layer = COUCHE_OCCURRENCES,
  quiet = TRUE
)

cat("Nombre initial d'entités :", nrow(occurrences), "\n")


cat("Lecture de la zone d'étude...\n")

zone_etude <- st_read(
  FICHIER_ZOI,
  quiet = TRUE
)


# ------------------------------------------------------------
# 6. Vérification de la colonne d'espèce
# ------------------------------------------------------------

if (!"nameori" %in% names(occurrences)) {
  stop(
    "ERREUR : la colonne 'nameori' n'existe pas dans la table attributaire.\n",
    "Colonnes disponibles : ",
    paste(names(occurrences), collapse = ", ")
  )
}


# ------------------------------------------------------------
# 7. Suppression des géométries polygonales
# ------------------------------------------------------------
# La couche source peut contenir des polygones et des points.
# On conserve STRICTEMENT les géométries de type POINT.

types_geom <- as.character(st_geometry_type(occurrences))

cat("\nTypes de géométrie présents avant filtrage :\n")
print(table(types_geom))

occurrences <- occurrences[
  st_geometry_type(occurrences) == "POINT",
]

cat(
  "Nombre d'occurrences après suppression des géométries non ponctuelles :",
  nrow(occurrences),
  "\n"
)


# ------------------------------------------------------------
# 8. Harmonisation du système de coordonnées
# ------------------------------------------------------------

if (is.na(st_crs(occurrences))) {
  stop("ERREUR : le CRS de la couche d'occurrences n'est pas défini.")
}

if (is.na(st_crs(zone_etude))) {
  stop("ERREUR : le CRS de la ZOI n'est pas défini.")
}

occurrences <- st_transform(
  occurrences,
  crs = CRS_PROJET
)

zone_etude <- st_transform(
  zone_etude,
  crs = CRS_PROJET
)


# ------------------------------------------------------------
# 9. Filtrage sur les espèces
# ------------------------------------------------------------

cat("\nFiltrage des espèces...\n")

# Suppression des espaces inutiles autour du nom
occurrences$nameori <- trimws(as.character(occurrences$nameori))

occurrences <- occurrences %>%
  filter(nameori %in% especes_cibles)

cat(
  "Nombre d'occurrences après filtrage des espèces :",
  nrow(occurrences),
  "\n"
)


# ------------------------------------------------------------
# 10. Filtrage géographique sur la ZOI
# ------------------------------------------------------------

cat("\nFiltrage géographique sur la ZOI...\n")

# Union de la ZOI afin de disposer d'une seule géométrie de référence
zone_etude_union <- st_union(zone_etude)

# st_intersects conserve également les points situés exactement
# sur la limite de la zone d'étude.
dans_zoi <- lengths(
  st_intersects(
    occurrences,
    zone_etude_union
  )
) > 0

occurrences <- occurrences[dans_zoi, ]

cat(
  "Nombre d'occurrences après filtrage géographique :",
  nrow(occurrences),
  "\n"
)


# ------------------------------------------------------------
# 11. Vérifications finales
# ------------------------------------------------------------

if (nrow(occurrences) == 0) {
  stop(
    "ERREUR : aucune occurrence ne reste après les trois filtres."
  )
}

# Vérification : uniquement des points
if (!all(st_geometry_type(occurrences) == "POINT")) {
  stop(
    "ERREUR : des géométries autres que POINT sont encore présentes."
  )
}

# Vérification : uniquement les espèces demandées
especes_finales <- unique(occurrences$nameori)

especes_non_autorisees <- setdiff(
  especes_finales,
  especes_cibles
)

if (length(especes_non_autorisees) > 0) {
  stop(
    "ERREUR : des espèces non autorisées sont encore présentes : ",
    paste(especes_non_autorisees, collapse = ", ")
  )
}

# Vérification géographique
hors_zoi <- lengths(
  st_intersects(
    occurrences,
    zone_etude_union
  )
) == 0

if (any(hors_zoi)) {
  stop(
    "ERREUR : certaines occurrences sont encore hors de la ZOI."
  )
}


# ------------------------------------------------------------
# 12. Résumé final
# ------------------------------------------------------------

cat("\n============================================\n")
cat("RÉSULTAT DU FILTRAGE\n")
cat("============================================\n")

cat(
  "Nombre final d'occurrences :",
  nrow(occurrences),
  "\n"
)

cat(
  "Nombre d'espèces conservées :",
  length(unique(occurrences$nameori)),
  "\n\n"
)

cat("Occurrences par espèce :\n")
print(
  occurrences %>%
    st_drop_geometry() %>%
    count(nameori, sort = TRUE)
)

cat("\nEspèces présentes dans le résultat :\n")
print(sort(unique(occurrences$nameori)))


# ------------------------------------------------------------
# 13. Suppression de l'ancien fichier de sortie
# ------------------------------------------------------------

if (file.exists(FICHIER_SORTIE)) {
  cat(
    "\nUn fichier de sortie existe déjà. Suppression :\n",
    FICHIER_SORTIE,
    "\n"
  )
  
  file.remove(FICHIER_SORTIE)
}


# ------------------------------------------------------------
# 14. Export du GeoPackage
# ------------------------------------------------------------

cat("\nÉcriture du GeoPackage filtré...\n")

st_write(
  occurrences,
  dsn = FICHIER_SORTIE,
  layer = COUCHE_SORTIE,
  driver = "GPKG",
  quiet = TRUE
)


# ------------------------------------------------------------
# 15. Vérification de l'export
# ------------------------------------------------------------

if (!file.exists(FICHIER_SORTIE)) {
  stop(
    "ERREUR : le fichier GeoPackage n'a pas été créé."
  )
}

cat("\n============================================\n")
cat("EXPORT TERMINÉ AVEC SUCCÈS\n")
cat("============================================\n")

cat(
  "Fichier :",
  FICHIER_SORTIE,
  "\n"
)

cat(
  "Couche :",
  COUCHE_SORTIE,
  "\n"
)

cat(
  "CRS : EPSG:",
  CRS_PROJET,
  "\n"
)

cat(
  "Nombre d'occurrences :",
  nrow(occurrences),
  "\n"
)

cat(
  "Nombre d'espèces :",
  length(unique(occurrences$nameori)),
  "\n"
)

cat("\nLe fichier peut maintenant être importé directement dans QGIS.\n")
