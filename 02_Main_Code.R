# ==============================================================================
# MASTER'S THESIS - Reconnecting grazing patches (Hungarian Grey Cattle)
# Neusiedler See-Seewinkel National Park, Austria
#
# STEP 1 / 5: Project configuration + layer import + calculation of the
#             nearest boundary points between patches
#
# CHANGE COMPARED TO THE PREVIOUS VERSION:
# Centroids are no longer used. Each path must start/end at the precise point
# on the BOUNDARY of one patch that is closest to the boundary of the other
# patch to be connected. This point is therefore specific to EACH PAIR of
# patches, rather than a single point for each patch.
# ==============================================================================


# ------------------------------------------------------------------------------
# 0. PACKAGE INSTALLATION (run only once, then comment out
#    these lines by adding a # in front of each one, or delete them)
# ------------------------------------------------------------------------------

# install.packages("sf")
# install.packages("terra")
# install.packages("leastcostpath")
# install.packages("dplyr")
# install.packages("ggplot2")


# ------------------------------------------------------------------------------
# 1. LOADING LIBRARIES (run at each session)
# ------------------------------------------------------------------------------

library(sf)
library(terra)
library(leastcostpath)
library(dplyr)
library(ggplot2)


# ------------------------------------------------------------------------------
# 2. PROJECT CONFIGURATION
# ------------------------------------------------------------------------------

CRS_PROJET <- 31287   # MGI / Austria Lambert
DOSSIER_DONNEES <- "/Users/mattistalmant/Desktop/MT_POM/Data_POM"   # MODIFY this path to point to your data folder


# ------------------------------------------------------------------------------
# 3. IMPORTING LAYERS
# ------------------------------------------------------------------------------
zone_etude          <- st_read(file.path(DOSSIER_DONNEES, "ZOI.shp"))
patches             <- st_read(file.path(DOSSIER_DONNEES, "Grazing_Patches.shp"))
parcelles_invekos   <- st_read(file.path(DOSSIER_DONNEES, "Hull_data.shp"))
occurrences_points <- st_read(
  file.path(DOSSIER_DONNEES, "a17_spec_B_filtre.gpkg"),
  layer = "a17_pt_spec_filtre"
)

# ------------------------------------------------------------------------------
# 4. CRS HARMONIZATION
# ------------------------------------------------------------------------------
zone_etude          <- st_transform(zone_etude, CRS_PROJET)
patches             <- st_transform(patches, CRS_PROJET)
parcelles_invekos   <- st_transform(parcelles_invekos, CRS_PROJET)
occurrences_points     <- st_transform(occurrences_points, CRS_PROJET)


# ------------------------------------------------------------------------------
# 5. UNIQUE AND PERMANENT IDENTIFIER FOR EACH PATCH
# ------------------------------------------------------------------------------
#
# IMPORTANT:
#
# Existing identifiers must remain unchanged.
#
# The new patches must have identifiers 52, 53, 54 and 55.
#
# The script therefore NEVER recreates identifiers using seq_len().
#
# It retrieves the identifiers stored in the QGIS layer, then converts them
# to integers if the Shapefile imported them as text.
# ------------------------------------------------------------------------------


# ------------------------------------------------------------------------------
# 5.1. Check whether the patch_id column exists
# ------------------------------------------------------------------------------

if (!"patch_id" %in% names(patches)) {
  
  stop(
    "ERROR: the 'patch_id' column is missing from the ",
    "'Grazing_Patches.shp' layer.\n\n",
    "Create this column in QGIS and assign a permanent identifier ",
    "to each patch."
  )
  
}


# ------------------------------------------------------------------------------
# 5.2. Convert patch_id to numeric integers
# ------------------------------------------------------------------------------
#
# This conversion is essential.
#
# In a Shapefile, a column containing 1, 2, 3, etc. may be imported
# as text. For example:
#
# "1", "2", "3", ..., "55"
#
# The as.integer(as.character(...)) function converts these values into:
#
# 1, 2, 3, ..., 55
#
# IMPORTANT:
# This operation changes the column type.
# It does not recreate the identifiers or modify their values.
# ------------------------------------------------------------------------------

cat(
  "patch_id type before conversion:",
  paste(class(patches$patch_id), collapse = ", "),
  "\n"
)

patches$patch_id <- suppressWarnings(
  as.integer(
    as.character(
      patches$patch_id
    )
  )
)


cat(
  "patch_id type after conversion:",
  paste(class(patches$patch_id), collapse = ", "),
  "\n"
)


# ------------------------------------------------------------------------------
# 5.3. Check for values that could not be converted
# ------------------------------------------------------------------------------

if (anyNA(patches$patch_id)) {
  
  lignes_problematiques <- which(
    is.na(patches$patch_id)
  )
  
  stop(
    "ERROR: some 'patch_id' values are non-numeric ",
    "or missing.\n\n",
    "Problematic rows: ",
    paste(lignes_problematiques, collapse = ", "),
    "\n\n",
    "Check the patch_id values in QGIS."
  )
  
}


# ------------------------------------------------------------------------------
# 5.4. Check that identifiers are unique
# ------------------------------------------------------------------------------

if (anyDuplicated(patches$patch_id) > 0) {
  
  identifiants_dupliques <- unique(
    patches$patch_id[
      duplicated(patches$patch_id)
    ]
  )
  
  stop(
    "ERROR: several patches have the same patch_id.\n\n",
    "Duplicated identifiers: ",
    paste(identifiants_dupliques, collapse = ", "),
    "\n\n",
    "Each patch must have a unique identifier."
  )
  
}


# ------------------------------------------------------------------------------
# 5.5. Check the number of patches
# ------------------------------------------------------------------------------

nombre_patches <- nrow(patches)

cat(
  "Number of imported patches:",
  nombre_patches,
  "\n"
)

if (nombre_patches != 55) {
  
  stop(
    "ERROR: the script expects 55 patches after the addition of the four new ",
    "polygons, but ",
    nombre_patches,
    " patches were imported.\n\n",
    "Check that the Grazing_Patches.shp file contains the 51 original ",
    "patches and the 4 new ones."
  )
  
}


# ------------------------------------------------------------------------------
# 5.6. Check the expected identifiers
# ------------------------------------------------------------------------------
#
# The expected identifiers are:
#
# 1 to 51  = original patches
# 52 to 55 = new patches
# ------------------------------------------------------------------------------

identifiants_attendus <- seq_len(55)

identifiants_manquants <- setdiff(
  identifiants_attendus,
  patches$patch_id
)

identifiants_incorrects <- setdiff(
  patches$patch_id,
  identifiants_attendus
)


if (
  length(identifiants_manquants) > 0 ||
  length(identifiants_incorrects) > 0
) {
  
  stop(
    "ERROR: the patch identifiers do not match the expected sequence ",
    "from 1 to 55.\n\n",
    "Missing identifiers: ",
    ifelse(
      length(identifiants_manquants) == 0,
      "none",
      paste(identifiants_manquants, collapse = ", ")
    ),
    "\n",
    "Unexpected identifiers: ",
    ifelse(
      length(identifiants_incorrects) == 0,
      "none",
      paste(identifiants_incorrects, collapse = ", ")
    ),
    "\n\n",
    "Check the patch_id values in QGIS."
  )
  
}


# ------------------------------------------------------------------------------
# 5.7. Specific check for the four new patches
# ------------------------------------------------------------------------------

nouveaux_patch_id <- c(
  52L,
  53L,
  54L,
  55L
)

if (!all(nouveaux_patch_id %in% patches$patch_id)) {
  
  stop(
    "ERROR: the four new patches must have the identifiers ",
    "52, 53, 54 and 55."
  )
  
}


# ------------------------------------------------------------------------------
# 5.8. Final display of identifiers
# ------------------------------------------------------------------------------

cat(
  "Patch identifiers:",
  paste(sort(patches$patch_id), collapse = ", "),
  "\n"
)

cat(
  "Check successful: patch_id is numeric, unique and complete.\n"
)

cat(
  "The new patches are:",
  paste(nouveaux_patch_id, collapse = ", "),
  "\n\n"
)


# ==============================================================================
# 5.9. PATCH AREAS AND DISTANCE TO THE NEAREST PATCH (ENN)
# ==============================================================================

# Area of each patch in hectares
surface_ha <- as.numeric(
  units::set_units(
    st_area(patches),
    ha
  )
)

# Euclidean distances between all pairs of patches (in metres)
distances_m <- units::drop_units(
  st_distance(patches)
)

# Exclude the distance from each patch to itself
diag(distances_m) <- Inf

# For each patch, retain the minimum distance to another patch
enn_m <- apply(
  distances_m,
  1,
  min
)

# Create the table and rank patches from most to least isolated
table_enn_patches <- data.frame(
  ID = patches$patch_id,
  Surface_ha = surface_ha,
  ENN_m = enn_m
) %>%
  arrange(desc(ENN_m))

# Export the table
write.csv(
  table_enn_patches,
  file.path(
    DOSSIER_DONNEES,
    "ENN_surfaces_55_patches.csv"
  ),
  row.names = FALSE
)

cat(
  "Table of patch areas and ENN distances exported: ",
  file.path(DOSSIER_DONNEES, "ENN_surfaces_55_patches.csv"),
  "\n"
)

# ============================================================
# 6. DEFINITION OF PATCH PAIRS
# ============================================================

# ------------------------------------------------------------
# 6A. Original pairs: retain all existing pairs
# ------------------------------------------------------------

paires_initiales <- data.frame(
  patch_a = c(
    11,
    37,
    41,
    41,
    25,
    10,
    48,
    26,
    7,
    7,
    9,
    20,
    40
  ),
  
  patch_b = c(
    17,
    10,
    12,
    13,
    6,
    15,
    19,
    11,
    5,
    9,
    17,
    8,
    15
  )
)

# ------------------------------------------------------------
# 6B. New path to be added
#
# 18 → 52 → 53 → 54 → 9 → 55 → 11 → 17
# ------------------------------------------------------------

route_nouveaux_patches <- data.frame(
  ordre = 1:8,
  patch_id = c(
    18L,
    52L,
    53L,
    54L,
    9L,
    55L,
    11L,
    17L
  )
)

# ------------------------------------------------------------
# 6C. Convert the new path into successive pairs
# ------------------------------------------------------------

paires_nouveau_chemin <- data.frame(
  patch_a = route_nouveaux_patches$patch_id[
    -nrow(route_nouveaux_patches)
  ],
  patch_b = route_nouveaux_patches$patch_id[
    -1
  ]
)

# ------------------------------------------------------------
# 6E. Additional requested connections
# ------------------------------------------------------------

paires_supplementaires <- data.frame(
  patch_a = c(12L, 13L),
  patch_b = c(3L, 3L)
)

# ------------------------------------------------------------
# 6D. Combine the original pairs and the new path
# ------------------------------------------------------------

paires_patches <- bind_rows(
  paires_initiales,
  paires_nouveau_chemin,
  paires_supplementaires
) %>%
  distinct(patch_a, patch_b, .keep_all = TRUE)
# ------------------------------------------------------------
# 6E. Checks
# ------------------------------------------------------------

# Check the identifiers used
ids_utilises <- unique(
  c(
    paires_patches$patch_a,
    paires_patches$patch_b
  )
)

ids_invalides <- ids_utilises[
  !ids_utilises %in% patches$patch_id
]

if (length(ids_invalides) > 0) {
  stop(
    "The following identifiers used in the pairs ",
    "do not exist in the patches layer: ",
    paste(ids_invalides, collapse = ", ")
  )
}

# Check the new path
paires_attendues_nouveau_chemin <- data.frame(
  patch_a = c(18L, 52L, 53L, 54L, 9L, 55L, 11L),
  patch_b = c(52L, 53L, 54L, 9L, 55L, 11L, 17L)
)

if (!all(
  apply(
    paires_attendues_nouveau_chemin,
    1,
    function(x) {
      any(
        paires_patches$patch_a == as.integer(x[1]) &
        paires_patches$patch_b == as.integer(x[2])
      )
    }
  )
)) {
  stop(
    "The new path 18-52-53-54-9-55-11-17 ",
    "was not added correctly."
  )
}

cat("\nTotal number of pairs to reconnect:", nrow(paires_patches), "\n")

cat("\nPairs in the new path:\n")
print(paires_nouveau_chemin)

cat("\nAll pairs to reconnect:\n")
print(paires_patches)


# Check: all patch_id values mentioned in paires_patches must
# actually exist in the patches layer.

ids_manquants <- setdiff(
  unique(
    c(
      paires_patches$patch_a,
      paires_patches$patch_b
    )
  ),
  patches$patch_id
)

if (length(ids_manquants) > 0) {
  
  stop(
    "ERROR: the following patch_id values used in 'paires_patches' ",
    "do not exist in the 'patches' layer: ",
    paste(ids_manquants, collapse = ", ")
  )
}

cat("Number of patch pairs to connect:", nrow(paires_patches), "\n\n")


# ------------------------------------------------------------------------------
# 7. FUNCTION: NEAREST BOUNDARY POINTS BETWEEN TWO PATCHES
# ------------------------------------------------------------------------------

obtenir_points_bordure <- function(patch_a_geom, patch_b_geom) {
  
  # st_nearest_points creates a line connecting the two
  # nearest points between the two patches
  ligne_plus_courte <- st_nearest_points(
    patch_a_geom,
    patch_b_geom
  )
  
  # Extract the coordinates of the two endpoints of the line
  coordonnees <- st_coordinates(ligne_plus_courte)
  
  # First point = point located on patch A
  point_depart <- st_sfc(
    st_point(coordonnees[1, 1:2]),
    crs = st_crs(patch_a_geom)
  )
  
  # Last point = point located on patch B
  point_arrivee <- st_sfc(
    st_point(coordonnees[nrow(coordonnees), 1:2]),
    crs = st_crs(patch_b_geom)
  )
  
  list(
    depart = point_depart,
    arrivee = point_arrivee
  )
}

# ------------------------------------------------------------------------------
# 7B. CHECK THAT PATCH_ID MATCHES THE CORRESPONDING GEOMETRY
# ------------------------------------------------------------------------------

cat("\n")
cat("====================================================\n")
cat("CHECKING THE PATCHES USED\n")
cat("====================================================\n")

for (id in unique(
  c(
    paires_patches$patch_a,
    paires_patches$patch_b
  )
)) {
  
  nombre_geometries <- sum(
    patches$patch_id == id
  )
  
  cat(
    "patch_id ",
    id,
    " : ",
    nombre_geometries,
    " geometry/geometries\n",
    sep = ""
  )
  
  if (nombre_geometries != 1) {
    
    stop(
      "ERROR: patch_id ",
      id,
      " corresponds to ",
      nombre_geometries,
      " geometries in the 'patches' layer. ",
      "Each patch_id used must correspond to exactly one polygon."
    )
  }
}

cat(
  "patch_id / geometry check successful.\n\n"
)

# ------------------------------------------------------------------------------
# 8. CALCULATE THE BOUNDARY POINTS FOR EACH PAIR
# ------------------------------------------------------------------------------

if (nrow(paires_patches) > 0) {
  
  liste_points_depart <- vector(
    mode = "list",
    length = nrow(paires_patches)
  )
  
  liste_points_arrivee <- vector(
    mode = "list",
    length = nrow(paires_patches)
  )
  
  
  for (i in seq_len(nrow(paires_patches))) {
    
    id_a <- paires_patches$patch_a[i]
    id_b <- paires_patches$patch_b[i]
    
    
    # Select patch A
    geom_a <- patches[
      patches$patch_id == id_a,
    ]
    
    
    # Select patch B
    geom_b <- patches[
      patches$patch_id == id_b,
    ]
    
    
    # Safety check
    if (nrow(geom_a) != 1) {
      
      stop(
        "ERROR: patch_a ",
        id_a,
        " does not correspond to a single polygon. ",
        "Number of geometries found: ",
        nrow(geom_a)
      )
      
    }
    
    if (nrow(geom_b) != 1) {
      
      stop(
        "ERROR: patch_b ",
        id_b,
        " does not correspond to a single polygon. ",
        "Number of geometries found: ",
        nrow(geom_b)
      )
      
    }
    
    # Calculate the two boundary points
    points <- obtenir_points_bordure(
      st_geometry(geom_a),
      st_geometry(geom_b)
    )
    
    
    # Extract the first point
    liste_points_depart[[i]] <- points$depart[[1]]
    
    
    # Extract the second point
    liste_points_arrivee[[i]] <- points$arrivee[[1]]
    
  }
  
  
  # Convert the point lists into sfc_POINT objects
  
  geometries_depart <- st_sfc(
    liste_points_depart,
    crs = CRS_PROJET
  )
  
  geometries_arrivee <- st_sfc(
    liste_points_arrivee,
    crs = CRS_PROJET
  )
  
  
  # Create the final sf layer
  
  points_bordure <- st_sf(
    
    patch_a = as.integer(
      paires_patches$patch_a
    ),
    
    patch_b = as.integer(
      paires_patches$patch_b
    ),
    
    geometry_depart = geometries_depart,
    
    geometry_arrivee = geometries_arrivee,
    
    crs = CRS_PROJET
    
  )
  
  cat(
    "Boundary points calculated for",
    nrow(points_bordure),
    "patch pairs.\n\n"
  )
  
  
} else {
  
  points_bordure <- NULL
  
  cat(
    "paires_patches is empty: no boundary points to calculate.\n"
  )
  
}

# ------------------------------------------------------------------------------
# 9. CHECKS
# ------------------------------------------------------------------------------

cat("=== CRS CHECK ===\n")
cat("zone_etude:", st_crs(zone_etude)$input, "\n")
cat("patches:", st_crs(patches)$input, "\n")
cat("parcelles_invekos:", st_crs(parcelles_invekos)$input, "\n")
cat("occurrences_points:", st_crs(occurrences_points)$input, "\n")


cat("=== INVEKOS LAYER COLUMNS ===\n")
print(names(parcelles_invekos))
cat("\n-> Identify the EXACT column names for: gross margin, crop type,\n")
cat("   organic/conventional status, farm ID, land-use classification.\n")
cat("   We will use these names as they are in Step 2.\n\n")


# ------------------------------------------------------------------------------
# 10A. PATCH_ID IDENTIFICATION MAP
# ------------------------------------------------------------------------------
# This map displays ONLY the patches with their patch_id labels.
# It is used to visually identify which patches you want to connect, so that
# you can then fill in the "paires_patches" list in Step 6 above.

centroides_labels <- st_centroid(patches)   # used only to POSITION the text,
# it has no role in the model

ggplot() +
  geom_sf(data = zone_etude, fill = NA, color = "black", linewidth = 0.8) +
  geom_sf(data = patches, fill = "forestgreen", alpha = 0.5) +
  geom_sf_text(data = centroides_labels, aes(label = patch_id), size = 3, color = "black") +
  labs(title = "Patch identification",
       subtitle = "Use these patch_id values to build your list of pairs in Step 6") +
  theme_minimal()


# ------------------------------------------------------------------------------
# 10B. VISUAL CHECK OF THE BOUNDARY POINTS
# ------------------------------------------------------------------------------
# ------------------------------------------------------------------------------
# This map displays ONLY the patches with their patch_id labels.
# It is used to visually identify which patches you want to connect, so that
# you can then fill in the "paires_patches" list in Step 6 above.

centroides_labels <- st_centroid(patches)   # used only to POSITION the text,
# it has no role in the model

ggplot() +
  geom_sf(data = zone_etude, fill = NA, color = "black", linewidth = 0.8) +
  geom_sf(data = patches, fill = "forestgreen", alpha = 0.5) +
  geom_sf_text(data = centroides_labels, aes(label = patch_id), size = 3, color = "black") +
  labs(title = "Patch identification",
       subtitle = "Use these patch_id values to build your list of pairs in Step 6") +
  theme_minimal()


# ------------------------------------------------------------------------------
# 10B. VISUAL CHECK OF THE BOUNDARY POINTS
# ------------------------------------------------------------------------------
#
# This map displays:
#
# - the patches;
# - the segments between the boundary points;
# - the starting points;
# - the ending points;
# - the point occurrences.
#
# The orange segments are not yet the least-cost paths.
# They are only used to check the starting and ending points.
# ------------------------------------------------------------------------------

if (
  nrow(paires_patches) > 0 &&
  !is.null(points_bordure)
) {
  
  
  # ---------------------------------------------------------------------------
  # 10B.1. Creation of the check lines
  # ---------------------------------------------------------------------------
  
  liste_segments_controle <- vector(
    mode = "list",
    length = nrow(points_bordure)
  )
  
  
  for (i in seq_len(nrow(points_bordure))) {
    
    depart <- st_coordinates(
      points_bordure$geometry_depart[i]
    )
    
    arrivee <- st_coordinates(
      points_bordure$geometry_arrivee[i]
    )
    
    
    # Each line has two vertices:
    #
    # 1. the boundary point of patch A;
    # 2. the boundary point of patch B.
    
    coordonnees_ligne <- rbind(
      depart[1, 1:2],
      arrivee[1, 1:2]
    )
    
    
    liste_segments_controle[[i]] <- st_linestring(
      coordonnees_ligne
    )
    
  }
  
  
  # Convert the list into an sfc_LINESTRING object
  
  geometries_segments <- st_sfc(
    liste_segments_controle,
    crs = CRS_PROJET
  )
  
  
  # Create the sf layer containing the segments
  
  segments_controle <- st_sf(
    
    patch_a = points_bordure$patch_a,
    
    patch_b = points_bordure$patch_b,
    
    geometry = geometries_segments
    
  )
  
  # ---------------------------------------------------------------------------
  # 10B.2. Check map
  # ---------------------------------------------------------------------------
  
  ggplot() +
    
    geom_sf(
      data = zone_etude,
      fill = NA,
      color = "black",
      linewidth = 0.8
    ) +
    
    geom_sf(
      data = patches,
      fill = "forestgreen",
      alpha = 0.5
    ) +
    
    geom_sf(
      data = segments_controle,
      color = "orange",
      linewidth = 0.4,
      linetype = "dashed"
    ) +
    
    geom_sf(
      data = st_as_sf(
        points_bordure,
        sf_column_name = "geometry_depart"
      ),
      color = "darkgreen",
      size = 1
    ) +
    
    geom_sf(
      data = st_as_sf(
        points_bordure,
        sf_column_name = "geometry_arrivee"
      ),
      color = "blue",
      size = 1
    ) +
    
    geom_sf(
      data = occurrences_points,
      color = "red",
      size = 1,
      shape = 4
    ) +
    
    labs(
      title =
        "Check: nearest boundary points between patch pairs",
      
      subtitle =
        "Orange dashed lines = direct connection between boundaries, not the final path"
    ) +
    
    theme_minimal()
  
  
} else {
  
  cat(
    "paires_patches is empty: no check map to produce.\n"
  )
  
}
# ==============================================================================
# NEXT STEP (script 02): spatial join between patches and INVEKOS, followed by
# normalization of the cost variables, in preparation for the cost grid used
# by leastcostpath. The "depart"/"arrivee" points calculated here will be used
# as the origin/destination for create_lcp() on this grid.
# ==============================================================================



# ==============================================================================
# MASTER'S THESIS - Reconnecting grazing patches
# Hungarian Grey Cattle
# Neusiedler See-Seewinkel National Park, Austria
#
# STEP 2 / 5: Construction of the cost surface
#
# CURRENT MODEL VERSION:
#
# 1. The path must remain EXCLUSIVELY within INVEKOS parcels.
#
# 2. Parcels with:
#       - gross_marg = NA
#       - gross_marg <= 0
#    are temporarily FORBIDDEN for passage.
#
# 3. Polygon occurrences are NOT used.
#
# 4. Point occurrences receive a 10 m buffer.
#
# 5. An area close to a larger number of occurrences receives
#    a lower cost.
#
# IMPORTANT:
# Nb_F (number of farms crossed) is NOT calculated here.
# This variable depends on the complete path and will be calculated
# after the paths have been generated.
# ==============================================================================


# ------------------------------------------------------------------------------
# 1. LOADING LIBRARIES
# ------------------------------------------------------------------------------

library(sf)
library(terra)
library(dplyr)
library(ggplot2)


# ------------------------------------------------------------------------------
# 2. CHECKING THE REQUIRED DATA
# ------------------------------------------------------------------------------
# Script 01 must have been run before this script.

objets_necessaires <- c(
  "zone_etude",
  "patches",
  "parcelles_invekos_modele",
  "occurrences_points",
  "DOSSIER_DONNEES",
  "CRS_PROJET"
)

objets_manquants <- objets_necessaires[
  !objets_necessaires %in% ls()
]

if (length(objets_manquants) > 0) {
  
  stop(
    "ERROR: the following objects are missing from the R environment: ",
    paste(objets_manquants, collapse = ", "),
    "\n\nRun script 01 first."
  )
  
}

# ------------------------------------------------------------------------------
# USING THE PARCELS PREPARED FOR THE MODEL
# ------------------------------------------------------------------------------

# Script 01b processes the GRÜNBRACHE and GRÜNLANDBRACHE parcels
# and creates the parcelles_invekos_modele object.

parcelles_modele <- parcelles_invekos_modele
# ------------------------------------------------------------------------------
# 3. MODEL PARAMETERS
# ------------------------------------------------------------------------------

# Raster cell size
RESOLUTION <- 10

# Distance around each point occurrence
BUFFER_OCCURRENCES <- 10


# ------------------------------------------------------------------------------
# 4. WEIGHTING FACTORS
# ------------------------------------------------------------------------------
#
# ⚠️ TO BE DEFINED LATER
#
# To allow the script to run during testing, the two weights
# are temporarily set to the same value.
#
# IMPORTANT:
# These values do NOT yet represent a definitive methodological choice.

POIDS_GROSS_MARGIN <- 0.5
POIDS_OCCURRENCES  <- 0.5


# ------------------------------------------------------------------------------
# 5. GROSS MARGIN CHECK
# ------------------------------------------------------------------------------

cat("\n")
cat("====================================================\n")
cat("GROSS MARGIN CHECK\n")
cat("====================================================\n")

cat(
  "Total number of INVEKOS parcels:",
  nrow(parcelles_invekos_modele),
  "\n"
)
cat(
  "Parcels with gross_marg NA:",
  sum(is.na(parcelles_invekos_modele$gross_marg)),
  "\n"
)

cat(
  "Parcels with gross_marg <= 0:",
  sum(
    !is.na(parcelles_invekos_modele$gross_marg) &
      parcelles_invekos_modele$gross_marg <= 0
  ),
  "\n"
)


# ------------------------------------------------------------------------------
# 6. CREATION OF THE ALLOWED PARCELS
# ------------------------------------------------------------------------------
#
# A parcel can be used only if:
#
# gross_marg > 0
#
# NA, zero or negative parcels are excluded.

parcelles_autorisees <- parcelles_invekos_modele %>%
  filter(
    !is.na(gross_marg),
    gross_marg > 0
  )

cat(
  "Number of ALLOWED parcels:",
  nrow(parcelles_autorisees),
  "\n"
)

cat(
  "Number of FORBIDDEN parcels:",
  nrow(parcelles_invekos_modele) -
    nrow(parcelles_autorisees),
  "\n\n"
)


# Safety check

if (nrow(parcelles_autorisees) == 0) {
  
  stop(
    "ERROR: no allowed parcels were found."
  )
  
}

# ------------------------------------------------------------------------------
# 6B. CHECKING THE GROSS MARGIN DISTRIBUTION
# ------------------------------------------------------------------------------

cat("\n")
cat("====================================================\n")
cat("GROSS MARGIN DISTRIBUTION\n")
cat("====================================================\n")

# Number of distinct values
cat(
  "Number of distinct values:",
  length(unique(parcelles_autorisees$gross_marg)),
  "\n"
)

# Descriptive statistics
print(
  summary(parcelles_autorisees$gross_marg)
)

# Quantiles
print(
  quantile(
    parcelles_autorisees$gross_marg,
    probs = c(0, 0.25, 0.5, 0.75, 0.9, 0.95, 0.99, 1),
    na.rm = TRUE
  )
)

# ------------------------------------------------------------------------------
# 7. CREATION OF THE REFERENCE RASTER
# ------------------------------------------------------------------------------
#
# The raster covers the entire study area.
#
# However, only cells corresponding to allowed parcels
# will be retained at the end.

emprise <- ext(vect(zone_etude))

grille_reference <- rast(
  emprise,
  resolution = RESOLUTION,
  crs = paste0("EPSG:", CRS_PROJET)
)


cat("====================================================\n")
cat("REFERENCE GRID\n")
cat("====================================================\n")

cat(
  "Number of rows:",
  nrow(grille_reference),
  "\n"
)

cat(
  "Number of columns:",
  ncol(grille_reference),
  "\n"
)

cat(
  "Total number of cells:",
  ncell(grille_reference),
  "\n\n"
)


# ------------------------------------------------------------------------------
# 8. CREATION OF THE ALLOWED-AREA MASK
# ------------------------------------------------------------------------------
#
# All allowed parcels are assigned the value 1.
#
# Areas outside the allowed parcels remain NA.
#
# IMPORTANT:
# NA cells will be forbidden for the future path.

parcelles_autorisees_vect <- vect(parcelles_autorisees)

masque_invekos <- rasterize(
  parcelles_autorisees_vect,
  grille_reference,
  field = 1,
  background = NA,
  touches = FALSE
)


# Count the allowed cells

nombre_cellules_autorisees <- global(
  !is.na(masque_invekos),
  "sum",
  na.rm = TRUE
)[1, 1]


cat(
  "Number of allowed cells:",
  nombre_cellules_autorisees,
  "\n"
)


# ------------------------------------------------------------------------------
# 9. RASTERIZATION OF THE GROSS MARGIN
# ------------------------------------------------------------------------------
#
# Each cell receives the gross margin of the parcel it falls within.

raster_gross_margin <- rasterize(
  parcelles_autorisees_vect,
  grille_reference,
  field = "gross_marg",
  background = NA,
  touches = FALSE
)


# Explicitly apply the mask.
#
# This ensures that, even if unexpected behaviour occurs during rasterization,
# no cell outside an allowed parcel can receive
# a usable value.

raster_gross_margin <- mask(
  raster_gross_margin,
  masque_invekos
)


# Check

valeurs_gm <- values(
  raster_gross_margin,
  na.rm = TRUE
)


cat("\n")
cat("====================================================\n")
cat("GROSS MARGIN\n")
cat("====================================================\n")

cat(
  "Minimum:",
  min(valeurs_gm),
  "\n"
)

cat(
  "Maximum:",
  max(valeurs_gm),
  "\n"
)


# ------------------------------------------------------------------------------
# 10. NORMALIZATION OF THE GROSS MARGIN
# ------------------------------------------------------------------------------
#
# Formula:
#
# (value - minimum) / (maximum - minimum)
#
# Result:
#
# minimum = 0
# maximum = 1

gm_min <- min(valeurs_gm)
gm_max <- max(valeurs_gm)


if (gm_min == gm_max) {
  
  stop(
    "ERROR: all gross margin values are identical."
  )
  
}


gross_margin_normalise <- (
  raster_gross_margin - gm_min
) / (
  gm_max - gm_min
)


# Apply the mask once again to ensure that
# forbidden areas remain NA.

gross_margin_normalise <- mask(
  gross_margin_normalise,
  masque_invekos
)


# ------------------------------------------------------------------------------
# 11. CREATION OF BUFFERS AROUND OCCURRENCES
# ------------------------------------------------------------------------------
#
# Polygon occurrences are deliberately ignored.
#
# Each point occurrence receives a 10-metre buffer.

cat("\n")
cat("====================================================\n")
cat("OCCURRENCES\n")
cat("====================================================\n")

cat(
  "Number of point occurrences:",
  nrow(occurrences_points),
  "\n"
)


buffers_occurrences <- st_buffer(
  occurrences_points,
  dist = BUFFER_OCCURRENCES
)


# ------------------------------------------------------------------------------
# 12. RASTERIZATION OF OCCURRENCES
# ------------------------------------------------------------------------------
#
# We want to count the number of buffers intersecting each cell.
#
# A cell:
#
# 0 = no nearby occurrence
# 1 = close to one occurrence
# 2 = close to two occurrences
# etc.

buffers_occurrences_vect <- vect(buffers_occurrences)


raster_occurrences <- rasterize(
  buffers_occurrences_vect,
  grille_reference,
  field = 1,
  fun = "sum",
  background = 0,
  touches = TRUE
)


# Apply the INVEKOS mask.
#
# Occurrences located outside the allowed areas therefore
# have no effect on the cost calculation.

raster_occurrences <- mask(
  raster_occurrences,
  masque_invekos
)


# Check

valeurs_occ <- values(
  raster_occurrences,
  na.rm = TRUE
)


cat(
  "Maximum number of occurrences in a cell:",
  max(valeurs_occ),
  "\n"
)


# ------------------------------------------------------------------------------
# 13. NORMALIZATION OF OCCURRENCES
# ------------------------------------------------------------------------------
#
# 0 occurrences = 0
#
# Observed maximum number of occurrences = 1

occ_min <- min(valeurs_occ)
occ_max <- max(valeurs_occ)


if (occ_max == occ_min) {
  
  cat(
    "\nWARNING: there is no variation in the occurrence values.\n"
  )
  
  occurrences_normalise <- raster_occurrences * 0
  
} else {
  
  occurrences_normalise <- (
    raster_occurrences - occ_min
  ) / (
    occ_max - occ_min
  )
  
}


occurrences_normalise <- mask(
  occurrences_normalise,
  masque_invekos
)


# ------------------------------------------------------------------------------
# 14. CONSTRUCTION OF THE COST SURFACE
# ------------------------------------------------------------------------------
#
# CURRENT VERSION:
#
# cost =
#
# gross_margin_weight × normalized_gross_margin
#
# +
#
# occurrence_weight × (1 - normalized_occurrences)
#
#
# Therefore:
#
# High gross margin
# → high cost
#
# Many occurrences
# → lower cost

grille_cout <- (
  POIDS_GROSS_MARGIN *
    gross_margin_normalise
) +
  (
    POIDS_OCCURRENCES *
      (1 - occurrences_normalise)
  )


# ------------------------------------------------------------------------------
# 15. FINAL APPLICATION OF THE MASK
# ------------------------------------------------------------------------------
#
# This step definitively ensures that:
#
# outside allowed INVEKOS parcels = NA
#
# Therefore:
#
# passage is impossible.

grille_cout <- mask(
  grille_cout,
  masque_invekos
)

# ------------------------------------------------------------------------------
# 15A. GUARANTEE OF A STRICTLY POSITIVE COST
# ------------------------------------------------------------------------------
#
# leastcostpath must not receive any accessible cell with a cost
# lower than or equal to zero.
#
# Forbidden cells remain NA and are therefore NOT modified.
#
# Only accessible cells that may have a cost equal to zero
# are assigned a very small positive cost.

COUT_MINIMUM <- 0.001


# Identify accessible cells with a cost <= 0

grille_cout <- ifel(
  
  !is.na(grille_cout) &
    grille_cout <= 0,
  
  COUT_MINIMUM,
  
  grille_cout
  
)


# Reapply the mask as a safety measure.
#
# Forbidden areas must remain NA.

grille_cout <- mask(
  
  grille_cout,
  
  masque_invekos
  
)


# Immediate check

valeurs_cout_controle <- values(
  
  grille_cout,
  
  na.rm = TRUE
  
)


if (any(valeurs_cout_controle <= 0)) {
  
  stop(
    "ERROR: some accessible cells still have a cost <= 0 ",
    "after correction."
  )
  
}


cat(
  "\nStrictly positive minimum cost guaranteed:",
  min(valeurs_cout_controle),
  "\n\n"
)

# ==============================================================================
# 15B. CONNECTING ACCESSIBLE COMPONENTS SEPARATED BY SMALL OBSTACLES
# ==============================================================================
#
# OBJECTIVE
# --------
#
# Some allowed INVEKOS areas are separated by small gaps
# that are currently forbidden for passage:
#
# - roads;
# - ditches;
# - utility strips;
# - small areas not covered by an INVEKOS parcel;
# - other narrow discontinuities.
#
# These areas appear as NA cells in the cost grid.
#
# The model allows the creation of minimal artificial corridors
# ONLY when two accessible components are separated by a
# maximum distance of 50 metres.
#
# A gap greater than 50 metres remains impassable.
#
# IMPORTANT:
#
# This version uses a spatial search with a spatial index in order
# to avoid comparing every component with all the others.
# ==============================================================================


# ------------------------------------------------------------------------------
# 1. PARAMETERS
# ------------------------------------------------------------------------------

# Maximum distance allowing the creation of an artificial corridor.

DISTANCE_MAX_CORRIDOR <- 50


# Cost assigned to artificially opened cells.
#
# The normal cost surface ranges approximately between:
#
# 0.001 and 1
#
# A cost of 2 is therefore deliberately higher.
#
# The model will favour normal INVEKOS parcels and will use
# an artificial corridor only when necessary.

COUT_CORRIDOR <- 2




  # ------------------------------------------------------------------------------
# 2. IDENTIFICATION OF ACCESSIBLE CELLS
# ------------------------------------------------------------------------------
#
# Any cell whose cost is not NA is currently accessible.

zones_accessibles <- ifel(
  !is.na(grille_cout),
  1,
  NA
)


# ------------------------------------------------------------------------------
# 3. IDENTIFICATION OF CONNECTED COMPONENTS
# ------------------------------------------------------------------------------
#
# Each continuous group of accessible cells receives an identifier.
#
# directions = 8 means that cells are considered connected
# when they touch:
#
# - horizontally;
# - vertically;
# - diagonally.

composantes <- patches(
  zones_accessibles,
  directions = 8
)


# Retrieve the component identifiers.

ids_composantes <- unique(
  values(
    composantes,
    na.rm = TRUE
  )
)


nombre_composantes_initial <- length(
  ids_composantes
)


cat("\n")
cat("====================================================\n")
cat("CONNECTING ACCESSIBLE COMPONENTS\n")
cat("====================================================\n")

cat(
  "Initial number of accessible components:",
  nombre_composantes_initial,
  "\n"
)


# ------------------------------------------------------------------------------
# 4. CONVERSION OF COMPONENTS INTO POLYGONS
# ------------------------------------------------------------------------------
#
# Each raster component is converted into a polygon.
#
# dissolve = TRUE groups all cells belonging
# to the same component.

composantes_vect <- as.polygons(
  composantes,
  dissolve = TRUE,
  values = TRUE,
  na.rm = TRUE
)


# Convert to sf.

composantes_sf <- st_as_sf(
  composantes_vect
)


# ------------------------------------------------------------------------------
# 5. IDENTIFICATION OF THE COLUMN CONTAINING THE COMPONENT ID
# ------------------------------------------------------------------------------
#
# terra automatically assigns a column containing the value of each
# component.
#
# Here, we retrieve its name automatically.

colonnes_attributs <- setdiff(
  names(composantes_sf),
  attr(composantes_sf, "sf_column")
)


# Safety check.

if (length(colonnes_attributs) == 0) {
  
  stop(
    "ERROR: no component identification column was found."
  )
  
}


nom_colonne_composante <- colonnes_attributs[1]


# Create an explicit identifier.

composantes_sf$component_id <- seq_len(
  nrow(composantes_sf)
)


cat(
  "Number of components converted into polygons:",
  nrow(composantes_sf),
  "\n"
)


# ------------------------------------------------------------------------------
# 6. FAST SEARCH FOR NEARBY COMPONENTS
# ------------------------------------------------------------------------------
#
# Instead of calculating the distance between ALL components, we use
# st_is_within_distance().
#
# This function uses spatial indexing to directly identify
# components located at DISTANCE_MAX_CORRIDOR metres or less.
#
# This avoids computationally expensive exhaustive loops.

voisins_proches <- st_is_within_distance(
  composantes_sf,
  composantes_sf,
  dist = DISTANCE_MAX_CORRIDOR,
  sparse = TRUE
)


# ------------------------------------------------------------------------------
# 7. BUILDING THE UNIQUE LIST OF NEARBY PAIRS
# ------------------------------------------------------------------------------
#
# The same relationship appears twice:
#
# A -> B
# B -> A
#
# We retain only unique pairs.

paires_proches <- list()


compteur_paires <- 0


for (i in seq_along(voisins_proches)) {
  
  voisins_i <- voisins_proches[[i]]
  
  
  # Remove:
  #
  # - the component itself;
  # - pairs that have already been processed.
  
  voisins_i <- voisins_i[
    voisins_i > i
  ]
  
  
  if (length(voisins_i) > 0) {
    
    for (j in voisins_i) {
      
      compteur_paires <- compteur_paires + 1
      
      
      paires_proches[[compteur_paires]] <- c(
        i,
        j
      )
    }
  }
}


cat(
  "Number of component pairs located within <= ",
  DISTANCE_MAX_CORRIDOR,
  " m: ",
  compteur_paires,
  "\n",
  sep = ""
)


# ------------------------------------------------------------------------------
# 8. CREATION OF MINIMAL CORRIDORS
# ------------------------------------------------------------------------------
#
# For each nearby pair:
#
# 1. calculate the line between the two nearest points;
# 2. this line represents the minimal corridor;
# 3. check its length once again.
#
# The second check is deliberately retained as a safety measure.

corridors_liste <- list()


compteur_corridors <- 0


if (compteur_paires > 0) {
  
  for (k in seq_len(compteur_paires)) {
    
    i <- paires_proches[[k]][1]
    j <- paires_proches[[k]][2]
    
    
    geom_i <- st_geometry(
      composantes_sf[i, ]
    )
    
    
    geom_j <- st_geometry(
      composantes_sf[j, ]
    )
    
    
    # Line connecting the two nearest points.
    
    ligne_corridor <- st_nearest_points(
      geom_i,
      geom_j
    )
    
    
    # Calculate the actual corridor length.
    
    longueur_corridor <- as.numeric(
      st_length(
        ligne_corridor
      )
    )
    
    
    # Safety check:
    #
    # The corridor is retained only if its length is:
    #
    # > 0
    # <= 50 m
    
    if (
      !is.na(longueur_corridor) &&
      longueur_corridor > 0 &&
      longueur_corridor <= DISTANCE_MAX_CORRIDOR
    ) {
      
      compteur_corridors <- compteur_corridors + 1
      
      
      corridors_liste[[compteur_corridors]] <-
        ligne_corridor[[1]]
    }
  }
}


cat(
  "Number of corridors actually created:",
  compteur_corridors,
  "\n"
)


# ------------------------------------------------------------------------------
# 9. CONVERSION OF CORRIDORS INTO AN SF OBJECT
# ------------------------------------------------------------------------------

if (compteur_corridors > 0) {
  
  
  corridors_sf <- st_sf(
    
    corridor_id = seq_len(
      compteur_corridors
    ),
    
    geometry = st_sfc(
      corridors_liste,
      crs = st_crs(composantes_sf)
    )
  )
  
  
} else {
  
  
  corridors_sf <- NULL
  
}


# ------------------------------------------------------------------------------
# 10. RASTERIZATION OF CORRIDORS
# ------------------------------------------------------------------------------
#
# The corridors are converted into raster cells using the same grid as
# grille_cout.
#
# touches = TRUE selects all cells crossed
# or touched by a corridor.

if (!is.null(corridors_sf)) {
  
  
  corridors_vect <- vect(
    corridors_sf
  )
  
  
  raster_corridors <- rasterize(
    corridors_vect,
    grille_cout,
    field = 1,
    background = NA,
    touches = TRUE
  )
  
  
  # ---------------------------------------------------------------------------
  # 11. OPENING ONLY CELLS THAT ARE CURRENTLY FORBIDDEN
  # ---------------------------------------------------------------------------
  #
  # Cells that are already accessible retain their original cost.
  #
  # Only NA cells crossed by a corridor become accessible.
  
  cellules_a_ouvrir <- ifel(
    
    is.na(grille_cout) &
      !is.na(raster_corridors),
    
    1,
    
    0
  )
  
  
  # Assign the corridor cost.
  
  grille_cout <- ifel(
    
    cellules_a_ouvrir == 1,
    
    COUT_CORRIDOR,
    
    grille_cout
  )
  
  
} else {
  
  
  cat(
    "No corridor has been added to the cost grid.\n"
  )
}


# ------------------------------------------------------------------------------
# 12. CHECKING THE NUMBER OF OPENED CELLS
# ------------------------------------------------------------------------------

nombre_cellules_corridor <- sum(
  values(
    grille_cout
  ) == COUT_CORRIDOR,
  
  na.rm = TRUE
)


cat(
  "Number of artificially opened cells:",
  nombre_cellules_corridor,
  "\n"
)


cat(
  "Maximum allowed distance:",
  DISTANCE_MAX_CORRIDOR,
  "m\n"
)


cat(
  "Cost assigned to corridors:",
  COUT_CORRIDOR,
  "\n"
)


# ------------------------------------------------------------------------------
# 13. CHECKING THE NUMBER OF COMPONENTS AFTER ADDING CORRIDORS
# ------------------------------------------------------------------------------
#
# This check is important.
#
# It shows whether the corridors have actually reconnected some
# previously isolated areas.

zones_accessibles_apres_corridors <- ifel(
  !is.na(grille_cout),
  1,
  NA
)


composantes_apres_corridors <- patches(
  zones_accessibles_apres_corridors,
  directions = 8
)


ids_composantes_apres <- unique(
  values(
    composantes_apres_corridors,
    na.rm = TRUE
  )
)


nombre_composantes_apres <- length(
  ids_composantes_apres
)

cat(
  "Number of components after corridor creation:",
  nombre_composantes_apres,
  "\n"
)


cat(
  "Reduction in the number of components:",
  nombre_composantes_initial -
    nombre_composantes_apres,
  "\n\n"
)


# ------------------------------------------------------------------------------
# 14. CORRIDOR CHECK MAP
# ------------------------------------------------------------------------------

grille_cout_controle_df <- as.data.frame(
  grille_cout,
  xy = TRUE,
  na.rm = TRUE
)


names(
  grille_cout_controle_df
)[3] <- "cout"


ggplot() +
  
  geom_raster(
    
    data = grille_cout_controle_df,
    
    aes(
      x = x,
      y = y,
      fill = cout
    )
  ) +
  
  geom_sf(
    
    data = patches,
    
    fill = NA,
    
    color = "white",
    
    linewidth = 0.3
  ) +
  
  {
    
    if (!is.null(corridors_sf)) {
      
      geom_sf(
        
        data = corridors_sf,
        
        color = "cyan",
        
        linewidth = 0.4
      )
    }
  } +
  
  coord_sf() +
  
  labs(
    
    title =
      "Cost surface after connecting small discontinuities",
    
    subtitle =
      paste0(
        "Corridors created only when two components are separated by <= ",
        DISTANCE_MAX_CORRIDOR,
        " m"
      ),
    
    fill = "Cost"
  ) +
  
  theme_minimal()


# ------------------------------------------------------------------------------
# 15. END OF CORRIDOR PROCESSING
# ------------------------------------------------------------------------------

cat("====================================================\n")
cat("CORRIDORS COMPLETED\n")
cat("====================================================\n\n")

# ==============================================================================
# DIAGNOSTIC 1 - CONNECTED COMPONENTS AFTER CORRIDOR CREATION
# ==============================================================================
#
# Objective:
# Identify accessible areas that remain separated from one another
# after the creation of artificial corridors of <= 50 m.
#
# One component = one continuous group of accessible cells.
#
# NA cells remain forbidden and are not included in the components.
# ==============================================================================


cat("\n")
cat("====================================================\n")
cat("ACCESSIBLE COMPONENTS DIAGNOSTIC\n")
cat("====================================================\n")


# ------------------------------------------------------------------------------
# 1. CREATION OF A BINARY ACCESSIBILITY RASTER
# ------------------------------------------------------------------------------
#
# 1 = accessible cell
# NA = forbidden cell
#

raster_accessible <- ifel(
  !is.na(grille_cout),
  1,
  NA
)


# ------------------------------------------------------------------------------
# 2. IDENTIFICATION OF CONNECTED COMPONENTS
# ------------------------------------------------------------------------------
#
# directions = 8 means that a cell can be connected:
#
# - horizontally
# - vertically
# - diagonally
#
# This choice is consistent with movement across a raster.
#

composantes <- patches(
  raster_accessible,
  directions = 8,
  zeroAsNA = TRUE,
  allowGaps = FALSE
)


# ------------------------------------------------------------------------------
# 3. TOTAL NUMBER OF COMPONENTS
# ------------------------------------------------------------------------------

nombre_composantes <- global(
  composantes,
  "max",
  na.rm = TRUE
)[1, 1]


cat(
  "Number of remaining accessible components:",
  nombre_composantes,
  "\n\n"
)

# ------------------------------------------------------------------------------
# 5D. BUILDING THE ACCESSIBLE-CELL LAYER
# ------------------------------------------------------------------------------
# Each non-NA cell in the cost grid becomes a point (its centre),
# with its cell number retained. This is the layer on which
# st_nearest_feature() will search, for each boundary point, for the
# nearest accessible cell.

toutes_valeurs   <- terra::values(grille_cout, mat = FALSE)
cellules_valides <- which(!is.na(toutes_valeurs))
coords_valides   <- terra::xyFromCell(grille_cout, cellules_valides)

points_accessibles <- st_as_sf(
  data.frame(
    cellule = cellules_valides,
    x = coords_valides[, 1],
    y = coords_valides[, 2]
  ),
  coords = c("x", "y"),
  crs = CRS_PROJET
)

cat("Number of accessible cells available for snapping:",
    nrow(points_accessibles), "\n\n")

# ------------------------------------------------------------------------------
# 4. NUMBER OF CELLS PER COMPONENT
# ------------------------------------------------------------------------------

# terra::freq() returns the frequencies of the values present in the raster.
#
# In our case:
#
# - value = component identifier
# - count = number of cells belonging to that component
#
# The optional "layer" column is removed because it is not needed
# for the diagnostic.

table_composantes <- as.data.frame(
  terra::freq(
    composantes
  )
)


# We retain only:
#
# - the component identifier
# - the number of cells

table_composantes <- table_composantes %>%
  select(
    composante_id = value,
    nombre_cellules = count
  )

# ------------------------------------------------------------------------------
# 5. AREA CALCULATION
# ------------------------------------------------------------------------------
#
# The resolution is 10 m.
#
# One cell = 10 x 10 = 100 m².
#

surface_cellule_m2 <- RESOLUTION^2


table_composantes$surface_m2 <-
  table_composantes$nombre_cellules *
  surface_cellule_m2


table_composantes$surface_ha <-
  table_composantes$surface_m2 / 10000


# ------------------------------------------------------------------------------
# 6. SORTING FROM LARGEST TO SMALLEST
# ------------------------------------------------------------------------------

table_composantes <- table_composantes %>%
  arrange(
    desc(nombre_cellules)
  )


# ------------------------------------------------------------------------------
# 7. DISPLAYING THE RESULTS
# ------------------------------------------------------------------------------

cat("SIZE OF ACCESSIBLE COMPONENTS:\n\n")

print(
  table_composantes
)


# ------------------------------------------------------------------------------
# 8. IDENTIFICATION OF THE MAIN COMPONENT
# ------------------------------------------------------------------------------

composante_principale <-
  table_composantes$composante_id[1]


cat("\n")

cat(
  "Main component:",
  composante_principale,
  "\n"
)

cat(
  "Number of cells:",
  table_composantes$nombre_cellules[1],
  "\n"
)

cat(
  "Approximate area (ha):",
  round(
    table_composantes$surface_ha[1],
    2
  ),
  "\n\n"
)

# ------------------------------------------------------------------------------
# 9. MAP OF THE REMAINING COMPONENTS
# ------------------------------------------------------------------------------

composantes_df <- as.data.frame(
  composantes,
  xy = TRUE,
  na.rm = TRUE
)


names(composantes_df)[3] <- "composante_id"


ggplot() +
  
  geom_raster(
    data = composantes_df,
    aes(
      x = x,
      y = y,
      fill = factor(composante_id)
    )
  ) +
  
  geom_sf(
    data = patches,
    fill = NA,
    color = "black",
    linewidth = 0.25
  ) +
  
  coord_sf() +
  
  labs(
    title =
      "Accessible components after corridor creation",
    
    subtitle =
      paste(
        nombre_composantes,
        "accessible components remaining"
      ),
    
    fill =
      "Component"
  ) +
  
  theme_minimal()

# ------------------------------------------------------------------------------
# 16. CHECKING THE FINAL VALUES
# ------------------------------------------------------------------------------

valeurs_cout <- values(
  grille_cout,
  na.rm = TRUE
)


cat("\n")
cat("====================================================\n")
cat("FINAL COST SURFACE\n")
cat("====================================================\n")

cat(
  "Minimum cost:",
  min(valeurs_cout),
  "\n"
)

cat(
  "Maximum cost:",
  max(valeurs_cout),
  "\n"
)

cat(
  "Number of accessible cells:",
  sum(!is.na(values(grille_cout))),
  "\n\n"
)


# ------------------------------------------------------------------------------
# 17. MAP 1: ALLOWED AND FORBIDDEN PARCELS
# ------------------------------------------------------------------------------

parcelles_invekos_modele$statut_modele <- ifelse(
  !is.na(parcelles_invekos_modele$gross_marg) &
    parcelles_invekos_modele$gross_marg > 0,
  "Allowed",
  "Forbidden"
)

ggplot() +
  
  geom_sf(
    data = parcelles_invekos_modele,
    aes(fill = statut_modele),
    color = NA
  ) +
  
  geom_sf(
    data = patches,
    fill = NA,
    color = "black",
    linewidth = 0.3
  ) +
  
  coord_sf() +
  
  labs(
    title = "Parcels accessible to the model",
    subtitle =
      "Accessible: gross margin > 0 | Forbidden: NA or gross margin <= 0",
    fill = "Status"
  ) +
  
  theme_minimal()

# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# 17B. GROSS MARGIN CLASSIFICATION FOR THE DESCRIPTIVE MAP
# ------------------------------------------------------------------------------
#
# Gross margin remains a continuous quantitative variable in the LCP model.
# This classification is used only to improve the readability
# of its cartographic representation.
#
# It therefore does not modify the gross_margin_normalise variable used
# to construct the cost surface.


# Convert the raster into a dataframe for cartographic representation

gross_margin_df <- as.data.frame(
  gross_margin_normalise,
  xy = TRUE,
  na.rm = TRUE
)

names(gross_margin_df)[3] <- "gross_margin_normalise"


# Define the boundaries of the five classes based on quantiles

bornes_gm <- quantile(
  gross_margin_df$gross_margin_normalise,
  probs = seq(0, 1, length.out = 6),
  na.rm = TRUE
)


# Remove any duplicate class boundaries

bornes_gm <- unique(bornes_gm)


# Assign a class to each cell

gross_margin_df$gross_margin_classe <- cut(
  gross_margin_df$gross_margin_normalise,
  breaks = bornes_gm,
  include.lowest = TRUE,
  labels = FALSE
)


# Create labels corresponding to the value intervals

etiquettes_gm <- paste0(
  round(bornes_gm[-length(bornes_gm)], 2),
  " – ",
  round(bornes_gm[-1], 2)
)

# ------------------------------------------------------------------------------
# 18. MAP 2: DISTRIBUTION OF NORMALIZED GROSS MARGIN
# ------------------------------------------------------------------------------

ggplot() +
  
  geom_raster(
    data = gross_margin_df,
    aes(
      x = x,
      y = y,
      fill = factor(gross_margin_classe)
    )
  ) +
  
  geom_sf(
    data = patches,
    fill = NA,
    color = "white",
    linewidth = 0.3
  ) +
  
  scale_fill_viridis_d(
    name = "Normalized\ngross margin",
    labels = etiquettes_gm
  ) +
  
  coord_sf() +
  
  labs(
    title = "Distribution of normalized gross margin",
    subtitle = "Classification into five quantile classes"
  ) +
  
  theme_minimal()

# ------------------------------------------------------------------------------
# 20. MAP 4: FINAL COST SURFACE
# ------------------------------------------------------------------------------

grille_cout_df <- as.data.frame(
  grille_cout,
  xy = TRUE,
  na.rm = TRUE
)

names(grille_cout_df)[3] <- "cout"


ggplot() +
  
  geom_raster(
    data = grille_cout_df,
    aes(
      x = x,
      y = y,
      fill = cout
    )
  ) +
  
  geom_sf(
    data = patches,
    fill = NA,
    color = "white",
    linewidth = 0.4
  ) +
  
  scale_fill_viridis_c(
    name = "Cost",
    option = "magma"
  ) +
  
  coord_sf() +
  
  labs(
    title = "Final cost surface",
    subtitle =
      "Only allowed INVEKOS parcels are accessible"
  ) +
  
  theme_minimal()


# ------------------------------------------------------------------------------
# 21. SAVING THE RESULTS
# ------------------------------------------------------------------------------

# Main cost surface

chemin_grille_cout <- file.path(
  DOSSIER_DONNEES,
  "grille_cout.tif"
)


writeRaster(
  grille_cout,
  chemin_grille_cout,
  overwrite = TRUE
)


# Mask of accessible areas

chemin_masque <- file.path(
  DOSSIER_DONNEES,
  "masque_invekos_autorise.tif"
)


writeRaster(
  masque_invekos,
  chemin_masque,
  overwrite = TRUE
)


# Normalized gross margin

chemin_gm <- file.path(
  DOSSIER_DONNEES,
  "gross_margin_normalise.tif"
)


writeRaster(
  gross_margin_normalise,
  chemin_gm,
  overwrite = TRUE
)


# Normalized occurrences

chemin_occ <- file.path(
  DOSSIER_DONNEES,
  "occurrences_normalisees.tif"
)


writeRaster(
  occurrences_normalise,
  chemin_occ,
  overwrite = TRUE
)


cat("\n")
cat("====================================================\n")
cat("SCRIPT 02 COMPLETED\n")
cat("====================================================\n")

cat(
  "Cost surface:",
  chemin_grille_cout,
  "\n"
)

cat(
  "INVEKOS mask:",
  chemin_masque,
  "\n"
)

cat(
  "Gross margin:",
  chemin_gm,
  "\n"
)

cat(
  "Occurrences:",
  chemin_occ,
  "\n"
)

cat("\n")


# ==============================================================================
# NEXT STEP:
#
# SCRIPT 03
#
# Calculation of least-cost paths using leastcostpath.
#
# The paths must remain exclusively within the non-NA cells
# of the cost grid.
# ==============================================================================

cat(
  "Maximum number of occurrences in a cell:",
  max(valeurs_occ),
  
  "\n"
)