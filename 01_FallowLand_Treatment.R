
# SCRIPT 01
# Fallow land treatment
# 
# Objective:
# Parcels which crop_name is :
#
#   - GRÜNBRACHE
#   - GRÜNLANDBRACHE
#
# temporarily receives :
#
#   1. Most common crop_name amongst the neighbouring parcels
#   2. A gross_marg corresponding to the average of the gross margins
#      of neighbouring parcels belonging to this predominant crop
#
# New object: parcelles_invekos_modele
#
# This object will be used in 02
# ==============================================================================


# ------------------------------------------------------------------------------
# 1. VERIFICATION OF REQUIRED DATA 
# ------------------------------------------------------------------------------


if (!exists("parcelles_invekos")) {
  
  stop(
    "ERROR: the object 'parcelles_invekos' does not exist.\n",
    "Run script 01 first."
  )
  
}

# ------------------------------------------------------------------------------
# 2. LOADING PACKAGES 
# ------------------------------------------------------------------------------

library(sf)
library(dplyr)


# ------------------------------------------------------------------------------
# 3. CREATING A COPY OF "parcelles_invekos"
# ------------------------------------------------------------------------------


parcelles_invekos_modele <- parcelles_invekos


# ------------------------------------------------------------------------------
# 4. IDENTIFICATION OF FALLOW PARCELS 
# ------------------------------------------------------------------------------

types_jachere <- c(
  "GRÜNBRACHE",
  "GRÜNLANDBRACHE"
)


parcelles_jachere <- parcelles_invekos_modele %>%
  filter(
    crop_name %in% types_jachere
  )


cat("\n")
cat("====================================================\n")
cat("FALLOW PARCEL TREATMENT\n")
cat("====================================================\n")

cat(
  "Total number of INVEKOS parcels:",
  nrow(parcelles_invekos_modele),
  "\n"
)

cat(
  "Number of GRÜNBRACHE or GRÜNLANDBRACHE parcels:",
  nrow(parcelles_jachere),
  "\n\n"
)


# Check

if (nrow(parcelles_jachere) == 0) {
  
  warning(
    "No GRÜNBRACHE or GRÜNLANDBRACHE parcels were found."
  )
  
}


# ------------------------------------------------------------------------------
# 5. CREATION OF MONITORING COLUMNS 
# ------------------------------------------------------------------------------


parcelles_invekos_modele$crop_name_original <-
  parcelles_invekos_modele$crop_name

parcelles_invekos_modele$gross_marg_original <-
  parcelles_invekos_modele$gross_marg


# Column indicating whether the parcel has been modified.

parcelles_invekos_modele$jachere_traitee <- FALSE


# ------------------------------------------------------------------------------
# 6. IDENTIFICATION OF PARCELS TO PROCESS
# ------------------------------------------------------------------------------

indices_jachere <- which(
  parcelles_invekos_modele$crop_name %in% types_jachere
)


# ------------------------------------------------------------------------------
# 7. TREATMENT OF FALLOW PARCELS 
# ------------------------------------------------------------------------------

for (i in indices_jachere) {
  
  
  # --------------------------------------------------------------------------
  # 7.1 Currently processed parcel
  # --------------------------------------------------------------------------
  
  parcelle_cible <- parcelles_invekos_modele[i, ]
  
  
  # --------------------------------------------------------------------------
  # 7.2 Identification of neighbouring parcels
  # --------------------------------------------------------------------------
  #
  # st_touches identifies polygons that share a boundary.
  
  voisins <- st_touches(
    parcelle_cible,
    parcelles_invekos_modele
  )[[1]]
  
  
  # --------------------------------------------------------------------------
  # 7.3 If no neighbour is found
  # --------------------------------------------------------------------------
  
  if (length(voisins) == 0) {
    
    next
    
  }
  
  
  # Extraction of neighbouring parcels
  
  parcelles_voisines <- parcelles_invekos_modele[voisins, ]
  
  
  # --------------------------------------------------------------------------
  # 7.4 Selection of usable neighbours
  # --------------------------------------------------------------------------
  #
  # Excluding:
  #
  # - GRÜNBRACHE
  # - GRÜNLANDBRACHE
  # - NA gross margins
  # - gross margins <= 0
  
  voisins_valides <- parcelles_voisines %>%
    filter(
      !crop_name %in% types_jachere,
      !is.na(crop_name),
      !is.na(gross_marg),
      gross_marg > 0
    )
  
  
  # --------------------------------------------------------------------------
  # 7.5 If no valid neighbour is available
  # --------------------------------------------------------------------------
  
  if (nrow(voisins_valides) == 0) {
    
    next
    
  }
  
  
  # --------------------------------------------------------------------------
  # 7.6 Counting the number of parcels belonging to each crop type
  # --------------------------------------------------------------------------
  
  cultures_voisines <- voisins_valides %>%
    st_drop_geometry() %>%
    count(
      crop_name,
      name = "nombre"
    ) %>%
    arrange(
      desc(nombre)
    )
  
  
  # Most represented crop type
  
  culture_majoritaire <- cultures_voisines$crop_name[1]
  
  
  # --------------------------------------------------------------------------
  # 7.7 Selection of neighbours belonging to the predominant crop type
  # --------------------------------------------------------------------------
  
  voisins_culture_majoritaire <- voisins_valides %>%
    filter(
      crop_name == culture_majoritaire
    )
  
  
  # --------------------------------------------------------------------------
  # 7.8 Calculation of the gross margin
  # --------------------------------------------------------------------------
  #
  # Using the mean gross margin of neighbouring parcels belonging to
  # the predominant crop type.
  
  nouveau_gross_marg <- mean(
    voisins_culture_majoritaire$gross_marg,
    na.rm = TRUE
  )
  
  
  # --------------------------------------------------------------------------
  # 7.9 Modification of the parcel
  # --------------------------------------------------------------------------
  
  parcelles_invekos_modele$crop_name[i] <-
    culture_majoritaire
  
  
  parcelles_invekos_modele$gross_marg[i] <-
    nouveau_gross_marg
  
  
  parcelles_invekos_modele$jachere_traitee[i] <-
    TRUE
  
}


# ------------------------------------------------------------------------------
# 8. TREATMENT RESULTS
# ------------------------------------------------------------------------------

cat("\n")
cat("====================================================\n")
cat("TREATMENT RESULTS\n")
cat("====================================================\n")


nombre_jacheres_initial <- sum(
  parcelles_invekos$crop_name %in% types_jachere
)


nombre_jacheres_traitees <- sum(
  parcelles_invekos_modele$jachere_traitee
)


nombre_jacheres_non_traitees <-
  nombre_jacheres_initial -
  nombre_jacheres_traitees


cat(
  "Initial number of fallow parcels:",
  nombre_jacheres_initial,
  "\n"
)


cat(
  "Number of treated parcels:",
  nombre_jacheres_traitees,
  "\n"
)


cat(
  "Number of untreated parcels:",
  nombre_jacheres_non_traitees,
  "\n\n"
)


# ------------------------------------------------------------------------------
# 9. VERIFICATION OF REMAINING PARCELS
# ------------------------------------------------------------------------------

jachere_restantes <- parcelles_invekos_modele %>%
  filter(
    crop_name %in% types_jachere
  )


cat(
  "Number of parcels still identified as fallow land:",
  nrow(jachere_restantes),
  "\n\n"
)


# ------------------------------------------------------------------------------
# 10. SUMMARY OF MODIFICATIONS
# ------------------------------------------------------------------------------

resume_jacheres <- parcelles_invekos_modele %>%
  filter(jachere_traitee) %>%
  st_drop_geometry() %>%
  select(
    fid,
    crop_name_original,
    crop_name,
    gross_marg_original,
    gross_marg
  )


cat(
  "Preview of the first modified parcels:\n\n"
)


print(
  head(resume_jacheres)
)


# ------------------------------------------------------------------------------
# 11. FINAL CHECK
# ------------------------------------------------------------------------------

cat("\n")
cat("====================================================\n")
cat("FINAL CHECK\n")
cat("====================================================\n")


cat(
  "NA gross margins in the model object:",
  sum(is.na(parcelles_invekos_modele$gross_marg)),
  "\n"
)


cat(
  "Gross margins <= 0 in the model object:",
  sum(
    !is.na(parcelles_invekos_modele$gross_marg) &
      parcelles_invekos_modele$gross_marg <= 0
  ),
  "\n"
)


cat("\n")
cat("====================================================\n")
cat("SCRIPT 01b COMPLETED\n")
cat("====================================================\n")

cat(
  "New object created: parcelles_invekos_modele\n"
)

cat(
  "This object should now be used in script 02.\n\n"
)




