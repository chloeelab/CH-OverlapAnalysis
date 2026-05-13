# Cleaning CPCPAD data, ECCC CH data and DFO CH data
# Chloée Labonté
# Created on April 3rd, 2026

# Clearing your environment 
rm(list=ls())


# Install required packages if they are not yet installed 
packages <- c("sf", "dplyr", "janitor", "readr", "ggplot2", "ggimage") # List the required packages 
installedpackages <- packages %in% rownames(installed.packages()) # Check if packages are already installed

if (any(installedpackages == FALSE)) { # If any packages aren't installed, 
  install.packages(packages[!installedpackages]) # install packages, except for ones already installed
}


# Load packages 
lapply(packages, library, character.only = TRUE)


# Clean up environment
rm(packages)
rm(installedpackages)


# 1. LOAD DATA -----------------------------------------------------------


# CPCAD (Protected Areas)
cpcad <- st_read(
  dsn = "data/ProtectedConservedArea_2025/ProtectedConservedArea_2025.gdb",
  layer = "ProtectedConservedArea_2025",
  quiet = TRUE
)

# ECCC Critical Habitat
species_habitat_ECCC <- st_read(
  dsn = "data/CriticalHabitat/CriticalHabitat.gdb",
  layer = "CriticalHabitatArea",
  quiet = TRUE
)

# DFO Critical Habitat
species_habitat_DFO <- st_read(
  dsn = "data/CriticalHabitat_HabitatEssentiel.gdb",
  layer = "DFO_SARA_CH_EDH_EN",
  quiet = TRUE
)


# 2. CLEAN + STANDARDIZE GEOMETRY -----------------------------------------


clean_geom <- function(x) {
  x %>%
    
    # remove empty geometries
    filter(!st_is_empty(.)) %>%
    
    # Drop Z/M dimensions (i.e. hidden geometry)
    st_zm(drop = TRUE, what = "ZM") %>%
    
    # 
    .[st_geometry_type(.) %in% c("POLYGON", "MULTIPOLYGON"), ] %>%
    
    # Fix geometries
    st_make_valid() %>%
    
    # Final standardization
    st_cast("MULTIPOLYGON")
}

cpcad <- clean_geom(cpcad)
species_habitat_ECCC <- clean_geom(species_habitat_ECCC)
species_habitat_DFO <- clean_geom(species_habitat_DFO)


# 3. ALIGN CRS ------------------------------------------------------------


target_crs <- st_crs(cpcad)

species_habitat_ECCC <- st_transform(species_habitat_ECCC, target_crs)
species_habitat_DFO  <- st_transform(species_habitat_DFO, target_crs)


# 4. HARMONIZE ATTRIBUTES -------------------------------------------------


# Clean names first 
species_habitat_ECCC <- clean_names(species_habitat_ECCC)
species_habitat_DFO  <- clean_names(species_habitat_DFO)


# Rename geometry column 
names(species_habitat_DFO)[names(species_habitat_DFO) == "Shape"] <- "geometry"
names(species_habitat_ECCC)[names(species_habitat_ECCC) == "SHAPE"] <- "geometry"

# Tell sf which column is geometry
st_geometry(species_habitat_DFO) <- "geometry"
st_geometry(species_habitat_ECCC) <- "geometry"

# --- DFO ---
species_habitat_DFO <- species_habitat_DFO %>%
  transmute(
    sci_name     = scientific,
    common_name  = common_e,
    population   = pop_e,
    taxon        = taxon_e,
    sara_status  = sarastat_e,
    ch_status    = chstatus_e,
    eco_type     = eco_type_e,
    area_km2     = area_km2,
    area_ha      = NA_real_,
    source       = "DFO",
    geometry 
  ) 


# Standardized the data type 
species_habitat_DFO <- species_habitat_DFO %>%
  mutate(
    taxon = as.character(taxon),
    sara_status = as.character(sara_status),
    population = as.character(population), 
    ch_status = as.character(ch_status)
  )


# --- ECCC ---
species_habitat_ECCC <- species_habitat_ECCC %>%
  transmute(
    sci_name     = sci_name,
    common_name  = comm_name_e,
    population   = population_e,
    taxon        = taxon,
    sara_status  = sara_status,
    ch_status    = rd_status,
    eco_type     = type_e,
    area_km2     = NA_real_,
    area_ha      = area_ha,
    source       = "ECCC",
    geometry 
  )


# Standardized the data type 
species_habitat_ECCC <- species_habitat_ECCC %>%
  mutate(
    taxon = as.character(taxon),
    sara_status = as.character(sara_status),
    population = as.character(population), 
    ch_status = as.character(ch_status)
  )


# 5. COMBINE DATASETS -----------------------------------------------------


combined_CHdata <- bind_rows(
  species_habitat_ECCC,
  species_habitat_DFO
)


# 6. FILTER TO FRESHWATER SPECIES -----------------------------------------


desforges <- read_csv("data/FwDepBdCan_wInvasives.csv")

# Standardize names 
desforges <- desforges %>%
  mutate(species = tolower(species))

combined_CHdata <- combined_CHdata %>%
  mutate(sci_name = tolower(sci_name))


# Filter the dataset
filtered_CHdata <- combined_CHdata %>%
  filter(sci_name %in% desforges$species)



# 7. CLEAN ---------------------------------------------------------------


# The taxon row entries are not standardized
filtered_CHdata <- filtered_CHdata %>%
  mutate(
    taxon = case_when(
      taxon == 1 ~ "Amphibians",
      taxon == 2 ~ "Invertebrates",  # Arthropods
      taxon == 3 ~ "Birds",
      taxon == 4 ~ "Fishes",
      taxon == 5 ~ "Fishes",
      taxon == 6 ~ "Lichens",
      taxon == 7 ~ "Mammals",
      taxon == 8 ~ "Mammals",
      taxon == 9 ~ "Invertebrates",  # Mollusks
      taxon == 10 ~ "Invertebrates",
      taxon == 11 ~ "Reptiles",
      taxon == 12 ~ "Plants",
      taxon == 13 ~ "Plants",
      taxon == 14 ~ "Fungi",
      taxon == "Molluscs" ~ "Invertebrates",
      TRUE ~ as.character(taxon)
    )
  )

# ECCC SARA status is numbered, while DFO is written out. Standardize. 
filtered_CHdata <- filtered_CHdata %>%
  mutate(
    sara_status = case_when(
      sara_status == 2 ~ "Endangered",
      sara_status == 3 ~ "Threatened",  
      TRUE ~ as.character(sara_status)
    )
  )



# Some species have km2 CH area values and other have ha
# Let's calculate and fill both for each 
filtered_CHdata <- filtered_CHdata %>%
  mutate(
    area_ha = if_else(is.na(area_ha), area_km2 * 100, area_ha),
    area_km2     = if_else(is.na(area_km2), area_ha / 100, area_km2)
  )


# There a still some columns with missing area data
# We can use the geometry to calculate the CH data 
filtered_CHdata <- filtered_CHdata %>%
  mutate(
    area_m2 = st_area(geom),                     # area in m²
    area_ha = if_else(is.na(area_ha), as.numeric(area_m2) / 10000, area_ha),
    area_km2     = if_else(is.na(area_km2), as.numeric(area_m2) / 1e6, area_km2)
  )
# Kewl beans 



# 8. EXPORT ---------------------------------------------------------------

# Write GeoPackage (.gpkg) file for CH data 
# st_write(filtered_CHdata, "data/Combined_CH_filtered.gpkg", append = FALSE)

# Open file 
# filtered_CHdata <- st_read("data/Combined_CH_filtered.gpkg")












