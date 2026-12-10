# Corrected analysis including freshwater-dependent SAR that were listed on DFO, but NOT on Desforges et al.'s (2022) list. 
# Chloée Labonté 
# December 9th, 2026


# 0. ENV SETUP ----------------------------------------------------------

# Clearing environment 
rm(list=ls())

# Install required packages if they are not yet installed 
packages <- c("sf", "dplyr", "janitor", "readr", "ggplot2", "ggimage", "ggimage", "lme4", "units", "betareg", "colorspace", "stringr", "patchwork", "colorspace", "tidyverse") # List the required packages 
installedpackages <- packages %in% rownames(installed.packages()) # Check if packages are already installed

if (any(installedpackages == FALSE)) { # If any packages aren't installed, 
  install.packages(packages[!installedpackages]) # install packages, except for ones already installed
}

# Load packages 
lapply(packages, library, character.only = TRUE)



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


desforges <- read_csv("C:/Users/ChloeeLabonte/OneDrive - Carleton University/Msc_Thesis/SCRAPPEDchap1/data/FwDepBdCan_wInvasives.csv")




# 2. PREP DATA -----------------------------------------------------------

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


## Align crs ---- 

target_crs <- st_crs(cpcad)

species_habitat_ECCC <- st_transform(species_habitat_ECCC, target_crs)
species_habitat_DFO  <- st_transform(species_habitat_DFO, target_crs)


## harmonize attributes ----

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




# Standardize names 
desforges <- desforges %>%
  mutate(species = tolower(species))

species_habitat_DFO <- species_habitat_DFO %>%
  mutate(sci_name = tolower(sci_name))

species_habitat_ECCC<- species_habitat_ECCC %>%
  mutate(sci_name = tolower(sci_name))



# 3. CHECK FOR MISSING AQUATIC SAR ----------------------------------------

# It was highlighted that some freshwater-dependent species listed as at-risk on the Species at Risk Act were missing on the Desforges et al. (2022) list of freshwater-dependent species in Canada
# We go through the DFO critical habitat dataset to retrive missed species

## Finding DFO species missing in Desforges et al. (2022) ----

are_in <- species_habitat_DFO %>%
  filter(sci_name %in% desforges$species) %>%
  pull(sci_name)

print(length(unique(are_in))) # Print the number of unique entries in list
# 35



arent_in <- species_habitat_DFO %>%
  filter(!(sci_name %in% desforges$species)) %>%
  pull(sci_name)


print(length(unique(arent_in))) # print the number of unique entries in list 
# 17
print(unique(arent_in))
# [1] "delphinapterus leucas"       "eubalaena glacialis"         "hyperoodon ampullatus"      
# [4] "anarhichas minor"            "catostomus catostomus ssp"   "cottus sp."                 
# [7] "orcinus orca"                "coregonus sp"                "phoca vitulina mellonae"    
# [10] "rhinichthys cataractae ssp"  "oncorhynchus clarkii lewisi" "anarhichas denticulatus"    
# [13] "noturus stigmosus"           "barnea truncata"             "moxostoma duquesnei"        
# [16] "epioblasma rangiana"         "lepomis gulosus" 



## Look at each non-included DFO SAR individually ----
# Each species/ genus is looked up online to check if it's freshwater(❌) or saltwater (✅)

### "delphinapterus leucas" ----
# beluga whale in saltwater ✅

### "eubalaena glacialis"  ----       
# North Atlantic right whale in saltwater ✅

### "hyperoodon ampullatus"  ----
# Northern bottlenose whale in saltwater ✅

### "anarhichas minor"  ----
# spotted wolffish in saltwater ✅

### "catostomus catostomus ssp" ----  
# This is a freshwater fish ❌

### "cottus sp."   ----   
# This is a freshwater genus ❌

### "orcinus orca" ----   
# Orca in saltwater ✅

### "coregonus sp"   ----   
# This is an anadromous (moving between salt water and fresh water) genus ❌

### "phoca vitulina mellonae" ----  
# Harbour seal in saltwater ✅

### "rhinichthys cataractae ssp"  ---- 
# Freshwarer minnow ❌

### "oncorhynchus clarkii lewisi" --- 
# Freshwater fish ❌

### "anarhichas denticulatus"  ----  
# Northern wolffish in saltwater ✅

### "noturus stigmosus"  ----
# Northern madtom is a freshwater fish ❌

### "barnea truncata"   ----  
# Atlantic Mud-piddock in saltwater ✅

### "moxostoma duquesnei"   ----     
# Black redhorse is a freshwater fish ❌

### "epioblasma rangiana"  ---- 
# Northern riffleshell is a freshwater mussel ❌

### "lepomis gulosus"    ----
# Warmouth is a freshwater fish ❌



# 4. FILTER FOR FRESHWATER SPECIES ------------------------------------------

species_habitat_DFO <- species_habitat_DFO %>%
  mutate(sci_name = tolower(sci_name))

# We will be removing the saltwater species identified in the earlier part of the this code:  
#"delphinapterus leucas"
# "eubalaena glacialis" 
# "hyperoodon ampullatus" 
# "anarhichas minor"  
# "orcinus orca" 
# "phoca vitulina mellonae" 
# "anarhichas denticulatus" 
# "barnea truncata" 


filtered_DFOdata <- species_habitat_DFO %>% 
  filter(!sci_name %in% c("delphinapterus leucas", "eubalaena glacialis", "hyperoodon ampullatus", "anarhichas minor", "orcinus orca", "phoca vitulina mellonae", "anarhichas denticulatus", "barnea truncata"))




### ECCC ----

desforges <- read_csv("C:/Users/ChloeeLabonte/OneDrive - Carleton University/Msc_Thesis/SCRAPPEDchap1/data/FwDepBdCan_wInvasives.csv")

# Standardize names 
desforges <- desforges %>%
  mutate(species = tolower(species))


species_habitat_ECCC<- species_habitat_ECCC %>%
  mutate(sci_name = tolower(sci_name))


# Filter the dataset
filtered_ECCCdata <- species_habitat_ECCC %>%
  filter(sci_name %in% desforges$species)



## Combine DFO and ECCC datasets ---- 


combined_CHdata <- bind_rows(
  filtered_ECCCdata,
  filtered_DFOdata
)



## Re-clean ---- 

# The taxon row entries are not standardized
combined_CHdata <- combined_CHdata %>%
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
combined_CHdata <- combined_CHdata %>%
  mutate(
    sara_status = case_when(
      sara_status == 2 ~ "Endangered",
      sara_status == 3 ~ "Threatened",  
      TRUE ~ as.character(sara_status)
    )
  )



# Some species have km2 CH area values and other have ha
# Let's calculate and fill both for each 
combined_CHdata <- combined_CHdata %>%
  mutate(
    area_ha = if_else(is.na(area_ha), area_km2 * 100, area_ha),
    area_km2     = if_else(is.na(area_km2), area_ha / 100, area_km2)
  )


# There a still some columns with missing area data
# We can use the geometry to calculate the CH data 
combined_CHdata <- combined_CHdata %>%
  mutate(
    area_m2 = st_area(geometry),                     # area in m²
    area_ha = if_else(is.na(area_ha), as.numeric(area_m2) / 10000, area_ha),
    area_km2     = if_else(is.na(area_km2), as.numeric(area_m2) / 1e6, area_km2)
  )


## Export ----

# Write GeoPackage (.gpkg) file for CH data 
# st_write(filtered_CHdata_AMENDED, "data/Combined_CH_filtered.gpkg", append = FALSE)


# Open file 
# combined_CHdata <- st_read("data/Combined_CH_filtered_AMENDED.gpkg")



# 5. SPATIAL ANALYSIS ----------------------------- ---------------------------



## Global overlap ----

# Dissolve CH polygons 
ch_union <- st_union(combined_CHdata)

# Dissolve protected areas
pa_union <- st_union(cpcad)

# Intersection = protected critical habitat
protected_ch <- st_intersection(ch_union, pa_union)

# Calculate areas 
ch_area <- st_area(ch_union)
protected_area <- st_area(protected_ch)

# Percent protected
percent_protected <- as.numeric(protected_area / ch_area) * 100

print(percent_protected) # [1] 8.460744




## Per species ---- 


species_geom <- combined_CHdata %>%
  group_by(sci_name) %>%
  summarise(geometry = st_union(geometry), .groups = "drop")

intersections <- st_intersection(species_geom, pa_union)

protected_summary <- intersections %>%
  group_by(sci_name) %>%
  summarise(protected_area = sum(st_area(geometry)), .groups = "drop") %>%
  st_drop_geometry()

species_overlap <- species_geom %>%
  mutate(ch_area = st_area(geometry)) %>%
  left_join(protected_summary, by = "sci_name") %>%
  mutate(
    protected_area = ifelse(is.na(protected_area), 0, protected_area),
    percent_protected = as.numeric(protected_area / ch_area) * 100
  )

print(species_overlap)



# 6. VISUALS ---------------------------------------------------------------


## Setup ----
taxa_colors <- c("Amphibians" = "#F3C300", 
                 "Plants" = "#875692", 
                 "Mammals" = "#BE0032", 
                 "Fishes" = "#0067A5", 
                 "Birds" = "#008856",
                 "Invertebrates" = "#F38400", 
                 "Reptiles" = "#848482")


# Darker versions of the same colors ^^^
taxa_colors_dark <- darken(taxa_colors, amount = 0.3)


# Recover taxon and common name 
species_info <- combined_CHdata %>%
  st_drop_geometry() %>%
  group_by(sci_name) %>%
  summarise(
    taxon = first(taxon),
    common_name = first(common_name),
    .groups = "drop"
  )

# Join taxa and common name back into the data 
species_overlap <- species_overlap %>%
  left_join(species_info, by = "sci_name")

# Capitalize the genus name  
species_overlap$sci_name <- str_to_sentence(species_overlap$sci_name)


### Bar chart with sci name ----
perspecies_plot <- species_overlap %>% 
  
  ggplot(aes(x = reorder(sci_name, -percent_protected), 
             y = percent_protected, 
             fill = taxon, 
             color = taxon)) +
  
  # By default, bars take up most of the available space (width = 0.9). 
  # Reducing the width creates gaps between bars.
  geom_col(width = 0.7) +
  
  scale_fill_manual(values = taxa_colors) +
  
  scale_color_manual(values = taxa_colors_dark) +
  
  scale_y_continuous(expand = c(0, 0)) +
  
  coord_flip() +
  
  labs(
    # title = "Percentage of Critical Habitat in Protected Area by Taxa",
    x = "Freshwater-Dependent Species at Risk with Designated Critical Habitat in Canada",
    y = "Proportion of Critical Habitat Area Protected (%)", 
    fill = "Taxon", 
    color = "Taxon"
  ) +
  
  theme_classic() +
  
  theme(
    axis.text.y = element_text(size = 17, lineheight = 24),
    axis.text.x = element_text(size = 23), 
    axis.title = element_text(size = 30),
    legend.title = element_text(size = 30),
    legend.text = element_text(size = 24)
  )





## Bar chart with common name ----

# Create a column with the common name, without the subpopulations 
species_overlap <- species_overlap %>%
  mutate(common_name_clean = str_remove(common_name, "\\s*\\(.*\\)"))

perspeciesplot_commname <- species_overlap %>% 
  
  ggplot(aes(x = reorder(common_name_clean, -percent_protected), 
             y = percent_protected, 
             fill = taxon, 
             color = taxon)) +
  
  geom_col(width = 0.7) +
  
  scale_fill_manual(values = taxa_colors) +
  
  scale_color_manual(values = taxa_colors_dark) +
  
  scale_y_continuous(expand = c(0, 0)) +
  
  coord_flip() +
  
  labs(
    # title = "Percentage of Critical Habitat in Protected Area by Taxa",
    x = "Freshwater-Dependent Species at Risk with Designated Critical Habitat in Canada",
    y = "Proportion of Critical Habitat Area Protected (%)", 
    fill = "Taxon", 
    fill = "Taxon", 
    color = "Taxon"
  ) +
  
  theme_classic() +
  
  theme(
    axis.text.y = element_text(size = 18, lineheight = 24),
    axis.text.x = element_text(size = 23), 
    axis.title = element_text(size = 30),
    legend.title = element_text(size = 30),
    legend.text = element_text(size = 24),
    legend.position = c(0.8, 0.8)
  )


## Violin plot per taxa ----
pertaxa_plot <- species_overlap %>%
  st_drop_geometry() %>% # Use non-sf data 
  
  ggplot(aes(x = reorder(taxon, percent_protected, median),
             y = percent_protected,
             fill = taxon,
             color = taxon,
             group = taxon)) +
  
  geom_violin(alpha = 0.7) +
  
  scale_fill_manual(values = taxa_colors) +
  scale_color_manual(values = taxa_colors_dark) +
  
  geom_jitter(width = 0.15, size = 2, alpha = 0.7) +
  
  labs(
    # title = "Distribution of Critical Habitat Protection by Taxa",
    x = "Taxonomic Group",
    y = "Proportion of Critical Habitat Area Protected (%)"
  ) +
  
  theme_classic(base_size = 15) +
  
  theme(
    legend.position = "none", 
    axis.text.y = element_text(size = 23, lineheight = 20),
    axis.text.x = element_text(size = 23), 
    axis.title = element_text(size = 30),
  )


## Create a paneled figure ----

# Add tags to the panels
perspeciesplot_commname <- perspeciesplot_commname +
  labs(tag = "A") +
  theme(
    plot.tag = element_text(size = 32, face = "bold"),
    plot.tag.position = c(0, 1)  # top-left
  )

pertaxa_plot <- pertaxa_plot +
  labs(tag = "B") +
  theme(
    plot.tag = element_text(size = 32, face = "bold"),
    plot.tag.position = c(0, 1)
  )

# Make plot
stacked_plot_commname <-   
  (perspeciesplot_commname + theme(plot.margin = margin(b = 0))) /
  (pertaxa_plot + theme(plot.margin = margin(t = 30))) +
  plot_layout(heights = c(1.80, 1)) & # adjust ratio as needed
  theme(plot.margin = margin(20, 20, 20, 20))



# ggsave("r_outputs/CH_OverlapAnalysis/Visuals/Round8_wDFOspecies/stacked_plot_commname.png", plot = stacked_plot_commname, width = 25, height = 34, dpi = 300)




## Interactive violin plot ----

############ HTML VIOLING PLOT 
# Courtesy of Lauren Lawson

#Install plotly if it is not already installed, then open the library
library(plotly)

# Add tooltip column to the data, this is what will pop up when you hover over the point
# change what text labels pop up as desired
violin_plot_data <- species_overlap %>%
  st_drop_geometry() %>%
  mutate(
    tooltip = paste0(
      "<b>Common Name:</b> ", common_name, "<br>",
      "<b>Scientific Name:</b> <i>", sci_name, "</i><br>",
      "<b>Percentage of Critical Habitat Overlapping with Protected Area:</b> ", round(percent_protected, 1), "%"
    )
  )

# Build ggplot with tooltip aesthetic on the jitter layer only
#not yet interactive until next steps
species_overlap_violinplot <- violin_plot_data %>%
  ggplot(aes(x = reorder(taxon, percent_protected, median),
             y = percent_protected,
             fill = taxon,
             color = taxon,
             group = taxon)) +
  
  geom_violin(alpha = 0.7) +
  
  scale_fill_manual(values = taxa_colors) +
  scale_color_manual(values = taxa_colors_dark) +
  
  # tooltip aesthetic here that ggplotly picks it up
  geom_jitter(aes(text = tooltip), width = 0.15, size = 2, alpha = 0.7) +
  
  labs(
    x = "Taxonomic Group",
    y = "Proportion of Critical Habitat Area Overlapping with Protected Area (%)"
  ) +
  
  theme_classic() +
  theme(legend.position = "none")

# Convert to Plotly, using the tooltip column for hover ; now will be interactive with hover
violin_fig <- ggplotly(species_overlap_violinplot, tooltip = "text")

# These lines stop the 'density' from showing up when you hover over the violin plot
for (i in seq_along(violin_fig$x$data)) {
  if (is.null(violin_fig$x$data[[i]]$text) || !any(grepl("Common Name", violin_fig$x$data[[i]]$text))) {
    violin_fig$x$data[[i]]$hoverinfo <- "none"
  }
}

#final output
violin_fig


#saves to whatever your working directory is, then you can go click on it like a website.
#When self contained is true, it can be shared through email without needing to attach data/code
htmlwidgets::saveWidget(violin_fig, "violin_plot.html", selfcontained = TRUE)



# 7. STATISTICAL TEST --------------------------------------------------------

## Kruskal-Wallis ---- 

# The data is non-normally distributed
# Use Kruskal-Wallis is good for three or more independent groups
KWtest <- kruskal.test(percent_protected ~ taxon, data = species_overlap)
# Kruskal-Wallis chi-squared = 9.4608, df = 6, p-value = 0.1493
# NOT statistically significant

summary(KWtest)



# How many species per taxon
combined_CHdata %>% 
  group_by(taxon) %>% 
  summarise(unique_species = n_distinct(sci_name))
combined_CHdata

































