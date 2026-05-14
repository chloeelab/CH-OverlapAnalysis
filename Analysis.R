
# Analysis looking at overlap between SAR CH and PAs in Canada 
# Chloée Labonté 
# 7 avril 2026


# Clearing environment 
rm(list=ls())



# Load packages ------------------------------------------------------------

# Install required packages if they are not yet installed 
packages <- c("sf", "dplyr", "janitor", "readr", "ggplot2", "ggimage", "lme4", "units", "betareg", "colorspace", "stringr", "patchwork") # List the required packages 
installedpackages <- packages %in% rownames(installed.packages()) # Check if packages are already installed

if (any(installedpackages == FALSE)) { # If any packages aren't installed, 
  install.packages(packages[!installedpackages]) # install packages, except for ones already installed
}

# Load packages 
lapply(packages, library, character.only = TRUE)


rm(packages)
rm(installedpackages)


# Read in data----------------------------------------------------------------

## Cleaned CH data ----
# Cleaned in CleaningSpatialData script
filtered_CHdata <- st_read("data/Combined_CH_filtered.gpkg")

length(unique(filtered_CHdata$sci_name))
# [1] 77 unique species in the dataset

filtered_CHdata %>% 
  group_by(taxon) %>% 
  summarise(unique_species = n_distinct(sci_name))
filtered_CHdata
# Amphibians: 11
# Birds: 7
# Fishes: 24
# Invertebrates: 10
# Mammals: 1
# Plants: 18 
# Reptiles: 6 



## Read in CPCAD data and clean ----
# (As done in the CleaningSpatialData script)

# Load
cpcad <- st_read(
  dsn = "data/ProtectedConservedArea_2025/ProtectedConservedArea_2025.gdb",
  layer = "ProtectedConservedArea_2025",
  quiet = TRUE
)


# Clean and standardize 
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

# Run the function
cpcad <- clean_geom(cpcad)

# Remove the function from env to reduce clutter
rm(clean_geom)




# Overlap analyses -----------------------------------------------------------




## Global overlap ----

# Dissolve CH polygons 
ch_union <- st_union(filtered_CHdata)

# Dissolve protected areas
pa_union <- st_union(cpcad)

# Intersection = protected critical habitat
protected_ch <- st_intersection(ch_union, pa_union)

# Calculate areas 
ch_area <- st_area(ch_union)
protected_area <- st_area(protected_ch)

# Percent protected
percent_protected <- as.numeric(protected_area / ch_area) * 100

print(percent_protected) # [1] 8.459886






## Per species ---- 


species_geom <- filtered_CHdata %>%
  group_by(sci_name) %>%
  summarise(geometry = st_union(geom), .groups = "drop")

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





# Create a good looking table with the data 
table <- species_overlap %>% 
  select(sci_name, percent_protected) %>% 
  
  # Drop geometry column and turn converts object from sf to dataframe
  st_drop_geometry() %>% 
  
  arrange(percent_protected) %>% 
  
  print(n = Inf) # Print all rows



### Visualization ---- 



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
species_info <- filtered_CHdata %>%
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


# Bar chart with sci name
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
    axis.text.y = element_text(size = 20, lineheight = 24),
    axis.text.x = element_text(size = 23), 
    axis.title = element_text(size = 30),
    legend.title = element_text(size = 30),
    legend.text = element_text(size = 24)
  )



# Save the plot as a png 
# ggsave("perspecies_plot.png", plot = perspecies_plot, width = 18, height = 15, dpi = 300)

# Create a column with the common name, without the subpopulations 
species_overlap <- species_overlap %>%
  mutate(common_name_clean = str_remove(common_name, "\\s*\\(.*\\)"))
  

# Bar chart with common name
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
    color = "Taxon"
  ) +
  
  theme_classic() +
  
  theme(
    axis.text.y = element_text(size = 18, lineheight = 24),
    axis.text.x = element_text(size = 23), 
    axis.title = element_text(size = 30),
    legend.title = element_text(size = 30),
    legend.text = element_text(size = 24)
  )



## Per taxa ---- 


# Compute overlap per taxon 
taxon_overlap <- species_overlap %>%
  group_by(taxon) %>%
  summarise(
    total_ch_area = sum(ch_area),
    total_protected_area = sum(protected_area),
    percent_protected = as.numeric(total_protected_area / total_ch_area) * 100,
    .groups = "drop"
  )


# Create a good looking table that displays this info 
table2 <- taxon_overlap %>% 
  select(taxon, percent_protected) %>% 
  
  # Drop geometry column and turn converts object from sf to dataframe
  st_drop_geometry() %>% 
  
  print(n = Inf) # Print all rows


### Visualization ---- 


#### Bar chart ----
taxon_overlap %>% 
  ggplot(aes(x = reorder(taxon, -percent_protected), 
             y = percent_protected)) +
  
  geom_col(color = "black", fill = "#8cc5e3") +
  
  geom_image(
    aes(
      image = image,
      y = percent_protected + 3 
    ),
    size = 0.1
  ) +
  
  labs(
    title = "Percentage of Critical Habitat in Protected Area by Taxa",
    x = "Taxonomic Group",
    y = "Proportion of Critical Habitat Area Protected (%)"
  ) +
  
  scale_y_continuous(expand = expansion(mult = c(0, 0.15))) + #prevents clipping
  
  theme_classic()



#### Violin plot ----
# x-axis is taxa, y-axis is percentage overlap, and each individual point within taxa is a species

# Create a lookup table for images
# Instead of mutating species_overlap, make a separate dataset with one row per taxon



# Make the violin plot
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




# Save the plot as a png 
# ggsave("pertaxa_plot.png", plot = # pertaxa_plot, width = 18, height = 15, dpi = 300)


#### HTML VIOLING PLOT ----
# Code by Lauren Lawson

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

##
##
##



#### Box plot ----
# x-axis is taxa, y-axis is percentage overlap, and each individual point within taxa is a species

species_overlap %>%
  st_drop_geometry() %>% # Use non-sf data
  
  ggplot(aes(x = reorder(taxon, percent_protected, median), # Ordered by median protection 
             y = percent_protected)) +
  
  
  geom_boxplot(width = 0.15, fill = "lightskyblue",color = "skyblue4", outlier.shape = NA) + # boxplot
  
  # Points (each species)
  geom_jitter(width = 0.15, size = 2, alpha = 0.7, color = "skyblue4") +
  
  labs(
    title = "Distribution of Critical Habitat Protection by Taxa",
    x = "Taxonomic Group",
    y = "Proportion of Critical Habitat Area Protected (%)"
  ) +
  
  theme_classic()




### Combined plots ---- 


#### Sci names ----

# Add tags to the panels
perspecies_plot <- perspecies_plot +
  labs(tag = "A") +
  theme(
    plot.tag = element_text(size = 18, face = "bold"),
    plot.tag.position = c(0.9, 0.9)  # top-left
  )

pertaxa_plot <- pertaxa_plot +
  labs(tag = "B") +
  theme(
    plot.tag = element_text(size = 18, face = "bold"),
    plot.tag.position = c(0.9, 0.9)
  )


# Stacked plot
stacked_plot <-   
  (perspecies_plot + theme(plot.margin = margin(b = 0))) /
  (pertaxa_plot + theme(plot.margin = margin(t = 30))) +
  plot_layout(heights = c(1.5, 1))  # adjust ratio as needed

# ggsave("stacked_plot.png", plot = # stacked_plot, width = 19, height = 24, dpi = 300)



#### Comm names ----

# Add tags to the panels
perspeciesplot_commname <- perspeciesplot_commname +
  labs(tag = "A") +
  theme(
    plot.tag = element_text(size = 30, face = "bold"),
    plot.tag.position = c(0.9, 0.9)  # top-left
  )

pertaxa_plot <- pertaxa_plot +
  labs(tag = "B") +
  theme(
    plot.tag = element_text(size = 30, face = "bold"),
    plot.tag.position = c(0.9, 0.9)
  )


# Stacked plot
stacked_plot_commname <-   
  (perspeciesplot_commname + theme(plot.margin = margin(b = 0))) /
  (pertaxa_plot + theme(plot.margin = margin(t = 30))) +
  plot_layout(heights = c(1.80, 1))  # adjust ratio as needed

# ggsave("stacked_plot_commname.png", plot = stacked_plot_commname, width = 25, height = 30, dpi = 300)


# Statistically significant difference between taxon? ----

## ANOVA ----

# Running an ANOVA to test if protection between groups is significantly differs 
# One-Way ANOVA: Compares means across levels of a single categorical factor
# aov(dependent_var ~ independent_var, data = my_data)


# Although the data might violates the assumptions of the ANOVA, run an ANOVA to give an idea
# I.e. rough check
# Do species in different taxa have systematically different protection levels?
diff_between_taxon <- aov(percent_protected ~ taxon, data = species_overlap)
summary(diff_between_taxon)
# Df Sum Sq Mean Sq F value Pr(>F)  
# taxon        6  10083  1680.6     2.1  0.064 .
# Residuals   70  56006   800.1                 
# ---
#   Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

# Pairwise Comparison
pairwise <- TukeyHSD(diff_between_taxon)
print(pairwise)
# NO significant p-value 

plot(pairwise) # see results 


# Check ANOVA assumptions: Normality and homogeneity of variance
plot(diff_between_taxon)
shapiro.test(residuals(diff_between_taxon)) # p < 0.05: data significantly deviates from normality
car::leveneTest(percent_protected ~ taxon, data = species_overlap) # p = 0.1143; homogeneity of variance across groups



## Kruskal-Wallis ---- 

# The data is non-normally distributed
# Use Kruskal-Wallis is good for three or more independent groups
KWtest <- kruskal.test(percent_protected ~ taxon, data = species_overlap)
# Kruskal-Wallis chi-squared = 10.142, df = 6, p-value = 0.1188
# NOT statistically significant

summary(KWtest)





# Check how many freshwater-dependent species do not have CH designation ----

##  Load list of SAR from GC website ----
SARspecies <- read_csv("data/SARspecies.csv") 

colnames(SARspecies) <- gsub(" ", "_", colnames(SARspecies)) # Swap spaces for underscores in the header titles

## Load in the Desforges dataset ----
desforges <- read_csv("C:/Users/ChloeeLabonte/OneDrive - Carleton University/Msc_Thesis/SCRAPPEDchap1/data/FwDepBdCan_wInvasives.csv")

# Standardize names 
desforges <- desforges %>%
  mutate(sci_name = species)



## Check how many freshwater-dependent species do not have CH designation ---- 

result <- SARspecies %>% 
  
  # Keep only species that SHOULD have CH designation: endangered, threatened, or extirpated species
  filter(Schedule_1_status %in% c("Endangered", "Threatened", "Extirpated")) %>%
  
  # Rename the column in the latin name to be the same as in species_overlap dataset. This will make subsequent analyses in this pipe easier 
  rename(sci_name = Scientific_name) %>% 
  
  # Filter to retain only FW dependent species
  filter(sci_name %in% desforges$sci_name) %>% 
  
  # Returns the species in SARspecies NOT found in species_overlap
  anti_join(species_overlap, by = "sci_name") %>% 
  
  # Summarise both count + species names
  summarise(
    n_species = n(),
    species_names = list(sci_name)
  )

cat(result$species_names[[1]], sep = "\n")

# 34 species don't have CH designation: 
# Sanfilippodytes bertae
# Acris blanchardi
# Minuartia pusilla
# Alasmidonta heterodon
# Terrapene carolina
# Geum peckii
# Ambystoma tigrinum
# Ambystoma tigrinum
# Numenius borealis
# Pedicularis furbishiae
# Erimystax x-punctatus
# Obovaria olivaria
# Somatochlora hineana
# Brychius hungerfordi
# Juncus kelloggii
# Ptychobranchus fasciolaris
# Rallus elegans
# Quadrula quadrula
# Catostomus platyrhynchus
# Rhinichthys cataractae
# Actinemys marmorata
# Potamogeton ogdenii
# Polyodon spathula
# Hybognathus placitus
# Villosa fabalis
# Calidris canutus roselaari  -- Rufa has CH, but not roselaari
# Rhodostethia rosea
# Obovaria subrotunda
# Pleurobema sintoxia
# Simpsonaias ambigua
# Coregonus reighardi
# Epioblasma triquetra
# Gyrinophilus porphyriticus
# Rhynchospora macrostachya
  
  















