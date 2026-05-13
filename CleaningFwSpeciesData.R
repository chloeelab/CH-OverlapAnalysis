# Chloée Labonté
# Created on March 13, 2026

# Clearing your environment 
rm(list=ls())
dev.off()

# Install required packages if they are not yet installed 
packages <- c("readr", "tidyverse", "taxize", "dplyr", "stringr", "ggplot2", "readxl", "janitor", "ggimage") # List the required packages 
installedpackages <- packages %in% rownames(installed.packages()) # Check if packages are already installed

if (any(installedpackages == FALSE)) { # If any packages aren't installed, 
  install.packages(packages[!installedpackages]) # install packages, except for ones already installed
}


# Load packages 
lapply(packages, library, character.only = TRUE)





# Tidying -----------------------------------------------

# Import the data 
desforges <- read_csv("data/Desforges_et_al2022.csv")


# Take a look at it
length(desforges$Taxa) # Length of dataset
# [1] 3218 species

colnames(desforges) # Look at column names 
str(desforges) # Look at dataset structure



# Columns of interest: Taxa, Order, Family and species 
# Other columns will be removed from the dataset. Will be looked at first to make sure there isn't any information of interest being removed 


    ## "origin" column: ----
unique(desforges$origin) # Look at entries in the column
# [1] 1 0 
# -- This isn't very informative. Get rid of this column
desforges <- desforges %>% 
  select(-origin)



    ## "Assessed" column: ----
unique(desforges$Assessed) # Look at entries in the column
# [1] "Y" "y" "N" 
# -- Remove the column
desforges <- desforges %>% 
  select(-Assessed)



    ## "Source" column: ----
unique(desforges$Source)
# [1] "COSEWIC/CESCC" "CESCC"         "iucn"          "cosewic"       "cescc"         "IUCN"        "COSEWIC"   
# -- Remove the column 
desforges <- desforges %>% 
  select(-Source)



    ## "Overall Assessment" column: ----

#Column name has a space in it. Remove that space so to examine the contents of the column: 
names(desforges) <- gsub(" ", "_", names(desforges)) # replace all spaces with an underscore

#Investigate the contents of the column
unique(desforges$Overall_Assessment)
# -- Remove the column
desforges <- desforges %>% 
  select(-Overall_Assessment)



    ## "Taxa" column: ----
any(is.na(desforges$Taxa)) # Check for NAs--> No NAs!
unique(desforges$Taxa) # Check out the unique entries
# [1] "Birds" "Invertebrates" "Mammals" "Plants" "Amphibians" "Reptiles"  "Fishes"  -- There are no misspelled entries. It's tidy!



    ## "Order" column: ----
any(is.na(desforges$Order)) # Check for NAs--> No NAs!
unique(desforges$Order) 

# There are a lot of unique Orders in this dataset. Use the taxize package to make sure there are no misspelled names: 
desforges %>% 
  pull(Order) %>% 
  unique() %>% 
  gna_verifier(best_match_only = TRUE) %>% 
  filter(is.na(matchedName)) %>%
  print(n = Inf) # print all rows

# The output is a tibble with the rows for which the function did not find a match for Orders. Manually fix these entries.There are two in the desforges dataset: Plantiginales and 85 Anguiliformes (85). 

    ### Manually fixing the erronous 'Order' columns in R ----
# Upon manually searching up "Plantiginales", the closest name match found is "Plantaginaceae". Any entries that read "Plantaginaceae" in the database? 
any(desforges$Order == "Plantaginaceae") 
# [1] FALSE -- Nope! Check if the species listed as "Plantiginales" are classified as "Plantaginaceae" online. 
print(desforges$species[desforges$Order == "Plantiginales"])
# [1] "Plantago cordata" -- According to the internet, this species is of the order "Lamiales", and of the family " Plantaginaceae". Fix this: 
desforges$Order[desforges$Order == "Plantiginales"] <- "Lamiales"

# Upon manually searching up "Anguiliformes", the closest name match found is "Anguilliformes". This is a typo. Fix it: 
desforges$Order[desforges$Order == "Anguiliformes"] <- "Anguilliformes"



    ## "Family" column: ----

any(is.na(desforges$Family)) # Check for NAs--> No NAs!
unique(desforges$Family)

# There are a lot of unique Families in this dataset. Notice a lack of tidyness: Not all the entries have are sentence case. Fix that:
desforges <- desforges %>%
  mutate(Family = str_to_sentence(Family))

# Now, use the taxize package to make sure there are no misspelled names: 
desforges %>% 
  pull(Family) %>% 
  unique() %>% 
  gna_verifier(best_match_only = TRUE) %>%
  filter(is.na(matchedName)) %>%
  print(n = Inf) # print all rows
# The output is a tibble with the rows for which the function did not find a match for Families.There are two in the desforges dataset: Siphlounrankableridae and Anguilidae. Manually fix these entries...


      ### Manually fixing the 'Family' columns in R ----
# Upon manually searching up "Siphlounrankableridae", the closest name match found is "Siphlonurankableridae". This is a typo. Fix it:
desforges$Family[desforges$Family == "Siphlounrankableridae"] <- "Siphlonurankableridae"

# Upon manually searching up "Anguilidae", the closest name match found is "Anguillidae". This is a typo. Fix it: 
desforges$Family[desforges$Family == "Anguilidae"] <- "Anguillidae"




    ## "species" column: ----
any(is.na(desforges$species)) # Check for NAs--> No NAs!
unique(desforges$species)

# Notice that not all entries are sentence case... That's not very tidy. Fix that: 
desforges <- desforges %>%
  mutate(species = str_to_sentence(species))

# Check for duplicates: 
sum(duplicated(desforges$species))
# [1] 4 -- There are 4 duplicates! Find them: 

all_duplicates <- duplicated(desforges$species) | duplicated(desforges$species, fromLast = TRUE) 
# This creates a logical vector that marks all instances of a duplicated value as TRUE

duplicated_rows <- desforges[all_duplicates, ] # Filter the data frame to show all these rows
duplicated_rows
# Potamogeton ogdenii, Psilocarphus brevissimus, Rotala ramosior and Eleocharis geniculata  are duplicated. 

# Remove the duplicates:  
desforges <- desforges %>%
  distinct(species, .keep_all = TRUE)



# There a handful of weird symbols, space, and the word "applicable" in the species column. Get rid of those: 
desforges <- desforges %>% 
  clean_names() %>%
  mutate(across(everything(), ~str_replace(.x, "\u00A0", " "))) %>%  # Replace no-breaking space with space
  mutate(across(everything(), ~str_remove_all(.x, "\u00C2"))) %>%  # Remove capital A with circumflex accent
  mutate(across(everything(), ~str_remove_all(.x, "\u00AC"))) %>%  # Remove not sign
  mutate(across(everything(), ~str_remove_all(.x, "\u2020"))) %>%  # Remove dagger
  mutate(across(everything(), ~str_trim(.x, "both"))) %>%  # Trim leading and trailing whitespace
  mutate(species = str_remove(species, " applicable"))



       ### Species name spell check ---- 
# Monchamps et al. (2023) wrote and published a code inspecting the the taxa names of the Desforges. The code is lengthy and computationally demanding, so manually fix the mistakes they identified (typos and spelling mistakes in certain species scientific names) 
desforges[desforges$species == "Acerpenot akataleptos", "species"] <- "Acerpenna akataleptos"
desforges[desforges$species == "Acerpenot macdunnoughi", "species"] <- "Acerpenna macdunnoughi"
desforges[desforges$species == "Acerpenot pygmaea", "species"] <- "Acerpenna pygmaea"
desforges[desforges$species == "Molanot albicans", "species"] <- "Molanna albicans"
desforges[desforges$species == "Molanot blenda", "species"] <- "Molanna blenda"
desforges[desforges$species == "Molanot cinerea", "species"] <- "Molanna cinerea"
desforges[desforges$species == "Molanot flavicornis", "species"] <- "Molanna flavicornis"
desforges[desforges$species == "Molanot  tryphena", "species"] <- "Molanna  tryphena"
desforges[desforges$species == "Molanot ulmerina", "species"] <- "Molanna ulmerina"
desforges[desforges$species == "Molanot uniophila", "species"] <- "Molanna uniophila"
desforges[desforges$species == "Amystoma maculatum", "species"] <- "Ambystoma maculatum"
desforges[desforges$species == "Asynarchus cinot moneus", "species"] <- "Asynarchus cinnamoneus"
desforges[desforges$species == "Enallagma anot", "species"] <- "Enallagma anna"
desforges[desforges$species == "Enallagma antenot tum", "species"] <- "Enallagma antennatum"
desforges[desforges$species == "Esatina eschscholtzii", "species"] <- "Ensatina eschscholtzii"
desforges[desforges$species == "Fisheserola nuttallii", "species"] <- "Fisherola nuttalli"
desforges[desforges$species == "Graptemy geographica", "species"] <- "Graptemys geographica"
desforges[desforges$species == "Hyla chysoscelis", "species"] <- "Hyla chrysoscelis"
desforges[desforges$species == "Lithobates sylvacticus", "species"] <- "Lithobates sylvaticus"
desforges[desforges$species == "Plegais falcinellus", "species"] <- "Plegadis falcinellus"
desforges[desforges$species == "Wormaldia clauseni", "species"] <- "Wormaldia occidea clauseni"



# Clear the environment 
rm(duplicated_rows)
rm(all_duplicates)





# Citations --------------------------------------------------------------

# Desforges, J. E., Clarke, J., Harmsen, E. J., Jardine, A. M., Robichaud, J. A., Serré, S., Chakrabarty, P., Bennett, J. R., Hanna, D. E. L., Smol, J. P., Rytwinski, T., Taylor, J. J., Martel, A. L., Winegardner, A. K., Marty, J., Taylor, M. K., O’Connor, C. M., Robinson, S. A., Reid, A. J., … Cooke, S. J. (2022). The alarming state of freshwater biodiversity in Canada. Canadian Journal of Fisheries and Aquatic Sciences, 79(2), 352–365. https://doi.org/10.1139/cjfas-2021-0073 

# Monchamp, M.-E., Taranu, Z. E., Garner, R. E., Rehill, T., Morissette, O., Iversen, L. L., Fugère, V., Littlefair, J. E., Da Costa, N. B., Desforges, J. E., Sánchez Schacht, J. R., Derry, A. M., Cooke, S. J., Barrett, R. D. H., Walsh, D. A., Ragoussis, J., Albert, M., Cristescu, M. E., & Gregory-Eaves, I. (2023). Prioritizing taxa for genetic reference database development to advance inland water conservation. Biological Conservation, 280, 109963. https://doi.org/10.1016/j.biocon.2023.109963 





























