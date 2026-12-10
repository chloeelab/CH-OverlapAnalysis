# CH-OverlapAnalysis

This repository hosts the R scripts and data used for the publication "Spatial overlap of protected areas and critical habitat of freshwater-dependent species at risk in Canada". 

An interactive map that allows users to explore the distribution of critical habitat across Canada and identify areas where critical habitat overlaps with protected areas can be found at https://carleton-u.maps.arcgis.com/apps/instant/sidebar/index.html?appid=c1b5dfe7afbb48a895dfcea5bbe9a1d1. 

Scripts should be run in the following order: 
1) CleaningFwSpeciesData.R
    This script tidies the list of freshwater-dependent species in Canada developed by Desforges et al. (2022). 
2) CleaningSpatialData.R
    This script tidies and combines the spatial and attribute data of the Canadian Protected and Conserved Area Database (CPCPAD), the Critical Habitat for Species at Risk National Dataset—Canada and the Critical Habitat for Aquatic Species at Risk—Canada dataset. 
3) Analysis.R*
    This script runs the overlap analysis, creates the figures presented in the manuscript (and others), and tests if protection between groups significantly differs.
*This code is subject to a correction (see Corrigendum below)

This repository contains a few data files: 
1) Desforges_et_al2022.csv
    Desforges et al. (2022) developed an exhaustive list of 3218 freshwater-dependent species (or higher taxa for cases in which species-level identification is not possible) documented in Canada using existing biological data. Species were identified as freshwater-dependent and included in the list if (1) the species accomplished all or part of its lifecycle in, or on, inland waters or (2) the species showed dependency on inland water habitats for food or habitat. The list includes aquatic plants, invertebrates (with a focus on freshwater mussels), fish, herpetofauna (reptiles and amphibians), birds, and mammals. Species that were historically present in Canada but that have since become extinct or extirpated were not included for logistical reasons. Due to a lack of sufficient data for status assessment, the list unfortunately excludes microbial biota, zooplankton, copepods, some other macroinvertebrates, ostracods, freshwater fungi, lichens, porifera, etc. Species that were considered non-native to Canada’s fresh waters were intentionally excluded from Desforges et al. (2022). 
2) SARspecies.csv
    This list of all species listed on Schedule 1 of the federal Species at Risk Act (SARA, 2002, sch 1) was extracted from the Species at Risk public registry (https://www.canada.ca/en/environment-climate-change/services/species-risk-public-registry.html). 

Due to their large size and public availability, the following data, used in the analyses, were not uploaded to this GitHub repository. For more information about the datasets, or to access the data, navigate to the attached links: 
1) Government of Canada. (2024). Canadian Protected and Conserved Areas Database (CPCAD) [Datasets]. Environment and Climate Change Canada, Canadian Wildlife Service. https://app.geo.ca/en-ca/map-browser/record/6c343726-1e92-451a-876a-76e17d398a1c.
    The CPCAD is the authoritative national database of protected and conserved areas in Canada, containing spatial and attribute information for terrestrial and marine protected areas, as well as Other Effective Area-Based Conservation Measures (OECMs) and recognized Indigenous Protected and Conserved Areas. It combines information from federal, provincial, territorial, Indigenous, and other reporting authorities and supports conservation planning, national reporting, and biodiversity monitoring.
2) Government of Canada; Environment and Climate Change Canada; Canadian Wildlife Service. (n.d.). Critical Habitat for Species at Risk National Dataset—Canada [Dataset]. Retrieved May 1, 2026, from https://data-donnees.az.ec.gc.ca/data/species/protectrestore/critical-habitat-species-at-risk-canada/. **
  This dataset maps the geographic areas where critical habitat for federally listed non-freshwater-dwelling (i.e. terrestrial) species at risk occurs in Canada, focusing on species for which Environment and Climate Change Canada or Parks Canada is responsible.
3) Government of Canada; Fisheries and Oceans Canada. (n.d.). Critical Habitat for Aquatic Species at Risk—Canada [Dataset]. Retrieved May 1, 2026, from https://open.canada.ca/data/en/dataset/db177a8c-5d7d-49eb-8290-31e6a45d786c.
   This dataset identifies and maps critical habitat for aquatic species at risk listed as Endangered or Threatened under Canada’s Species at Risk Act, including freshwater and marine species such as fish, molluscs, sea turtles, and whales. It is maintained by Fisheries and Oceans Canada and is available in geospatial formats including a file geodatabase and ESRI REST services; the mapped information is intended to support the protection and recovery of aquatic species. **
    


** Additional information on the ECCC and DFO critical habitat (CH) data: 

Under the Species at Risk Act (SARA), critical habitat is habitat necessary for the survival or recovery of a listed species and that is identified as critical habitat in a recovery strategy or action plan. CH descriptions for individual species can be accessed in the federal Species at Risk Registry, in their Recovery Strategy (or, in some cases, a subsequent Action Plan). These documents include information on the mapped CH polygons and details about the habitat features and attributes that define CH. Usually, both ‘Final’ and ‘Proposed’ recovery documents include CH descriptions. Only once the document is posted as Final does the CH become legal. The Species at Risk Act prohibits the killing, harming, harassing, capturing, and taking of species listed as Extirpated, Endangered, or Threatened. Activities likely to destroy CH are also prohibited, as they are likely to kill, harm or harass individuals. 

The legislation requires CH to be identified "to the extent possible" using the best available information - the polygons are not simply "where the species has been observed." ECCC's formal Critical Habitat Identification Toolbox describes a six-step process to identify a species CH: review recovery objectives, gather information, establish criteria, apply a spatial identification method, assess the candidate CH, and present the resulting CH. This process attempts to determine: 
        Where the species needs habitat to meet its population and distribution objectives;
        What habitat characteristics are required for the species' survival/recovery;
        Which locations contain those characteristics;
        How much and which configuration of habitat is required; and
        How that information can be represented spatially in the recovery document and GIS database.
Depending on the species' biology and the available information, many approaches can be used to draw critical habitat polygons. Often used are: 
1) overlaying occurrence data with ecological/habitat layers and identifying areas meeting habitat conditions;
2) using a specified distance from observations and then modifying the resulting geometry to include habitat required for dispersal or other life processes; or 
3) using a distribution/habitat suitability model.
        
Although fundamentally similar, DFO's approach is somewhat different because aquatic habitat is often intrinsically associated with watercourses, shorelines, waterbodies, depth ranges, flow regimes, substrates, spawning areas, migration routes, etc. DFO's Recovery Potential Assessments can be used to define the biophysical attributes needed by a species and to identify candidate areas that meet those requirements. Biological information is translated into spatial areas to determine the location of CH. 

It is important to recognize that not the entire CH polygon is necessarily CH. Rather, the polygon is the spatial envelope within which CH occurs. In application, the actual CH is determined in conjunction with the stated biophysical attributes.

------------------------------------------------------------------------

# Corrigendum 

Following publication, it was noticed that a few species listed as at-risk in the Critical Habitat for Aquatic Species at Risk—Canada dataset (Government of Canada; Fisheries and Oceans Canada, n.d.) were missing from the list of freshwater-dependent species in Canada published by Desforges et al. (2022). As this list was used to subset the critical habitat databases, these freshwater species were unintentionally omitted from the analysis. To correct this oversight, the analysis was repeated including the missing species. The code file, titled "Corrigendum.R", is now available on this repository. Although the addition of missing species does not change the overarching results, a correction was issued by the publishing journal to update the following. 
- Figures updated to include missing species
- Sentence added to methods to report manual addition of freshwater species
- n-values updated to reflect the new total number of species in the analysis
- Kruskal-Wallis test updated with revised results (note: the significance of the test did not change)
