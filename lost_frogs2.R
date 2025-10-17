library(ggplot2)
library(dplyr)
library(sf)
library(terra)
library(mapview)
library(geobr)
library(rinat)
library(units)
library(data.table)
library(readxl)
library(raster)
library(rleuven)
library(ape)
library(phytools)
library(geiger)
library(Hmisc)
library(tidyr)

setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
"%nin% " <- function(x, table) match(x, table, nomatch = 0L) == 0L

#loads the atlantic forest
atlfor = read_biomes(year = 2019) %>% 
  dplyr::filter(name_biome == "Mata Atlântica")

ext_atlfor = ext(atlfor)
#loads the 'Lost species' list
lost_full = readxl::read_xlsx("Full_list_2024.xlsx") %>% 
  dplyr::rename("Especie" = "Scientific Name",
                last_seen = "Last Seen",
                IUCN_status = "Red List Status") %>% 
  dplyr::mutate(last_seen = as.numeric(last_seen))


temp = list.files(path = "species_occ", pattern="\\.csv$", full.names = TRUE)



#joins the occ from SALVE with the 'Lost species' list
lost_frogs=do.call(rbind, lapply(temp, fread))  %>% 
  dplyr::mutate(col.id = row_number()) %>% 
  dplyr::left_join(lost_full) %>% 
  dplyr::mutate(last_seen = ifelse(Especie == "Boana cymbalum", 1962, last_seen),
                last_seen = ifelse(Especie =="Haddadus plicifer", 1888, last_seen),
                last_seen = ifelse(Especie =="Ischnocnema epipeda", 1978, last_seen),
                IUCN_status = ifelse(Especie == "Boana cymbalum", "EX", IUCN_status),
                IUCN_status = ifelse(Especie == "Haddadus plicifer", "DD", IUCN_status),
                IUCN_status = ifelse(Especie == "Ischnocnema epipeda", "CR(PE)", IUCN_status)
                )
                

#number and name of lost species
unique(lost_frogs$Especie)
sf_use_s2(T)
#convert to sf
lost_frogs_sf = lost_frogs %>% 
  sf::st_as_sf( coords = c("Longitude", "Latitude"), crs = 4326) %>% 
  sf::st_buffer(dist = 5000)  # %>%   st_dissolve(.,Especie) not necessary

mapView(lost_frogs_sf)
sort(names(lost_frogs_sf))

head(lost_frogs_sf$col.id)


#loads atlantic amphibians - surveys
atl_amphib = read.csv("ecy2392-sup-0001-datas1/ATLANTIC_AMPHIBIANS_sites.csv")  

#loads atlantic amphibians - species from surveys
atl_amphib_sp = read.csv("ecy2392-sup-0001-datas1/ATLANTIC_AMPHIBIANS_species.csv")  %>% 
  dplyr::left_join(atl_amphib) %>% 
  dplyr::mutate(row.id = row_number()) %>% 
  dplyr::mutate(species = dplyr::recode(species, "Hyla faber"= "Boana faber", #correcting the taxonomy for some spp.
                                        "Hypsiboas faber"= "Boana faber",
                                        "Bokermannohyla circundata"= "Bokermannohyla circumdata",
                                        "Bokermanoyla hylax"= "Bokermannohyla hylax",
                                        "Apiatodiscus albosignatus"= "Aplastodiscus albosignatus",
                                        "Aplastodiscus leucopygiu"= "Aplastodiscus leucopygius",
                                        "Aplatodiscus leucopygius"= "Aplastodiscus leucopygius",
                                        "Aplastodiscus arilde"= "Aplastodiscus arildae",
                                        "Bufo crucifer"= "Rhinella crucifer",
                                        "Bufo ictericus"= "Rhinella icterica",
                                        "Centrolenella eurygnatha"= "Vitreorana eurygnatha",
                                        "Centrolenella uranoscopa"= "Vitreorana uranoscopa",
                                        "Chaunus crucifer"= "Rhinella crucifer",
                                        "Chaunus granulosus"= "Rhinella granulosa",
                                        "Chaunus pombali"= "Rhinella pombali",
                                        "Dendrophrynicus brevipollicatus"= "Dendrophryniscus brevipollicatus",
                                        "Eleutherodactylus binotatus"= "Haddadus binotatus",
                                        "Eleutherodactylus guentheri"= "Ischnocnema guentheri",
                                        "Chaunus pombali"= "Rhinella pombali",
                                        "Eleutherodactylus guentheri"= "Ischnocnema guentheri",
                                        "Eleutherodactylus hoehnei"= "Ischnocnema hoehnei",
                                        "Eleutherodactylus nasutus"= "Ischnocnema nasuta",
                                        "Eleutherodactylus parvus"= "Ischnocnema parva",
                                        "Eleutherodactylus randorum"= "Ischnocnema randorum",
                                        "Flectonotus fissilis"= "Fritziana fissilis",
                                        "Flectonotus goeldii"= "Fritziana goeldii",
                                        "Flectonotus ohausi"= "Fritziana ohausi",
                                        "Hadaddus binotatus"= "Haddadus binotatus",
                                        "Hyla albofrenata"= "Aplastodiscus albofrenatus",
                                        "Hyla albopunctata"= "Boana albopunctata",
                                        "Hyla albosignata"= "Aplastodiscus albosignatus",
                                        "Hyla arildae"= "Aplastodiscus arildae",
                                        "Hyla astartea"= "Bokermannohyla astartea",
                                        "Hyla circundata"= "Bokermannohyla circumdata",
                                        "Hyla hylax"= "Bokermannohyla hylax",
                                        "Aplastodiscus callipygius"= "Aplastodiscus albosignatus",
                                        "Hyla leucopygia"= "Aplastodiscus leucopygius",
                                        "Hyla microps"= "Dendropsophus microps",
                                        "Hyla minuta"= "Dendropsophus minutus",
                                        "Hyla multilineata"= "Boana bischoffi",
                                        "Hyla padalis"= "Boana pardalis",
                                        "Hyla pardalis"= "Boana pardalis",
                                        "Hyla polytaenia"= "Boana polytaenia",
                                        "Hyla senicula"= "Dendropsophus seniculus",
                                        "Hypsiboas albomarginatus"= "Boana albomarginata",
                                        "Hypsiboas albopunctatus"= "Boana albopunctata",
                                        "Hypsiboas bandeirantes"= "Boana bandeirantes",
                                        "Hypsiboas bischoffi"= "Boana bischoffi",
                                        "Hypsiboas crepitans"= "Boana crepitans",
                                        "Hypsiboas pardalis"= "Boana pardalis",
                                        "Hypsiboas polytaenius"= "Boana polytaenia",
                                        "Hypsiboas pombali"= "Boana pombali",
                                        "Hypsiboas semilineatus"= "Boana semilineata",
                                        "Ischnochnema parva"= "Ischnocnema parva",
                                        "Ischnocnema nasutus"= "Ischnocnema nasuta",
                                        "Ischnocnema parvus"= "Ischnocnema parva",
                                        "Ischnonecnema guentheri"= "Ischnocnema guentheri",
                                        "Leptodactylus marmoratus"= "Adenomera marmorata",
                                        "Hyla prasina"= "Boana prasina",
                                        "Ischnochnema guentheri"= "Ischnocnema guentheri",
                                        "Leptodactylus ocellatus"= "Leptodactylus latrans",
                                        "Leptodacylus ocellatus"= "Leptodactylus latrans",
                                        "Megaelosia apuana"= "Phantasmarana apuana",
                                        "Ololygon flavoguttata"= "Scinax flavoguttatus",
                                        "Ololygon hayii"= "Scinax hayii",
                                        "Ololygon obtriangulata"= "Scinax obtriangulatus",
                                        "Ololygon perpusilla"= "Scinax perpusillus",
                                        "Ololygon x-signata"= "Scinax x-signatus",
                                        "Osteocephalus langsdorffii"= "Itapotihyla langsdorffii",
                                        "Phyllomedusa cochranae"= "Phasmahyla cochranae",
                                        "Physalaemus franciscae"= "Physalaemus moreirae",
                                        "Physalaemus olfersi"= "Physalaemus olfersii",
                                        "Scinax fuscovaria"= "Scinax fuscovarius",
                                        "Scinax kautskyi"= "Scinax obtriangulatus",
                                        "Scinax perpusilla"= "Scinax perpusillus",
                                        "Scinax perpusilla"= "Scinax perpusillus",
                                        "Scinax perpusilus"= "Scinax perpusillus",
                                        "Sphaenorhynchus orophilus"= "Sphaenorhynchus platycephalus",
                                        "Sphaenorhyncus orophilus"= "Sphaenorhynchus platycephalus",
                                        "Trachycephialus mesophaeus"= "Trachycephalus mesophaeus" ,
                                        "Proceratophrys phyllostoma"= "Proceratophrys phyllostomus",
                                        "Chaunus ictericus" = "Rhinella icterica",
                                        "Chaunus ornatus" = "Rhinella ornata",
                                        "Dendropsophus minutos" = "Dendropsophus minutus",
                                        "Hyla albomarginata" = "Boana albomarginata",
                                        "Hyla anceps" = "Dendropsophus anceps",
                                        "Hyla berthalutzae" = "Dendropsophus berthalutzae",
                                        "Hyla bipunctata" = "Dendropsophus bipunctatus",
                                        "Hyla bischoffi" = "Boana bischoffi",
                                        "Hyla callipygia" = "Aplastodiscus albosignatus",
                                        "Hyla circumdata" = "Bokermannohyla circumdata",
                                        "Hyla decipiens" = "Dendropsophus decipiens",
                                        "Hyla elegans" = "Dendropsophus elegans",
                                        "Hyla luctuosa" = "Bokermannohyla luctuosa",
                                        "Hyla meridiana" = "Dendropsophus meridianus",
                                        "Hyla pseudomeridiana" = "Dendropsophus pseudomeridianus",
                                        "Hyla semilineata" = "Boana semilineata",
                                        "Hyla werneri" = "Dendropsophus werneri",
                                        "Ischinocnema octavioi" = "Ischnocnema octavioi",
                                        "Eleutherodactylus octavioi" = "Ischnocnema octavioi",
                                        "Ischnocnema abdit" = "Ischnocnema abdita",
                                        "Leptodactylus ajurauna" = "Adenomera ajurauna",
                                        "Leptodactylus engelsi" = "Adenomera engelsi",
                                        "Ololygon littoralis" = "Scinax littoralis",
                                        "Phrynohyas mesophaea" = "Trachycephalus mesophaeus",
                                        "Physalaemus curvieri" = "Physalaemus cuvieri",
                                        "Rhinella abei" = "Rhinella ornata"
                                        )) 

#testing if altitude predicts the effort (it does not)
ggplot(atl_amphib, aes(x=altitude, y =effort_months)) +
  geom_point() +
  geom_smooth(method = "glm") +
  theme_classic()

atl_amphib_sf = atl_amphib_sp %>% 
  st_as_sf( coords = c("longitude", "latitude"), crs = 4326) 


#select which species compose the frog assemblages around lost species points
lost_frogs_in = st_within(atl_amphib_sf, lost_frogs_sf) %>%  #selects points within the 5000m buffer
  as.data.frame() %>% 
  dplyr::right_join(lost_frogs) %>% 
  dplyr::select(row.id, col.id, Genero, Especie, Latitude, Longitude, last_seen, IUCN_status) %>% 
  dplyr::left_join(atl_amphib_sp) %>% 
  dplyr::mutate(effort_months = ifelse(is.na(effort_months), 0, effort_months)) %>% 
  dplyr::filter(!is.na(species)) %>% ### SOME SPECIES DO NOT HAVE SURVEYS NEARBY
  dplyr::rename(latitude_sp = Latitude,
                longitude_sp = Longitude) %>% 
  dplyr::select(id, Genero, Especie, latitude_sp, longitude_sp, last_seen, IUCN_status, species, reference_number, species_number,
                active_methods, passive_methods, year_start, year_finish, effort_months, latitude, longitude,
                altitude, temperature, precipitation, row.id, col.id) %>% 
  dplyr::rename(latitude_study = latitude,
                longitude_study = longitude) %>% 
  dplyr::mutate(last_seen = as.numeric(last_seen),
                effort_months = effort_months+1,
                effort_months = ifelse(is.na(effort_months), 1, effort_months),
                previous_survey = ifelse(year_finish < last_seen, 1, 0)) %>% 
  dplyr::filter(!grepl("cf.", species),
                !grepl("sp.", species),
                !grepl("gr.", species),
                !grepl("aff.", species)) 
#this may be needed
  # dplyr::mutate(Especie = dplyr::recode(Especie, "Boana clepsydra"= "Boana pulchella",
  #                                "Phrynomedusa vanzolinii" = "Phrynomedusa marginata",
  #                                "Thoropa petropolitana" = "Thoropa lutzi",
  #                                "Holoaden pholeter" = "Holoaden bradei",
  #                                "Proceratophrys phyllostomus" = "Proceratophrys melanopogon"))
#only one study was carried out prior to the last year of reporting a species (Paratelmatobius yepiranga)

unique(lost_frogs_in$Especie)

# creating a dataframe with all unique species
all_species_comm = c(lost_frogs_in$Especie, lost_frogs_in$species)
lost_frogs_spp = all_species_comm %>% 
  as.data.frame() %>% 
  dplyr::rename(Especie = 1) %>% 
  distinct(Especie, .keep_all = T)

row.names(lost_frogs_spp)=as.character(lost_frogs_spp$Especie)


### STILL NOT INCORPORATED
#inaturalist

inat_lost = read.csv("inat/observations-602502.csv")

inat_lost_sf = inat_lost  %>%  
  sf::st_as_sf(coords = c("longitude", "latitude"), crs = 4326) 
  
st_crs(atlfor) = st_crs(inat_lost_sf)

inat_lost_sf_atl = st_crop(inat_lost_sf, atlfor)  %>% 
  dplyr::mutate(row.id = row_number())

# mapView(inat_lost_sf_atl)

#select inaturalist records within 5000m buffer
inat_lost_atl = st_within(inat_lost_sf_atl, lost_frogs_sf, prepared = T) %>% 
  as.data.frame() %>% 
  dplyr::right_join(lost_frogs, by = "col.id") %>% 
  dplyr::left_join(as.data.frame(inat_lost_sf_atl), by = "row.id") %>% 
  dplyr::select(row.id, col.id, Genero, Especie, Latitude, Longitude, last_seen, IUCN_status, scientific_name)

# summing the number of observations for each loc
inat_lost_atl2 = inat_lost_atl%>% 
  group_by(Especie, Latitude, Longitude) %>% 
  dplyr::summarise(total_obs = length(scientific_name)) %>% 
  dplyr::right_join(inat_lost_atl)

sort(names(inat_lost_atl2))

#it would be to calculate average or total number of inat records within lost species buffers


all_species_inat = c(inat_lost_atl2$Especie, inat_lost_atl2$scientific_name)
lost_frogs_inat = all_species_inat %>% 
  as.data.frame() %>% 
  dplyr::rename(Especie = 1) %>% 
  distinct(Especie, .keep_all = T) %>% 
  na.omit(Especie) 

row.names(lost_frogs_inat)=as.character(lost_frogs_inat$Especie)

lost_frogs_all = rbind(lost_frogs_spp, lost_frogs_inat) %>% 
  dplyr::mutate(Especie = recode(Especie, "Ololygon argyreornata"= "Scinax argyreornatus",
                                 "Ololygon catharinae" = "Scinax catharinae",
                                 "Ololygon flavoguttatus" = "Scinax flavoguttatus",
                                 "Ololygon luizotavioi" = "Scinax luizotavioi",
                                 "Ololygon obtriangulata" = "Scinax obtriangulatus",
                                 "Ololygon perpusilla" = "Scinax perpusillus",
                                 "Ololygon v-signata" = "Scinax v-signatus",
                                 "Pithecopus rohdei" = "Phyllomedusa rohdei",
                                 "Adenomera ajuaruna" = "Adenomera ajurauna",
                                 "Fritziana fssilis" = "Fritziana fissilis",
                                 "Aplastodiscus ?umineus" = "Aplastodiscus flumineus",
                                 "Chaunnus crucifer" = "Rhinella crucifer",
                                 "Scinax fscovarius" = "Scinax fuscovarius",
                                 "Scinax x -signatus" = "Scinax x-signatus",
                                 "Aplastodicus leucopygius" = "Aplastodiscus leucopygius",
                                 "Aplastodiscus cocrhanae" = "Aplastodiscus cochranae",
                                 "Bokermanohyla circundata" = "Bokermannohyla circumdata",
                                 "Hyla heyeri" = "Hylodes heyeri",
                                 "Hyalinobatrachium uranoscopum" = "Vitreorana uranoscopa",
                                 "Hypsiboas atlanticus" = "Boana atlantica",
                                 "Hypsiboas bischof" = "Boana bischoffi",
                                 "Hypsiboas bischoff" = "Boana bischoffi",
                                 "Hypsiboas poaju" = "Boana poaju",
                                 "Hypsiboas prasinus" = "Boana prasina",
                                 "Hypsiboas raniceps" = "Boana raniceps",
                                 "Leptodatylus fuscus" = "Leptodactylus fuscus",
                                 "Lithobates palmipes" = "Rana palmipes",
                                 "Ololygon albicans" = "Scinax albicans",
                                 "Ololygon humilis" = "Scinax humilis",
                                 "Ololygon kautskyi" = "Scinax kautskyi",
                                 "Ololygon rizibilis" = "Scinax rizibilis",
                                 "Ololygon v-signatus" = "Scinax v-signatus",
                                 "Proceratophrys schirchii" = "Proceratophrys schirchi",
                                 "Scythrophys sawayae" = "Scythrophrys sawayae",
                                 "Vitreorana parvula" = "Vitreorana uranoscopa")) %>% 
  dplyr::filter(Especie != "Rhinella") %>% 
  distinct(Especie, .keep_all = T) 

row.names(lost_frogs_all) = lost_frogs_all$Especie


                                 
                                 
#200 species within lost species buffers


# reads phylogenetic tree
phy = ape::read.tree("RAxML_Rooted_Anura_bestTree_support.tre") # loading the phylogeny 
phy$tip.label <- gsub("_", " ", phy$tip.label)
head(phy)
phy = force.ultrametric(phy)

phy_species = as.data.frame(phy$tip.label) %>%
  rename(SCI_NAME = 1)


### MAYBE IMPUTATE!
# replacing related species with lost species (usually not present)

lost_species_missing = c("Aplastodiscus flumineus","Boana clepsydra","Boana cymbalum",  
                         "Bokermannohyla langei", "Crossodactylodes pintoi", "Crossodactylus dispar", 
                         "Crossodactylus boulengeri","Crossodactylus grandis", "Cycloramphus asper", "Cycloramphus catarinensis",  "Cycloramphus diringshofeni", 
                         "Cycloramphus duseni", "Dendrophryniscus stawiarskyi", "Haddadus plicifer", "Holoaden pholeter", "Hylodes glaber", 
                         "Hylodes mertensi",
                         "Hylodes vanzolinii", "Ischnocnema epipeda", "Ischnocnema pusilla",  "Melanophryniscus peritus",
                         "Phantasmarana jordanensis", "Phrynomedusa bokermanni", "Phrynomedusa vanzolinii",
                         "Physalaemus insperatus", "Proceratophrys gladius", "Proceratophrys phyllostomus",
                         "Scinax jureia", "Thoropa petropolitana"
                        
                         )

lost_species_sister = c("Aplastodiscus albosignatus","Boana ericae", "Boana cordobae",
                        "Bokermannohyla martinsi", "Crossodactylodes itambe", 
                        "Crossodactylus trachystomus", "Crossodactylus trachystomus", "Crossodactylus werneri", "Cycloramphus dubius", "Cycloramphus rhyakonastes",
                        "Cycloramphus lutzorum", "Cycloramphus mirandaribeiroi", "Dendrophryniscus brevipollicatus", "Haddadus binotatus",
                        "Holoaden bradei", "Hylodes sazimai", "Hylodes regius",
                        "Hylodes lateristrigatus", "Ischnocnema guentheri", "Ischnocnema parva","Melanophryniscus tumifrons",
                        "Megaelosia goeldii", "Phrynomedusa marginata", "Phrynomedusa marginata", 
                        "Physalaemus aguirrei", "Proceratophrys melanopogon", "Proceratophrys appendiculata",
                        "Scinax catharinae" ,"Thoropa lutzi"
                         )


attachment_list <- data.frame(
  new_species = lost_species_missing,
  target_species = lost_species_sister,
  branch_length = 0.01)

phy_mod = phy

new_branch_length = 0.01



for (i in 1:nrow(attachment_list)) {
  
  # Get the names for the current iteration
  new_sp <- attachment_list$new_species[i]
  target_sp <- attachment_list$target_species[i]
  
  # Find the numeric index of the target species
  target_index <- which(phy_mod$tip.label == target_sp)
  
  # CRITICAL CHECK: Ensure the target species exists in the tree
  if (length(target_index) == 0) {
    cat(paste0("Warning: Target species '", target_sp, 
               "' for new species '", new_sp, 
               "' was not found. Skipping this tip.\n"))
    next # Skip to the next iteration of the loop
  }
  
  # Attach the new tip
  phy_mod <- bind.tip(
    tree = phy_mod, 
    tip.label = new_sp, 
    where = target_index,
    edge.length = new_branch_length
  )
  
  cat(paste0("Successfully added '", new_sp, "' next to '", target_sp, "'.\n"))
}



all_species2 = as.data.frame(phy_mod$tip.label) %>%
  rename(SCI_NAME = 1)

sort(setdiff(lost_frogs_all$Especie,all_species2$SCI_NAME))


incons=name.check(phy_mod,lost_frogs_all) #check which species are in both datasets
incons.tree=as.vector(incons$tree_not_data)
atlfor_comm=drop.tip(phy_mod, incons.tree)
atlfor_comm=drop.tip(atlfor_comm, "Siphonops paulensis")

plot(atlfor_comm)
atlfor_comm_sp = as.data.frame(atlfor_comm$tip.label)

dist_matrix = cophenetic(atlfor_comm)


long_sp_dist = dist_matrix %>%
  # Step 1: Convert the matrix to a tibble, making row names into a new column
  as_tibble(rownames = "source_species") %>%
  # Step 2: Pivot the 'species' columns into a long format
  pivot_longer(
    cols = -source_species,         # Select all columns EXCEPT 'source_species' to pivot
    names_to = "target_species",    # Name the new column that holds the original column names
    values_to = "distance"          # Name the new column that holds the values (distances)
  ) %>% 
  dplyr::rename(Especie = source_species,
                species = target_species)


lost_frogs_surveys2 = lost_frogs_in %>% 
                  dplyr::left_join(long_sp_dist) %>% 
  group_by(id, Especie, latitude_sp, longitude_sp) %>% 
  dplyr::summarise(effort_months_sum = sum(effort_months),
            phydist_avg = mean(na.omit(distance))) %>% 
  ungroup()
  

lost_frogs_in_sf = lost_frogs_surveys2 %>% 
  st_as_sf(coords = c("longitude_sp", "latitude_sp"), crs = 4326) %>% 
  st_buffer(dist = set_units(5000,'m')) 


mapView(lost_frogs_in_sf)
mapbiomas1985 = raster("landuse/brasil_coverage_1985.tif")
mapbiomas2023 = raster("landuse/brasil_coverage_2023.tif")


all_species_percentages <- data.frame(
  Especie = character(),
  Pixels_Value_3_1985 = numeric(),
  Pixels_Value_3_2005 = numeric(),
  Percentage_Change_1985_2005 = numeric(),
  stringsAsFactors = FALSE # Prevents character columns from becoming factors
)



#####
for (i in 1:nrow(lost_frogs_in_sf)) {
  
  # Get the current species name (or identifier) for the current row
  current_species_name <- lost_frogs_in_sf$Especie[i]
  
  # --- Extract and process for 1985 ---
  # Extract raster values for the current spatial feature (row i)
  # df = TRUE ensures the output is a dataframe, making it easy to pipe with dplyr.
  mapbiomas1985_current_feature <- raster::extract(mapbiomas1985, lost_frogs_in_sf[i,], na.rm = TRUE, df = TRUE)
  
  # Calculate count of pixels with value 3 for 1985
  # Check if the extracted dataframe is not empty and contains the expected column
  if (!is.null(mapbiomas1985_current_feature) &&
      nrow(mapbiomas1985_current_feature) > 0 &&
      "brasil_coverage_1985" %in% colnames(mapbiomas1985_current_feature)) {
    
    # Count pixels with value 3
    count_1985 <- mapbiomas1985_current_feature %>%
      dplyr::filter(brasil_coverage_1985 == 3) %>%
      nrow() # Directly count the filtered rows
  } else {
    count_1985 <- 0 # No data or no pixels with value 3 found
  }
  
  
  # --- Extract and process for 2005 ---
  # Extract raster values for the current spatial feature (row i)
  mapbiomas2023_current_feature <- raster::extract(mapbiomas2023, lost_frogs_in_sf[i,], na.rm = TRUE, df = TRUE)
  
  # Calculate count of pixels with value 3 for 2023
  if (!is.null(mapbiomas2023_current_feature) &&
      nrow(mapbiomas2023_current_feature) > 0 &&
      "brasil_coverage_2023" %in% colnames(mapbiomas2023_current_feature)) {
    
    # Count pixels with value 3
    count_2023 <- mapbiomas2023_current_feature %>%
      dplyr::filter(brasil_coverage_2023 == 3) %>%
      nrow() # Directly count the filtered rows
  } else {
    count_2023 <- 0 # No data or no pixels with value 3 found
  }
  
  # --- Calculate Percentage Change ---
  percentage_change <- 0
  if (count_1985 > 0) {
    # Calculate percentage change: (new - old) / old * 100
    percentage_change <- ((count_2023 - count_1985) / count_1985) * 100
  } else if (count_2023 > 0) {
    # If 1985 count was 0 but 2023 count is > 0, it's an infinite increase.
    # We can represent this as a very large number or a specific indicator.
    # For simplicity, let's set it to 100 if 2023 has pixels but 1985 didn't.
    # Adjust this logic based on how you want to interpret this scenario.
    percentage_change <- Inf # Or a large number like 100 if you prefer a finite value
  } else {
    # Both are 0, so no change.
    percentage_change <- 0
  }
  
  
  # --- Store results for the current feature ---
  # Create a temporary dataframe for the current row's results
  current_feature_results <- data.frame(
    Especie = current_species_name,
    Pixels_Value_3_1985 = count_1985,
    Pixels_Value_3_2023 = count_2023,
    Percentage_Change_1985_2023 = percentage_change,
    stringsAsFactors = FALSE
  )
  
  # Append the results to the main dataframe
  all_species_percentages <- rbind(all_species_percentages, current_feature_results)
}

all_species_percentages2 = all_species_percentages %>% 
  dplyr::rename(Especie2 = Especie)
lost_frogs_in2 = lost_frogs_surveys2 %>% 
  cbind(all_species_percentages2) %>% 
  dplyr::rename(perc_forestloss_mean = Percentage_Change_1985_2023) %>% 
  dplyr::select(id, 2, last_seen, effort_months_sum, phydist_avg, perc_forestloss_mean, latitude_sp, longitude_sp)


#normalizing per population
normalize_minmax <- function(x) {
  return((x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE)))
}

frog_data_normalized_pop  = lost_frogs_in2 %>%
  dplyr::mutate(
    # Normalize TotalMonthsSurvey (higher values indicate higher disappearance likelihood)
    TotalMonthsSurvey_norm = normalize_minmax(effort_months_sum),
    
    # Normalize PercentForestLoss (higher values indicate higher disappearance likelihood)
    PercentForestLoss_norm = normalize_minmax(perc_forestloss_mean),
    
    # Normalize YearLastSeen, then invert it
    # First, normalize YearLastSeen (higher year -> higher norm value)
    YearLastSeen_norm = normalize_minmax(last_seen),
    # Then, invert it: (1 - normalized_value) so that earlier years (lower original values)
    # get a higher score, indicating higher disappearance likelihood.
    YearLastSeen_inverted = 1 - YearLastSeen_norm,
    phydist_norm = normalize_minmax(phydist_avg)
  )


frog_data_indexed_pop = frog_data_normalized_pop %>%
  dplyr::mutate(
    Disappearance_Index_Equal = TotalMonthsSurvey_norm + PercentForestLoss_norm + YearLastSeen_inverted + phydist_norm
  )

write.csv(frog_data_indexed_pop, "index_lostspecies_pop.csv")
unique(lost_frogs_in2$Especie)


### Some species are missing. why?
lost_frogs_in2_sp = (lost_frogs_in2 %>% 
                       dplyr::select(-id, latitude_sp, longitude_sp)) %>% 
  group_by(Especie) %>% 
  dplyr::summarise(perc_forestloss_mean = mean(perc_forestloss_mean),
                   phydist_avg_sp = mean(phydist_avg),
                   last_seen = mean( last_seen),
                   effort_avg = mean(effort_months_sum)) %>% 
  dplyr::left_join(lost_frogs_in2 %>% 
                     dplyr::select(-id, latitude_sp, longitude_sp)) %>% 
  dplyr::distinct(Especie, .keep_all = T)


names(lost_frogs_in2)

ggplot(lost_frogs_in2, aes(y = phydist_avg, x = effort_months_sum, color = perc_forestloss_mean)) +
  geom_smooth(method = "lm", color = "grey2", fill = "grey") + 
  geom_point(size = 6) + 
  theme_classic() +
  scale_color_gradient(low = "orange4", high = "darkgreen")

normalize_minmax <- function(x) {
  return((x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE)))
}

frog_data_normalized <- lost_frogs_in2 %>%
  dplyr::mutate(
    # Normalize TotalMonthsSurvey (higher values indicate higher disappearance likelihood)
    TotalMonthsSurvey_norm = normalize_minmax(effort_months_sum),
    
    # Normalize PercentForestLoss (higher values indicate higher disappearance likelihood)
    PercentForestLoss_norm = normalize_minmax(perc_forestloss_mean),
    
    # Normalize YearLastSeen, then invert it
    # First, normalize YearLastSeen (higher year -> higher norm value)
    YearLastSeen_norm = normalize_minmax(last_seen),
    # Then, invert it: (1 - normalized_value) so that earlier years (lower original values)
    # get a higher score, indicating higher disappearance likelihood.
    YearLastSeen_inverted = 1 - YearLastSeen_norm,
    phydist_norm = normalize_minmax(phydist_avg)
  )


frog_data_indexed <- frog_data_normalized %>%
  dplyr::mutate(
    Disappearance_Index_Equal = TotalMonthsSurvey_norm + PercentForestLoss_norm + YearLastSeen_inverted + phydist_norm
  )


ranked_species = frog_data_indexed %>%
  dplyr::arrange(desc(Disappearance_Index_Equal)) %>% # Use the equal-weighted index for ranking
  dplyr::select(Especie, phydist_norm, effort_months_sum, perc_forestloss_mean, last_seen, Disappearance_Index_Equal, latitude_sp, longitude_sp)  %>% 
  dplyr::left_join(lost_frogs_in %>% 
                     dplyr::distinct(Especie, .keep_all = T) %>% 
                     dplyr::select(Especie, IUCN_status)) %>% 
  dplyr::mutate(Especie = ifelse(last_seen == 1983, "Phrynomedusa vanzolinii", Especie),
                IUCN_status = ifelse(Especie == "Phrynomedusa vanzolinii", "CR(PE)", IUCN_status))

ranked_species_sf = ranked_species %>% 
  st_as_sf(coords = c("longitude_sp", "latitude_sp"), crs = 4326) %>% 
  st_buffer(dist = set_units(5000,'m'))

st_crs(atlfor) = st_crs(ranked_species_sf)


ranked_species_sp = ranked_species %>% 
  group_by(Especie, last_seen) %>% 
  dplyr::summarise(phydist_norm_avg = mean(phydist_norm),
                   peffort_months_sum_avg = mean(effort_months_sum),
                   perc_forestloss_mean_avg = mean(perc_forestloss_mean),
                   disappearance_avg = mean(Disappearance_Index_Equal),
                   disappearance_sd = sd(Disappearance_Index_Equal)) %>% 
  dplyr::left_join(ranked_species %>% 
                    dplyr::distinct(Especie, .keep_all = T) %>% 
                    dplyr::select(Especie, IUCN_status)) %>% 
  dplyr::mutate(disappearance_sd = ifelse(is.na(disappearance_sd), 0, disappearance_sd))

row.names(ranked_species_sp) = ranked_species_sp$Especie

ranked_species_spp = unique(ranked_species_sp$Especie)
  
library(forcats)

ggplot(ranked_species_sp, aes(y = as.numeric(disappearance_avg), x = fct_reorder(Especie, disappearance_avg), 
                              color = IUCN_status, 
                              size = disappearance_sd)) +
  geom_point() +
  theme_classic() +
  scale_color_manual(values = c("#D81E05", "#D1D1C6", "black", "#60C659"))

library(diversitree)

atlfor_comm2 = atlfor_comm

incons2=name.check(atlfor_comm,ranked_species_sp) #check which species are in both datasets
incons.tree2=as.vector(incons2$tree_not_data)
atlfor_comm3=drop.tip(atlfor_comm, incons.tree2)

dev.new()
plot(atlfor_comm3)




ggplot()+  
  geom_sf(data = atlfor, colour="black",fill="grey", alpha=.3, size = .25) +
  theme_classic(base_size = 14) +
  geom_sf(data=ranked_species_sf, aes(fill = Disappearance_Index_Equal), pch=20, size=20, alpha = 0.9) +
  scale_fill_gradient(low = "darkblue", high = "darkred") +
  theme(legend.position = "")





