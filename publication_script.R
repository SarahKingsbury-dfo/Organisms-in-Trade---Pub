library(readxl)
library(ggplot2)
library(scales)
library(kableExtra)
library (viridis)
library(ggforce)
library (taxize)
library (stringr)
library(RColorBrewer)
library(stringdist)
library (tidyverse)


#species that were catalogued visually-offered for sale online or observed instore
Catalogued<-read_excel("data/SS5-Species Catalogue.xlsx")%>%
  mutate(Keyword=gsub("Crustcean", "Crustacean", Keyword, fixed=T)) #fixing a typo

#species genetically IDed
ABL<-read_excel('data/SS3-Species Genetic Analysis.xlsx')%>%
  rename("Keyword"="Specimen Type")%>%
  mutate(Keyword=gsub("Crustcean", "Crustacean", Keyword, fixed=T)) #fixing a typo

#species that were morphologically IDed
Morph_ID<-read_excel('data/SS2-Species Morphologic Assessments.xlsx')%>%
  mutate(Keyword=gsub("Crustcean", "Crustacean", Keyword, fixed=T)) #fixing a typo

#bind together catalogued and morphologically IDed lists
Allen<-Catalogued%>%
  mutate(ID='NA')%>%
  rename("scientific_name"='likely_scientific_name')%>%
  select("Keyword", "scientific_name", 'ID',  "instore_scientific_name", "instore_common_name", 'day', 'month')%>%
  rbind(Morph_ID%>% select("Keyword", "scientific_name", 'ID',  "instore_scientific_name", "instore_common_name", 'day', 'month'))

#summarize the number of species
sum_allen<-Allen%>%
  filter(!scientific_name %in% c('N/a', 'Unknown', 'Unlisted', 'Corydoras sp. CW010', 'NA', "Various Species", "Variable", 'Unclear'))%>%
  mutate(scientific_name=gsub('sp.', "", scientific_name, fixed=T), #multiple entries that give the genus but also the genus with sp. or spp.
         scientific_name=gsub('spp.', "", scientific_name, fixed=T),
         morph=case_when(!ID == 'NA'~'Yes',
                         ID== 'NA'~'No'))%>%
  group_by(Keyword, morph)%>%
  filter(!scientific_name == 'NA')%>%
  distinct(scientific_name)%>%
  summarise(n=n())

ggplot(sum_allen, aes(x=Keyword, fill=Keyword))+
  geom_histogram(stat='count')

N_sources_allen<-Catalogued%>%
  select(likely_scientific_name, Source)%>%
  group_by(Source)%>%
  summarize(n_source=n())

costs<-Catalogued%>%
  select(likely_scientific_name, instore_price_CAD, Keyword)%>%
  mutate(instore_price_CAD=as.numeric(instore_price_CAD))%>%
  filter (!instore_price_CAD %in% c("Unlisted, N/a"))%>%
  filter (instore_price_CAD <200)#remove outliers that are greater than this value

ggplot(costs, aes(x=Keyword, instore_price_CAD))+
  geom_count(aes(col = Keyword, size=after_stat(n)), position = 'jitter')+
  scale_color_discrete(palette = 'viridis', guide='none')+
  labs(y="Listed price per species ($ CDN)", x='Taxon', size="Number of species")+
  theme_bw()+
  coord_flip()

ggsave('outputdata/price_per_species.png')

#Comparisons of Allen and ABL list with MAR FW AIS watchlist
watchlist_risk<-read_excel("data/SS8-RLRA Assessed List_revised_17Mar2025.xlsx", sheet = 2)

watchlist_OIT_allen<-Allen%>%
  left_join(watchlist_risk, by=c('scientific_name'='species_latin'))%>%
  filter(scientific_name %in% c(watchlist_risk$species_latin))%>%
  select(scientific_name, species_common, Family, `Global environmental risk`)%>%
  rename('Scientific Name'='scientific_name',
         'Common Name'='species_common')%>%
  distinct()%>%
  mutate(`Visual ID`="x")

watchlist_OIT_ABL<-ABL%>%
  left_join(watchlist_risk, by=c(`Genetic Scientific Name`='species_latin'))%>%
  filter(`Genetic Scientific Name` %in% c(watchlist_risk$species_latin))%>%
  select(`Genetic Scientific Name`, species_common, Family, `Global environmental risk`)%>%
  rename('Scientific Name'=`Genetic Scientific Name`,
         'Common Name'='species_common')%>%
  distinct()%>%
  mutate(`Genetic ID`="x")

watchlist_OIT<-watchlist_OIT_allen%>%
  left_join(watchlist_OIT_ABL, by=c('Scientific Name', 'Common Name', 'Family', 'Global environmental risk'))

table1<-kbl(watchlist_OIT)%>%
  kable_classic()

save_kable(table1, "outputdata/High-risk_OIT_Table.png")

#ABL vs Allen list comparison
Allen_names<-Allen%>%
  filter(!scientific_name %in% c('N/a', 'Unknown', 'Unlisted', 'Corydoras sp. CW010', 'NA', "Various Species", "Variable", 'Unclear'))%>%
  mutate(scientific_name =gsub('sp.', "", scientific_name , fixed=T), #multiple entries that give the genus but also the genus with sp. or spp.
         scientific_name=gsub('spp.', "", scientific_name , fixed=T))%>%
  distinct(scientific_name )

ABL_names<-ABL%>%
  rename('Scientific Name'=`Genetic Scientific Name`, 
         'Sp. Good Match?'='Morphogical ID match Genetic ID: Species-level',
         'Gn. Good Match?'='Morphogical ID match Genetic ID: Genus-level',
         'scientific_name'= "Morphological Scientific Name")%>%
  select('Scientific Name', 'Sp. Good Match?','Gn. Good Match?', 'scientific_name', 'Keyword')%>%
  mutate(`Scientific Name`=gsub('sp.', "", `Scientific Name`, fixed=T), #multiple entries that give the genus but also the genus with sp. or spp.
         `Scientific Name`=gsub('spp.', "", `Scientific Name`, fixed=T))%>%
  distinct()

#what species were found only by genetic ID?
ABL_only<-ABL_names%>%
  distinct(`Scientific Name`)%>%
  filter(!`Scientific Name` %in% Allen_names$scientific_name)

MisID<-ABL_names%>%
  rowwise()%>%
  mutate(dist=stringdist(scientific_name, `Scientific Name`, method='jw')) #calculate the Jaro distance between species names to determine threshold for genus to species match

MisID_names<-MisID%>%
  distinct(`Scientific Name`)

write.csv(MisID, "outputdata/Misidentified_sp_19Jan2026.csv")

#data summaries
name_given<-Morph_ID%>% #compare difference between instore species names and morphologically assessed names
  na.omit(instore_scientific_name)%>% #remove NAs
  filter(!(instore_scientific_name %in% c("N/a", "Unclear", "Unlisted", "Various Species", "Variable")))%>% #remove when the store had not assigned a name
  rowwise()%>%
  mutate(dist=stringdist(scientific_name, instore_scientific_name, method='jw'))%>% 
  as.data.frame()%>%
  arrange(dist)

name_correctness<-name_given%>%
  filter(!dist=='NA')%>% #remove any potential NAs
  group_by(Keyword, dist)%>% #for each type of taxon and each category of distance
  summarise(n=n())

ggplot(name_correctness, aes(x=Keyword, y=n))+
  geom_bar(stat='identity')+
  theme_bw()

ggplot(name_given, aes(x=Keyword, y=dist))+
  geom_boxplot(fill='orchid3')+
  geom_jitter(colour='black', size=1, alpha=0.9)+
  labs(x='Taxon', y='Distance Between Names')+
  theme_bw()

ggsave("outputdata/box_n_whisker_petstorename_Allenname.png", width=8, height=8, unit='in')

ggplot(MisID %>% filter(!Keyword == 'Hitchhiker'), aes(x=Keyword, y=dist))+
  geom_boxplot(fill='orchid3')+
  geom_jitter(colour='black', size=1, alpha=0.9)+
  labs(x='Taxon', y='Distance Between Names')+
  theme_bw()

ggsave("outputdata/box_n_whisker_morphID vs geneID.png", width=8, height=8, unit='in')

#compare across all IDing exercises
MisID_all<-MisID%>% 
  filter(`Gn. Good Match?`=='N')%>% #determine what sp were morphologically misIDed
  left_join(name_given, by="scientific_name")%>%
  filter(!instore_scientific_name == 'NA') #compared to instore IDs


#####inter list comparisons
#Now compare Acadia U species list with Brinklow et al. 2021 OIT species list and Kingsbury et al. 2025 watchlist
brinklow<-read_xlsx("data/Brinklow_etal_2021_SpeciesList.xlsx")

freq<-brinklow%>%
  group_by(Updated_Standardized_SpSciName)%>%
  summarise(n=n())

#How often were species IDed in Nova Scotia that weren't in the Brinklow paper? 
match_allen<-Allen_names%>% 
  select(scientific_name)%>% #matching only between species names
  distinct(scientific_name)%>% #only count each species one time
  left_join(freq, by=c('scientific_name'='Updated_Standardized_SpSciName'))%>% #match Allen names to those imported into Canada
  mutate(n=ifelse(is.na(n), 0, n)) #not all species from the Acadia U find were reported as imported to Canada. therefore, we need to change NA to zero. 

match_ABL<-ABL_names%>% 
  select("Scientific Name")%>% #matching only between species names
  distinct(`Scientific Name`)%>% #only count each species one time
  left_join(freq, by=c("Scientific Name"='Updated_Standardized_SpSciName'))%>% #match ABL names to those imported into Canada
  mutate(n=ifelse(is.na(n), 0, n))%>% #not all species from the Acadia U find were reported as imported to Canada. therefore, we need to change NA to zero. 
  filter(!`Scientific Name` %in% match_allen$scientific_name)#remove species already covered by the Allen match

#frequency plot of how often Allen project species were reported as imported into Canada by Brinklow

ggplot(match_allen, aes(x=n))+
  geom_density(aes(y=..count..), fill = "lightgray")+
  theme_bw()

ggplot(match_allen, aes(x=n))+
  geom_histogram(bins=30, col='black', fill='grey')+
  geom_histogram(data=match_ABL, aes(x=n), bins=30, col='black', fill='lightblue')+
  labs(y="# species from Allen list", x="# of import records (Brinklow et al. 2021)")+
  theme_bw()+
  facet_zoom(ylim=c(0, 50))

ggsave("outputdata/histogram of Allen list imported.png")

#Comparison with CBSA data from T. Skelton (2024) data

Skelton<-read_xlsx("data/SS4-Skelton List.xlsx")%>%
  select(-Full_name)%>%
  mutate(ScientificName= as.character(paste0(Genus, " ", Species)))

#No sp. from the SKelton list matched sp. from G. Allen's list
#But how many sp. in Allen list are plants or molluscs or crustacean? 
#Skelton groups species by plant, 'live rock,' and 'snail', which loosely would match Allen categories of "Plant, Mollusc, Crustacean" 
sticky_pets_allen<-Allen%>%
  rename("ScientificName"="scientific_name")%>%
  filter(Keyword %in% c("Plant", "Mollusc", "Hitchhiker"))%>% #removed comparisons with fish and amphibians
  filter(!ScientificName %in% c('N/a', 'Unknown', 'Unlisted', 'Corydoras sp. CW010', 'NA', "Various Species", "Variable", 'Unclear'))%>%
  mutate(ScientificName=gsub('spp.', "sp.", ScientificName, fixed=T))%>% #the SKelton list uses sp. but not sp.
  select (ScientificName)%>%
  distinct(ScientificName)%>% #only count each sp once
  left_join(Skelton, by="ScientificName")%>%
  select(-Item_category, -Genus, -Species)%>%
  mutate(Count=ifelse(is.na(Count), 0, Count))%>%
  select(ScientificName, Count)

sticky_pets_ABL<- ABL%>%
  rename("ScientificName"="Genetic Scientific Name")%>%
  filter(Keyword %in% c("Plant", "Mollusc", "Hitchhiker"))%>% #removed comparisons with fish and amphibians
  select (ScientificName)%>%
  distinct(ScientificName)%>% #only count each sp once
  left_join(Skelton, by="ScientificName")%>%
  select(-Item_category, -Genus, -Species)%>%
  mutate(Count=ifelse(is.na(Count), 0, Count))%>%
  filter(!ScientificName %in% sticky_pets_allen$ScientificName)%>%#remove duplicates with the Allen list above
  #rename("scientific_name"="Scientific Name")%>%
  select(ScientificName, Count)

sticky_pets<-rbind(sticky_pets_allen, sticky_pets_ABL)


ggplot(sticky_pets_allen, aes(x=Count))+
  geom_histogram(bins=30, col='black', fill='grey')+
  geom_histogram(data=sticky_pets_ABL, aes(x=Count), bins=30, col='black', fill='lightblue')+
  labs(y="# species from Allen list", x="# of import records (Skelton 2024)")+
  theme_bw()+
  facet_zoom(ylim=c(0, 50))

ggsave("outputdata/histogram of Allen list vs. import occurrence from SkeltonList.png")

#Olden et al. 2020 online auction list of species purchased in Canada 
#Data downloaded 18 Sept 2025 from https://public.tableau.com/app/profile/julian.olden/viz/Olden_etal2020/Trade_Flow_Map

Olden<-read.csv("data/Olden_2020_CAN_data.csv")%>%
  mutate(species=stringr::str_extract(string = Final.Sp.Cat,
                                      pattern = "(?<=\\().*(?=\\))"))

#Check for matches between species found in NS and Olden's list of species

Olden_allen<-Allen_names%>% 
  select(scientific_name)%>% #matching only between species names
  distinct(scientific_name)%>% #only count each species one time
  left_join(Olden, by=c("scientific_name"="species"))%>% #We will only be matching species with full names from Olden's list
  filter(!Buyerloc == 'NA')%>% #remove any joins that did not match between both lists
  group_by(scientific_name)%>%
  summarise(n=n())%>%
  filter(!scientific_name == 'NA')

Olden_ABL<-ABL_names%>% 
  select("Scientific Name")%>% #matching only between species names
  distinct(`Scientific Name`)%>% #only count each species one time
  left_join(Olden, by=c(`Scientific Name`="species"))%>%
  filter(!Buyerloc == 'NA')%>% #remove any joins that did not match between both lists
  filter(!`Scientific Name` %in% Olden_allen$scientific_name)%>% #remove duplicates with the Allen list above
  group_by(`Scientific Name`)%>%
  summarise(n=n())

#Appendix 6 list from Mandrak et al. (2013): https://waves-vagues.dfo-mpo.gc.ca/Library/361243.pdf
Mandrak<-read_excel('data/Mandrak.xlsx')%>%
  select("Scientific name", "Aquarium Trade Volume (#)")%>%
  filter(`Aquarium Trade Volume (#)` >=1)%>% #some species may have been considered but did not have import records
  na.omit() #some species simply had an NA

Mandrak_allen<-Allen_names%>% 
  select(scientific_name)%>% #matching only between species names
  distinct(scientific_name)%>% #only count each species one time
  left_join(Mandrak, by=c("scientific_name"="Scientific name"))%>% 
  mutate(Count=ifelse(is.na(`Aquarium Trade Volume (#)`), 0, `Aquarium Trade Volume (#)`))%>% #only include species that are imported for aquariums
  select(scientific_name, Count)

MAndrak_ABL<-ABL_names%>% 
  select("Scientific Name")%>% #matching only between species names
  distinct(`Scientific Name`)%>% #only count each species one time
  left_join(Mandrak, by=c(`Scientific Name`="Scientific name"))%>%
  mutate(Count=ifelse(is.na(`Aquarium Trade Volume (#)`), 0, `Aquarium Trade Volume (#)`)) %>%
  filter(!`Scientific Name` %in% Mandrak_allen$scientific_name)%>% #remove duplicates with the Allen list above
  rename('scientific_name'='Scientific Name')%>%
  select(scientific_name, Count)

Mandrak_match<-rbind(Mandrak_allen, MAndrak_ABL)

ggplot(Mandrak_allen, aes(x=Count))+
  #geom_freqpoly(stat='bin')
  geom_histogram(bins=30, col='black', fill='grey')+
  geom_histogram(data=MAndrak_ABL, aes(x=Count), bins=30, col='black', fill='lightblue')+
  ggbreak::scale_x_break(breaks=c(55000,4571500 ))+
  labs(y="# species from Allen list", x="# of import records (Mandrake et al. 2013)")+
  theme_bw()+
  facet_zoom(ylim=c(0, 50))

ggsave("outputdata/histogram of Allen list vs. import occurrence from MandrakeList.png") #Unfortunately, plot is unuseful b/c too many species w/variety of # import records

###Watchlist Comparisons

#What about watchlist species with the Skelton report, are there any matches? 
#Look more specifically for high-risk sp. from the Kingsbury et al. watchlist
match_h_risk<-Allen_names%>%
  left_join(watchlist_risk, by=c('scientific_name'='species_latin'))%>%
  filter(scientific_name %in% c(watchlist_risk$species_latin))%>%
  select(scientific_name, `Global environmental risk`)%>%
  distinct()%>%
  rename("species"="scientific_name")%>%
  mutate(source="Allen")

brinklow_watchlist<-freq%>%
  left_join(watchlist_risk, by=c('Updated_Standardized_SpSciName'='species_latin'))%>%
  filter(Updated_Standardized_SpSciName %in% c(watchlist_risk$species_latin))%>%
  select(Updated_Standardized_SpSciName, `Global environmental risk`)%>%
  distinct()%>%
  rename("species"="Updated_Standardized_SpSciName")%>%
  mutate(source="Brinklow")

ABL_watchlist<-ABL_names%>%
  left_join(watchlist_risk, by=c("Scientific Name"='species_latin'))%>%
  filter(`Scientific Name` %in% c(watchlist_risk$species_latin))%>%
  select(`Scientific Name`, `Global environmental risk`)%>%
  distinct()%>%
  rename("species"="Scientific Name")%>%
  mutate(source="ABL")%>%
  filter(!species %in% match_h_risk$species)#remove species already covered by the Allen match

match_s_w<-Skelton%>%
  left_join(watchlist_risk, by=c("ScientificName"="species_latin"))%>%
  select(ScientificName, `Global environmental risk`)%>%
  mutate(source="Skelton")%>%
  rename("species"="ScientificName")%>%
  filter(!`Global environmental risk` =='NA')

Olden_watchlist<-Olden%>%
  left_join(watchlist_risk, by=c("species"="species_latin"))%>%
  filter(!Buyerloc == 'NA')%>%#remove any joins that did not match between both lists
  group_by(species, `Global environmental risk`)%>%
  mutate(source="Olden")%>%
  select(species, `Global environmental risk`, source)%>%
  filter(!`Global environmental risk` =='NA') #focus only on species from the Olden list that are also watchlist species

Mandrak_watchlist<-Mandrak%>%
  left_join(watchlist_risk, by=c("Scientific name"="species_latin"))%>% 
  filter(!`Aquarium Trade Volume (#)`=='NA')%>%
  group_by(`Scientific name`, `Global environmental risk`)%>%
  mutate(source="Mandrak")%>%
  rename("species"="Scientific name")%>%
  select(species, `Global environmental risk`, source)%>%
  filter(!`Global environmental risk` =='NA')
  
combined_OIT_watchlist<-rbind(match_h_risk, brinklow_watchlist, ABL_watchlist, Olden_watchlist, match_s_w, Mandrak_watchlist)%>%
  distinct()

ggplot(combined_OIT_watchlist, aes(x=species, y=`Global environmental risk`, col=source, shape=source))+
  geom_point(alpha=1, position = "jitter", size=3)+
  scale_color_manual(values=c(  
    "#313695",
    "#74ADD1",
    "grey",
    "#FEE090",
    "#FDAE61",
    "#D73027"
                                )) +
  labs(x="Species Name", y="Species Invasion Risk Score")+
  scale_y_continuous(breaks=c(2,4,6,8,10,12))+
  theme(panel.grid.major = element_line(linetype = "dashed", color = "grey", size = 0.5),
        panel.grid.minor = element_blank(),
        panel.background = element_rect(fill = "white", colour = "black"))+
  coord_flip()


ggsave("outputdata/watchlist_sp_imports.png", width=9, height = 9, unit='in')

#Now see if watchlist sp are capture in Skeleton's list



#Now look to see which watchlist species are common or unique across all lists
watchlist_sp<-rbind(watchlist_OIT_allen%>%
                      select(`Scientific Name`, `Global environmental risk`)%>%
                      mutate (source="Allen"),
                    watchlist_OIT_ABL%>%
                      select(`Scientific Name`, `Global environmental risk`)%>%
                      mutate(source="ABL"),
                    brinklow_watchlist%>%
                      select(species, `Global environmental risk`, source)%>%
                      rename("Scientific Name"="species"),
                    match_s_w%>%
                      select(species, `Global environmental risk`, source)%>%
                      rename("Scientific Name"="species"),
                    Olden_watchlist%>%
                      rename("Scientific Name"="species")%>%
                      select(`Scientific Name`, `Global environmental risk`, source),
                    Mandrak_watchlist%>%
                      rename("Scientific Name"="species")%>%
                      select(`Scientific Name`, `Global environmental risk`, source))%>%
  pivot_wider(names_from = c(source), values_from = source, values_fn=~1, values_fill = 0 )%>%
  arrange(`Scientific Name`)

watchlist_sp$sum<-rowSums(watchlist_sp[, c("Allen", "ABL", "Brinklow", "Skelton", 'Olden', 'Mandrak')])


write.csv(watchlist_sp, "outputdata/watchlist_sp_in_Canada.csv")

#Now remake the combined watchlist and summarize via table
table_5<-kbl(watchlist_sp%>%select(-sum))%>%
  kable_classic()

save_kable(table_5, "outputdata/watchlist_sp_in_Canada.png")

#How many species have some kind of import or online purchase record?
Allen_record<-Allen%>%
  rename("species"="scientific_name")%>%
  filter(!species %in% c('N/a', 'Unknown', 'Unlisted', 'Corydoras sp. CW010', 'NA', "Various Species", "Variable", 'Unclear'))%>%
  mutate(species=gsub('sp.', "", species, fixed=T), #multiple entries that give the genus but also the genus with sp. or spp.
         species=gsub('spp.', "", species, fixed=T))%>%
  select (species)%>%
  distinct(species)%>%
  mutate(imported_or_purchased=case_when(species %in% brinklow$Updated_Standardized_SpSciName ~ "Y",
                                         species %in% Skelton$ScientificName ~ "Y",
                                         species %in% Olden$species~ "Y",
                                         species %in% Mandrak$`Scientific name`~'Y'))%>%
  filter(imported_or_purchased == "Y")

ABL_record<-ABL%>%
  rename("species"="Genetic Scientific Name")%>%
  select (species)%>%
  distinct(species)%>%
  mutate(imported_or_purchased=case_when(species %in% brinklow$Updated_Standardized_SpSciName ~ "Y",
                                         species %in% Skelton$ScientificName ~ "Y",
                                         species %in% Olden$species~ "Y",
                                         species %in% Mandrak$`Scientific name`~'Y'))%>%
  filter(imported_or_purchased == "Y")%>%
  filter (!species %in% Allen_record$species)

records_avail<-rbind(Allen_record, ABL_record)

#Combine import comparisons into a single df for better plotting

combined_import<-rbind(sticky_pets_allen%>%
  mutate(source='Skelton')%>%
  rename('n'='Count',
         'scientific_name'='ScientificName'),
  sticky_pets_ABL%>%
    mutate(source='Skelton')%>%
    rename('n'='Count',
           'scientific_name'='ScientificName'),
  Olden_allen%>%
    mutate(source='Olden'),
  Mandrak_allen%>%
    mutate(source='Mandrak')%>%
    rename('n'='Count'),
  MAndrak_ABL%>%
    mutate(source='Mandrak')%>%
    rename('n'='Count'),
  match_allen%>%
    mutate(source='Brinklow'),
  match_ABL%>%
    mutate(source='Brinklow')%>%
    rename('scientific_name'='Scientific Name'))%>%
  mutate(n=as.numeric(n))%>%
  filter(!scientific_name=='NA')

check_import<-combined_import%>% 
  select(-source)%>%
  distinct(scientific_name)%>% 
  group_by(scientific_name)%>%
  summarise(n=sum(n))

#comparison of lists: which lists had the greatest number of zeros (i.e. no import/purchase record for Allen list)
ggplot(combined_import, 
       aes(x = n + 1, fill = source)) + #adjusted zeros to show on plot
  geom_density(
    aes(y = after_stat(density / max(density))),  # normalize peaks for inter-list comparisons
    linewidth = 1, 
    alpha = 0.5
  ) +
  scale_x_log10(expand = c(0, 0),
                breaks = scales::log_breaks(n = 6),
                labels = scales::label_number()) +
  scale_y_continuous(expand = c(0, 0))+
  labs(
    x = "Number of Import or Purchase Records by List (Log10 scale, zero adjusted)",
    y = "Density (each curve scaled to max = 1)",
    fill = "List"
  ) +
  theme_bw()

ggsave("outputdata/interlist_comparison.png", width=10, height=8, units = 'in')
