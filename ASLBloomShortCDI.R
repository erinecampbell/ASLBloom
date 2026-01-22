library(tidyverse)
library(here)
library(lme4)
library(stats)
library(readxl)
library(ggpubr)

set.seed(580)

AoACategories <- read_excel("ASLCDI_AoA_categories.xlsx") %>%
  # convert aoa_category columns to factors so that we can group by category
  mutate(BGLM_aoa_category = as.factor(BGLM_aoa_category),
         BGLM_aoa_category_evenbins = as.factor(BGLM_aoa_category_evenbins),
         Empirical_aoa_category = as.factor(Empirical_aoa_category),
         Empirical_aoa_category_evenbins = as.factor(Empiral_aoa_category_evenbins)) %>%
# remove NA values of Age.Of.Acquisition
na.omit(Age.Of.Acquisition)%>%
  rename("Sign" = `Entry ID`)

# create new dfs that include one randomly selected sign from each aoa category

BGLM_random_signs <- AoACategories %>%
  group_by(BGLM_aoa_category) %>%
  sample_n(1) %>%
  ungroup()%>%
  mutate(in_BGLM = "yes")
# BGLM_evenbins_random_signs <- AoACategories %>%
#   group_by(BGLM_aoa_category_evenbins) %>%
#   sample_n(1) %>%
#   ungroup()%>%
#   mutate(in_BGLM_evenbins = "yes")
BGLM_evenbins_random_signs <- AoACategories %>%
 rename("in_BGLM_evenbins" = "BGLM_aoa_category_evenbins_selected") %>%
  filter(in_BGLM_evenbins == "yes")

Empirical_random_signs <- AoACategories %>%
  group_by(Empirical_aoa_category) %>%
  sample_n(1) %>%
  ungroup() %>%
  mutate(in_Empirical = "yes")
Empirical_evenbins_random_signs <- AoACategories %>%
  group_by(Empirical_aoa_category_evenbins) %>%
  sample_n(1) %>%
  ungroup()%>%
  mutate(in_Empirical_evenbins = "yes")


# load/wrangle/clean full CDI data

######## SKIP TO LINE 233 ###########

# create object called "file_path" which is where the data will be saved ----
    ### FOR NOW THIS IS NOT WORKING, SO I AM JUST COPYING FROM ANOTHER PROJECT FOLDER
file_path <- here("data", "mydata.rdata") 

# load data if already saved; if not, pull live data from Knack ----

file_path <- here("data", "mydata.rdata") 

# load data if already saved; if not, pull live data from Knack ----

if (file.exists(file_path)) {
  load(file_path)
} else {
  setwd(here("ASLCDI-master"))
  devtools::install()
  library(ASLCDI)
  dat <- LiveKnackData()
  ChildLevel <- dat$allCombined #this is the child-level data
  ItemLevel <- dat$CDI #this is the item-level data
  save(ChildLevel, ItemLevel, file = here("data", "mydata.RData"))
}

# clean child level data ----
# two children are duplicated; remove the second entry for the duplicate ID

ChildLevel <- ChildLevel %>%
  group_by(ID) %>%
  filter(row_number() == 1)

# filter out participants > 60 months ----

ChildLevel <- ChildLevel %>% filter(Age < "61")

# filter out null parent hearing status

ChildLevel <-
  ChildLevel %>% filter(ParentHearingStatus == "Deaf Parents" |
                          ParentHearingStatus == "Hearing Parents")

# filter out "prefer not to answer" and 'hearing' child hearing status

ChildLevel <-
  ChildLevel %>% filter(
    Childs.Hearing.Status == "Deaf (severe/profound)" |
      Childs.Hearing.Status == "Hard of Hearing (mild/moderate)"
  )

# filter out participants with additional diagnoses

ChildLevel <-
  ChildLevel %>% filter(AdditionalDiagnosis == "No")

# scale Age

## rename Age 

ChildLevel <- ChildLevel %>% 
  rename(AgeRaw = Age)

## create new columns Age and ND1 and ND2 with scaled values

ChildLevel$Age <-
  (ChildLevel$AgeRaw - mean(ChildLevel$AgeRaw)) / sd(ChildLevel$AgeRaw)


# clean item level data ----

# Check for duplicated "Sign" values within each "ID" group
ItemLevelDuplicates <-
  lapply(split(ItemLevel$Sign, ItemLevel$ID), function(x)
    x[duplicated(x)])

# Keep (OR REMOVE??) just first row of duplicated Sign within each ID group 

ItemLevel <- ItemLevel %>%
  group_by(ID, Sign) %>%
  filter(row_number() == 1)


# join child-level and item-level data ----

ASLCDI <- inner_join(ItemLevel, ChildLevel, by = "ID", multiple = "all")

# keep only "TRUE" and "FALSE" for "comprehends and produces"

ASLCDI <- filter(ASLCDI, !is.na(ComprehendsAndProduces))

# make Sign lowercase

ASLCDI$Sign <- tolower(ASLCDI$Sign)

# fix Sign labels; syntax for recode is "old" = "new"

## I changed "kick" to "kick_1", is that right?

ASLCDI$Sign <- recode(
  ASLCDI$Sign,
  "yucky_1" = "yucky",
  "tv" = "TV",
  "oh_i_see" = "oh_I_see",
  "hear" = "hear_1",
  "dark" = "dark_1",
  "stand" = "stand_1",
  "wash_face"  = "wash_face_1",
  "feed"  = "feed_1",
  "they" = "they_1",
  "dinner" = "dinner_1",
  "hit" = "hit_1",
  "bee" = "bee_1",
  "hear" = "hear_1",
  "upset" = "upset_1",
  "glass" = "glass_1",
  "breakfast" = "breakfast_1",
  "ride" = "ride_1",
  "soon" = "soon_1",
  "spill" = "spill_1",
  "story" = "story_1",
  "catch" = "catch_1",
  "i_love_you" = "I_love_you",
  "wash" = "wash_1",
  "tear_rip" = "tear_rip_1",
  "kick" = "kick_1",
  "upset" = "upset_1",
  "ride" = "ride_1",
  "soon" = "soon_1",
  "spill" = "spill_1",
  "boy]" = "boy",
  "over_1" = "over",
  "fork" = "fork_1"
)


# load and clean LEX 2.0 data ----

LEX <- read.csv('LEX2.0.csv')

# EntryID 'true' gets read in as TRUE so need to change

LEX$EntryID <- ifelse(LEX$EntryID == "TRUE", "true", LEX$EntryID) 

# there are some duplicate EntryIDs, so keep first and remove the duplicates
# this keeps the first occurrence

LEX <- LEX %>%
  group_by(EntryID) %>%
  filter(row_number() == 1)

# rename EntryID as Sign 

LEX <- LEX %>% rename(Sign = EntryID)

# fix misnamed Sign(s)

LEX$Sign <- recode(LEX$Sign, "close " = "close")

# Scale ND1 and ND2

## rename ND1 and ND2 

LEX <- LEX %>% 
  rename(ND1Raw = Parameter.Neighborhood.Density.2.0,
         ND2Raw = Neighborhood.Density.2.0)

## create new columns Age and ND1 and ND2 with scaled values

LEX$ND1 <-
  (LEX$ND1Raw - mean(LEX$ND1Raw)) / sd(LEX$ND1Raw)

LEX$ND2 <-
  (LEX$ND2Raw - mean(LEX$ND2Raw)) / sd(LEX$ND2Raw)


# merge LEX and ASLCDI data by Sign as a new dataframe ----

CDILEX <- merge(LEX, ASLCDI, by = "Sign", all = FALSE)


# fix column names ----

CDILEX <- CDILEX %>% 
  rename(Gender = Sex,
         Frequency = SignFrequency.Z., 
         Iconicity = Iconicity.Z.,  
         CaregiverHearingStatus = ParentHearingStatus,
         PrimaryCaregiverEducation = MaternalEducation,
         AgeOfASLExposure = ASLAge)

# change "Parents" to "Caregivers" in levels

CDILEX$CaregiverHearingStatus <- recode(
  CDILEX$CaregiverHearingStatus,
  "Hearing Caregivers" = "Hearing Parents",
  "Deaf Caregivers" = "Deaf Parents")


CDILEX$ComprehendsAndProduces <- as.factor(CDILEX$ComprehendsAndProduces)

## READING IN BECAUSE PULLING FROM KNACK ISN'T WORKING ----

CDILEX <- read.csv("CDILEX.csv") %>%
  mutate(ComprehendsAndProduces = as.factor(ComprehendsAndProduces)) %>%
  mutate(
    in_BGLM = as.factor(case_when(
      Sign %in% BGLM_random_signs$Sign ~ "yes",
      TRUE ~ "no"
    )),
    in_BGLM_evenbins = as.factor(
      case_when(Sign %in% BGLM_evenbins_random_signs$Sign ~ "yes",
                TRUE ~ "no")
    ),
    in_Empirical = as.factor(
      case_when(Sign %in% Empirical_random_signs$Sign ~ "yes",
                TRUE ~ "no")
    ),
    in_Empirical_evenbins = as.factor(
      case_when(
        Sign %in% Empirical_evenbins_random_signs$Sign ~ "yes",
        TRUE ~ "no"
      )
    )
  )

## x - % correct/30 y, % correct/total, each dot is a kid or a test, if a kid has multiple tests


ProportionsCorrect <- 
  CDILEX %>% dplyr::group_by(ID) %>% dplyr::summarise(
    
    num_words_CDI = sum(!is.na(ComprehendsAndProduces)),
    
    num_words_BGLM = sum(in_BGLM == "yes", na.rm = TRUE),
    
    num_words_Empirical = sum(in_Empirical == "yes", na.rm = TRUE),
    
    num_words_BGLM_evenbins = sum(in_BGLM_evenbins == "yes", na.rm = TRUE),
    
    num_words_Empirical_evenbins = sum(in_Empirical_evenbins == "yes", na.rm = TRUE),
    
    num_known_words_CDI = sum(ComprehendsAndProduces == "TRUE", na.rm = TRUE),
    
    num_known_words_BGLM = sum(ComprehendsAndProduces == "TRUE" & in_BGLM == "yes",
                               na.rm = TRUE),
    
    num_known_words_Empirical = sum(ComprehendsAndProduces == "TRUE" & 
                                      in_Empirical == "yes", na.rm = TRUE),
    
    num_known_words_BGLM_evenbins = sum(ComprehendsAndProduces == "TRUE" & in_BGLM_evenbins == "yes",
                               na.rm = TRUE),
    
    num_known_words_Empirical_evenbins = sum(ComprehendsAndProduces == "TRUE" & 
                                      in_Empirical_evenbins == "yes", na.rm = TRUE),
    
    known_prop_CDI = num_known_words_CDI / num_words_CDI,
    
    known_prop_BGLM = num_known_words_BGLM / num_words_BGLM,
    
    known_prop_Empirical = num_known_words_Empirical / num_words_Empirical,
    
    known_prop_BGLM_evenbins = num_known_words_BGLM_evenbins / num_words_BGLM_evenbins,
    
    known_prop_Empirical_evenbins = num_known_words_Empirical_evenbins / num_words_Empirical_evenbins

  )

BGLMbyCDIplot <- ggplot(ProportionsCorrect, aes(x=known_prop_CDI,
                                                y=known_prop_BGLM)) +
  geom_point(alpha=.3) +
  theme_classic() +
  stat_cor() +
  xlab("Proportion known on full CDI") +
  ylab("Proportion known on 30-word CDI\n(Selected by BGLM AoA)")
BGLMbyCDIplot  

BGLMbyCDIplot_evenbins <- ggplot(ProportionsCorrect, aes(x=known_prop_CDI,
                                                y=known_prop_BGLM_evenbins)) +
  geom_point(alpha=.3) +
  theme_classic() +
  stat_cor() +
  xlab("Proportion known on full CDI") +
  ylab("Proportion known on 30-word CDI\n(Selected by BGLM AoA, even-sized AoA bins)")
BGLMbyCDIplot_evenbins  

EmpiricalbyCDIplot <- ggplot(ProportionsCorrect, aes(x=known_prop_CDI,
                                                     y=known_prop_Empirical)) +
  geom_point(alpha=.3) +
  theme_classic() +
  stat_cor()+
  xlab("Proportion known on full CDI") +
  ylab("Proportion known on 30-word CDI\n(Selected by Empirical AoA)")
EmpiricalbyCDIplot
EmpiricalbyCDIplot_evenbins <- ggplot(ProportionsCorrect, aes(x=known_prop_CDI,
                                                     y=known_prop_Empirical_evenbins)) +
  geom_point(alpha=.3) +
  theme_classic() +
  stat_cor()+
  xlab("Proportion known on full CDI") +
  ylab("Proportion known on 30-word CDI\n(Selected by Empirical AoA, even-sized AoA bins)")
EmpiricalbyCDIplot_evenbins

