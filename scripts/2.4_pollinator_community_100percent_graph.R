#########################################################################
# new pca analysis aggregated by WiBee categories + plant categories 
#########################################################################

library(ggplot2)
library(FactoMineR)
library(factoextra)
library(corrplot)
library(missMDA)     # for missing values in PCA analysis 
library(readr)       # for data reading 
library(tidyverse)   # for pivoting to long format and stacaked barchart 


# load data 
#--------------------------------------------

d = read.csv(glm_abundance_filepath, header = TRUE) # make sure to re-load this, we want the cultivar to appear as a column name 
# we'll need to aggregate by functional groups of insects 
# And then aggregate by functional groups of flowers 
# - species, structure, color, species + structure, # fertile flowers 
# Then create stacked barcharts of bugs per flower category (out of 100%)
# then do nmds as a supplementary chart 

# Group the data by guilds of insects 

d_guilds <- d %>%
  mutate(
    
    small_dark_bees = Protandrena + Melissodes + Ceratina + Hylaeus + 
      Halictidae + Halictus + Lasioglossum, 
    
    green_sweatbees = Agapostemon + Augochlora + Green.Sweatbee, 
    
    large_dark_bees = Xylocopa + Andrenidae, 
    
    honeybee = Apis.mellifera, 
    
    bumble_bees = Bombus.affinis + Bombus.auricomus + Bombus.bimaculatus + Bombus.impatiens + Bombus.griseocollis + Bombus.vagans, 
    
    flies = Diptera + Bombyliidae + Calliphoridae + Conopidae + Cecidomyiidae + Culicidae + Dolichopodidae + Drosophilidae + Empididae + Muscidae + Oestroidea + Syrphidae_total + Unknown_Bristly_Flies + Tipulidae + Ulidiidae,
    
    true_bugs = Hemiptera + Aphididae + Cicadellidae + Miridae + Reduviidae, 
    
    butterflies = Lepidoptera + Hesperiidae + Celastrina.ladon +  Epargyreus.clarus + Libythean.carinenta + Pieris.rapae + Polygonia.comma + Vanessa.atalanta, 
    
    wasps = Symmorphus + Eurytoma + Braconidae + Apocrita + Scolia + Sphecius.speciosus + Sphex + Vespidae + Dolichovespula.maculata + Dolichovespula + Astata + Cerceris + Chrysididae, 
    
    beetles = Chauliognathus + Cerambycidae + Chrysomelidae + Curculionidae + Mordellidae + Scarabaeoidea, 
    
    unknown_hymenoptera = Hymenoptera, 
  )

# now aggrregate by tag number + cultivar + species + flower shape 

d_plant_level = d_guilds %>% 
  group_by(
    Tag.Number, 
    Cultivar, 
    Species, 
    Flower.shape,
    Flower.Type, 
    Color
  ) %>% 
  summarise(
    across(
      c(small_dark_bees, green_sweatbees, large_dark_bees, honeybee, bumble_bees, flies, true_bugs, butterflies, wasps, beetles, unknown_hymenoptera), 
      ~ mean(.x, na.rm = TRUE)), 
    n_days = n(), 
    .groups = "drop")

# Aggregating by different plant categories 
# --------------------------------------------------------------------------------------

#  aggrregating by cultivar 
d_plant_level = d_guilds %>% 
  group_by(
    Cultivar, 
    Species, 
    Flower.shape,
    Flower.Type, 
    Color
  ) %>% 
  summarise(
    across(
      c(small_dark_bees, green_sweatbees, large_dark_bees, honeybee, bumble_bees, flies, true_bugs, butterflies, wasps, beetles, unknown_hymenoptera), 
      ~ mean(.x, na.rm = TRUE)), 
    n_days = n(), 
    .groups = "drop")
# gives insect abundance per day on average by cultivar 

d_plant_level_small = d_guilds %>% 
  group_by(
    Species, 
    Flower.shape,
  ) %>% 
  summarise(
    across(
      c(small_dark_bees, green_sweatbees, large_dark_bees, honeybee, bumble_bees, flies, true_bugs, butterflies, wasps, beetles, unknown_hymenoptera), 
      ~ mean(.x, na.rm = TRUE)), 
    n_days = n(), 
    .groups = "drop") %>% 
  mutate(
    total_bugs = rowSums(across(small_dark_bees:unknown_hymenoptera))
  )
# gives insect abundance per day on average by plant species and shape. 
# Helpful for determining the relative percentage by category fo rthe results. 

# convert the d_plant_level to longform 

d_shape_long = d_plant_level %>% 
  pivot_longer(
    cols = c(small_dark_bees, green_sweatbees, large_dark_bees, honeybee, bumble_bees, flies, true_bugs, butterflies, wasps, beetles, unknown_hymenoptera), 
    names_to = "guild", 
    values_to = "abundance"
  ) 

d_shape_long$Flower.Type= as.factor(d_shape_long$Flower.Type)
# graphing a 100% stacked barchart with ggplot2 
# ------------------------------------------------------------------------------

# colorblind palette 
cb_palette <- c(
  "#E69F00", # orange
  "#56B4E9", # sky blue
  "#009E73", # bluish green
  "#F0E442", # yellow
  "#0072B2", # blue
  "#D55E00", # vermillion
  "#CC79A7", # reddish purple
  "#999999", # gray
  "#332288", # dark indigo
  "#88CCEE", # light cyan
  "#000000" # black 
) 

# By cultivar 
ggplot(d_shape_long, aes(fill=guild, y=abundance, x=Cultivar)) + 
  geom_bar(position="fill", stat="identity") + 
  scale_fill_manual(values = cb_palette) + 
  theme_classic()

# By plant species 
ggplot(d_shape_long, aes(fill=guild, y=abundance, x=Species)) + 
  geom_bar(position="fill", stat="identity") + 
  scale_fill_manual(values = cb_palette) + 
  theme_classic()

# by shape 
ggplot(d_shape_long, aes(fill=guild, y=abundance, x=Flower.shape)) + 
  geom_bar(position="fill", stat="identity") + 
  scale_fill_manual(values = cb_palette) + 
  theme_classic()

# by species + shape 
  ggplot(d_shape_long, aes(fill=guild, y=abundance, x=Flower.Type)) + 
  geom_bar(position="fill", stat="identity") + 
  scale_fill_manual(values = cb_palette) + 
  theme_classic(base_size = 16)

# Attempting to make prettier (copilot's work) 

# Make sure it knows arial font 
windowsFonts(
  Arial = windowsFont("Arial")
)
  
  
plot(
  ggplot(
  d_shape_long,
  aes(fill = guild, y = abundance, x = Flower.Type)
) +
  geom_bar(position = "fill", stat = "identity") +
  scale_x_discrete(
    limits = c("Mop","Lacy","Mop-like panicle","Lacy panicle"), 
    labels = c(
      "Lacy" = "Lacy",
      "Lacy panicle" = "Lacy",
      "Mop" = "Mop", 
      "Mop-like panicle" = "Mop"
    )
  ) + 
  scale_fill_manual(
    name = "Insect taxa categories",
    values = cb_palette,
    labels = c(
      beetles = "Beetles",
      bumble_bees = "Bumblebees",
      butterflies = "Butterflies",
      flies = "Flies",
      green_sweatbees = "Green sweatbees", 
      honeybee = "Honey bees", 
      large_dark_bees = "Large dark bees", 
      small_dark_bees = "Small dark bees", 
      true_bugs = "True bugs", 
      unknown_hymenoptera = "Unknown hymenoptera",
      wasps = "Wasps"
    )) + 
  theme_classic(base_size = 16, base_family = "Arial") +
  theme(
    # Axis titles
    axis.title = element_text(size = 16, color = "black"),
    
    # Axis tick labels
    axis.text = element_text(size = 16, color = "black"),
    
    # Legend title
    legend.title = element_text(size = 16, color = "black"),
    
    # Legend labels
    legend.text = element_text(size = 16, color = "black"),
    
    # Increase vertical spacing between legend entries
    legend.spacing.y = unit(0.8, "cm"),
    
    # Increase space between color box and text
    legend.key.width = unit(0.8, "cm"),
    
    # Make legend keys a little taller
    legend.key.height = unit(0.9, "cm")
  )
) 
