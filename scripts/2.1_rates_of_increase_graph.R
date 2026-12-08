#################################################
# Generating graphs for comparative curves
#################################################

#-----------------------------load libraries

#install.packages("jtools")
library(jtools)
#install.packages("broom")
library(broom)
#install.packages("ggstance")
library(ggstance)
#install.packages("interactions")
library(interactions)
#citation('interactions')
library(tidyverse)
library(cowplot)            # for graphing ggplots side by side 

#########################################################
# Make default font Arial 
#########################################################

windowsFonts(
  Arial = windowsFont("Arial")
)

par(
  family = "Arial",
  cex = 1.3
)

# note: this ONLY affects base R, when using ggplot2 we need to use themes 

# our default theme is
# theme_classic(base_family = "Arial", base_size = 16)

#########################################################
# Load data
#########################################################

# --- dmerge data for abundance # -----

dmerge = read.csv(dmergeFINAL_filepath) #reset the data, we were dividing by plant number for the plots, but for this analysis we don't need to and more data is better. Also, the non-integer numbers will throw off the poisson model because it is count based. 
dmerge$TotalInflorescences_AB = as.numeric(dmerge$TotalInflorescences_AB)  #setting up data correctly 

dmerge$TotalInflorescences_AB = log(dmerge$TotalInflorescences_AB + 1) #take natural log for inflorescnces, since our previous scatterplots showed that it is a logarithmic relationship + 1 to fix the zero values and the infinite valuesl that result from zeroes. 

dmerge$Rain = as.factor(dmerge$Rain)
dmerge$Wind = as.numeric(dmerge$Wind)
dmerge$Cloud = as.numeric(dmerge$Cloud)
dmerge$TempF = as.numeric(dmerge$TempF)
dmerge$Month = as.factor(dmerge$Month)
dmerge$Cultivar = as.factor(dmerge$Cultivar)
dmerge$Species = as.factor(dmerge$Species)
dmerge$Flower.Type = as.factor(dmerge$Flower.Type)
dmerge$Color = as.factor(dmerge$Color)

# removing silver leaf 
dmerge = dmerge %>% 
  filter(Cultivar != "Silver Leaf")

# --- dmerge data for richness # -----

dmergeRichness = read.csv(glm_richness_filepath) # also getting it for richness 
dmerge$TotalInflorescences_AB = as.numeric(dmerge$TotalInflorescences_AB)  #setting up data correctly 

dmergeRichness$TotalInflorescences_AB = log(dmergeRichness$TotalInflorescences_AB + 1) #take natural log for inflorescnces, since our previous scatterplots showed that it is a logarithmic relationship + 1 to fix the zero values and the infinite valuesl that result from zeroes. 

dmergeRichness$Rain = as.factor(dmergeRichness$Rain)
dmergeRichness$Wind = as.numeric(dmergeRichness$Wind)
dmergeRichness$Cloud = as.numeric(dmergeRichness$Cloud)
dmergeRichness$TempF = as.numeric(dmergeRichness$TempF)
dmergeRichness$Month = as.factor(dmergeRichness$Month)
dmergeRichness$Cultivar = as.factor(dmergeRichness$Cultivar)
dmergeRichness$Species = as.factor(dmergeRichness$Species)
dmergeRichness$Flower.Type = as.factor(dmergeRichness$Flower.Type)
#dmergeRichness$Color = as.factor(dmergeRichness$Color)

# calculating shannon diversity 
dmerge$shannon = diversity(dmerge[,29:96], index = "shannon", MARGIN = 1, base = exp(1))

#dmerge = dmerge[-178,] #there's a single day where shannon diversity index calculated as NA, not sure why, let's just remove it 
dmerge$shannon

# removing silver leaf 
dmergeRichness = dmergeRichness %>% 
  filter(Cultivar != "Silver Leaf")

############################################################
# Insect Abundance Graphs 
############################################################


# Insect Abundance Raw Graph 
#-------------------------------------------------------------

plot(jitter(dmerge$TotalInsects) ~ jitter(dmerge$TotalInflorescences_AB))
# total infloresences per 61 sq cm quadrat 
# initial plot for visualization in base R 

#  graph of insect abundance raw data, scatterplot 
print(
  ggplot(
    dmerge,
    aes(
      y = TotalInsects,
      x = TotalInflorescences_AB,
      color = Species,
      shape = Flower.shape
    )
  ) +
    geom_point(size = 4) +
    
    scale_color_manual(
      values = c("#08306B", "#8B0000")
    ) +
    
    scale_shape_manual(
      values = c(16, 2)   # filled circle, empty triangle
    ) +
    
    scale_x_continuous(
      limits = c(0,15)
    ) +
    
    scale_y_continuous(
      limits = c(0, 40)
    ) +
    
    labs(
      x = "log(Number of fertile flowers + 1)",
      y = "Insect abundance per plant per day",
      color = "Plant species",
      shape = "Flower shape"
    ) +
    
    theme_classic(base_family = "Arial", base_size = 20) + 
    theme(legend.position = "none") 
  
)

# Insect Abundance Modeled Plot / Confidence Intervals Graph 
#-------------------------------------------------------------

# the underlying model 

model1 = glm.nb(TotalInsects ~ TotalInflorescences_AB*Flower.Type + TempF+ Month, data = dmerge)

# setting up colors and lines 

type_cols <- c(
  "Mop"              = "#08306B",
  "Lacy"             = "#08306B",
  "Mop-like panicle" = "#8B0000",
  "Lacy panicle"     = "#8B0000"
)

type_ltys <- c(
  "Mop"              = "solid",
  "Lacy"             = "dotted",
  "Mop-like panicle" = "solid",
  "Lacy panicle"     = "dotted"
)

# the actual plot  

p_abundance = interact_plot(
  model1,
  pred = TotalInflorescences_AB,
  modx = Flower.Type,
  interval = TRUE,    # draw confidence interval 
  int.width = 0.95,   # set at 95% confidence 
  vary.lty = TRUE     # Keep the dots and dashes 
) +
  scale_y_continuous(limits = c(0, 80)) +   # manually set y axes
  
  scale_color_manual(values = type_cols) +
  scale_linetype_manual(values = type_ltys) +
  scale_fill_manual(
    values = c("#08306B", "#8B0000", "#08306B", "#8B0000"),
    guide = "none"
  ) +
  
  labs(
    x = "log(Number of fertile flowers + 1)",
    y = "Insect abundance per plant per day"
  ) +
  
  theme_classic(base_family = "Arial", base_size = 20) + 
  theme(legend.position = "none")  # you can't just add this into the other theme_classic, they are different things and it'll get all confused. Theme_classic has all this pre-saved stuff in it, adding another theme command says, take theme classic and then add a customization 
print(p_abundance)


# Graphing it without the confidence intervals 
# -------------------------------------------------
#everything same except interval = FALSE 

model1 = glm.nb(TotalInsects ~ TotalInflorescences_AB*Flower.Type + TempF+ Month, data = dmerge)


type_cols <- c(
  "Mop"              = "#08306B",
  "Lacy"             = "#08306B",
  "Mop-like panicle" = "#8B0000",
  "Lacy panicle"     = "#8B0000"
)

type_ltys <- c(
  "Mop"              = "solid",
  "Lacy"             = "dotted",
  "Mop-like panicle" = "solid",
  "Lacy panicle"     = "dotted"
)

# final graph 

p_abundance = interact_plot(
  model1,
  pred = TotalInflorescences_AB,
  modx = Flower.Type,
  interval = FALSE,
  int.width = 0.95,
  vary.lty = TRUE
) +
  
  scale_x_continuous(
    limits = c(0,15)
  ) +
  
  scale_y_continuous(
    limits = c(0, 40)
  ) +
  
  
  scale_color_manual(values = type_cols) +
  scale_linetype_manual(values = type_ltys) +
  scale_fill_manual(
    values = c("#08306B", "#8B0000", "#08306B", "#8B0000"),
    guide = "none"
  ) +
  
  labs(
    x = "log(Number of fertile flowers + 1)",
    y = "Insect abundance per plant per day"
  ) +
  
  theme_classic(base_family = "Arial", base_size = 20) + 
  theme(legend.position = "none") 

p_abundance = p_abundance +
  theme(
    panel.background = element_rect(fill = "transparent", color = NA),
    plot.background  = element_rect(fill = "transparent", color = NA),
    legend.background = element_rect(fill = "transparent"),
    legend.box.background = element_rect(fill = "transparent")
  )
print(p_abundance)

# for a transparent background, we need ggsave with bg = "transparent", copying it will just get us a white background still 

ggsave(
  "output/insect_abundance_fitted_lines_scatterplot.png",
  p_abundance,
  bg = "transparent",
  width = 6,
  height = 4,
  dpi = 300
)


############################################################
# Insect Richness Graphs 
############################################################

# Insect Richness Raw Graph 
#-------------------------------------------------------------

plot(jitter(dmergeRichness$InsectRichness) ~ jitter(dmergeRichness$TotalInflorescences_AB))
# total infloresences per 61 sq cm quadrat 


#  plot of raw data for insect richness 

print(
  
  ggplot(
    dmergeRichness,
    aes(
      y = InsectRichness,
      x = TotalInflorescences_AB,
      color = Species,
      shape = Flower.shape
    )
  ) +
    
    geom_point(size = 4) +
    
    scale_color_manual(
      values = c("#08306B", "#8B0000")
    ) +
    
    scale_shape_manual(
      values = c(16, 2) # filled circle, empty triangle
    ) +
    
    
    scale_x_continuous(
      limits = c(0,15)
    ) +
    
    scale_y_continuous(
      limits = c(0, 15)
    ) +
    
    labs(
      x = "log(Number of fertile flowers + 1)",
      y = "Insect richness per plant per day",
      color = "Plant species",
      shape = "Flower shape"
    ) +
    
    theme_classic(base_family = "Arial", base_size = 20) + 
    theme(legend.position = "none")
)


# Insect Richness Modeled Plot / Confidence Intervals Graph 
#-------------------------------------------------------------

# underlying model 

model2 = glm(InsectRichness ~ TotalInflorescences_AB*Flower.Type + TempF+ Month, data = dmergeRichness, family = quasipoisson(link = "log"))

# setting up our colors and lines 

type_cols <- c(
  "Mop"              = "#08306B",
  "Lacy"             = "#08306B",
  "Mop-like panicle" = "#8B0000",
  "Lacy panicle"     = "#8B0000"
)

type_ltys <- c(
  "Mop"              = "solid",
  "Lacy"             = "dotted",
  "Mop-like panicle" = "solid",
  "Lacy panicle"     = "dotted"
)

# actual graph 

p_richness = interact_plot(
  model2,
  pred = TotalInflorescences_AB,
  modx = Flower.Type,
  interval = TRUE,        # draw the confidence interval 
  int.width = 0.95,       # 95% confidence interval 
  vary.lty = TRUE         # so the dots and dashes stay 
) +
  
  scale_y_continuous(limits = c(0, 50)) +  
  # Manually selecting the y limit 

  scale_color_manual(values = type_cols) +
  scale_linetype_manual(values = type_ltys) +
  scale_fill_manual(
    values = c("#08306B", "#8B0000", "#08306B", "#8B0000"),
    guide = "none"
  ) +
  
  labs(
    x = "log(Number of fertile flowers + 1)",
    y = "Insect richness per plant per day"
  ) +
  theme_classic(
    base_family = "Arial",
    base_size = 20
  ) + 
  theme(legend.position = "none") 

print(p_richness)

# Graphing it without the confidence intervals 
# -------------------------------------------------

# underlying model 

model2 = glm(InsectRichness ~ TotalInflorescences_AB*Flower.Type + TempF+ Month, data = dmergeRichness, family = quasipoisson(link = "log"))

# setting up our colors and lines 

type_cols <- c(
  "Mop"              = "#08306B",
  "Lacy"             = "#08306B",
  "Mop-like panicle" = "#8B0000",
  "Lacy panicle"     = "#8B0000"
)

type_ltys <- c(
  "Mop"              = "solid",
  "Lacy"             = "dotted",
  "Mop-like panicle" = "solid",
  "Lacy panicle"     = "dotted"
)

# actual graph 

p_richness = interact_plot(
  model2,
  pred = TotalInflorescences_AB,
  modx = Flower.Type,
  interval = FALSE,        # do NOT draw the confidence interval 
  int.width = 0.95,       # 95% confidence interval 
  vary.lty = TRUE         # so the dots and dashes stay 
) +
  
  scale_x_continuous(     # manually setting x and y limits
    limits = c(0,15)
  ) +
  
  scale_y_continuous(
    limits = c(0, 15)
  ) +
  
  scale_color_manual(values = type_cols) +
  scale_linetype_manual(values = type_ltys) +
  scale_fill_manual(
    values = c("#08306B", "#8B0000", "#08306B", "#8B0000"),
    guide = "none"
  ) +
  
  labs(
    x = "log(Number of fertile flowers + 1)",
    y = "Insect richness per plant per day"
  ) +
  theme_classic(
    base_family = "Arial",
    base_size = 20
  ) + 
  theme(legend.position = "none") 

p_richness = p_richness +
  theme(
    panel.background = element_rect(fill = "transparent", color = NA),
    plot.background  = element_rect(fill = "transparent", color = NA),
    legend.background = element_rect(fill = "transparent"),
    legend.box.background = element_rect(fill = "transparent")
  )
print(p_richness)

# for a transparent background, we need ggsave with bg = "transparent", copying it will just get us a white background still 

ggsave(
  "output/iinsect_richness_fitted_lines_scatterplot.png",
  p_richness,
  bg = "transparent",
  width = 6,
  height = 4,
  dpi = 300
)


###############################################################################
# Not using this but saving just in case 
###############################################################################

#------------------------------Graph for insect diversity  

model3 = glm(shannon ~ TotalInflorescences_AB*Flower.Type + TempF+ Month, data = dmerge, family = gaussian)
p = interact_plot(model3, pred = TotalInflorescences_AB, modx = Flower.Type)
p + 
  labs(title = "Insect Diversity Increased as Fertile Flowers Increased, \nAt Consistent Rates",
       subtitle = "Plotted by Flower Type",
       x = "log(Number of Fertile Flowers + 1)", 
       y = "Average Shannon Diversity Per Plant Per Day", 
       fill = "Total Inflorescences per Plant")
