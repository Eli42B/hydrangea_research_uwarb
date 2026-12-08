# Hydrangea Research UW Arb

Repository containing data and code associated with the manuscript:

Flower visiting insects on native and non-native ornamental hydrangeas highlight value of urban landscape plantings 

## Overview

This repository contains datasets, analysis scripts, figures, and supporting materials used to evaluate flower-visiting insect communities associated with plant traits of panicle hydrangeas (Hydrangea paniculata) and smooth hydrangeas (Hydrangea arborescens).

The study included three years of photographic sampling and one year of visual and physical insect sampling across hydrangea cultivars within a horticultural collection in the Midwestern United States.

## Manuscript Abstract

Abstract: Hydrangeas (Hydrangea spp.) can be attractive to flower visiting insects, but comparing these quantifiably is challenging. We collected three years of photo (N = 6,064 photos) and one year of visual (N = 776) and physical (N = 1,156) samples of insects visiting 42 cultivars of panicle hydrangeas (Hydrangea paniculata, native to Asia) and 10 cultivars of smooth hydrangeas (Hydrangea arborescens, native to the eastern United States) in an arboretum collection in the Midwestern US. The rapid inventory of flower visiting species to a fine taxonomic level (genus or species) was assisted by use of computer-vision assisted identifications. The most attractive cultivars had 20 times more flower visiting insects per day than the least attractive cultivars. The non-native panicle hydrangeas (H. paniculata) had higher insect abundance and richness each day, likely due to breeding choices in cultivars rather than plant nativity per se. Lacy shapes were associated with higher daily insect abundance and richness.  Fertile flower count was significantly associated with greater abundance of flower visiting insects and richness. Insect community composition varied significantly with hydrangea species and flower shape, but these traits explained 6.7% of community variation, suggesting substantial unexplained variability at the community level in insect assemblages among hydrangea types. Top cultivars included Kyushu, Greenspire, Fire & IceTM, and White Dome®. We found up to 51% of the total 45 possible genera of bees in the upper Midwest visiting hydrangeas in the horticultural garden, including an endangered species of bumble bee.  

Keywords: woody plants, machine learning, pollinator conservation, flower enhancements, bees


## Repository Structure

excel_references/
Reference documents and supplementary spreadsheets used during data processing and manuscript preparation.

input/
Raw and intermediate datasets used as inputs for analyses.

scripts/
R scripts used to clean data, conduct analyses, and generate manuscript figures.

output/
Figures, tables, and derived datasets generated from the analysis workflow.

old_files/
Archived files retained for project history and reproducibility but not required for manuscript analyses.

### Reproducing Analyses

To reproduce all analyses associated with the manuscript:

1. Clone or download this repository.
2. Open `hydrangea_research_uwarb.Rproj` in RStudio.
3. Open the scripts folder
3. Run `0_setup_script.R`.
4. Run `00_runall.R`.

The `00_runall.R` script executes all analyses and figure-generation scripts in sequence and will recreate manuscript results using the files contained within this repository.

## Detailed Documentation

Additional metadata documentation is available in:

- Data_Dictionary.md
- scripts/README.md
- input/README.md

## Contact

Elizabeth Braatz
University of Wisconsin-Madison
**eybraatz@wisc.edu** 