# TidyTuesday

My [TidyTuesday](https://github.com/rfordatascience/tidytuesday) work in R. TidyTuesday is a weekly data project run by the R for Data Science community.

**Author:** Golapri Rose

## What is here

| Week | Dataset | Script |
| --- | --- | --- |
| 2020, week 31 | Palmer penguins | `week31.R` |

## 2020, week 31: Palmer penguins

`week31.R` explores the `palmerpenguins` data. It covers:

- counts of penguins by species, island and sex
- scatterplots of flipper length, body mass and bill dimensions by species
- histograms and boxplots of flipper length and body mass
- a pairs plot and correlations of the four body measurements
- a principal component analysis with `recipes`, with the loadings and a biplot

The three images in `week31/` are artwork by Allison Horst from the `palmerpenguins` package. They are not plots from this script.

## Packages

`palmerpenguins`, `tidyverse`, `visdat`, `recipes`, `tidytext`, `corrr` and `GGally`.

## Data credit

Horst AM, Hill AP, Gorman KB (2020). palmerpenguins: Palmer Archipelago (Antarctica) penguin data. R package version 0.1.0. <https://allisonhorst.github.io/palmerpenguins/>

The data were collected by Dr. Kristen Gorman and the Palmer Station, Antarctica LTER.
