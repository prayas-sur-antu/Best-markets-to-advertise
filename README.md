# Finding the Best Markets to Advertise In (R)

A data analysis project in R that uses survey data to recommend which countries an e-learning company should spend its advertising budget on. This started as a Dataquest guided project, which I worked through to practise exploratory analysis, outlier handling and turning messy survey data into a recommendation.

## What it does

- Uses freeCodeCamp's 2017 New Coder Survey (about 18,000 respondents) as a stand-in for the company's potential customers, and checks that the sample matches the audience the company teaches (mostly web and mobile development, about 86% of respondents).
- Treats each country as a market and finds where new coders are concentrated (the US holds about 45% of potential customers).
- Calculates how much students spend per month in each country, to judge willingness to pay against the company's $59 monthly subscription.
- Investigates extreme outliers case by case (for example, checking whether large sums came from bootcamp attendance) before deciding what to drop.

## Key result

The US is clearly the strongest market, with the largest share of potential customers and solid monthly spending. The second choice is unclear. After cleaning, Canada showed higher average monthly spend (about $93) than India (about $66), but India has nearly twice as many potential customers. Rather than force a single answer, the analysis lays out the trade-off and recommends passing the cleaned findings to a marketing team with domain knowledge, or running a follow-up survey. The data settles the first market but not the second.

## How to run

Open `best_markets_analysis.Rmd` in RStudio with the CSV in the same folder and knit it. The rendered report is in `best_markets_analysis.md`.

## Tech stack

R, tidyverse (`readr`, `dplyr`, `ggplot2`, `stringr`, `purrr`, `tidyr`). Written in R Markdown.

## Notes

- The survey is used as a proxy for the company's target population, so the conclusions depend on how well that proxy holds. The analysis states this rather than assuming it away.
