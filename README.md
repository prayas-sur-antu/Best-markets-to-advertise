# Finding the Best Markets to Advertise In (R)

A data-analysis project in R that uses survey data to recommend which countries an e-learning company should spend its advertising budget on. This started as a Dataquest guided project; I worked through it to practise real-world exploratory analysis, outlier handling, and turning messy survey data into a defensible recommendation.

## What it does

- Uses freeCodeCamp's 2017 New Coder Survey (~18,000 respondents) as a stand-in for the company's potential customers, and checks that the sample is representative of the audience the company teaches (mostly web and mobile development, ~86% of respondents).
- Frames each country as a market and finds where new coders are concentrated (the US holds ~45% of potential customers).
- Calculates how much money students spend per month per country, to gauge willingness to pay against the company's $59/month subscription.
- Investigates and removes extreme outliers carefully rather than blindly, examining individual high-spend cases (for example, checking whether large sums came from bootcamp attendance) before deciding what to drop.

## Key result

The US is clearly the strongest market: the largest share of potential customers and solid monthly spending. The second choice is genuinely unclear. After cleaning, Canada showed higher average monthly spend (~$93) than India (~$66), but India has nearly twice as many potential customers as Canada. Rather than force a single answer, the analysis lays out the trade-off and recommends handing the cleaned findings to a marketing team with domain knowledge, or running a follow-up survey. The honest conclusion is that the data settles the first market but not the second.

## What this project is really about

The useful skill here is judgment with messy real data: deciding what's representative, handling implausible values by investigating them instead of deleting them reflexively, and being honest when the data doesn't support a clean, single recommendation. That restraint is often more valuable than a confident but unsupported answer.

## Tech stack

R, tidyverse (`readr`, `dplyr`, `ggplot2`, `stringr`, `purrr`, `tidyr`). Written in R Markdown.

## Notes

- The survey is used as a proxy for the company's target population, so the conclusions depend on how well that proxy holds. This is stated in the analysis rather than assumed away.
