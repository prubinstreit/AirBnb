# Airbnb regulation and the short-term rental market

Does a small administrative burden change who lists a property?

In September 2019 Montréal introduced a modest registration requirement for
Airbnb hosts. This repository treats that as a natural experiment and estimates
its effect with difference-in-differences.

**Headline result:** the policy is associated with roughly **645–659 fewer
listings** in Montréal relative to the control city, significant at the 1% level
and stable across all four specifications.

## Design

| | |
|---|---|
| Treated | Montréal, QC |
| Control | Victoria, BC |
| Treatment date | September 2019 |
| Unit | Listing-month panel |
| Estimator | Difference-in-differences, clustered standard errors |

Specifications add listing controls (bathrooms, bedrooms, review score)
progressively; month dummies enter in the fourth.

## Data

- [InsideAirbnb](http://insideairbnb.com/) — monthly listing-level snapshots,
  differential calendar data and cumulative review data for multiple cities.
- The Internet Archive — used to backfill months missing from InsideAirbnb's
  current index (see the Data Sources slide of the presentation).

## What's in here

| File | Purpose |
|---|---|
| `Merging Airbnb Data.ipynb`, `Merging_Reviews.ipynb` | Assemble the monthly snapshots and review data into a panel |
| `Aggregate.ipynb` | Collapse listing-level data to the aggregates used in the regressions |
| `Airbnb Analysis for Git.ipynb` | Exploratory analysis and plots |
| `Boston Listings Analysis.ipynb` | Parallel look at Boston |
| `Airbnb Diff in Diff.R`, `Diff in Diff with Cluster SE.R` | The DiD estimates |
| `Latex from Stargazer in R.R` | Regression tables straight to LaTeX |
| `City to Dta to Graph Instructions.do` | Stata graphing steps |
| `Airbnb Presentation Nov 2021.pdf` | Full write-up: motivation, data, specification, results |

Start with the presentation PDF — it has the specification and the result
tables. The notebooks are the data pipeline behind it.

## Open question

Which channel carries the effect: minimum-night requirements, single-unit hosts,
or superhosts. The presentation includes trends for each.

## Author

Philip Strumine — <https://prubinstreit.github.io>
Presented at Northeastern University, November 2021.
