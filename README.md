# Hat Films × CribGuessr: how good are they at guessing US house prices?

A fan analysis of every round of [Hat Films'](https://www.youtube.com/@hatfilms) US
[CribGuessr / Property Guessr series](https://www.youtube.com/playlist?list=PLW1Yb5N9dD8fYwIxMG-tsDcSPAH8BG36A).

**Live site: https://matt-albar.github.io/hatfilms-cribguessr/**

It looks at:

- **Guess vs. listing price**: log–log regression (R²), plus an error-vs-price view that shows the
  regression-to-the-mean pattern (over-guessing cheap homes, under-guessing expensive ones)
- **Accuracy by price tier**
- **Accuracy by region**: state map, 4 Census regions and 9 divisions
- **Learning over time**: across episodes, and from house 1 to house 5 within an episode

## Repo layout

| Path | What |
|---|---|
| `data/cribguessr_rounds.csv` | One row per house: episode, state, round, guess, listing price, points, address, beds/baths/sqft, reveal timestamp |
| `data/data.xlsx` | Original hand-logged spreadsheet (first episodes) |
| `R/analysis.R` | All statistics; writes `docs/data/*.json` for the site and `figures/*.png` |
| `R/Hat Films - CribGuessr.R` | Original exploratory script |
| `docs/` | The GitHub Pages site (`index.html` + `data/`) |
| `figures/` | Static PNG versions of the key charts |

## Updating after a new episode

1. Add five rows to `data/cribguessr_rounds.csv`.
2. Run `Rscript R/analysis.R` (or source it in RStudio).
3. Commit and push; the site rebuilds automatically.

## Data notes

Numbers come from the CribGuessr results screen shown in each video (guess, actual listing price, points,
address). The game scores against **listing** price, so that is the target here. Unofficial; not affiliated
with Hat Films or CribGuessr.
