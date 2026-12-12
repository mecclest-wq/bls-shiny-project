# Where Work Pays: Wages, Inflation, Job Turnover & Geography (2015-2025)

An interactive 3-tab R Shiny dashboard that asks whether paychecks kept up
with prices, how job turnover relates to wage growth, and how Tech and
Healthcare pay compares across careers and U.S. regions.

**Live app:** https://01a267d0-1216-e03f-3fa5-d6cd91ba5685.share.connect.posit.cloud 
**Video walkthrough:** https://drive.google.com/file/d/1ZJ5NfjrM5iKf6sXsK5AIrv1fqenPr1zp/view?usp=drivesdk  

## Research questions
1. Did hourly earnings keep pace with inflation from 2015 to 2025, and was the
   average real wage higher in 2021-2025 than in 2015-2019?
2. Did the quits-to-layoffs ratio peak during the 2021-2023 inflation surge,
   and did more quitting go along with faster wage growth?
3. In today's dollars, how do Tech and Healthcare jobs compare on median pay
   and on the gap between entry-level and senior pay?
4. Do Northeast metros pay a bigger premium over the U.S. median than Midwest
   metros for the same Tech and Healthcare jobs?

## Data (U.S. Bureau of Labor Statistics)
- **Time series:** monthly CPI, average hourly earnings, unemployment, and
  JOLTS job turnover, 2015-2025
- **OEWS:** May 2024 occupational wages for the U.S. and for each metro area

## What's in the app
- **Tab 1 - Overview & Data Audit:** research questions, data cleaning steps,
  and engineered features
- **Tab 2 - Data Story & Charts:** 7 interactive charts plus a
  typical-metro vs. typical-worker comparison
- **Tab 3 - Test, Model & Predictor:** a t-test on real wages, a linear
  regression of wage growth, and a live prediction tool

## Run it yourself
1. Download the data: `Rscript fetch_bls_data.R`
2. Open `app.R` in RStudio and click **Run App**

## Files
| File | Purpose |
|---|---|
| `app.R` | The Shiny app (cleaning, charts, test, model) |
| `fetch_bls_data.R` | Downloads the BLS data into `data/` |
| `data/` | The downloaded CSV files |
| `renv.lock` | Package versions for deployment |

## Team
Mikayla Eccleston, Abbie Ng, Haechan Chung
