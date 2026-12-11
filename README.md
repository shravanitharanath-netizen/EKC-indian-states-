# Income Growth and Energy CO2 across Indian States, 2005-2018

**Status:** working paper, not peer reviewed. Author: Shravani Tharanath, Dr. B.R. Ambedkar School of Economics University, Bengaluru.

## Question
Does energy-related CO2 per person fall as Indian states get richer (the environmental Kuznets curve, EKC)? Is any curvature a power-generation effect? What drove the growth in emissions between 2005 and 2018?

## Main findings (31 states and union territories, 2005-06 to 2018-19, 434 observations)
- CO2 per person rises strongly with income: elasticity 0.69 (0.38 with year effects).
- The elasticity falls with income (about 1.1 at Rs 20,000 to 0.3 at Rs 3 lakh) but never reaches zero.
- The quadratic term is significant with state effects (p = 0.040) and not with year effects (p = 0.157). The implied turning point (Rs 5.3-8.5 lakh) is above the highest observed income (Rs 3.09 lakh). A state-cluster bootstrap places it above the data in 62-91% of resamples.
- The curvature is concentrated in public power generation, but hubs and other states do not differ significantly (joint p = 0.34).
- LMDI decomposition: income per person (+1,125 Mt) and population (+274 Mt) outweighed lower CO2 per rupee (-208 Mt), and the fall was concentrated in a few richer states.
- **No robust evidence of an inverted U. All results are associations, not causal effects.**

## Repository structure
```
code/        00_utils.R ... 05_bootstrap.R, run_all.R
data/raw/    put the three raw files here (not committed; see data/README.md)
data/processed/  generated panel and sector emissions
output/      tables (csv), figures (png), results_log.txt
paper/       paper PDF
presentation/ Beamer slides (.tex and .pdf)
```

## How to run
1. Install R (4.3 or later) and the packages: `install.packages(c("readxl", "dplyr", "tidyr", "stringr"))`.
2. Download the three raw files (see `data/README.md`) into `data/raw/`.
3. From the repository root run: `Rscript code/run_all.R`
   (or run the scripts in `code/` in numeric order). The whole analysis takes under a minute.

Regressions use base R `lm` with state (and year) dummies. Standard errors are clustered by state and computed in `code/00_utils.R`. The bootstrap resamples whole states (1,000 draws, `set.seed(123)`).

## Data sources
- **Emissions:** GHG Platform India, energy-sector estimates 2005-2018 (consolidated file combining CSTEP and Vasudha Foundation estimates).
- **Income and population inputs:** Reserve Bank of India, state domestic product tables at constant prices (Tables 6 and 10). Population is derived as total NSDP divided by NSDP per person.

Please cite the data sources if you reuse any derived file, and acknowledge CSTEP and GHG Platform India as the data provider requires.

## Limitations
No control variables; 14 years and 31 clusters; Andhra Pradesh and Telangana excluded (the two sources treat the 2014 split differently); production-based emissions (where fuel is burned); sector and hub tests are exploratory; two RBI income bases are linked at 2011-12.

## Licence
Code is released under the MIT licence (see `LICENSE`). Data remain the property of their providers.
