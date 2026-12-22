# data-raw

Build scripts for the stock datasets shipped under `data/`. Each
script is fully deterministic (fixed seed) and writes a single
`.rda` file. Run a script from the package root:

```r
source("data-raw/build_birdsong.R")
source("data-raw/build_lake_chemistry.R")
source("data-raw/build_coral_surveys.R")
source("data-raw/build_bird_surveys.R")
```

`build_bird_surveys.R` simulates nothing. It reshapes two field
datasets that the spAbundance package ships. It runs only where
spAbundance is installed. Each dataset's help page records its source and licence.

The scripts reuse low-level primitives from `R/sim_helpers.R`
(`sim_smooth`, `sim_re`, `rmvn`, family RNGs) but the generative
recursion / structural math for each dataset is spelled out
explicitly so the truth is auditable.

| Script | Output | Generative structure |
|---|---|---|
| `build_birdsong.R` | `data/birdsong.rda` | 4 species x 80 weeks, Poisson, shared cyclic seasonal smooth + species-specific AR(1) trends (2 declining, 2 increasing) + species random intercept |
| `build_lake_chemistry.R` | `data/lake_chemistry.rda` | 5 lakes x 60 months, Gamma total phosphorus (log link), per-lake random-walk trends + binary treatment with random slope (2 lakes positive, 3 lakes negative) |
| `build_coral_surveys.R` | `data/coral_surveys.rda` | 3 reefs x ~50 obs at irregular times (gap ~ Uniform(1, 6) months), binomial bleached colonies of those inspected, per-reef CAR(1) (phi = 0.9, sigma = 0.3) + smooth SST effect |
| `build_bird_surveys.R` | `data/warbler_counts.rda`, `data/bird_distances.rda` | Field data reshaped from spAbundance 0.2.1: repeated point counts of 12 species at 373 Hubbard Brook points (2015), and distance-binned point counts of 16 species at 90 NEON points in Florida (2018) |
