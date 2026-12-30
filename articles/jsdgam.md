# Joint species distribution models with mvgam

Most of the native vegetation around Canberra has been cleared for
grazing, crops and housing. Since the early 1980s, landholders have
replanted patches of pasture with eucalypts and wattles. Gibb et al.
([2015](https://doi.org/10.1007/s00442-014-3101-9)) trapped ants at 30
sites, from treeless pasture through plantings of different ages to
woodland that was never cleared. I use their survey to find which ants a
site loses and gains under trees. I then predict the ants of two
paddocks that nobody has trapped.

The models are joint species distribution models, fitted with
[`jsdgam()`](https://nicholasjclark.github.io/mvgam/reference/jsdgam.md).
Each species has its own relationship with habitat. A few latent
factors, shared by all the species, take up the site-to-site variation
that the habitat variables miss (Warton et al.
[2015](https://doi.org/10.1016/j.tree.2015.09.007)). The
[cheatsheet](https://nicholasjclark.github.io/mvgam/cheatsheets/jsdgam_cheatsheet.pdf)
lists the functions on one page.

## Trap records of 41 ants

The data come with the mvabund package. Each site had ten pitfall traps,
opened for 18 days in spring and again in autumn. Each number is how
many of those 20 catches held the species. It measures how widespread an
ant was at a site. It is no guide to how many ants lived there.

[`pivot_species_matrix()`](https://nicholasjclark.github.io/mvgam/reference/pivot_species_matrix.md)
turns a table with one row per site and one column per species into the
long format
[`jsdgam()`](https://nicholasjclark.github.io/mvgam/reference/jsdgam.md)
takes. I divide the habitat variables by 10. An effect is then the
change for 10% more cover:

``` r

data(antTraits, package = "mvabund")
ants <- antTraits$abund
habitat <- antTraits$env[, c("Bare.ground", "Canopy.cover", "Shrub.cover")] / 10

ant_data <- pivot_species_matrix(
  ants, site_covs = habitat,
  site_id_name = "site", series_name = "species", values_to = "records"
)
ant_data$catches <- 20
head(ant_data)
#>                       species site records Bare.ground Canopy.cover Shrub.cover
#> 1        Amblyopone.australis    1       0         0.9         0.35        0.05
#> 2     Aphaenogaster.longiceps    1       0         0.9         0.35        0.05
#> 3 Camponotus.cinereus.amperei    1       0         0.9         0.35        0.05
#> 4         Camponotus.claripes    1       2         0.9         0.35        0.05
#> 5      Camponotus.consobrinus    1       1         0.9         0.35        0.05
#> 6        Camponotus.nigriceps    1       6         0.9         0.35        0.05
#>   catches
#> 1      20
#> 2      20
#> 3      20
#> 4      20
#> 5      20
#> 6      20
```

``` r

sort(antTraits$env$Canopy.cover)
#>  [1]  0.00  0.00  0.00  0.00  0.00  0.00  0.00  0.00  0.00  0.00  0.00  0.00
#> [13]  0.00  0.00  0.00  0.00  0.00  0.00  0.00  0.00  0.00  0.00  0.00  0.25
#> [25]  3.50  6.80 12.25 14.30 15.75 16.60
```

Only six of the 30 sites have more than 1% canopy cover. Every result
about canopy below rests on those six.

## Canopy effects with and without latent factors

I start without factors, by setting `n_lv = 0`. Each species gets its
own slope for each habitat variable. The slopes are drawn from a common
distribution, which steadies the estimates of ants with few records. A
species cannot appear in more than 20 catches. The beta-binomial family
respects that limit:

``` r

mod_alone <- jsdgam(
  records | trials(catches) ~ Bare.ground + Canopy.cover + Shrub.cover +
    (1 + Bare.ground + Canopy.cover + Shrub.cover | species),
  data = ant_data,
  family = beta_binomial(),
  unit = site,
  species = species,
  n_lv = 0,
  chains = 4, cores = 4, seed = 2025, silent = 2
)
```

The usual joint model keeps those slopes and adds two factors:

``` r

mod_slopes <- update(mod_alone, n_lv = 2, seed = 2025)
```

The raw records show a few widespread ants and many scarce ones:

``` r

plot(mod_alone, type = "data")
```

![Proportion of the 30 sites where each ant was trapped (left). Its mean
number of records per site, with the central 80% of sites
(right).](figures/jsdgam-raw-1.png)

Proportion of the 30 sites where each ant was trapped (left). Its mean
number of records per site, with the central 80% of sites (right).

[`species_effects()`](https://nicholasjclark.github.io/mvgam/reference/species_effects.md)
takes a list of models and compares the effect of canopy in each:

``` r

effects <- species_effects(
  list("No factors" = mod_alone, "Two factors" = mod_slopes),
  variables = "Canopy.cover"
)
plot(effects)
```

![Change in the log odds of a trap record for 10% more canopy cover,
with 95% credible intervals.](figures/jsdgam-two-models-1.png)

Change in the log odds of a trap record for 10% more canopy cover, with
95% credible intervals.

*Iridomyrmex rufoniger* is at the bottom of the figure. It averaged 15.8
records at open sites and 3.3 at the six shaded ones. The first model
shows a clear decline. In the second, its interval crosses zero, as do
those of the other ants that were scarcer in shade.

The factors cause this. They can follow any difference between sites. A
factor that runs from open to shaded sites explains the missing ants as
well as canopy does, which leaves the canopy slopes uncertain. Every
joint model with free latent factors is open to the same problem. It is
worth fitting the model without factors to see what changes.

## Habitat effects that act through the factors

The conflict goes away if habitat is allowed to explain the factors.
[`lv_axis()`](https://nicholasjclark.github.io/mvgam/reference/lv_axis.md)
in `factor_formula` gives each factor its own response to each habitat
variable. A species responds to habitat through its loadings on the
factors:

``` r

mod_shared <- jsdgam(
  records | trials(catches) ~ 1 + (1 | species),
  factor_formula = ~ -1 + Bare.ground:lv_axis() +
    Canopy.cover:lv_axis() + Shrub.cover:lv_axis(),
  data = ant_data,
  family = beta_binomial(),
  unit = site,
  species = species,
  n_lv = 2,
  chains = 4, cores = 4, seed = 2025, silent = 2
)
```

``` r

species_effects(
  list("No factors" = mod_alone, "Two factors" = mod_slopes,
       "Through the factors" = mod_shared),
  variables = "Canopy.cover"
)
#> Species by sign of response, prob_nonzero > 0.95
#> 
#>  model               effect       positive negative species
#>  No factors          Canopy.cover 8        11       41     
#>  Two factors         Canopy.cover 9         0       41     
#>  Through the factors Canopy.cover 9        12       41     
#> 
#> summary() gives each species' estimate and interval in each model.
```

Most of the declines return. This model has a cost. With two factors,
all 41 ants must respond to habitat along the same two directions. An
ant with an unusual response to shrub cover, say, would be described
poorly.

[`pp_check()`](https://nicholasjclark.github.io/mvgam/reference/pp_check.mvgam.md)
compares the records with those the model expects. `incl_autocor = TRUE`
uses the factor values estimated for these sites:

``` r

pp_check(mod_shared, type = "rootogram", ndraws = 200, incl_autocor = TRUE) +
  labs(x = "Catches holding the species, of 20")
```

![Observed trap records (bars) and those the model expects (line, with a
90% interval), on a square-root scale.](figures/jsdgam-check-1.png)

Observed trap records (bars) and those the model expects (line, with a
90% interval), on a square-root scale.

The model reproduces the many absences and the small peak at 20.

## Fitted canopy responses of six ants

``` r

six <- c("Iridomyrmex.rufoniger", "Iridomyrmex.bicknelli",
         "Monomorium.rothsteini", "Aphaenogaster.longiceps",
         "Camponotus.nigriceps", "Iridomyrmex.purpureus")
canopy_axis <- scale_x_continuous("Canopy cover (%)",
                                  labels = \(x) 10 * x)

conditional_effects(mod_shared, "Canopy.cover", series = six,
                    points = TRUE)[[1]] + canopy_axis
```

![Expected trap records along canopy cover at average bare ground and
shrub cover, with 95% credible intervals. Points are the 30 sites. Each
panel has its own vertical scale.](figures/jsdgam-curves-1.png)

Expected trap records along canopy cover at average bare ground and
shrub cover, with 95% credible intervals. Points are the 30 sites. Each
panel has its own vertical scale.

*I. rufoniger* had 14 records at the most lightly shaded site and one or
none at the sites with more than 12% cover. *A. longiceps* had 20
records at two shaded sites and none at two others, hence its wide
interval.

The curve for the meat ant, *I. purpureus*, is misleading. The model
gives it a clear gain. Two sites with moderate canopy produce that gain.
The three most shaded sites had one record or none. The model fits a
straight line on the logit scale, which cannot rise and then fall. I
would not report that meat ants gain from canopy.

## The community along the canopy gradient

[`community()`](https://nicholasjclark.github.io/mvgam/reference/community.md)
adds the species up at each point of a gradient. Give it species traits
and it averages them over the community, weighting each species by its
expected records. Here the trait is whether an ant is an *Iridomyrmex*.
The average is then the proportion of records that belong to the genus:

``` r

genus <- data.frame(
  Iridomyrmex = as.numeric(startsWith(names(ants), "Iridomyrmex")),
  row.names = names(ants)
)
along_canopy <- community(
  mod_shared, traits = genus,
  newdata = datagrid(model = mod_shared,
                     Canopy.cover = seq(0, 1.6, by = 0.2))
)
```

``` r

plot(along_canopy) + canopy_axis
```

![Expected number of the 41 species trapped at a site, with 20%, 40%,
60% and 80% credible intervals.](figures/jsdgam-richness-1.png)

Expected number of the 41 species trapped at a site, with 20%, 40%, 60%
and 80% credible intervals.

``` r

plot(along_canopy, type = "diversity") + canopy_axis
```

![Two measures of diversity (Hill numbers) and the proportion of records
that belong to Iridomyrmex, with the same
intervals.](figures/jsdgam-diversity-1.png)

Two measures of diversity (Hill numbers) and the proportion of records
that belong to Iridomyrmex, with the same intervals.

The model expects about one species fewer under the densest canopy, with
enough uncertainty that there may be no loss at all. The proportion of
records that belong to *Iridomyrmex* falls from about 27% to about 17%.

The ordination shows which ants go with which sites:

``` r

ordinate(mod_shared)
```

![Biplot of the sites (numbers) and the species loadings
(arrows).](figures/jsdgam-ordination-1.png)

Biplot of the sites (numbers) and the species loadings (arrows).

Four of the six shaded sites (16, 17, 19 and 20) lie on the left, in the
direction of *A. longiceps* and *Paraparatrechina* sp. B. Ants of open
country, such as *I. rufoniger* and *Monomorium rothsteini*, point the
other way.

## Meat ants and *Iridomyrmex rufoniger*

Meat ants defend food against other ants. Four sites had nine or more
records of them:

``` r

ants[ants$Iridomyrmex.purpureus >= 9,
     c("Iridomyrmex.purpureus", "Iridomyrmex.rufoniger")]
#>    Iridomyrmex.purpureus Iridomyrmex.rufoniger
#> 4                      9                     6
#> 10                    18                     5
#> 16                    13                     4
#> 18                    10                     0
```

*I. rufoniger* was scarce at all four. Two of them, sites 4 and 10, had
no canopy. At 18 of the other 22 open sites it was in at least 17 of the
20 catches.

[`residual_cor()`](https://nicholasjclark.github.io/mvgam/reference/residual_cor.md)
gives the correlations between species that the factors imply. Here are
those of the meat ant:

``` r

plot(residual_cor(mod_shared), series = "Iridomyrmex.purpureus")
```

![Posterior mean correlation of the meat ant with each other species,
with 95% credible intervals.](figures/jsdgam-associations-1.png)

Posterior mean correlation of the meat ant with each other species, with
95% credible intervals.

These correlations are not evidence of competition. Habitat acts through
the same loadings that produce them. Two ants with opposite responses to
canopy will be negatively correlated for that reason alone.

Gibb and Hochuli ([2004](https://doi.org/10.1890/03-0007)) tested the
idea with an experiment on sandstone outcrops in south-eastern
Australia. Their survey linked meat ants with several other species.
When they caged the meat ants out for a year, only other *Iridomyrmex*
changed in abundance. *I. rufoniger* is therefore the pair here with the
best claim to competition. The other negative correlations may only
reflect habitat.

## Ants to expect in a new paddock

Take two untrapped paddocks, one bare of trees and one with 10% canopy.
Bare ground and shrub cover are average in both.
[`community()`](https://nicholasjclark.github.io/mvgam/reference/community.md)
gives the chance of trapping each ant there:

``` r

paddocks <- datagrid(model = mod_shared, Canopy.cover = c(0, 1))
presence <- summary(community(mod_shared, newdata = paddocks))$presence
```

``` r

subset(presence, species %in% six,
       select = c(species, Canopy.cover, Q50, Q2.5, Q97.5))
#> # A tibble: 12 × 5
#>    species                 Canopy.cover   Q50   Q2.5 Q97.5
#>    <chr>                          <dbl> <dbl>  <dbl> <dbl>
#>  1 Aphaenogaster.longiceps            0 0.140 0.0628 0.280
#>  2 Camponotus.nigriceps               0 0.213 0.100  0.371
#>  3 Iridomyrmex.bicknelli              0 0.774 0.630  0.884
#>  4 Iridomyrmex.purpureus              0 0.331 0.181  0.493
#>  5 Iridomyrmex.rufoniger              0 0.944 0.872  0.983
#>  6 Monomorium.rothsteini              0 0.562 0.403  0.714
#>  7 Aphaenogaster.longiceps            1 0.528 0.236  0.802
#>  8 Camponotus.nigriceps               1 0.417 0.202  0.682
#>  9 Iridomyrmex.bicknelli              1 0.503 0.243  0.753
#> 10 Iridomyrmex.purpureus              1 0.582 0.340  0.790
#> 11 Iridomyrmex.rufoniger              1 0.713 0.425  0.897
#> 12 Monomorium.rothsteini              1 0.223 0.0701 0.465
```

[`predict()`](https://rdrr.io/r/stats/predict.html) gives the number of
catches to expect. `process_error = TRUE` includes the differences
between sites that habitat does not explain:

``` r

rufoniger <- datagrid(model = mod_shared, Canopy.cover = c(0, 1),
                      species = "Iridomyrmex.rufoniger")
predict(mod_shared, newdata = rufoniger, process_error = TRUE)
#>      Estimate Est.Error Q2.5 Q97.5
#> [1,]  13.1255  6.877614    0    20
#> [2,]   6.1595  6.684963    0    20
```

The model is useful for saying which ants are likely to be there. It
says very little about how widespread each will be. Even for *I.
rufoniger* in the open paddock, the interval runs from no catches to all
20. Three habitat measurements leave most of the difference between
sites unexplained.

## Limits of this survey

Canopy cover reached only 17% at these sites. The results should not be
carried over to closed forest. Five of the 30 sites were remnants that
had never been cleared. The table does not say which. If they are among
the shaded sites, some of what I have called a canopy effect is an
effect of site history.

## Other kinds of survey

Presence and absence data use `family = bernoulli()`. Counts of animals
use [`poisson()`](https://rdrr.io/r/stats/family.html) or
[`negbinomial()`](https://paulbuerkner.com/brms/reference/brmsfamily.html).
Where a species can be present and go undetected,
[`occ()`](https://nicholasjclark.github.io/mvgam/reference/occ.md),
[`nmix()`](https://nicholasjclark.github.io/mvgam/reference/nmix.md) and
[`distsamp()`](https://nicholasjclark.github.io/mvgam/reference/distsamp.md)
model detection separately. The
[occupancy](https://nicholasjclark.github.io/mvgam/articles/occupancy.md)
and [distance
sampling](https://nicholasjclark.github.io/mvgam/articles/distance.md)
articles fit them to several species. The `traits` and `phylo` arguments
let similar or related species have similar loadings (Heaps and Jermyn
[2024](https://doi.org/10.1007/s11222-024-10454-0)). For sites visited
repeatedly, the [dynamic
factor](https://nicholasjclark.github.io/mvgam/articles/dfm.md) article
shows factors that change through time.

## References

Gibb H and Hochuli DF (2004). Removal experiment reveals limited effects
of a behaviorally dominant species on ant assemblages. *Ecology* 85(3),
648-657. [doi:10.1890/03-0007](https://doi.org/10.1890/03-0007)

Gibb H, Stoklosa J, Warton DI, Brown AM, Andrew NR and Cunningham SA
(2015). Does morphology predict trophic position and habitat use of ant
species and assemblages? *Oecologia* 177(2), 519-531.
[doi:10.1007/s00442-014-3101-9](https://doi.org/10.1007/s00442-014-3101-9)

Heaps SE and Jermyn IH (2024). Structured prior distributions for the
covariance matrix in latent factor models. *Statistics and Computing*
34, 143.
[doi:10.1007/s11222-024-10454-0](https://doi.org/10.1007/s11222-024-10454-0)

Warton DI, Blanchet FG, O’Hara RB, Ovaskainen O, Taskinen S, Walker SC
and Hui FKC (2015). So many variables: joint modeling in community
ecology. *Trends in Ecology and Evolution* 30(12), 766-779.
[doi:10.1016/j.tree.2015.09.007](https://doi.org/10.1016/j.tree.2015.09.007)
