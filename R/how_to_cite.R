#' A methods paragraph and references for an \pkg{mvgam} model
#'
#' Drafts a methods paragraph for a fitted model, with the references
#' it cites and their BibTeX entries. The text and references follow
#' the model's structure: the family and link, the trend, the factor
#' identification and loadings prior, Gaussian process smooths,
#' piecewise trends, the Stan backend and the sampling algorithm.
#'
#' @name how_to_cite.mvgam
#'
#' @param object A fitted `mvgam` or `jsdgam` object.
#' @param ... Unused. Anything passed here is refused.
#'
#' @return A `how_to_cite` object holding the `methods_text`, the
#'   `citations` it makes, an `other_citations` list of related
#'   references and a `bibtex` list keyed by reference. [bibtex()]
#'   extracts the BibTeX entries. `print()` shows every section.
#'
#' @author Nicholas J Clark
#'
#' @seealso [methods_md()] writes the model's equations to accompany
#'   the paragraph. [utils::citation()] cites the package itself.
#'
#' @examples
#' \dontrun{
#' set.seed(13)
#' simdat <- sim_mvgam(family = poisson(), n_series = 1L,
#'                      n_timepoints = 120L, trend_model = AR())
#' mod <- mvgam(y ~ 1, trend_formula = ~ s(x, k = 5) + AR(p = 1),
#'               data    = simdat$data_train,
#'               family  = poisson(),
#'               chains  = 2, silent = 2)
#'
#' # A methods paragraph naming the Poisson family and the AR(1) trend,
#' # with the references it cites
#' cite <- how_to_cite(mod)
#' cite
#'
#' # The BibTeX entries, for a reference manager
#' bibtex(cite)
#'
#' # Next, methods_md() writes the model's equations
#' }
#'
#' @family posterior summaries
#' @export
how_to_cite <- function(object, ...) {
  UseMethod("how_to_cite", object)
}


#' The references how_to_cite() can return
#'
#' Each entry holds the citation as BibTeX and as text in the
#' "(Author Year)" form of the methods text. The detection table of
#' `how_to_cite()` names entries by key. Roxygen blocks elsewhere
#' insert an entry's text through inline R code.
#'
#' @return Named list with one element per reference key, each a list
#'   of character scalars `text` and `bibtex`
#' @noRd
reference_db <- function() {
  list(
    clark_dgam = list(
      text = "Clark NJ and Wells K (2023). Dynamic Generalized Additive Models (DGAMs) for forecasting discrete ecological time series. Methods in Ecology and Evolution, 14(3), 771-784. https://doi.org/10.1111/2041-210X.13974",
      bibtex = paste(
        "@article{clark2023dgam,",
        paste0(
          "  title = {Dynamic Generalized Additive Models {(DGAMs)} for ",
          "forecasting discrete ecological time series},"
        ),
        "  author = {Clark, Nicholas J. and Wells, Konstans},",
        "  journal = {Methods in Ecology and Evolution},",
        "  volume = {14},",
        "  number = {3},",
        "  pages = {771--784},",
        "  year = {2023},",
        "  doi = {10.1111/2041-210X.13974}",
        "}",
        sep = "\n"
      )
    ),
    burkner_brms = list(
      text = "Burkner PC (2017). brms: An R Package for Bayesian Multilevel Models Using Stan. Journal of Statistical Software, 80(1), 1-28. https://doi.org/10.18637/jss.v080.i01",
      bibtex = paste(
        "@article{burkner2017brms,",
        paste0(
          "  title = {{brms}: An {R} Package for {B}ayesian Multilevel Models ",
          "Using {S}tan},"
        ),
        "  author = {B{\\\"u}rkner, Paul-Christian},",
        "  journal = {Journal of Statistical Software},",
        "  volume = {80},",
        "  number = {1},",
        "  pages = {1--28},",
        "  year = {2017},",
        "  doi = {10.18637/jss.v080.i01}",
        "}",
        sep = "\n"
      )
    ),
    wood_gam = list(
      text = paste0(
        "Wood SN (2017). Generalized Additive Models: An Introduction with R ",
        "(2nd edition). Chapman and Hall/CRC."
      ),
      bibtex = paste(
        "@book{wood2017gam,",
        "  title = {Generalized Additive Models: An Introduction with {R}},",
        "  author = {Wood, Simon N.},",
        "  publisher = {Chapman and Hall/CRC},",
        "  edition = {2},",
        "  year = {2017}",
        "}",
        sep = "\n"
      )
    ),
    stan = list(
      text = "Carpenter B, Gelman A, Hoffman MD, Lee D, Goodrich B, Betancourt M, Brubaker M, Guo J, Li P and Riddell A (2017). Stan: A probabilistic programming language. Journal of Statistical Software, 76(1), 1-32. https://doi.org/10.18637/jss.v076.i01",
      bibtex = paste(
        "@article{carpenter2017stan,",
        "  title = {{Stan}: A Probabilistic Programming Language},",
        paste0(
          "  author = {Carpenter, Bob and Gelman, Andrew and Hoffman, Matthew ",
          "D. and Lee, Daniel and Goodrich, Ben and Betancourt, Michael and ",
          "Brubaker, Marcus and Guo, Jiqiang and Li, Peter and Riddell, ",
          "Allen},"
        ),
        "  journal = {Journal of Statistical Software},",
        "  volume = {76},",
        "  number = {1},",
        "  pages = {1--32},",
        "  year = {2017},",
        "  doi = {10.18637/jss.v076.i01}",
        "}",
        sep = "\n"
      )
    ),
    cmdstanr = list(
      text = "Gabry J, Cesnovar R, Johnson A and Bronder S (2024). cmdstanr: R Interface to 'CmdStan'. https://mc-stan.org/cmdstanr/",
      bibtex = paste(
        "@misc{gabry2024cmdstanr,",
        "  title = {{cmdstanr}: {R} Interface to {'CmdStan'}},",
        paste0(
          "  author = {Gabry, Jonah and {\\v C}e{\\v s}novar, Rok and ",
          "Johnson, Andrew and Bronder, Steve},"
        ),
        "  year = {2024},",
        "  url = {https://mc-stan.org/cmdstanr/}",
        "}",
        sep = "\n"
      )
    ),
    rstan = list(
      text = "Stan Development Team (2024). RStan: the R interface to Stan. https://mc-stan.org/",
      bibtex = paste(
        "@misc{standevteam2024rstan,",
        "  title = {{RStan}: the {R} interface to {Stan}},",
        "  author = {{Stan Development Team}},",
        "  year = {2024},",
        "  url = {https://mc-stan.org/}",
        "}",
        sep = "\n"
      )
    ),
    vehtari_rhat = list(
      text = "Vehtari A, Gelman A, Simpson D, Carpenter B and Burkner P (2021). Rank-normalization, folding, and localization: An improved Rhat for assessing convergence of MCMC. Bayesian Analysis, 16(2), 667-718. https://doi.org/10.1214/20-BA1221",
      bibtex = paste(
        "@article{vehtari2021rhat,",
        paste0(
          "  title = {Rank-Normalization, Folding, and Localization: {A}n ",
          "Improved {R-hat} for Assessing Convergence of {MCMC}},"
        ),
        paste0(
          "  author = {Vehtari, Aki and Gelman, Andrew and Simpson, Daniel ",
          "and Carpenter, Bob and B{\\\"u}rkner, Paul-Christian},"
        ),
        "  journal = {Bayesian Analysis},",
        "  volume = {16},",
        "  number = {2},",
        "  pages = {667--718},",
        "  year = {2021},",
        "  doi = {10.1214/20-BA1221}",
        "}",
        sep = "\n"
      )
    ),
    kucukelbir_advi = list(
      text = paste0(
        "Kucukelbir A, Tran D, Ranganath R, Gelman A and Blei DM (2017). ",
        "Automatic Differentiation Variational Inference. Journal of Machine ",
        "Learning Research, 18(14), 1-45."
      ),
      bibtex = paste(
        "@article{kucukelbir2017advi,",
        "  title = {Automatic Differentiation Variational Inference},",
        paste0(
          "  author = {Kucukelbir, Alp and Tran, Dustin and Ranganath, Rajesh ",
          "and Gelman, Andrew and Blei, David M.},"
        ),
        "  journal = {Journal of Machine Learning Research},",
        "  volume = {18},",
        "  number = {14},",
        "  pages = {1--45},",
        "  year = {2017}",
        "}",
        sep = "\n"
      )
    ),
    zhang_pathfinder = list(
      text = paste0(
        "Zhang L, Carpenter B, Gelman A and Vehtari A (2022). Pathfinder: ",
        "parallel Quasi-Newton variational inference. Journal of Machine ",
        "Learning Research, 23(306), 1-49."
      ),
      bibtex = paste(
        "@article{zhang2022pathfinder,",
        paste0(
          "  title = {Pathfinder: parallel Quasi-{N}ewton variational ",
          "inference},"
        ),
        paste0(
          "  author = {Zhang, Lu and Carpenter, Bob and Gelman, Andrew and ",
          "Vehtari, Aki},"
        ),
        "  journal = {Journal of Machine Learning Research},",
        "  volume = {23},",
        "  number = {306},",
        "  pages = {1--49},",
        "  year = {2022}",
        "}",
        sep = "\n"
      )
    ),
    harvey_llt = list(
      text = paste0(
        "Harvey AC (1989). Forecasting, Structural Time Series Models and the ",
        "Kalman Filter. Cambridge University Press."
      ),
      bibtex = paste(
        "@book{harvey1989forecasting,",
        paste0(
          "  title = {Forecasting, Structural Time Series Models and the ",
          "{K}alman Filter},"
        ),
        "  author = {Harvey, Andrew C.},",
        "  publisher = {Cambridge University Press},",
        "  year = {1989}",
        "}",
        sep = "\n"
      )
    ),
    delivera_trig = list(
      text = "De Livera AM, Hyndman RJ and Snyder RD (2011). Forecasting time series with complex seasonal patterns using exponential smoothing. Journal of the American Statistical Association, 106(496), 1513-1527. https://doi.org/10.1198/jasa.2011.tm09771",
      bibtex = paste(
        "@article{delivera2011forecasting,",
        paste0(
          "  title = {Forecasting time series with complex seasonal patterns ",
          "using exponential smoothing},"
        ),
        paste0(
          "  author = {De Livera, Alysha M. and Hyndman, Rob J. and Snyder, ",
          "Ralph D.},"
        ),
        "  journal = {Journal of the American Statistical Association},",
        "  volume = {106},",
        "  number = {496},",
        "  pages = {1513--1527},",
        "  year = {2011},",
        "  doi = {10.1198/jasa.2011.tm09771}",
        "}",
        sep = "\n"
      )
    ),
    gardner_damped = list(
      text = "Gardner ES and McKenzie E (1985). Forecasting trends in time series. Management Science, 31(10), 1237-1246. https://doi.org/10.1287/mnsc.31.10.1237",
      bibtex = paste(
        "@article{gardner1985forecasting,",
        "  title = {Forecasting trends in time series},",
        "  author = {Gardner, Everette S. and McKenzie, Ed},",
        "  journal = {Management Science},",
        "  volume = {31},",
        "  number = {10},",
        "  pages = {1237--1246},",
        "  year = {1985},",
        "  doi = {10.1287/mnsc.31.10.1237}",
        "}",
        sep = "\n"
      )
    ),
    savage_hvar = list(
      text = "Savage J (2016). Hierarchical Vector Autoregression. RPubs. https://rpubs.com/jimsavage/hierarchical_var",
      bibtex = paste(
        "@misc{savage2016hvar,",
        "  title = {Hierarchical Vector Autoregression},",
        "  author = {Savage, Jim},",
        "  year = {2016},",
        "  howpublished = {RPubs},",
        "  url = {https://rpubs.com/jimsavage/hierarchical_var}",
        "}",
        sep = "\n"
      )
    ),
    heaps_var = list(
      text = "Heaps SE (2023). Enforcing stationarity through the prior in vector autoregressions. Journal of Computational and Graphical Statistics, 32(1), 74-83. https://doi.org/10.1080/10618600.2022.2079648",
      bibtex = paste(
        "@article{heaps2023var,",
        paste0(
          "  title = {Enforcing stationarity through the prior in vector ",
          "autoregressions},"
        ),
        "  author = {Heaps, Sarah E.},",
        "  journal = {Journal of Computational and Graphical Statistics},",
        "  volume = {32},",
        "  number = {1},",
        "  pages = {74--83},",
        "  year = {2023},",
        "  doi = {10.1080/10618600.2022.2079648}",
        "}",
        sep = "\n"
      )
    ),
    clark_multispecies = list( # prose-lint-disable-line
      text = "Clark NJ, Ernest SKM, Senyondo H, Simonis J, White EP, Yenni GM and Karunarathna KANK (2025). Beyond single-species models: leveraging multispecies forecasts to navigate the dynamics of ecological predictability. PeerJ, 13, e18929. https://doi.org/10.7717/peerj.18929", # prose-lint-disable-line
      bibtex = paste(
        "@article{clark2025multispecies,",
        paste0(
          "  title = {Beyond single-species models: ", # prose-lint-disable-line
          "leveraging multispecies forecasts to ", # prose-lint-disable-line
          "navigate the dynamics of ecological ", # prose-lint-disable-line
          "predictability}," # prose-lint-disable-line
        ),
        paste0(
          "  author = {Clark, Nicholas J. and Ernest, S. K. Morgan and ",
          "Senyondo, Henry and Simonis, Juniper and White, Ethan P. and ",
          "Yenni, Glenda M. and Karunarathna, K. A. N. K.},"
        ),
        "  journal = {PeerJ},",
        "  volume = {13},",
        "  pages = {e18929},",
        "  year = {2025},",
        "  doi = {10.7717/peerj.18929}",
        "}",
        sep = "\n"
      )
    ),
    riutort_gp = list(
      text = "Riutort-Mayol G, Burkner PC, Andersen MR, Solin A and Vehtari A (2023). Practical Hilbert space approximate Bayesian Gaussian processes for probabilistic programming. Statistics and Computing, 33(1), 17. https://doi.org/10.1007/s11222-022-10167-2",
      bibtex = paste(
        "@article{riutort2023gp,",
        paste0(
          "  title = {Practical {H}ilbert space approximate {B}ayesian ",
          "{G}aussian processes for probabilistic programming},"
        ),
        paste0(
          "  author = {Riutort-Mayol, Gabriel and B{\\\"u}rkner, ",
          "Paul-Christian and Andersen, Michael R. and Solin, Arno and ",
          "Vehtari, Aki},"
        ),
        "  journal = {Statistics and Computing},",
        "  volume = {33},",
        "  number = {1},",
        "  pages = {17},",
        "  year = {2023},",
        "  doi = {10.1007/s11222-022-10167-2}",
        "}",
        sep = "\n"
      )
    ),
    rasmussen_gp = list(
      text = paste0(
        "Rasmussen CE and Williams CKI (2006). Gaussian Processes for Machine ",
        "Learning. MIT Press."
      ),
      bibtex = paste(
        "@book{rasmussen2006gp,",
        "  title = {{G}aussian Processes for Machine Learning},",
        "  author = {Rasmussen, Carl Edward and Williams, Christopher K. I.},",
        "  publisher = {MIT Press},",
        "  year = {2006}",
        "}",
        sep = "\n"
      )
    ),
    taylor_pw = list(
      text = "Taylor S and Letham B (2018). Forecasting at scale. The American Statistician, 72(1), 37-45. https://doi.org/10.1080/00031305.2017.1380080",
      bibtex = paste(
        "@article{taylor2018prophet,",
        "  title = {Forecasting at scale},",
        "  author = {Taylor, Sean J. and Letham, Benjamin},",
        "  journal = {The American Statistician},",
        "  volume = {72},",
        "  number = {1},",
        "  pages = {37--45},",
        "  year = {2018},",
        "  doi = {10.1080/00031305.2017.1380080}",
        "}",
        sep = "\n"
      )
    ),
    papastamoulis_factor = list(
      text = "Papastamoulis P and Ntzoufras I (2022). On the identifiability of Bayesian factor analytic models. Statistics and Computing, 32(2), 23. https://doi.org/10.1007/s11222-022-10084-4",
      bibtex = paste(
        "@article{papastamoulis2022identifiability,",
        paste0(
          "  title = {On the identifiability of Bayesian factor analytic ",
          "models},"
        ),
        "  author = {Papastamoulis, Panagiotis and Ntzoufras, Ioannis},",
        "  journal = {Statistics and Computing},",
        "  volume = {32},",
        "  number = {2},",
        "  pages = {23},",
        "  year = {2022},",
        "  doi = {10.1007/s11222-022-10084-4}",
        "}",
        sep = "\n"
      )
    ),
    heaps_jermyn = list(
      text = "Heaps SE and Jermyn IH (2024). Structured prior distributions for the covariance matrix in latent factor models. Statistics and Computing, 34(4), 143. https://doi.org/10.1007/s11222-024-10454-0",
      bibtex = paste(
        "@article{heaps2024structured,",
        paste0(
          "  title = {Structured prior distributions for the covariance ",
          "matrix in latent factor models},"
        ),
        "  author = {Heaps, Sarah E. and Jermyn, Ian H.},",
        "  journal = {Statistics and Computing},",
        "  volume = {34},",
        "  number = {4},",
        "  pages = {143},",
        "  year = {2024},",
        "  doi = {10.1007/s11222-024-10454-0}",
        "}",
        sep = "\n"
      )
    ),
    warton_jsdm = list(
      text = "Warton DI, Blanchet FG, O'Hara RB, Ovaskainen O, Taskinen S, Walker SC and Hui FKC (2015). So many variables: joint modeling in community ecology. Trends in Ecology and Evolution, 30(12), 766-779. https://doi.org/10.1016/j.tree.2015.09.007",
      bibtex = paste(
        "@article{warton2015jsdm,",
        "  title = {So many variables: joint modeling in community ecology},",
        paste0(
          "  author = {Warton, David I. and Blanchet, F. Guillaume and ",
          "O'Hara, Robert B. and Ovaskainen, Otso and Taskinen, Sara and ",
          "Walker, Steven C. and Hui, Francis K. C.},"
        ),
        "  journal = {Trends in Ecology and Evolution},",
        "  volume = {30},",
        "  number = {12},",
        "  pages = {766--779},",
        "  year = {2015},",
        "  doi = {10.1016/j.tree.2015.09.007}",
        "}",
        sep = "\n"
      )
    ),
    hui_boral = list(
      text = "Hui FKC (2016). boral - Bayesian Ordination and Regression Analysis of Multivariate Abundance Data in R. Methods in Ecology and Evolution, 7(6), 744-750. https://doi.org/10.1111/2041-210X.12514",
      bibtex = paste(
        "@article{hui2016boral,",
        paste0(
          "  title = {{boral} - {B}ayesian Ordination and Regression Analysis ",
          "of Multivariate Abundance Data in {R}},"
        ),
        "  author = {Hui, Francis K. C.},",
        "  journal = {Methods in Ecology and Evolution},",
        "  volume = {7},",
        "  number = {6},",
        "  pages = {744--750},",
        "  year = {2016},",
        "  doi = {10.1111/2041-210X.12514}",
        "}",
        sep = "\n"
      )
    ),
    ovaskainen_hmsc_2017 = list(
      text = "Ovaskainen O, Tikhonov G, Norberg A, Blanchet FG, Duan L, Dunson D, Roslin T and Abrego N (2017). How to make more out of community data? A conceptual framework and its implementation as models and software. Ecology Letters, 20(5), 561-576. https://doi.org/10.1111/ele.12757",
      bibtex = paste(
        "@article{ovaskainen2017hmsc,",
        paste0(
          "  title = {How to make more out of community data? {A} conceptual ",
          "framework and its implementation as models and software},"
        ),
        paste0(
          "  author = {Ovaskainen, Otso and Tikhonov, Gleb and Norberg, Anna ",
          "and Blanchet, F. Guillaume and Duan, Leo and Dunson, David and ",
          "Roslin, Tomas and Abrego, Nerea},"
        ),
        "  journal = {Ecology Letters},",
        "  volume = {20},",
        "  number = {5},",
        "  pages = {561--576},",
        "  year = {2017},",
        "  doi = {10.1111/ele.12757}",
        "}",
        sep = "\n"
      )
    ),
    pedersen_hgam = list(
      text = "Pedersen EJ, Miller DL, Simpson GL and Ross N (2019). Hierarchical generalized additive models in ecology: an introduction with mgcv. PeerJ, 7, e6876. https://doi.org/10.7717/peerj.6876",
      bibtex = paste(
        "@article{pedersen2019hgam,",
        paste0(
          "  title = {Hierarchical generalized additive models in ecology: an ",
          "introduction with mgcv},"
        ),
        paste0(
          "  author = {Pedersen, Eric J. and Miller, David L. and Simpson, ",
          "Gavin L. and Ross, Noam},"
        ),
        "  journal = {PeerJ},",
        "  volume = {7},",
        "  pages = {e6876},",
        "  year = {2019},",
        "  doi = {10.7717/peerj.6876}",
        "}",
        sep = "\n"
      )
    ),
    tikhonov_hmsc_2020 = list(
      text = "Tikhonov G, Opedal OH, Abrego N, Lehikoinen A, de Jonge MMJ, Oksanen J and Ovaskainen O (2020). Joint species distribution modelling with the R-package Hmsc. Methods in Ecology and Evolution, 11(3), 442-447. https://doi.org/10.1111/2041-210X.13345",
      bibtex = paste(
        "@article{tikhonov2020hmsc,",
        paste0(
          "  title = {Joint species distribution modelling with the ",
          "{R}-package {H}msc},"
        ),
        paste0(
          "  author = {Tikhonov, Gleb and Opedal, {\\O}ystein H. and Abrego, ",
          "Nerea and Lehikoinen, Aleksi and de Jonge, Melinda M. J. and ",
          "Oksanen, Jari and Ovaskainen, Otso},"
        ),
        "  journal = {Methods in Ecology and Evolution},",
        "  volume = {11},",
        "  number = {3},",
        "  pages = {442--447},",
        "  year = {2020},",
        "  doi = {10.1111/2041-210X.13345}",
        "}",
        sep = "\n"
      )
    ),
    bhattacharya_mgp = list(
      text = "Bhattacharya A and Dunson DB (2011). Sparse Bayesian infinite factor models. Biometrika, 98(2), 291-306. https://doi.org/10.1093/biomet/asr013",
      bibtex = paste(
        "@article{bhattacharya2011mgp,",
        "  title = {Sparse {B}ayesian infinite factor models},",
        "  author = {Bhattacharya, Anirban and Dunson, David B.},",
        "  journal = {Biometrika},",
        "  volume = {98},",
        "  number = {2},",
        "  pages = {291--306},",
        "  year = {2011},",
        "  doi = {10.1093/biomet/asr013}",
        "}",
        sep = "\n"
      )
    ),
    arel_bundock_marginaleffects = list(
      text = "Arel-Bundock V, Greifer N and Heiss A (2024). How to interpret statistical models using marginaleffects for R and Python. Journal of Statistical Software, 111(9), 1-32. https://doi.org/10.18637/jss.v111.i09",
      bibtex = paste(
        "@article{arelbundock2024marginal,",
        paste0(
          "  title = {How to interpret statistical models using ",
          "{marginaleffects} for {R} and {Python}},"
        ),
        paste0(
          "  author = {Arel-Bundock, Vincent and Greifer, Noah and Heiss, ",
          "Andrew},"
        ),
        "  journal = {Journal of Statistical Software},",
        "  volume = {111},",
        "  number = {9},",
        "  pages = {1--32},",
        "  year = {2024},",
        "  doi = {10.18637/jss.v111.i09}",
        "}",
        sep = "\n"
      )
    ),
    gabry_workflow = list(
      text = "Gabry J, Simpson D, Vehtari A, Betancourt M and Gelman A (2019). Visualization in Bayesian workflow. Journal of the Royal Statistical Society: Series A (Statistics in Society), 182(2), 389-402. https://doi.org/10.1111/rssa.12378",
      bibtex = paste(
        "@article{gabry2019workflow,",
        "  title = {Visualization in {B}ayesian workflow},",
        paste0(
          "  author = {Gabry, Jonah and Simpson, Daniel and Vehtari, Aki and ",
          "Betancourt, Michael and Gelman, Andrew},"
        ),
        paste0(
          "  journal = {Journal of the Royal Statistical Society: Series A ",
          "(Statistics in Society)},"
        ),
        "  volume = {182},",
        "  number = {2},",
        "  pages = {389--402},",
        "  year = {2019},",
        "  doi = {10.1111/rssa.12378}",
        "}",
        sep = "\n"
      )
    ),
    vehtari_loo = list(
      text = "Vehtari A, Gelman A and Gabry J (2017). Practical Bayesian model evaluation using leave-one-out cross-validation and WAIC. Statistics and Computing, 27(5), 1413-1432. https://doi.org/10.1007/s11222-016-9696-4",
      bibtex = paste(
        "@article{vehtari2017loo,",
        paste0(
          "  title = {Practical {B}ayesian model evaluation using ",
          "leave-one-out cross-validation and {WAIC}},"
        ),
        "  author = {Vehtari, Aki and Gelman, Andrew and Gabry, Jonah},",
        "  journal = {Statistics and Computing},",
        "  volume = {27},",
        "  number = {5},",
        "  pages = {1413--1432},",
        "  year = {2017},",
        "  doi = {10.1007/s11222-016-9696-4}",
        "}",
        sep = "\n"
      )
    ),
    burkner_lfo = list(
      text = "Burkner PC, Gabry J and Vehtari A (2020). Approximate leave-future-out cross-validation for Bayesian time series models. Journal of Statistical Computation and Simulation, 90(14), 2499-2523. https://doi.org/10.1080/00949655.2020.1783262",
      bibtex = paste(
        "@article{burkner2020lfo,",
        paste0(
          "  title = {Approximate leave-future-out cross-validation for ",
          "{B}ayesian time series models},"
        ),
        paste0(
          "  author = {B{\\\"u}rkner, Paul-Christian and Gabry, Jonah and ",
          "Vehtari, Aki},"
        ),
        "  journal = {Journal of Statistical Computation and Simulation},",
        "  volume = {90},",
        "  number = {14},",
        "  pages = {2499--2523},",
        "  year = {2020},",
        "  doi = {10.1080/00949655.2020.1783262}",
        "}",
        sep = "\n"
      )
    ),
    papaspiliopoulos_centring = list(
      text = "Papaspiliopoulos O, Roberts GO and Skold M (2007). A general framework for the parametrization of hierarchical models. Statistical Science, 22(1), 59-73. https://doi.org/10.1214/088342307000000014",
      bibtex = paste(
        "@article{papaspiliopoulos2007parametrization,",
        paste0(
          "  title = {A general framework for the parametrization of ",
          "hierarchical models},"
        ),
        paste0(
          "  author = {Papaspiliopoulos, Omiros and Roberts, Gareth O. and ",
          "Sk{\\\"o}ld, Martin},"
        ),
        "  journal = {Statistical Science},",
        "  volume = {22},",
        "  number = {1},",
        "  pages = {59--73},",
        "  year = {2007},",
        "  doi = {10.1214/088342307000000014}",
        "}",
        sep = "\n"
      )
    ),
    durbin_koopman_ssm = list(
      text = paste0(
        "Durbin J and Koopman SJ (2012). Time Series Analysis by State Space ",
        "Methods (2nd edition). Oxford University Press."
      ),
      bibtex = paste(
        "@book{durbin2012ssm,",
        "  title = {Time Series Analysis by State Space Methods},",
        "  author = {Durbin, James and Koopman, Siem Jan},",
        "  publisher = {Oxford University Press},",
        "  edition = {2},",
        "  year = {2012}",
        "}",
        sep = "\n"
      )
    ),
    irwin_waring = list(
      text = "Irwin JO (1968). The generalized Waring distribution applied to accident theory. Journal of the Royal Statistical Society: Series A (General), 131(2), 205-225. https://doi.org/10.2307/2343842",
      bibtex = paste(
        "@article{irwin1968waring,",
        paste0(
          "  title = {The generalized {W}aring distribution applied to ",
          "accident theory},"
        ),
        "  author = {Irwin, J. O.},",
        paste0(
          "  journal = {Journal of the Royal Statistical Society: Series A ",
          "(General)},"
        ),
        "  volume = {131},",
        "  number = {2},",
        "  pages = {205--225},",
        "  year = {1968},",
        "  doi = {10.2307/2343842}",
        "}",
        sep = "\n"
      )
    ),
    jorgensen_tweedie = list(
      text = "Jorgensen B (1987). Exponential dispersion models. Journal of the Royal Statistical Society: Series B (Methodological), 49(2), 127-162. https://doi.org/10.1111/j.2517-6161.1987.tb01685.x",
      bibtex = paste(
        "@article{jorgensen1987edm,",
        "  title = {Exponential dispersion models},",
        "  author = {J{\\o}rgensen, Bent},",
        paste0(
          "  journal = {Journal of the Royal Statistical Society: Series B ",
          "(Methodological)},"
        ),
        "  volume = {49},",
        "  number = {2},",
        "  pages = {127--162},",
        "  year = {1987},",
        "  doi = {10.1111/j.2517-6161.1987.tb01685.x}",
        "}",
        sep = "\n"
      )
    ),
    dunn_smyth_tweedie = list(
      text = "Dunn PK and Smyth GK (2005). Series evaluation of Tweedie exponential dispersion model densities. Statistics and Computing, 15(4), 267-280. https://doi.org/10.1007/s11222-005-4070-y",
      bibtex = paste(
        "@article{dunn2005tweedie,",
        paste0(
          "  title = {Series evaluation of {T}weedie exponential dispersion ",
          "model densities},"
        ),
        "  author = {Dunn, Peter K. and Smyth, Gordon K.},",
        "  journal = {Statistics and Computing},",
        "  volume = {15},",
        "  number = {4},",
        "  pages = {267--280},",
        "  year = {2005},",
        "  doi = {10.1007/s11222-005-4070-y}",
        "}",
        sep = "\n"
      )
    ),
    shmueli_cmb = list(
      text = "Shmueli G, Minka TP, Kadane JB, Borle S and Boatwright P (2005). A useful distribution for fitting discrete data: revival of the Conway-Maxwell-Poisson distribution. Journal of the Royal Statistical Society: Series C (Applied Statistics), 54(1), 127-142. https://doi.org/10.1111/j.1467-9876.2005.00474.x",
      bibtex = paste(
        "@article{shmueli2005cmp,",
        paste0(
          "  title = {A useful distribution for fitting discrete data: ",
          "revival of the {C}onway-{M}axwell-{P}oisson distribution},"
        ),
        paste0(
          "  author = {Shmueli, Galit and Minka, Thomas P. and Kadane, Joseph ",
          "B. and Borle, Sharad and Boatwright, Peter},"
        ),
        paste0(
          "  journal = {Journal of the Royal Statistical Society: Series C ",
          "(Applied Statistics)},"
        ),
        "  volume = {54},",
        "  number = {1},",
        "  pages = {127--142},",
        "  year = {2005},",
        "  doi = {10.1111/j.1467-9876.2005.00474.x}",
        "}",
        sep = "\n"
      )
    ),
    conway_maxwell_1962 = list(
      text = paste0(
        "Conway RW and Maxwell WL (1962). A queuing model with ",
        "state-dependent service rates. Journal of Industrial Engineering, ",
        "12(2), 132-136."
      ),
      bibtex = paste(
        "@article{conway1962queue,",
        "  title = {A queuing model with state-dependent service rates},",
        "  author = {Conway, Richard W. and Maxwell, William L.},",
        "  journal = {Journal of Industrial Engineering},",
        "  volume = {12},",
        "  number = {2},",
        "  pages = {132--136},",
        "  year = {1962}",
        "}",
        sep = "\n"
      )
    ),
    neyman_type_a_1939 = list(
      text = "Neyman J (1939). On a new class of contagious distributions, applicable in entomology and bacteriology. Annals of Mathematical Statistics, 10(1), 35-57. https://doi.org/10.1214/aoms/1177732245",
      bibtex = paste(
        "@article{neyman1939contagious,",
        paste0(
          "  title = {On a new class of contagious distributions, applicable ",
          "in entomology and bacteriology},"
        ),
        "  author = {Neyman, Jerzy},",
        "  journal = {Annals of Mathematical Statistics},",
        "  volume = {10},",
        "  number = {1},",
        "  pages = {35--57},",
        "  year = {1939},",
        "  doi = {10.1214/aoms/1177732245}",
        "}",
        sep = "\n"
      )
    ),
    royle_nichols_2003 = list(
      text = "Royle JA and Nichols JD (2003). Estimating abundance from repeated presence-absence data or point counts. Ecology, 84(3), 777-790. https://doi.org/10.1890/0012-9658(2003)084[0777:EAFRPA]2.0.CO;2",
      bibtex = paste(
        "@article{royle2003abundance,",
        paste0(
          "  title = {Estimating abundance from repeated presence-absence ",
          "data or point counts},"
        ),
        "  author = {Royle, J. Andrew and Nichols, James D.},",
        "  journal = {Ecology},",
        "  volume = {84},",
        "  number = {3},",
        "  pages = {777--790},",
        "  year = {2003},",
        "  doi = {10.1890/0012-9658(2003)084[0777:EAFRPA]2.0.CO;2}",
        "}",
        sep = "\n"
      )
    ),
    royle_nmix_2004 = list(
      text = "Royle JA (2004). N-mixture models for estimating population size from spatially replicated counts. Biometrics, 60(1), 108-115. https://doi.org/10.1111/j.0006-341X.2004.00142.x",
      bibtex = paste(
        "@article{royle2004nmixture,",
        paste0(
          "  title = {{N}-mixture models for estimating population size from ",
          "spatially replicated counts},"
        ),
        "  author = {Royle, J. Andrew},",
        "  journal = {Biometrics},",
        "  volume = {60},",
        "  number = {1},",
        "  pages = {108--115},",
        "  year = {2004},",
        "  doi = {10.1111/j.0006-341X.2004.00142.x}",
        "}",
        sep = "\n"
      )
    ),
    dennis_nmix_2015 = list(
      text = "Dennis EB, Morgan BJT and Ridout MS (2015). Computational aspects of N-mixture models. Biometrics, 71(1), 237-246. https://doi.org/10.1111/biom.12246",
      bibtex = paste(
        "@article{dennis2015nmixture,",
        "  title = {Computational aspects of {N}-mixture models},",
        paste0(
          "  author = {Dennis, Emily B. and Morgan, Byron J. T. and Ridout, ",
          "Martin S.},"
        ),
        "  journal = {Biometrics},",
        "  volume = {71},",
        "  number = {1},",
        "  pages = {237--246},",
        "  year = {2015},",
        "  doi = {10.1111/biom.12246}",
        "}",
        sep = "\n"
      )
    ),
    kery_nmix_2018 = list(
      text = "Kery M (2018). Identifiability in N-mixture models: a large-scale screening test with bird data. Ecology, 99(2), 281-288. https://doi.org/10.1002/ecy.2093",
      bibtex = paste(
        "@article{kery2018identifiability,",
        paste0(
          "  title = {Identifiability in {N}-mixture models: a large-scale ",
          "screening test with bird data},"
        ),
        "  author = {K{\\'e}ry, Marc},",
        "  journal = {Ecology},",
        "  volume = {99},",
        "  number = {2},",
        "  pages = {281--288},",
        "  year = {2018},",
        "  doi = {10.1002/ecy.2093}",
        "}",
        sep = "\n"
      )
    ),
    knape_overdispersion_2018 = list(
      text = "Knape J, Arlt D, Barraquand F, Berg A, Chevalier M, Part T, Ruete A and Zmihorski M (2018). Sensitivity of binomial N-mixture models to overdispersion: the importance of assessing model fit. Methods in Ecology and Evolution, 9(10), 2102-2114. https://doi.org/10.1111/2041-210X.13062",
      bibtex = paste(
        "@article{knape2018overdispersion,",
        paste0(
          "  title = {Sensitivity of binomial {N}-mixture models to ",
          "overdispersion: the importance of assessing model fit},"
        ),
        paste0(
          "  author = {Knape, Jonas and Arlt, Debora and Barraquand, ",
          "Fr{\\'e}d{\\'e}ric and Berg, {\\AA}ke and Chevalier, Mathieu and ",
          "P{\\\"a}rt, Tomas and Ruete, Alejandro and {\\.Z}mihorski, ",
          "Micha{\\l}},"
        ),
        "  journal = {Methods in Ecology and Evolution},",
        "  volume = {9},",
        "  number = {10},",
        "  pages = {2102--2114},",
        "  year = {2018},",
        "  doi = {10.1111/2041-210X.13062}",
        "}",
        sep = "\n"
      )
    ),
    buckland_distance_2001 = list(
      text = paste0(
        "Buckland ST, Anderson DR, Burnham KP, Laake JL, Borchers DL and ",
        "Thomas L (2001). Introduction to Distance Sampling: Estimating ",
        "Abundance of Biological Populations. Oxford University Press, ",
        "Oxford."
      ),
      bibtex = paste(
        "@book{buckland2001distance,",
        paste0(
          "  title = {Introduction to Distance Sampling: Estimating ",
          "Abundance of Biological Populations},"
        ),
        paste0(
          "  author = {Buckland, Stephen T. and Anderson, David R. and ",
          "Burnham, Kenneth P. and Laake, Jeffrey L. and Borchers, ",
          "David L. and Thomas, Len},"
        ),
        "  publisher = {Oxford University Press},",
        "  address = {Oxford},",
        "  year = {2001}",
        "}",
        sep = "\n"
      )
    ),
    royle_distsamp_2004 = list(
      text = paste0(
        "Royle JA, Dawson DK and Bates S (2004). Modeling abundance ",
        "effects in distance sampling. Ecology, 85(6), 1591-1597. ",
        "https://doi.org/10.1890/03-3127"
      ),
      bibtex = paste(
        "@article{royle2004distance,",
        "  title = {Modeling abundance effects in distance sampling},",
        paste0(
          "  author = {Royle, J. Andrew and Dawson, Deanna K. and ",
          "Bates, Scott},"
        ),
        "  journal = {Ecology},",
        "  volume = {85},",
        "  number = {6},",
        "  pages = {1591--1597},",
        "  year = {2004},",
        "  doi = {10.1890/03-3127}",
        "}",
        sep = "\n"
      )
    ),
    chandler_gdistsamp_2011 = list(
      text = paste0(
        "Chandler RB, Royle JA and King DI (2011). Inference about ",
        "density and temporary emigration in unmarked populations. ",
        "Ecology, 92(7), 1429-1435. https://doi.org/10.1890/10-2433.1"
      ),
      bibtex = paste(
        "@article{chandler2011inference,",
        paste0(
          "  title = {Inference about density and temporary emigration ",
          "in unmarked populations},"
        ),
        paste0(
          "  author = {Chandler, Richard B. and Royle, J. Andrew and ",
          "King, David I.},"
        ),
        "  journal = {Ecology},",
        "  volume = {92},",
        "  number = {7},",
        "  pages = {1429--1435},",
        "  year = {2011},",
        "  doi = {10.1890/10-2433.1}",
        "}",
        sep = "\n"
      )
    ),
    mackenzie_occu_2002 = list(
      text = "MacKenzie DI, Nichols JD, Lachman GB, Droege S, Royle JA and Langtimm CA (2002). Estimating site occupancy rates when detection probabilities are less than one. Ecology, 83(8), 2248-2255. https://doi.org/10.1890/0012-9658(2002)083[2248:ESORWD]2.0.CO;2",
      bibtex = paste(
        "@article{mackenzie2002occupancy,",
        paste0(
          "  title = {Estimating site occupancy rates when detection ",
          "probabilities are less than one},"
        ),
        paste0(
          "  author = {MacKenzie, Darryl I. and Nichols, James D. and ",
          "Lachman, Gideon B. and Droege, Sam and Royle, J. Andrew and ",
          "Langtimm, Catherine A.},"
        ),
        "  journal = {Ecology},",
        "  volume = {83},",
        "  number = {8},",
        "  pages = {2248--2255},",
        "  year = {2002},",
        "  doi = {10.1890/0012-9658(2002)083[2248:ESORWD]2.0.CO;2}",
        "}",
        sep = "\n"
      )
    ),
    sassen_occugam_2026 = list(
      text = paste0(
        "Sassen JM, Amir Z, Clark N and Luskin MS (2026). OccuGAMs: ",
        "Non-linear occupancy and abundance modelling with imperfect ",
        "detection. Methods in Ecology and Evolution, 17(3), 929-946. ",
        "https://doi.org/10.1111/2041-210x.70252"
      ),
      bibtex = paste(
        "@article{sassen2026occugams,",
        paste0(
          "  title = {{OccuGAMs}: Non-linear occupancy and abundance ",
          "modelling with imperfect detection},"
        ),
        paste0(
          "  author = {Sassen, Johannes Maria and Amir, Zachary and ",
          "Clark, Nicholas and Luskin, Matthew Scott},"
        ),
        "  journal = {Methods in Ecology and Evolution},",
        "  volume = {17},",
        "  number = {3},",
        "  pages = {929--946},",
        "  year = {2026},",
        "  doi = {10.1111/2041-210x.70252}",
        "}",
        sep = "\n"
      )
    ),
    royle_dorazio_2008 = list(
      text = paste0(
        "Royle JA and Dorazio RM (2008). Hierarchical Modeling and Inference ",
        "in Ecology: The Analysis of Data from Populations, Metapopulations ",
        "and Communities. Academic Press."
      ),
      bibtex = paste(
        "@book{royle2008hierarchical,",
        paste0(
          "  title = {Hierarchical Modeling and Inference in Ecology: The ",
          "Analysis of Data from Populations, Metapopulations and ",
          "Communities},"
        ),
        "  author = {Royle, J. Andrew and Dorazio, Robert M.},",
        "  year = {2008},",
        "  publisher = {Academic Press}",
        "}",
        sep = "\n"
      )
    ),
    niku_gllvm_2019 = list(
      text = "Niku J, Brooks W, Herliansyah R, Hui FKC, Taskinen S and Warton DI (2019). Efficient estimation of generalized linear latent variable models. PLoS ONE, 14(5), e0216129. https://doi.org/10.1371/journal.pone.0216129",
      bibtex = paste(
        "@article{niku2019gllvm,",
        paste0(
          "  title = {Efficient estimation of generalized linear latent ",
          "variable models},"
        ),
        paste0(
          "  author = {Niku, Jenni and Brooks, Wesley and Herliansyah, Riki ",
          "and Hui, Francis K. C. and Taskinen, Sara and Warton, David I.},"
        ),
        "  journal = {PLoS ONE},",
        "  volume = {14},",
        "  number = {5},",
        "  pages = {e0216129},",
        "  year = {2019},",
        "  doi = {10.1371/journal.pone.0216129}",
        "}",
        sep = "\n"
      )
    ),
    harrison_dmm_2020 = list(
      text = "Harrison JG, Calder WJ, Shastry V and Buerkle CA (2020). Dirichlet-multinomial modelling outperforms alternatives for analysis of microbiome and other ecological count data. Molecular Ecology Resources, 20(2), 481-497. https://doi.org/10.1111/1755-0998.13128",
      bibtex = paste(
        "@article{harrison2020dmm,",
        paste0(
          "  title = {{D}irichlet-multinomial modelling outperforms ",
          "alternatives for analysis of microbiome and other ecological count ",
          "data},"
        ),
        paste0(
          "  author = {Harrison, Joshua G. and Calder, W. John and Shastry, ",
          "Vivaswat and Buerkle, C. Alex},"
        ),
        "  journal = {Molecular Ecology Resources},",
        "  volume = {20},",
        "  number = {2},",
        "  pages = {481--497},",
        "  year = {2020},",
        "  doi = {10.1111/1755-0998.13128}",
        "}",
        sep = "\n"
      )
    )
  )
}

# The methods text describes Student-t latent innovations. A reader
# takes an undescribed process to be Gaussian.
#' @noRd
uses_heavy_tailed_trend <- function(object) {
  df <- object$trend_metadata$df %||% Inf
  !is_gaussian_df(df)
}

# Was the fit produced by `jsdgam()`? `jsdgam()` adds the `jsdgam`
# class. Its families and trends are those of any mvgam factor model
# and do not identify it.
#' @noRd
uses_jsdgam <- function(object) {
  inherits(object, "jsdgam")
}


#' Whether the fit's Stan program threads within chains
#'
#' Returns `TRUE` when the compiled Stan code contains a `reduce_sum()`
#' call. brms emits one through `partial_log_lik_lpmf` for native
#' families. mvgam emits one through its `partial_sum_*_lpmf` wrappers
#' for closure-unit families. Either path means within-chain
#' parallelism was on. When this returns `TRUE`, `how_to_cite()` cites
#' the threading interface of brms and `extract_sampling_info()`
#' reports a thread count.
#'
#' @param object Fitted `mvgam` object
#' @return Logical scalar, `FALSE` when the fit stores no Stan code
#' @noRd
uses_threading <- function(object) {
  sc <- object$stancode
  if (is.null(sc)) return(FALSE)
  grepl("reduce_sum\\(", sc)
}


#' The initial-value specification, when a reproduction call can print it
#'
#' An initial-value specification is echoed into a reproduction call
#' only when it is a single keyword. Numeric, list and function starts
#' are not printable. The file path Stan records for them is not
#' printable either. The keyword `"random"`, Stan's default, and an
#' empty string also return `NA`.
#'
#' @param init The `init` argument of a fit, or the value Stan recorded
#'   for it
#' @return Character scalar keyword, or `NA_character_` when `init` is
#'   not printable
#' @noRd
printable_init <- function(init) {
  if (is.null(init) || length(init) != 1L || !is.character(init)) {
    return(NA_character_)
  }
  if (identical(init, "random") || !nzchar(init)) {
    return(NA_character_)
  }
  init
}

#' The sampling settings of a fit
#'
#' Takes the settings from the `stan_args` slot of the stanfit that
#' mvgam builds from rstan and cmdstanr output alike. `how_to_cite()`
#' uses chains, warmup and iter. The Implementation block of
#' `methods_md()` also uses threads, adapt_delta, max_treedepth and
#' init. A field is `NA` where the user accepted the brms or Stan
#' default. Callers print only the fields that are set.
#'
#' @param object Fitted `mvgam` object
#' @return Named list of `chains`, `warmup`, `iter`, `threads`,
#'   `adapt_delta`, `max_treedepth` and `init`, each a scalar. `NULL`
#'   for a fit drawn by any algorithm other than NUTS, or when the slot
#'   is empty.
#' @noRd
extract_sampling_info <- function(object) {
  if (!identical(object$algorithm %||% "sampling", "sampling")) {
    return(NULL)
  }
  first <- recorded_stan_args(object$fit)[[1L]]
  if (is.null(first)) return(NULL)
  ctl <- first$control
  list(
    chains        = realised_chain_count(object$fit),
    warmup        = first$warmup %||% NA_integer_,
    iter          = first$iter   %||% NA_integer_,
    # cmdstanr records the threads it was given whether or not the
    # program threads. A program threads only through `reduce_sum`.
    threads       = if (uses_threading(object)) {
      as.integer(first$num_threads %||% NA_integer_)
    } else {
      NA_integer_
    },
    adapt_delta   = as.numeric(ctl$adapt_delta %||% NA_real_),
    max_treedepth = as.integer(ctl$max_treedepth %||% NA_integer_),
    init          = printable_init(first$init)
  )
}


#' The sentences of a methods paragraph naming the model's structure
#'
#' Names the family and link of each response, then the trend and
#' whether its innovations are correlated. A model without a trend
#' takes the family sentence alone. `ZMVN()` has no dynamics: its
#' states are independent over time. A `jsdgam()` fit names its latent
#' factors, as `printed_trend_label()` labels them.
#'
#' @param object Fitted `mvgam` object or prefit
#' @return Character scalar opening with a space
#' @noRd
model_structure_text <- function(object) {
  checkmate::assert_class(object, "mvgam")
  families <- formula_families(object, object$family)
  names_of <- vapply(families, resolve_family_name, character(1L))
  links <- vapply(families, function(fam) {
    paste0(" with the ", fam$link, " link")
  }, character(1L))
  out <- if (length(families) == 1L) {
    paste0(" Observations followed the ", names_of, " family", links, ".")
  } else {
    paste0(" The responses followed the families ",
           paste0(names(families), ": ", names_of, links, collapse = "; "),
           ".")
  }
  trend <- printed_trend_label(object)
  if (identical(trend, "None")) return(out)
  if (uses_jsdgam(object)) {
    return(paste0(
      out, " Residual associations among species were modelled with ",
      trend, "."
    ))
  }
  if (identical(get_trend_type(object), "ZMVN")) {
    return(paste0(
      out, " The latent states were zero-mean multivariate normal and",
      " independent over time",
      if (trend_samples_cor(object)) ", with correlations among series",
      "."
    ))
  }
  paste0(
    out, " The latent process followed ", trend, " dynamics",
    if (trend_samples_cor(object)) " with correlated innovations", "."
  )
}

#' The sentence naming what a structured loadings prior was built from
#'
#' @param object Fitted `mvgam` object or prefit
#' @return Character scalar opening with a space, or `""` for a fit
#'   without a loadings kernel
#' @noRd
loadings_prior_text <- function(object) {
  traits <- fit_loadings_traits(object)
  if (!traits$kernel) return("")
  series <- axis_nouns(object)$series
  sources <- c(
    if (traits$features) paste0("trait features of the ", series),
    if (traits$distances) paste0("pairwise distances among the ", series)
  )
  paste0(
    " The loadings prior was matrix normal. Its correlation among the ",
    series, " was built from ", paste(sources, collapse = " and "),
    " (Heaps and Jermyn 2024)."
  )
}


#' @rdname how_to_cite.mvgam
#' @method how_to_cite mvgam
#' @export
how_to_cite.mvgam <- function(object, ...) {
  checkmate::assert_class(object, "mvgam")
  rlang::check_dots_empty()
  db <- reference_db()

  # Always-cited references: mvgam itself plus its essential
  # upstream stack.
  refs <- c("clark_dgam", "burkner_brms", "wood_gam")
  methods_text <- paste0(
    "We used the R package mvgam (version ",
    utils::packageVersion("mvgam"),
    "; Clark & Wells, 2023) to construct, fit and interrogate the model.",
    " mvgam fits Bayesian state-space models that combine flexible",
    " predictor effects in both the process and observation components,",
    " using functionality from the brms (Burkner 2017) and",
    " mgcv (Wood 2017) packages.",
    model_structure_text(object)
  )

  # A prefit records its trend type in its metadata alone.
  # `get_trend_type()` checks the fitted slot and the metadata.
  trend_model <- get_trend_type(object)

  # Every response's family is cited. A multivariate model can pair a
  # tweedie response with a poisson one. The `family` argument then
  # names neither. `nmix()` gives each of its variants its own name.
  # The Poisson-binomial rule matches "nmix" alone.
  families <- formula_families(object, object$family)
  family_names <- vapply(families, resolve_family_name, character(1L))
  any_family <- function(test) any(vapply(families, test, logical(1L)))

  # Detection table: each rule pairs a TRUE/FALSE predicate
  # with the methods text it appends and the reference keys it
  # adds. Keeping all conditional citations in one structure
  # avoids scattering append() calls across the function and
  # makes new citations a one-line addition.
  identification <- fit_factor_identification(object)
  fixed_Z <- object$trend_metadata$fixed_Z
  spec <- first_trend_spec(object)
  pool_text <- if (is.null(spec)) "" else pooling_cite_text(spec)
  loadings_text <- loadings_prior_text(object)
  trait_slopes <- object$jsdgam_args$trait_slopes
  trait_slopes_smooth <- !is.null(trait_slopes) && any(
    formula_term_kinds(
      obs_arm_main_formula(object$jsdgam_args$formula)
    )$kinds %in% c("smooth", "gp")
  )
  rules <- list(
    list(
      detect = grepl("^VAR", trend_model),
      text = paste0(
        " To encourage stability and prevent forecast variance from ",
        "increasing indefinitely, we enforced stationarity of the Vector ",
        "Autoregressive process following Heaps (2023) and Clark et al. ",
        "(2025)."
      ),
      refs = c("heaps_var", "clark_multispecies")
    ),
    list(
      detect = "alpha_cor_trend" %in% object$prior$class,
      text = paste0(
        " The innovation correlation of each group was a weighted mix of a ",
        "shared population correlation and a deviation for that group. The ",
        "weight was estimated with the other parameters (Savage 2016)."
      ),
      refs = "savage_hvar"
    ),
    list(
      detect = grepl("^VAR", trend_model) &&
        !is.null(object$standata$N_groups_trend),
      text = paste0(
        " The unconstrained coefficient matrices of the groups shared an ",
        "exchangeable prior with estimated means and precisions before the ",
        "stationarity transform (Heaps 2023)."
      ),
      refs = "heaps_var"
    ),
    list(
      detect = gp_forms(object$standata)[["approximate"]],
      text = paste0(
        " Gaussian Process functional effects were estimated using the ",
        "low-rank Hilbert-space approximation of Riutort-Mayol et al. (2023)."
      ),
      refs = "riutort_gp"
    ),
    list(
      detect = gp_forms(object$standata)[["exact"]],
      text = paste0(
        " Exact Gaussian Process functional effects were estimated through ",
        "their full covariance kernels (Rasmussen and Williams 2006)."
      ),
      refs = "rasmussen_gp"
    ),
    list(
      detect = identical(trend_model, "LLT"),
      text = paste0(
        " The latent level followed a local linear trend with a time-varying ",
        "slope (Harvey 1989)."
      ),
      refs = "harvey_llt"
    ),
    list(
      detect = !is.null(first_trend_spec(object)$season),
      text = paste0(
        " A stochastic season added trigonometric harmonics to the level, ",
        "each a pair of states rotating at its frequency (Harvey 1989; De ",
        "Livera et al. 2011)."
      ),
      refs = c("harvey_llt", "delivera_trig")
    ),
    list(
      detect = isTRUE(first_trend_spec(object)$damped),
      text = " The slope was damped toward zero (Gardner and McKenzie 1985).",
      refs = "gardner_damped"
    ),
    list(
      detect = grepl("^PW", trend_model),
      text = paste0(
        " Piecewise dynamic trends were parameterised following Taylor and ",
        "Letham (2018)."
      ),
      refs = "taylor_pw"
    ),
    list(
      detect = identical(identification, "rotation"),
      text = paste0(
        " Latent-factor loadings were sampled unconstrained and identified ",
        "post-hoc via thin QR decomposition following Heaps and Jermyn (2024)."
      ),
      refs = "heaps_jermyn"
    ),
    list(
      detect = identical(identification, "relabel"),
      text = paste0(
        " Each latent factor took its own autoregressive or moving-average ",
        "coefficients, which leaves the factors identified up to their order ",
        "and signs. The factors of every posterior draw were reordered and ",
        "reflected after sampling to agree with a reference (Papastamoulis ",
        "and Ntzoufras 2022)."
      ),
      refs = "papastamoulis_factor"
    ),
    list(
      # Every entry of the `trend_map` is fixed and `Z` is data.
      detect = !is.null(fixed_Z) && !anyNA(fixed_Z),
      text = paste0(
        " Latent-factor loadings were fixed at the user-supplied `trend_map`, ",
        "preserving the encoded series-to-trend sharing structure exactly."
      ),
      refs = character(0)
    ),
    list(
      detect = anyNA(fixed_Z),
      text = paste0(
        " The user-supplied `trend_map` fixed some latent-factor loadings. ",
        "The remaining loadings were sampled."
      ),
      refs = character(0)
    ),
    list(
      detect = uses_jsdgam(object),
      text = paste0(
        " The joint species distribution model layered the",
        " latent-factor covariance directly on the species axis,",
        " following the general framework of Warton et al.",
        " (2015) and the structured implementations of",
        " Ovaskainen et al. (2017) and Tikhonov et al. (2020).",
        " The ordination and residual-correlation post-fit",
        " summaries follow the conventions of Hui (2016)."
      ),
      refs = c(
        "warton_jsdm",
        "ovaskainen_hmsc_2017",
        "tikhonov_hmsc_2020",
        "hui_boral"
      )
    ),
    list(
      detect = !is.null(trait_slopes),
      text = paste0(
        " Each species' intercept and covariate effects were regressed",
        " on its traits, with correlated species-level deviations, the",
        " fourth-corner model of Ovaskainen et al. (2017)."
      ),
      refs = "ovaskainen_hmsc_2017"
    ),
    list(
      detect = !is.null(trait_slopes) && trait_slopes_smooth,
      text = paste0(
        " Each smooth effect took a shared curve, a curve scaled by each",
        " trait and a curve per species penalised towards a flat line",
        " (Pedersen et al. 2019)."
      ),
      refs = "pedersen_hgam"
    ),
    list(
      detect = !is.null(detect_factor_n_lv(object)) && nzchar(loadings_text),
      text = loadings_text,
      refs = "heaps_jermyn"
    ),
    list(
      detect = !is.null(detect_factor_n_lv(object)) &&
               fit_loadings_traits(object)$mgp,
      text = paste0(
        " Column shrinkage on the factor variances used the multiplicative ",
        "gamma process of Bhattacharya and Dunson (2011)."
      ),
      refs = "bhattacharya_mgp"
    ),
    list(
      detect = "tweedie" %in% family_names,
      text = paste0(
        " Observations were modelled with the Tweedie compound",
        " Poisson-gamma family (Jorgensen 1987), with the",
        " log-density evaluated via the truncated Poisson-gamma",
        " series of Dunn and Smyth (2005)."
      ),
      refs = c("jorgensen_tweedie", "dunn_smyth_tweedie")
    ),
    list(
      detect = nzchar(pool_text),
      text = pool_text,
      refs = if (grepl("Papaspiliopoulos", pool_text, fixed = TRUE)) {
        "papaspiliopoulos_centring"
      }
    ),
    list(
      detect = isTRUE(object$trend_metadata$centred),
      text = paste0(
        " The latent states were sampled in centred form, each with its",
        " series' trend predictor and observation intercept",
        " (Papaspiliopoulos et al. 2007). The innovations were recovered",
        " from the states. The parameterisation leaves the model",
        " unchanged."
      ),
      refs = "papaspiliopoulos_centring"
    ),
    list(
      detect = uses_heavy_tailed_trend(object),
      text = paste0(
        " Innovations of the latent process followed a multivariate",
        " Student-t distribution. Its tails absorb an occasional large",
        " shock, which leaves the process variance of the rest of the",
        " series unchanged (Durbin and Koopman 2012). The innovation",
        " scale is shared across series at each time point: large",
        " innovations tend to occur together, while each series keeps",
        " the direction and magnitude of its own shock."
      ),
      refs = "durbin_koopman_ssm"
    ),
    list(
      detect = "beta_nb" %in% family_names,
      text = paste0(
        " Counts were modelled with the beta negative binomial",
        " family (Irwin 1968), which mixes the negative binomial",
        " success probability over a beta distribution. Its tail",
        " decays as a power law."
      ),
      refs = "irwin_waring"
    ),
    list(
      detect = "com_binomial" %in% family_names,
      text = paste0(
        " Bounded counts were modelled with the",
        " Conway-Maxwell-Binomial family (Shmueli et al. 2005;",
        " Conway and Maxwell 1962), extending the binomial with",
        " a dispersion exponent that admits both under- and",
        " super-dispersed mass on a fixed trials grid."
      ),
      refs = c("shmueli_cmb", "conway_maxwell_1962")
    ),
    list(
      detect = "nmix" %in% family_names,
      text = paste0(
        " Counts were modelled with the Poisson-binomial",
        " N-mixture family (Royle 2004), with the latent",
        " abundance marginalised analytically over a truncated",
        " support per closure unit using the log-sum-exp form",
        " of Dennis et al. (2015). Identifiability of detection",
        " and abundance under the visit structure was assessed",
        " following Kery (2018). Sensitivity to abundance",
        " over-dispersion was considered after Knape et al.",
        " (2018)."
      ),
      refs = c(
        "royle_nmix_2004",
        "dennis_nmix_2015",
        "kery_nmix_2018",
        "knape_overdispersion_2018"
      )
    ),
    list(
      detect = "nmix_royle_nichols" %in% family_names,
      text = paste0(
        " Binary detection / non-detection histories were modelled",
        " with the Royle-Nichols N-mixture family",
        " (Royle and Nichols 2003), where the per-visit detection",
        " probability `1 - (1 - r)^N` marginalises a per-",
        " individual detection `r` over latent abundance",
        " `N ~ Poisson(lambda)`. The marginalisation uses the",
        " log-sum-exp form of Dennis et al. (2015) over a",
        " truncated per-unit support. Identifiability under the",
        " visit structure was assessed following Kery (2018)."
      ),
      refs = c(
        "royle_nichols_2003",
        "dennis_nmix_2015",
        "kery_nmix_2018"
      )
    ),
    list(
      detect = "nmix_poisson_poisson" %in% family_names,
      text = paste0(
        " Encounter counts were modelled with the Poisson-Poisson",
        " N-mixture family, where per-visit counts `y ~ Poisson(N * p)`",
        " marginalise the per-individual encounter rate `p` over a",
        " latent abundance `N ~ Poisson(lambda)`. The compound",
        " marginal is the Neyman Type A distribution (Neyman 1939),",
        " over-dispersed relative to Poisson. The marginalisation",
        " uses the log-sum-exp form of Dennis et al. (2015) over a",
        " truncated per-unit support. Separate identification of",
        " `lambda` and `p` requires either a covariate on one of",
        " the formulae or an informative prior on at least one",
        " intercept (Kery 2018)."
      ),
      refs = c(
        "neyman_type_a_1939",
        "dennis_nmix_2015",
        "kery_nmix_2018"
      )
    ),
    list(
      detect = "occ" %in% family_names,
      text = paste0(
        " Detection / non-detection histories were modelled with",
        " the Bernoulli-binomial occupancy family",
        " (MacKenzie et al. 2002), with the latent occupancy state",
        " marginalised analytically per closure unit via",
        " log-sum-exp under the hierarchical framing of Royle and",
        " Dorazio (2008)."
      ),
      refs = c(
        "mackenzie_occu_2002",
        "royle_dorazio_2008"
      )
    ),
    list(
      detect = "distsamp" %in% family_names,
      text = paste0(
        " Counts by distance band were modelled with hierarchical",
        " distance sampling (Royle et al. 2004). A detection function",
        " of distance (Buckland et al. 2001) gave the probability of",
        " recording an individual in each band. The latent abundance",
        " of each closure unit was marginalised analytically."
      ),
      refs = c("royle_distsamp_2004", "buckland_distance_2001")
    ),
    list(
      detect = any_family(function(f) isTRUE(distsamp_design(f)$availability)),
      text = paste0(
        " Repeated surveys of each unit separated the probability",
        " that an individual was available for detection from its",
        " abundance (Chandler et al. 2011)."
      ),
      refs = "chandler_gdistsamp_2011"
    ),
    list(
      detect = any_family(is_closure_unit_family) &&
        length(mvgam_smooth_terms(object)) > 0L,
      text = paste0(
        " Non-linear effects in the imperfect-detection model were",
        " estimated with penalised smooths (Sassen et al. 2026)."
      ),
      refs = "sassen_occugam_2026"
    ),
    list(
      detect = any_family(is_multi_season_family),
      text = paste0(
        " Each site was assumed closed to change within a season.",
        " Every site and season formed its own closure unit, which",
        " let the latent state of a site change between seasons."
      ),
      refs = character(0)
    ),
    list(
      detect = any_family(is_simplex_response_family),
      text = paste0(
        " The multi-category response (proportions, counts or",
        " single-category outcomes across K mutually exclusive",
        " categories) was modelled with a softmax-link",
        " observation likelihood following the Dirichlet-multinomial",
        " framing of Harrison et al. (2020); the per-category",
        " linear predictors share the factor-loading structure of",
        " the generalised linear latent variable model (Niku et al.",
        " 2019) extended to joint species distribution modelling",
        " by Tikhonov et al. (2020). Mode-1 unidentified column",
        " shifts on the loadings matrix are removed with Stan's",
        " sum_to_zero_vector parameterisation. The per-site",
        " mode-2 shift is removed by subtracting the reference",
        " category from the per-site linear predictor inside the",
        " custom log-density."
      ),
      refs = c(
        "harrison_dmm_2020",
        "niku_gllvm_2019",
        "tikhonov_hmsc_2020"
      )
    ),
    list(
      detect = any_family(family_has_component_scale),
      text = paste0(
        " The multivariate continuous response was modelled with",
        " a conditional generalised linear latent variable",
        " parameterisation (Niku et al. 2019) in which",
        " per-category linear predictors share a low-rank factor",
        " loading; the resulting marginal residual covariance",
        " `Z Z' + diag(Psi^2)` (Gaussian) or",
        " `Z Z' + diag(Psi^2 * nu / (nu - 2))` (Student-t with",
        " hard floor at nu > 2) follows the joint species",
        " distribution framing of Tikhonov et al. (2020)."
      ),
      refs = c(
        "niku_gllvm_2019",
        "tikhonov_hmsc_2020"
      )
    ),
    list(
      detect = uses_threading(object),
      text = paste0(
        " Each chain evaluated the likelihood in parallel with",
        " Stan's `reduce_sum`, through the threading interface of",
        " brms (Burkner 2017)."
      ),
      refs = "burkner_brms"
    )
  )

  for (rule in rules) {
    if (isTRUE(rule$detect)) {
      methods_text <- paste0(methods_text, rule$text)
      refs <- c(refs, rule$refs)
    }
  }

  # Stan backend + algorithm.
  refs <- c(refs, "stan")
  backend <- object$backend
  checkmate::assert_choice(backend, backend_choices(),
                           .var.name = "object$backend")
  stan_text <- " The mvgam-constructed model and data were passed to Stan"
  if (backend == "cmdstanr") {
    stan_text <- paste0(
      stan_text,
      " (Carpenter et al. 2017) via the cmdstanr interface",
      " (Gabry et al. 2024)."
    )
    refs <- c(refs, "cmdstanr")
  } else {
    stan_text <- paste0(
      stan_text,
      " (Carpenter et al. 2017) via the rstan interface",
      " (Stan Development Team 2024)."
    )
    refs <- c(refs, "rstan")
  }

  algorithm <- object$algorithm
  checkmate::assert_choice(algorithm, c(algorithm_choices(), "none"),
                           .var.name = "object$algorithm")
  info <- extract_sampling_info(object)
  if (algorithm == "sampling") {
    if (!is.null(info)) {
      stan_text <- paste0(
        stan_text,
        " We ran ", info$chains,
        " Hamiltonian Monte Carlo chains for ", info$warmup,
        " warmup iterations and ", info$iter - info$warmup,
        " sampling iterations."
      )
    } else {
      stan_text <- paste0(
        stan_text,
        " We ran Hamiltonian Monte Carlo for joint posterior estimation."
      )
    }
    stan_text <- paste0(
      stan_text,
      " Rank-normalised split Rhat and effective sample sizes",
      " (Vehtari et al. 2021) were used to monitor convergence."
    )
    refs <- c(refs, "vehtari_rhat")
  } else if (algorithm %in% c("meanfield", "fullrank")) {
    stan_text <- paste0(
      stan_text,
      " We used Stan's Automatic Differentiation Variational Inference",
      " (Kucukelbir et al. 2017), specifically the ", algorithm,
      " algorithm, to draw samples from the approximate joint posterior."
    )
    refs <- c(refs, "kucukelbir_advi")
  } else if (algorithm == "laplace") {
    stan_text <- paste0(
      stan_text,
      " We used Stan's Laplace approximation algorithm to draw",
      " samples from the approximate joint posterior."
    )
  } else if (algorithm == "pathfinder") {
    stan_text <- paste0(
      stan_text,
      " We used Stan's Pathfinder variational approximation",
      " (Zhang et al. 2022) to draw samples from the approximate posterior."
    )
    refs <- c(refs, "zhang_pathfinder")
  }

  methods_text <- paste0(methods_text, stan_text)

  refs <- unique(refs)
  other_keys <- setdiff(c(
    "arel_bundock_marginaleffects", "gabry_workflow",
    "vehtari_loo", "burkner_lfo"
  ), refs)
  entries <- function(keys, field) {
    stats::setNames(lapply(keys, function(k) db[[k]][[field]]), keys)
  }

  # `bibtex` holds the cited entries first. `bibtex(other = FALSE)`
  # keeps the first `length(citations)` of them.
  structure(
    list(
      methods_text = methods_text,
      citations = unname(entries(refs, "text")),
      other_citations = unname(entries(other_keys, "text")),
      bibtex = c(entries(refs, "bibtex"), entries(other_keys, "bibtex"))
    ),
    class = "how_to_cite"
  )
}


#' The BibTeX entries of a `how_to_cite` object
#'
#' Joins the BibTeX entries of [how_to_cite()] into one string. It is
#' printed, or written to `file`.
#'
#' @param x A `how_to_cite` object.
#' @param file Optional path of a `.bib` file to write the entries to
#'   in place of printing them.
#' @param other Logical. `TRUE` (the default) includes the related
#'   references. `FALSE` keeps the references the methods text cites.
#' @param ... Unused. Anything passed here is refused.
#'
#' @return The string of entries separated by blank lines, invisibly.
#' @seealso [how_to_cite()] builds the object, with an example of both.
#'   [methods_md()] writes the model's equations.
#' @family posterior summaries
#' @export
bibtex <- function(x, ...) {
  UseMethod("bibtex", x)
}


#' @rdname bibtex
#' @export
bibtex.how_to_cite <- function(x, file = NULL, other = TRUE, ...) {
  rlang::check_dots_empty()
  checkmate::assert_string(file, null.ok = TRUE)
  checkmate::assert_flag(other)
  entries <- if (other) x$bibtex else x$bibtex[seq_along(x$citations)]
  out <- paste(unlist(entries), collapse = "\n\n")
  if (!is.null(file)) {
    writeLines(out, file)
    return(invisible(out))
  }
  cat(out, "\n", sep = "")
  invisible(out)
}


#' @export
print.how_to_cite <- function(x, ...) {
  cat("Methods text skeleton\n")
  cat(insight::format_message(x$methods_text))
  cat("\n\n")

  print_sorted <- function(citations, header) {
    if (length(citations) == 0L) return(invisible(NULL))
    cat(header, "\n", sep = "")
    refs <- vapply(citations, identity, character(1L))
    for (ref in refs[order(refs)]) {
      cat(insight::format_message(ref))
      cat("\n")
    }
  }
  print_sorted(x$citations, "Primary references")
  cat("\n")
  print_sorted(x$other_citations, "Other useful references")

  cat("\nUse `bibtex(x)` for a BibTeX block ready for your .bib file.\n")
  invisible(x)
}
