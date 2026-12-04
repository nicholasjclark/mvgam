#' Package attachment hook
#'
#' Called when mvgam is loaded via library() or require()
#' @param libname Library name
#' @param pkgname Package name
#' @noRd
.onAttach <- function(libname, pkgname) {
  # marginaleffects refuses a model class it does not list unless this
  # option names it
  options("marginaleffects_model_classes" = "mvgam")
  packageStartupMessage(insight::format_message(paste0(
    "Loading 'mvgam' (version ", utils::packageVersion("mvgam"), "). ",
    "Useful instructions can be found by typing help('mvgam'). ",
    "A more detailed introduction to the package is available through ",
    "vignette('mvgam_overview')."
  )))
}

#' Package loading hook
#'
#' Called when mvgam namespace is loaded
#' @param libname Library name
#' @param pkgname Package name
#' @noRd
.onLoad <- function(libname, pkgname) {
  # Register the core trend types
  ensure_registry_initialized()
  register_brms_methods()
  invisible()
}

#' Register methods on brms generics that not every supported brms has
#'
#' A static import of a generic that brms 2.22.0 lacks (`inits()`)
#' stops mvgam loading. Each method is registered when the installed
#' brms exports its generic.
#' @param generics Names of brms generics with an `mvgam` method.
#' @return `NULL`, invisibly.
#' @noRd
register_brms_methods <- function(generics = "inits") {
  checkmate::assert_character(generics, any.missing = FALSE)
  available <- intersect(generics, getNamespaceExports("brms"))
  ns <- asNamespace("mvgam")
  for (generic in available) {
    registerS3method(
      generic, "mvgam", get(paste0(generic, ".mvgam"), envir = ns),
      envir = asNamespace("brms")
    )
  }
  invisible()
}
