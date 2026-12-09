#' Apercu structurel et harmonisation des noms
#'
#' @param donnees Un data.frame.
#' @param nettoyer_noms Nettoyer les noms en snake_case (defaut : TRUE).
#' @return Une liste avec dimensions, types et donnees.
#' @examples
#' apercu_donnees(donnees_exemple())$dimensions
#' @export
apercu_donnees <- function(donnees, nettoyer_noms = TRUE) {
  if (!is.data.frame(donnees)) stop("donnees doit etre un data.frame.")
  if (nettoyer_noms) donnees <- janitor::clean_names(donnees)
  dims <- dim(donnees); names(dims) <- c("lignes", "colonnes")
  types <- vapply(donnees, function(x) class(x)[1], character(1))
  list(dimensions = dims, types = types, donnees = donnees)
}
