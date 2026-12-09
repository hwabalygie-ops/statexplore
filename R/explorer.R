#' Exploration complete d'un jeu de donnees
#'
#' @param donnees Un data.frame.
#' @param variable_groupe Nom de la colonne de groupe (optionnel).
#' @param alpha Seuil alpha (defaut : 0.05).
#' @param seuil_na Seuil de NA (defaut : 0.20).
#' @param decimales Nombre de decimales (defaut : 2).
#' @param graine Graine aleatoire (defaut : 123).
#' @return Un objet de classe explorer_resultat.
#' @examples
#' names(explorer(donnees_exemple(), "groupe"))
#' @export
explorer <- function(donnees, variable_groupe = NULL, alpha = 0.05, seuil_na = 0.20, decimales = 2, graine = 123) {
  if (!is.data.frame(donnees) || nrow(donnees) == 0) stop("donnees doit etre un data.frame non vide.")
  set.seed(graine)
  ap <- apercu_donnees(donnees, TRUE); df <- ap$donnees
  cq <- controle_qualite(df, seuil_na = seuil_na)
  desc <- resume_descriptif(df, TRUE, decimales)
  dist <- diagnostic_distribution(df, alpha = alpha)
  cats <- names(df)[vapply(df, function(x) is.character(x) || is.factor(x), logical(1))]
  freqs <- lapply(cats, function(v) as.data.frame(table(df[[v]], useNA = "ifany"))); names(freqs) <- cats
  eq <- NULL
  if (!is.null(variable_groupe)) {
    gc <- janitor::make_clean_names(variable_groupe)
    if (!gc %in% names(df)) stop("Variable de groupe introuvable.")
    eq <- table(df[[gc]])
    if (any(eq < 10)) warning("Groupe de faible effectif detecte.")
  }
  res <- list(apercu = ap, qualite = cq, descriptif = desc, distribution = dist, frequences = freqs, equilibre_groupes = eq)
  class(res) <- "explorer_resultat"
  res
}
