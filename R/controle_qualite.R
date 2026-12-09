#' Controle qualite d'un jeu de donnees
#'
#' @param donnees Un data.frame.
#' @param seuil_na Seuil de valeurs manquantes (defaut : 0.20).
#' @param seuil_rare Seuil de modalite rare (defaut : 0.05).
#' @return Une liste avec rapport_anomalies, nb_doublons, na_par_variable et na_par_ligne.
#' @examples
#' controle_qualite(donnees_exemple())$rapport_anomalies
#' @export
controle_qualite <- function(donnees, seuil_na = 0.20, seuil_rare = 0.05) {
  if (!is.data.frame(donnees)) stop("donnees doit etre un data.frame.")
  anomalies <- list()
  add_anom <- function(var, prob, val, dec) {
    anomalies[[length(anomalies) + 1]] <<- data.frame(
      variable = var, probleme = prob, valeur = as.character(val),
      decision_proposee = dec, stringsAsFactors = FALSE
    )
  }
  nb_doublons <- sum(duplicated(donnees))
  if (nb_doublons > 0) add_anom("Base", "Doublons", nb_doublons, "Supprimer doublons")
  na_var <- colMeans(is.na(donnees)); na_lig <- rowMeans(is.na(donnees))
  for (v in names(na_var)) {
    if (!is.na(na_var[v]) && na_var[v] > seuil_na) add_anom(v, "NA > seuil", round(na_var[v], 2), "Imputer ou exclure")
  }
  if (sum(na_lig > seuil_na) > 0) add_anom("Lignes", "NA ligne > seuil", sum(na_lig > seuil_na), "Verifier lignes")
  for (v in names(donnees)) {
    x <- donnees[[v]]; u <- unique(x[!is.na(x)])
    if (length(u) <= 1) {
      add_anom(v, "Constante", length(u), "Retirer variable")
    } else if (is.character(x) || is.factor(x)) {
      p <- prop.table(table(x)); r <- names(p)[p < seuil_rare]
      if (length(r) > 0) add_anom(v, "Modalite rare", paste(r, collapse = ","), "Regrouper")
    }
  }
  rap <- if (length(anomalies) > 0) do.call(rbind, anomalies) else {
    data.frame(variable = character(), probleme = character(), valeur = character(), decision_proposee = character())
  }
  list(rapport_anomalies = rap, nb_doublons = nb_doublons, na_par_variable = na_var, na_par_ligne = na_lig)
}
