#' Verifier si une mise a jour est disponible sur GitHub
#'
#' Compare la version locale installee du package statexplore avec la derniere
#' version publiee dans le fichier DESCRIPTION du depot GitHub.
#' @return Liste invisible contenant version_locale, version_distante et a_jour.
#' @examples
#' verifier_mise_a_jour()
#' @export
verifier_mise_a_jour <- function() {
  v_loc <- as.character(utils::packageVersion("statexplore"))
  url_desc <- "https://https://githubusercontent.com/hwabalygie-ops/statexplore/master/DESCRIPTION"
  lignes <- tryCatch(readLines(url_desc, warn = FALSE), error = function(e) NULL)
  if (is.null(lignes)) {
    message("Impossible de contacter GitHub. Version locale actuelle : ", v_loc)
    return(invisible(list(version_locale = v_loc, version_distante = NA, a_jour = NA)))
  }
  ligne_v <- grep("^Version:", lignes, value = TRUE)[1]
  v_dist <- trimws(sub("^Version:", "", ligne_v))
  est_a_jour <- utils::compareVersion(v_loc, v_dist) >= 0
  if (est_a_jour) {
    message("Le package 'statexplore' est a jour (version ", v_loc, ").")
  } else {
    message("Mise a jour disponible pour 'statexplore' : ", v_loc, " -> ", v_dist,
            ". Installez-la avec : remotes::install_github('hwabalygie-ops/statexplore')")
  }
  invisible(list(version_locale = v_loc, version_distante = v_dist, a_jour = est_a_jour))
}
