#' Diagnostic de normalite, valeurs aberrantes et correlations
#'
#' @param donnees Un data.frame.
#' @param alpha Seuil alpha (defaut : 0.05).
#' @param methode_cor Methode de correlation (pearson, spearman, kendall).
#' @param seuil_cor Seuil de colinearite (defaut : 0.8).
#' @return Une liste de diagnostics.
#' @examples
#' diagnostic_distribution(donnees_exemple())$normalite
#' @export
diagnostic_distribution <- function(donnees, alpha = 0.05, methode_cor = c("pearson", "spearman", "kendall"), seuil_cor = 0.8) {
  if (!is.data.frame(donnees)) stop("donnees doit etre un data.frame.")
  methode_cor <- match.arg(methode_cor)
  cols <- names(donnees)[vapply(donnees, is.numeric, logical(1))]
  norm <- do.call(rbind, lapply(cols, function(v) {
    x <- donnees[[v]][!is.na(donnees[[v]])]
    p <- if (length(x) >= 3 && length(x) <= 5000 && stats::sd(x) > 0) stats::shapiro.test(x)$p.value else NA_real_
    data.frame(variable = v, p_value = round(p, 4), normale = !is.na(p) & p > alpha, stringsAsFactors = FALSE)
  }))
  aber <- lapply(cols, function(v) {
    x <- donnees[[v]]; tk <- grDevices::boxplot.stats(x)$out; z <- as.numeric(scale(x))
    list(tukey_valeurs = tk, tukey_pos = which(x %in% tk), z_pos = which(!is.na(z) & abs(z) > 3))
  }); names(aber) <- cols
  mc <- if (length(cols) >= 2) stats::cor(donnees[, cols, drop = FALSE], use = "pairwise.complete.obs", method = methode_cor) else NULL
  paires <- data.frame(v1 = character(), v2 = character(), cor = numeric())
  if (!is.null(mc)) {
    idx <- which(upper.tri(mc) & abs(mc) >= seuil_cor, arr.ind = TRUE)
    if (nrow(idx) > 0) paires <- data.frame(v1 = rownames(mc)[idx[,1]], v2 = colnames(mc)[idx[,2]], cor = round(mc[idx], 3))
  }
  list(normalite = norm, aberrantes = aber, correlations = mc, paires_colineaires = paires)
}
