#' Resumes descriptifs des variables numeriques
#'
#' @param donnees Un data.frame.
#' @param na.rm Ignorer les NA (defaut : TRUE).
#' @param decimales Decimales (defaut : 2).
#' @return Un data.frame descriptif.
#' @examples
#' resume_descriptif(donnees_exemple())
#' @export
resume_descriptif <- function(donnees, na.rm = TRUE, decimales = 2) {
  if (!is.data.frame(donnees)) stop("donnees doit etre un data.frame.")
  cols <- names(donnees)[vapply(donnees, is.numeric, logical(1))]
  if (length(cols) == 0) stop("Aucune variable numerique.")
  res <- lapply(cols, function(v) {
    x <- donnees[[v]]; x_clean <- if (na.rm) x[!is.na(x)] else x
    tab <- table(x_clean); mod <- if (length(tab) > 0) as.numeric(names(tab)[which.max(tab)]) else NA_real_
    moy <- mean(x, na.rm = na.rm); et <- stats::sd(x, na.rm = na.rm)
    q <- stats::quantile(x, c(0.25, 0.75), na.rm = na.rm, names = FALSE)
    data.frame(
      variable = v, moyenne = round(moy, decimales), mediane = round(stats::median(x, na.rm = na.rm), decimales),
      mode = round(mod, decimales), ecart_type = round(et, decimales), variance = round(stats::var(x, na.rm = na.rm), decimales),
      etendue = round(diff(range(x, na.rm = na.rm)), decimales), q1 = round(q[1], decimales), q3 = round(q[2], decimales),
      iqr = round(stats::IQR(x, na.rm = na.rm), decimales), cv = round((et / abs(moy)) * 100, decimales),
      asymetrie = round(e1071::skewness(x, na.rm = na.rm), decimales), aplatissement = round(e1071::kurtosis(x, na.rm = na.rm), decimales),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, res)
}
