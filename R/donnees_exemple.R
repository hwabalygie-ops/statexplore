#' Jeu de donnees fictif imparfait pour tester statexplore
#'
#' Genere un tableau contenant volontairement des anomalies.
#' @param n Nombre de lignes souhaite (defaut : 150).
#' @param graine Graine aleatoire (defaut : 123).
#' @return Un data.frame imparfait.
#' @examples
#' dim(donnees_exemple())
#' @export
donnees_exemple <- function(n = 150, graine = 123) {
  if (!is.numeric(n) || length(n) != 1 || n < 10) stop("n doit etre >= 10.")
  set.seed(graine)
  groupe <- sample(c("Temoins", "Cas"), n, replace = TRUE, prob = c(0.6, 0.4))
  age <- round(stats::rnorm(n, 40, 12))
  score <- round(stats::rnorm(n, 50, 10), 1)
  score_bis <- round(score * 1.8 + stats::rnorm(n, 5, 2), 1)
  age[1] <- 250
  revenu <- round(stats::rlnorm(n, 6, 0.5))
  revenu[sample(seq_len(n), ceiling(0.25 * n))] <- NA
  categorie <- sample(c("A", "B", "Rare"), n, replace = TRUE, prob = c(0.55, 0.43, 0.02))
  df <- data.frame(
    groupe = groupe, `Age du patient` = age, `Revenu mensuel` = revenu,
    score = score, score_bis = score_bis, categorie = categorie,
    colonne_constante = rep("Identique", n), check.names = FALSE, stringsAsFactors = FALSE
  )
  df <- rbind(df, df[1:3, , drop = FALSE])
  rownames(df) <- NULL
  df
}
