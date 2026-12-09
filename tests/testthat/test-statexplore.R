test_that("Pipeline complet statexplore fonctionne", {
  d <- donnees_exemple(n = 80, graine = 42)
  expect_equal(nrow(d), 83)
  res <- explorer(d, variable_groupe = "groupe")
  expect_s3_class(res, "explorer_resultat")
  expect_equal(res$qualite$nb_doublons, 3)
  expect_true(250 %in% res$distribution$aberrantes$age_du_patient$tukey_valeurs)
  expect_error(explorer(data.frame()))
})
