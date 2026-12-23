testthat::test_that("Résolution nom fonction", {
  résoluPoint <- résoudreNomFonction("profil.ajouterNoms")
  testthat::expect_equal(résoluPoint, c("profil", "ajouterNoms"))

  résoluListe <- résoudreNomFonction(c("profil", "ajouterNoms"))
  testthat::expect_equal(résoluListe, c("profil", "ajouterNoms"))
})

testthat::test_that("Auto-détection type action", {
  résolu <- résoudreTypeFonction("obtIdCompte")
  testthat::expect_equal(résolu, "action")
})

testthat::test_that("Auto-détection type suivi", {
  résolu <- résoudreTypeFonction("profil.suivreCourriel")
  testthat::expect_equal(résolu, "suivi")
})

testthat::test_that("Auto-détection type recherche", {
  résolu <- résoudreTypeFonction("bds.recherche.selonNom")
  testthat::expect_equal(résolu, "recherche")
})

testthat::test_that("Conversion données tableau - une valeur vide", {
  données <- jsonlite::fromJSON(
    "[{\"col1\":123},{\"col2\":\"abc\",\"col1\":456}]",
    simplifyDataFrame = FALSE, simplifyVector = FALSE,
  )
  td <- donnéesTableauÀTrame(données)
  testthat::expect_equal(td, tibble::tibble(col1=c(123, 456), col2=c(NA, "abc")))
})

testthat::test_that("Conversion données tableau - données vides", {
  données <- jsonlite::fromJSON(
    "[]",
    simplifyDataFrame = FALSE, simplifyVector = FALSE,
  )
  td <- donnéesTableauÀTrame(données)
  testthat::expect_equal(td, tibble::tibble())
})

testthat::test_that("Conversion données nuées - toutes valeurs présentes", {
  auteur <- "/nébuleuse/compte/orbitdb/zdpuArq6apEDK91qULwvSNLx4jGpPNaaCx4F5sEHsctMYDSjN"
  idBd <- "/constl/bds/orbitdb/zdpuB1zwNirnuRt4QDdPjui5GRyzbXu48AvQBejqQVsgKRDmk"
  données <- jsonlite::fromJSON(
    "[{\"idBd\":\"/constl/bds/orbitdb/zdpuB1zwNirnuRt4QDdPjui5GRyzbXu48AvQBejqQVsgKRDmk\",\"données\":{\"id\":\"5d63d81d-f5ca-406b-8d84-a607f30c17a6\",\"données\":{\"col1\":123}},\"auteurs\":[\"/nébuleuse/compte/orbitdb/zdpuArq6apEDK91qULwvSNLx4jGpPNaaCx4F5sEHsctMYDSjN\"]},{\"idBd\":\"/constl/bds/orbitdb/zdpuB1zwNirnuRt4QDdPjui5GRyzbXu48AvQBejqQVsgKRDmk\",\"données\":{\"id\":\"53c8c0c8-b5ff-43c9-84fb-1cc8bfa08dc1\",\"données\":{\"col1\":456}},\"auteurs\":[\"/nébuleuse/compte/orbitdb/zdpuArq6apEDK91qULwvSNLx4jGpPNaaCx4F5sEHsctMYDSjN\"]}]",
    simplifyDataFrame = FALSE, simplifyVector = FALSE,
  )
  td <- donnéesNuéeÀTrame(données)

  référence <- tibble(col1=c(123, 456), auteurs=c(auteur, auteur), idBd=c(idBd, idBd))
  testthat::expect_equal(
    td %>% select(order(colnames(td))),
    référence %>% select(order(colnames(référence)))
  )
})

testthat::test_that("Conversion données nuées - une valeur vide", {
  auteur <- "/nébuleuse/compte/orbitdb/zdpuArq6apEDK91qULwvSNLx4jGpPNaaCx4F5sEHsctMYDSjN"
  idBd <- "/constl/bds/orbitdb/zdpuB1zwNirnuRt4QDdPjui5GRyzbXu48AvQBejqQVsgKRDmk"
  données <- jsonlite::fromJSON(
    "[{\"idBd\":\"/constl/bds/orbitdb/zdpuB1zwNirnuRt4QDdPjui5GRyzbXu48AvQBejqQVsgKRDmk\",\"données\":{\"id\":\"5d63d81d-f5ca-406b-8d84-a607f30c17a6\",\"données\":{\"col1\":123}},\"auteurs\":[\"/nébuleuse/compte/orbitdb/zdpuArq6apEDK91qULwvSNLx4jGpPNaaCx4F5sEHsctMYDSjN\"]},{\"idBd\":\"/constl/bds/orbitdb/zdpuB1zwNirnuRt4QDdPjui5GRyzbXu48AvQBejqQVsgKRDmk\",\"données\":{\"id\":\"53c8c0c8-b5ff-43c9-84fb-1cc8bfa08dc1\",\"données\":{\"col1\":456, \"col2\":\"abc\"}},\"auteurs\":[\"/nébuleuse/compte/orbitdb/zdpuArq6apEDK91qULwvSNLx4jGpPNaaCx4F5sEHsctMYDSjN\"]}]",
    simplifyDataFrame = FALSE, simplifyVector = FALSE,
  )
  td <- donnéesNuéeÀTrame(données)

  référence <- tibble::tibble(col1=c(123, 456), col2=c(NA, "abc"), auteurs=c(auteur, auteur), idBd=c(idBd, idBd))
  testthat::expect_equal(
    td %>% select(order(colnames(td))),
    référence %>% select(order(colnames(référence)))
  )
})

testthat::test_that("Conversion données nuée - données vides", {
  données <- jsonlite::fromJSON(
    "[]",
    simplifyDataFrame = FALSE, simplifyVector = FALSE,
  )
  td <- donnéesNuéeÀTrame(données)
  testthat::expect_equal(td, tibble::tibble())
})
