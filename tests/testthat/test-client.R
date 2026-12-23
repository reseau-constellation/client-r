avecClientEtServeurTest <- function(code) {
  id <- uuid::UUIDgenerate()
  dossier <- file.path(tempdir(), id)

  # Effacer le dossier temporaire une fois qu'on a fini
  on.exit(unlink(dossier, recursive = TRUE), add = TRUE)
  résultat <- constellationR::avecClientEtServeur(
    code,
    dossier = dossier,
  )
  return(résultat)
}


avecClientEtServeurTest(
  function (client) {
    testthat::test_that("Actions", {
      idCompte <- client$action("compte.obtIdCompte")
      testthat::expect_equal(class(idCompte), "character")
      testthat::expect_gt(nchar(idCompte), 0)
    })

    testthat::test_that("Suivi", {
      nomsProfil <- NULL
      oublier <- client$suivre(
        "profil.suivreNoms",
        list(f = function (noms) {
          nomsProfil <<- noms
        }),
      )
      client$action(
        "profil.sauvegarderNom", list(langue="fr", nom="C'est moi ! :)")
      )

      retry::wait_until(
        identical(nomsProfil, list(fr="C'est moi ! :)")),
        timeout = 5
      )

      testthat::expect_equal(nomsProfil, list(fr="C'est moi ! :)"))
    })

    testthat::test_that("Suivi une fois", {
      nomsProfil <- client$suivre("profil.suivreNoms")
      testthat::expect_equal(nomsProfil, list(fr="C'est moi ! :)"))
    })

    testthat::test_that("Recherche", {
      variablesTrouvées <- NULL
      f <- function(résultats) {
        variablesTrouvées <<- sapply(résultats, (\(x) x$id))
      }
      retour <- client$rechercher(
        "variables.recherche.selonNom",
        list(nomVariable="oiseaux", n = 10, f = f)
      )

      idVariableAudio <- client$action(
        "variables.créerVariable", list(catégorie="audio")
      )

      client$action(
        "variables.sauvegarderNom",
        list(idVariable=idVariableAudio, langue="fr", nom="Audio oiseaux")
      )

      idVariableNom <- client$action(
        "variables.créerVariable", list(catégorie="chaîne")
      )

      client$action(
        "variables.sauvegarderNom",
        list(idVariable=idVariableNom, langue="fr", nom="Nom oiseau")
      )

      retry::wait_until(length(variablesTrouvées) > 1, timeout=5)
      testthat::expect_true(
        all(c(idVariableNom, idVariableAudio) %in% variablesTrouvées)
      )

      retour$n(1)
      retry::wait_until(length(variablesTrouvées) <= 1, timeout=5)
      testthat::expect_true(idVariableAudio %in% variablesTrouvées)

      retour$n(3)
      retry::wait_until(length(variablesTrouvées) > 1, timeout=5)
      testthat::expect_true(
        all(c(idVariableNom, idVariableAudio) %in% variablesTrouvées)
      )

      retour$oublier()
    })

    testthat::test_that("Recherche une fois", {
      variablesTrouvées <- client$rechercher(
        "variables.recherche.selonNom",
        list(nomVariable="oiseaux", n = 10)
      )

      retry::wait_until(length(variablesTrouvées) > 1, timeout = 5)
      testthat::expect_true(all(nchar(variablesTrouvées) > 0))
    })

    testthat::test_that("Appeler action", {
      idDispositif <- client$appeler("compte.obtIdDispositif")
      testthat::expect_equal(class(idDispositif), "character")
      testthat::expect_gt(nchar(idDispositif), 0)
    })

    testthat::test_that("Appeler suivi", {
      nomsProfil <- client$appeler("profil.suivreNoms")
      testthat::expect_equal(nomsProfil, list(fr="C'est moi ! :)"))
    })

    testthat::test_that("Appeler recherche", {
      variablesTrouvées <- NULL
      f <- function(résultats) {
        variablesTrouvées <<- sapply(résultats, (\(x) x$id))
      }
      retour <- client$appeler(
        "variables.recherche.selonNom",
        list(nomVariable="oiseau", n = 10, f = f)
      )
      retry::wait_until(length(variablesTrouvées) > 1, timeout = 5)
      testthat::expect_true(all(nchar(variablesTrouvées) > 0))
    })

    testthat::test_that("Obtenir données tableau", {
      idBd <- client$appeler(
        "bds.créerBd",
        list(licence="ODbl-1_0")
      )
      idTableau <- client$appeler(
        "bds.ajouterTableau",
        list(idBd=idBd)
      )
      idVar <- client$appeler(
        "variables.créerVariable",
        list(catégorie="numérique")
      )
      idVarC <- client$appeler(
        "variables.créerVariable",
        list(catégorie="chaîneNonTraduisible")
      )
      idCol <- client$appeler(
        "bds.tableaux.ajouterColonne",
        list(idStructure=idBd, idTableau=idTableau, idVariable=idVar)
      )
      idColC <- client$appeler(
        "bds.tableaux.ajouterColonne",
        list(idStructure=idBd, idTableau=idTableau, idVariable=idVarC)
      )
      vals1 <- list()
      vals1[[idCol]] <- 123

      vals2 <- list()
      vals2[[idCol]] <- 456
      vals2[[idColC]] <- "abc"

      client$appeler(
        "bds.tableaux.ajouterÉléments",
        list(idStructure=idBd, idTableau=idTableau, éléments=list(vals1, vals2))
      )

      donnéesTableau <- client$obtDonnéesTableau(idBd = idBd, idTableau = idTableau)

      référence <- tibble::as_tibble(data.frame(colNumérique=c(123, 456), colTexte=c(NA, "abc")))
      names(référence)[names(référence) == "colNumérique"] <- idCol
      names(référence)[names(référence) == "colTexte"] <- idColC

      testthat::expect_equal(donnéesTableau, référence)
    })
})

avecClientEtServeurTest(
  function (client) {
    testthat::test_that("Obtenir données nuée", {

      idNuée <- client$appeler("nuées.créerNuée")
      idVariable <- client$appeler("variables.créerVariable", list(catégorie="numérique"))
      idTableau <- client$appeler("nuées.ajouterTableau", list(
        idNuée=idNuée
      ))
      idCol <- client$appeler('nuées.tableaux.ajouterColonne', list(
        idStructure=idNuée,
        idTableau=idTableau,
        idVariable=idVariable
      ))
      schéma <- client$appeler("nuées.créerSchémaDeNuée", list(
        idNuée=idNuée, licence="ODbl-1_0"
      ), patience = 60)

      idBd <- client$appeler("bds.créerBdDeSchéma", list(
        schéma=schéma
      ))

      vals1 <- list()
      vals1[[idCol]] <- 123
      vals2 <- list()
      vals2[[idCol]] <- 456

      client$appeler("bds.tableaux.ajouterÉléments", list(
        idStructure=idBd,
        idTableau=idTableau,
        éléments=list(vals1, vals2)
      ))

      données <- client$obtDonnéesTableauNuée(
        idNuée=idNuée, idTableau=idTableau,
      )

      idCompte <- client$appeler("compte.obtIdCompte")

      référence <- tibble::tibble(colNumérique=c(123, 456), auteurs=c(idCompte, idCompte), idBd=c(idBd, idBd))
      names(référence)[names(référence) == "colNumérique"] <- idCol

      # Ordonner les colonnes
      testthat::expect_equal(
        données %>% select(order(colnames(données))),
        référence %>% select(order(colnames(référence)))
      )
    })
  }
)

