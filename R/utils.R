
#' Essaie de deviner de quel type est une fonction Constellation.
#'
#' @param nomFonction Le nom de la fonction selon la documentation Constellation (https://docu.réseau-constellation.ca), par exemple, "obtIdCompte" ou "variables.créerVariable"
#'
#' @returns Le type de fonction, soit "suivi", "action", ou "recherche".
#'
#' @export
#'
#' @examples
#' typeFonction <- résoudreTypeFonction("variables.recherche.selonNom")
#' typeFonction == "recherche"
#'
résoudreTypeFonction <- function(nomFonction) {
  nomRésolu <- résoudreNomFonction(nomFonction)
  nomFonction <- nomRésolu[length(nomRésolu)]
  if (startsWith(nomFonction, "suivre")) {
    return("suivi")
  } else if ("recherche" %in% nomRésolu) {
    return("recherche")
  }
  return("action")
}

#' Résout le nom de la fonction en séparant ses composantes.
#'
#' @param nomFonction Le nom de la fonction; par exemple, "profil.sauvegarderNoms"
#'
#' @returns Le nom décomposé de la fonction en format vecteur
#'
#' @export
#'
#' @examples
#' nomRésolu <- résoudreNomFonction("profil.sauvegarderNoms")
#' nomRésolu == c("profil", "sauvegarderNoms")
#'
résoudreNomFonction <- function(nomFonction) {
  if (is.vector(nomFonction) & length(nomFonction) > 1) {
    return(nomFonction)
  } else {
    return(strsplit(nomFonction, split="[.]")[[1]])
  }
}

#' Transforme des données de tableau de format Constellation en
#' format de trame de données tibble R.
#'
#' @param données Les données provenant de Constellation
#'
#' @return Une trame de données en format tibble R
#'
#' @examples
#' données <- jsonlite::fromJSON("{
#'   \"données\":[{
#'     \"col1\":123},{\"col2\":\"abc\",\"col1\":456}
#'    ]}"
#'   , simplifyDataFrame = FALSE
#'  )
#' td <- donnéesTableauÀTrame(données["données"])
#'
donnéesTableauÀTrame <- function(données) {
  print("donnéesTableauÀTrame")
  print(données)

  colonnes <- unique(unlist(as.vector(sapply(données, function (x) names(x)))))
  print("colonnes")
  print(colonnes)
  nRangées <- length(données)

  trame_données <- data.frame(matrix(nrow=nRangées, ncol=length(colonnes)))
  colnames(trame_données) <- colonnes
  for (colonne in colonnes) {
    trame_données[[colonne]] <- sapply(données, function (x) if (is.null(x[[colonne]])) NA else x[[colonne]])
  }
  return(as_tibble(trame_données))
}

#' Transforme des données de nuée de format Constellation en
#' format de trame de données tibble R.
#'
#' @param données Les données provenant de Constellation
#'
#' @return Une trame de données en format tibble R
#'
#' @examples
#' données <- jsonlite::fromJSON(
#' "{\"données\":[
#'          {\"données\": {\"données\":{\"col1\":123}},
#'          \"auteurs\": [\"/orbitdb/zdpuB1wjvzSEsY9YZ4Z2kUEX2DLzwV9G8LCQnzfLccHgY1LdH\"],
#'          \"idBd\": \"/orbitdb/zdpuB1wjvzSEsY9YZ4Z2kUEX2DLzwV9G8LCQnzfLccHgY1LdH\"},
#'          {\"données\":{\"données\":{\"col2\":\"abc\",\"col1\":456}},
#'          \"auteurs\": [\"/orbitdb/zdpuB1wjvzSEsY9YZ4Z2kUEX2DLzwV9G8LCQnzfLccHgY1LdH\"], \"idBd\": \"/orbitdb/zdpuB1wjvzSEsY9YZ4Z2kUEX2DLzwV9G8LCQnzfLccHgY1LdH\"
#'          }]}",
#'simplifyDataFrame = FALSE
#')
#' td <- donnéesTableauÀTrame(données["données"])
#'
donnéesNuéeÀTrame <- function(données) {
  matrice <- sapply(
    données,
    function (x) c(c(idBd = x$idBd, auteurs = x$auteurs), x$données$données)
  )
  print("donnéesPourTrame - matrice")
  print(matrice)
  print("donnéesPourTrame - as.data.frame")
  print(as.data.frame(matrice))

  donnéesPourTrame <- as.list(as.data.frame(matrice))
  names(donnéesPourTrame) <- NULL

  return(donnéesTableauÀTrame(donnéesPourTrame))

}
