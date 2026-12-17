# Un client Constellation.

Cette classe se connecte à un serveur Constellation déjà ouvert. Nous
vous recommandons de ne pas l'utiliser directement, mais plutôt
d'appeler \`constellationR::avecClientEtServeur\`, ou bien
\`constellationR::avecClient\`, lesquels s'occuperont de la création et
de la fermeture du client pour vous.

## Methods

### Public methods

- [`ClientConstellation$new()`](#method-ClientConstellation-initialize)

- [`ClientConstellation$action()`](#method-ClientConstellation-action)

- [`ClientConstellation$suivre()`](#method-ClientConstellation-suivre)

- [`ClientConstellation$rechercher()`](#method-ClientConstellation-rechercher)

- [`ClientConstellation$appeler()`](#method-ClientConstellation-appeler)

- [`ClientConstellation$enregistrerÉcoute()`](#method-ClientConstellation-enregistrer%C3%89coute)

- [`ClientConstellation$obtDonnéesTableau()`](#method-ClientConstellation-obtDonn%C3%A9esTableau)

- [`ClientConstellation$obtDonnéesTableauNuée()`](#method-ClientConstellation-obtDonn%C3%A9esTableauNu%C3%A9e)

- [`ClientConstellation$fermer()`](#method-ClientConstellation-fermer)

- [`ClientConstellation$clone()`](#method-ClientConstellation-clone)

------------------------------------------------------------------------

### `ClientConstellation$new()`

#### Usage

    ClientConstellation$new(port, codeSecret = NULL)

#### Arguments

- `port`:

  Le numéro du port local sur lequel le serveur est ouvert, et auquel le
  client se connectera.

- `codeSecret`:

  Le code secret pour pouvoir se connecter au serveur.

  Fonction pour invoquer un action sur Constellation.

------------------------------------------------------------------------

### `ClientConstellation$action()`

#### Usage

    ClientConstellation$action(fonction, paramètres = NULL, patience = 15)

#### Arguments

- `fonction`:

  Le nom de la fonction à invoquer (p. ex., "variables.créerVariable")

- `paramètres`:

  Liste nommée avec les paramètres de la fonction

- `patience`:

  Le nombre de secondes qu'on va attendre pour une réponse avant de
  perdre patience.

#### Returns

Le résultat ded la fonction invoquée.

Fonction pour invoquer un suivi sur Constellation.

------------------------------------------------------------------------

### `ClientConstellation$suivre()`

#### Usage

    ClientConstellation$suivre(
      fonction,
      paramètres = NULL,
      nomArgFonction = "f",
      condition = function(x) !is.null(x),
      patience = 15
    )

#### Arguments

- `fonction`:

  Le nom de la fonction à invoquer (p. ex., "profil.suivreNoms")

- `paramètres`:

  Liste nommée avec les paramètres de la fonction

- `nomArgFonction`:

  Le nom du paramètre correspondant à la fonction de suivi (voir
  documentation IPA Constellation). "f" par défaut.

- `condition`:

  Condition nécessaire pour valider le premier résultat à retourner.
  Uniquement utilisé si \`paramètres\[\[nomArgFonction\]\]\` n'existe
  pas.

- `patience`:

  Le nombre de secondes qu'on va attendre pour une réponse avant de
  perdre patience.

#### Returns

Si \`paramètres\[\[nomArgFonction\]\]\` existe, cette fonction sera
invoqué de manière continue chaque fois que les résultats changent, et
la fonction \`suivre\` elle-même retournera une fonction pour annuler le
suivi. Si \`paramètres\[\[nomArgFonction\]\]\` n'existe pas, retourne le
premier résultat obtenu.

Fonction pour invoquer une recherche sur Constellation.

------------------------------------------------------------------------

### `ClientConstellation$rechercher()`

#### Usage

    ClientConstellation$rechercher(
      fonction,
      paramètres,
      nomArgFonction = "f",
      patience = 15
    )

#### Arguments

- `fonction`:

  Le nom de la fonction à invoquer (p. ex.,
  "recherche.rechercherVariablesSelonNom")

- `paramètres`:

  Liste nommée avec les paramètres de la fonction

- `nomArgFonction`:

  Le nom du paramètre correspondant à la fonction de suivi (voir
  documentation IPA Constellation). "f" par défaut.

- `patience`:

  Le nombre de secondes qu'on va attendre pour une réponse avant de
  perdre patience.

#### Returns

Si \`paramètres\[\[nomArgFonction\]\]\` existe, cette fonction sera
invoqué de manière continue chaque fois que les résultats de la
recherche changent, et la fonction \`recherche\` elle-même retournera
des fonctions pour annuler la recherche et pour changer le nombre de
résultats désirés. Si \`paramètres\[\[nomArgFonction\]\]\` n'existe pas,
retourne le premier résultat obtenu par la recherche.

Fonction pour invoquer une fonction (action, recherche, ou suivi) de
Constellation.

------------------------------------------------------------------------

### `ClientConstellation$appeler()`

#### Usage

    ClientConstellation$appeler(
      fonction,
      paramètres = NULL,
      nomArgFonction = "f",
      patience = 45
    )

#### Arguments

- `fonction`:

  Le nom de la fonction à invoquer (p. ex., "bds.créerBd")

- `paramètres`:

  Liste nommée avec les paramètres de la fonction, si approprié

- `nomArgFonction`:

  S'il s'agit d'un fonction de suivi ou de recherche, le nom du
  paramètre correspondant à la fonction de suivi (voir documentation IPA
  Constellation). "f" par défaut.

- `patience`:

  Le nombre de secondes qu'on va attendre pour une réponse avant de
  perdre patience.

#### Returns

Le résultat de la fonction

Méthode privée. Touche pas.

------------------------------------------------------------------------

### `ClientConstellation$enregistrerÉcoute()`

#### Usage

    ClientConstellation$enregistrerÉcoute(idRequête, résoudre, rejeter, f = NULL)

#### Arguments

- `idRequête`:

  Identifiant unique

- `résoudre`:

  Fonction résolution

- `rejeter`:

  Fonction rejet

- `f`:

  Fonction de suivi

  Fonction rapide pour obtenir des données d'un tableau en format tibble

------------------------------------------------------------------------

### `ClientConstellation$obtDonnéesTableau()`

#### Usage

    ClientConstellation$obtDonnéesTableau(idBd, idTableau, langues = NULL)

#### Arguments

- `idBd`:

  L'identifiant de la base de données

- `idTableau`:

  L'identifiant du tableau

- `langues`:

  Liste optionnelle des langues (en ordre de préférence) dans lesquelles
  on veut obtenir les résultats

#### Returns

Les données en format tibble::tibble

Fonction rapide pour obtenir des données d'une nuée en format tibble

------------------------------------------------------------------------

### `ClientConstellation$obtDonnéesTableauNuée()`

#### Usage

    ClientConstellation$obtDonnéesTableauNuée(idNuée, idTableau, langues = NULL)

#### Arguments

- `idNuée`:

  L'identifiant de la nuée

- `idTableau`:

  L'identifiant du tableau d'intérêt

- `langues`:

  Liste optionnelle des langues (en ordre de préférence) dans lesquelles
  on veut obtenir les résultats

#### Returns

Les données en format tibble::tibble

Fermer le client

------------------------------------------------------------------------

### `ClientConstellation$fermer()`

#### Usage

    ClientConstellation$fermer()

#### Returns

Rien

------------------------------------------------------------------------

### `ClientConstellation$clone()`

The objects of this class are cloneable with this method.

#### Usage

    ClientConstellation$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
