#' Tableau de statistiques descriptives stratifié par 1 ou 2 variables
#'
#' Calcule, pour chaque groupe, l'effectif, le pourcentage et les statistiques
#' choisies (moyenne, somme, écart-type...), avec une ligne Total. Les valeurs
#' manquantes sont ignorées dans les calculs.
#'
#' @param Data         Le data.frame à résumer.
#' @param VarBy1       Nom de la variable de groupe, entre guillemets. Si c'est
#'                     un facteur, les groupes suivent l'ordre de ses niveaux.
#' @param VarBy2       Nom d'une deuxième variable de groupe (NULL = aucune).
#' @param lVariable    Noms des variables à résumer (NULL = effectifs seulement).
#' @param lStats       Statistiques à calculer (voir la liste ci-dessous).
#' @param bNbLigne     TRUE pour afficher le nombre de lignes par groupe.
#' @param bPercNbLigne TRUE pour afficher le pourcentage de lignes par groupe.
#' @param bTotal       TRUE pour ajouter une ligne Total, calculée sur toutes
#'                     les données.
#' @param Individu     Ce que représente une ligne ("Truies", "Cases"...) : sert
#'                     à nommer les colonnes d'effectif et de pourcentage.
#' @param bRep         FALSE : toutes les statistiques pour chaque variable (le
#'                     plus simple). TRUE (par défaut) : `lVariable` et `lStats`
#'                     vont par paires, la 1ère statistique pour la 1ère
#'                     variable, etc.
#' @param iRound       Nombre de décimales.
#'
#' @section Statistiques disponibles:
#' - `"M"` : moyenne
#' - `"S"` : somme
#' - `"SD"` : écart-type
#' - `"MIN"` : minimum
#' - `"MAX"` : maximum
#' - `"NBNA"` : nombre de valeurs manquantes
#'
#' @return Un data.frame : une ligne par groupe (ou par combinaison des deux
#'   variables de groupe), plus la ligne Total.
#' @seealso [fBeautifullTableBase()] pour mettre le tableau en forme.
#'
#' @examples
#' # Poids de poussins à 21 jours selon le régime (données fournies avec R)
#' poussins <- subset(ChickWeight, Time == 21)
#'
#' # ---- 1. Effectifs seulement ----
#' fStatsDescBasiques(poussins, VarBy1 = "Diet", Individu = "Poussins")
#'
#' # ---- 2. Les mêmes statistiques pour chaque variable : bRep = FALSE ----
#' fStatsDescBasiques(iris, VarBy1 = "Species",
#'                    lVariable = c("Sepal.Length", "Petal.Length"),
#'                    lStats    = c("M", "SD"),
#'                    bRep = FALSE, Individu = "Fleurs")
#'
#' # ---- 3. Des statistiques différentes selon la variable : bRep = TRUE ----
#' # Moyenne et écart-type de l'ozone, maximum de la température
#' fStatsDescBasiques(airquality, VarBy1 = "Month",
#'                    lVariable = c("Ozone", "Ozone", "Temp"),
#'                    lStats    = c("M",     "SD",    "MAX"),
#'                    Individu = "Jours")
#'
#' # ---- 4. Deux variables de groupe, avec mise en forme ----
#' resu <- fStatsDescBasiques(ToothGrowth, VarBy1 = "supp", VarBy2 = "dose",
#'                            lVariable = "len", lStats = c("M", "SD"),
#'                            bRep = FALSE, bPercNbLigne = FALSE,
#'                            Individu = "Cobayes")
#' fBeautifullTableBase(resu, cCaption = "Longueur des dents")
#'
#' @export
fStatsDescBasiques <- function(Data,
                               VarBy1,
                               VarBy2       = NULL,
                               lVariable    = NULL,
                               lStats       = NULL,
                               bNbLigne     = TRUE,
                               bPercNbLigne = TRUE,
                               bTotal       = TRUE,
                               Individu     = "Individus",
                               bRep         = TRUE,
                               iRound       = 2) {
  # Toutes les statistiques pour chaque variable
  if (!bRep && !is.null(lVariable) && !is.null(lStats)) {
    nVar      <- length(lVariable)
    lVariable <- rep(lVariable, each = length(lStats))
    lStats    <- rep(lStats, times = nVar)
  }

  .verifier_stats_desc(Data, c(VarBy1, VarBy2), lVariable, lStats)

  # Un groupe par niveau, ou par combinaison de niveaux (VarBy2 varie en premier)
  groupe1 <- as.factor(Data[[VarBy1]])
  if (is.null(VarBy2)) {
    Resu   <- data.frame(levels(groupe1))
    lignes <- lapply(levels(groupe1), function(i) which(groupe1 == i))
  } else {
    groupe2 <- as.factor(Data[[VarBy2]])
    Resu <- data.frame(rep(levels(groupe1), each = nlevels(groupe2)),
                       rep(levels(groupe2), times = nlevels(groupe1)))
    lignes <- Map(function(i, j) which(groupe1 == i & groupe2 == j),
                  Resu[[1]], Resu[[2]])
  }
  names(Resu) <- c(VarBy1, VarBy2)

  nSansGroupe <- nrow(Data) - length(unlist(lignes))
  if (nSansGroupe > 0) {
    message(nSansGroupe, " ligne(s) sans groupe (valeur manquante dans ",
            paste(c(VarBy1, VarBy2), collapse = " ou "), ")",
            if (bTotal) " : compt\u00e9e(s) seulement dans le Total.")
  }

  if (bTotal) {
    Resu[nrow(Resu) + 1, ] <- "Total"
    lignes <- c(lignes, list(seq_len(nrow(Data))))
  }

  # Effectifs et pourcentages
  effectifs <- lengths(lignes, use.names = FALSE)
  if (bNbLigne)     Resu[[paste0("Nb_", Individu)]]   <- effectifs
  if (bPercNbLigne) Resu[[paste0("Perc_", Individu)]] <- round(effectifs / nrow(Data) * 100, iRound)

  # Statistiques
  for (k in seq_along(lVariable)) {
    x    <- Data[[lVariable[k]]]
    stat <- .stats_desc[[lStats[k]]]
    Resu[[paste0(stat$nom, "_", lVariable[k])]] <-
      round(vapply(lignes, function(l) as.numeric(stat$calcul(x[l])),
                   numeric(1), USE.NAMES = FALSE), iRound)
  }

  Resu
}


# ---- Fonctions internes ------------------------------------------------------

# Statistiques disponibles : début du nom de colonne et calcul.
# Un groupe sans aucune valeur donne NA (et non NaN ou Inf).
.stats_desc <- list(
  M    = list(nom = "Mean", calcul = function(x) if (all(is.na(x))) NA else mean(x, na.rm = TRUE)),
  S    = list(nom = "Sum",  calcul = function(x) sum(x, na.rm = TRUE)),
  SD   = list(nom = "SD",   calcul = function(x) stats::sd(x, na.rm = TRUE)),
  MIN  = list(nom = "MIN",  calcul = function(x) if (all(is.na(x))) NA else min(x, na.rm = TRUE)),
  MAX  = list(nom = "MAX",  calcul = function(x) if (all(is.na(x))) NA else max(x, na.rm = TRUE)),
  NBNA = list(nom = "NbNA", calcul = function(x) sum(is.na(x)))
)

# Arrête la fonction avec un message clair si un argument ne convient pas
.verifier_stats_desc <- function(Data, lGroupe, lVariable, lStats) {
  absentes <- setdiff(c(lGroupe, lVariable), names(Data))
  if (length(absentes) > 0) {
    stop("Variable(s) absente(s) de Data : ", paste(absentes, collapse = ", "),
         call. = FALSE)
  }

  inconnues <- setdiff(lStats, names(.stats_desc))
  if (length(inconnues) > 0) {
    stop("Statistique(s) inconnue(s) dans lStats : ", paste(inconnues, collapse = ", "),
         "\nValeurs possibles : M = moyenne, S = somme, SD = \u00e9cart-type, ",
         "MIN = minimum, MAX = maximum, NBNA = nombre de valeurs manquantes.",
         call. = FALSE)
  }

  if (length(lVariable) != length(lStats)) {
    stop("lVariable (", length(lVariable), ") et lStats (", length(lStats),
         ") n'ont pas la m\u00eame longueur.",
         "\nPour calculer toutes les statistiques sur chaque variable, ajouter bRep = FALSE.",
         call. = FALSE)
  }

  aCalculer <- unique(lVariable[lStats != "NBNA"])
  numerique <- vapply(aCalculer, function(v) is.numeric(Data[[v]]) || is.logical(Data[[v]]),
                      logical(1))
  if (any(!numerique)) {
    stop("Variable(s) non num\u00e9rique(s) : ", paste(aCalculer[!numerique], collapse = ", "),
         "\nSi ce sont des nombres, les convertir avec as.num.char().", call. = FALSE)
  }
}
