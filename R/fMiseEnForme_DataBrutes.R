#' Tableau de résultats d'essai : données brutes
#'
#' Calcule, par groupe et par période, l'effectif (n), la moyenne brute
#' (µ) et l'écart-type (σ) de chaque variable, puis met
#' le tout en forme. Les périodes sont placées côte à côte et une ligne Total
#' est ajoutée.
#'
#' Si le nombre de valeurs manquantes diffère d'une variable à l'autre, n
#' affiche l'effectif le plus petit et le plus grand ("22-24").
#'
#' @param Data          Les données brutes : une ligne par individu (ou case) et
#'                      par période, une colonne par variable.
#' @param NomVarGroupe  Nom de la colonne des groupes. Si c'est un facteur, les
#'                      groupes suivent l'ordre de ses niveaux.
#' @param bPeriode      TRUE pour séparer les résultats par période, FALSE si
#'                      l'essai n'a qu'une seule période.
#' @param NomVarPeriode Nom de la colonne des périodes.
#' @param lPeriode      Périodes à afficher, dans l'ordre voulu (NULL = toutes).
#' @param lVar          Noms des variables à afficher.
#' @param cCaption      Titre du tableau (NULL = pas de titre).
#' @param couleur       "bleu" (par défaut), "vert" ou une couleur R, comme dans
#'                      [fBeautifullTableBase()].
#' @param iRound        Nombre de décimales.
#'
#' @return Un tableau kableExtra, que l'on peut continuer à modifier avec les
#'   fonctions de kableExtra.
#' @seealso [fMiseEnForme_DataStats()] pour les résultats d'un modèle
#'   statistique, [fStatsDescBasiques()] pour d'autres statistiques.
#'
#' @examples
#' # Un essai fictif : 3 groupes de 8 cases, suivis sur 2 périodes
#' set.seed(1)
#' essai <- expand.grid(Case    = 1:8,
#'                      Groupe  = c("Témoin", "Essai A", "Essai B"),
#'                      Periode = c("J0-J14", "J14-J28"))
#' essai$Poids <- rnorm(48, mean = ifelse(essai$Periode == "J0-J14", 15, 24))
#' essai$GMQ   <- rnorm(48, mean = 600, sd = 40)
#' essai$CMJ   <- rnorm(48, mean = 950, sd = 60)
#' essai$IC    <- essai$CMJ / essai$GMQ
#'
#' # ---- 1. Toutes les périodes ----
#' fMiseEnForme_DataBrutes(essai, lVar = c("Poids", "GMQ", "CMJ", "IC"))
#'
#' # ---- 2. Une seule période, avec un titre, en vert ----
#' fMiseEnForme_DataBrutes(essai, lPeriode = "J14-J28", lVar = c("GMQ", "IC"),
#'                         cCaption = "Croissance de J14 à J28", couleur = "vert")
#'
#' # ---- 3. Un essai avec une seule période : bPeriode = FALSE ----
#' essai_1periode <- subset(essai, Periode == "J0-J14", select = -Periode)
#' fMiseEnForme_DataBrutes(essai_1periode, bPeriode = FALSE,
#'                         lVar = c("GMQ", "CMJ"))
#'
#' @export
fMiseEnForme_DataBrutes <- function(Data,
                                    NomVarGroupe  = "Groupe",
                                    bPeriode      = TRUE,
                                    NomVarPeriode = "Periode",
                                    lPeriode      = NULL,
                                    lVar          = c("Poids", "GMQ", "CMJ", "IC"),
                                    cCaption      = NULL,
                                    couleur       = "bleu",
                                    iRound        = 2) {
  .verifier_colonnes(Data, c(NomVarGroupe, if (bPeriode) NomVarPeriode, lVar))
  numerique <- vapply(lVar, function(v) is.numeric(Data[[v]]) || is.logical(Data[[v]]),
                      logical(1))
  if (any(!numerique)) {
    stop("Variable(s) non num\u00e9rique(s) : ", paste(lVar[!numerique], collapse = ", "),
         "\nSi ce sont des nombres, les convertir avec as.num.char().", call. = FALSE)
  }

  # Sans période, toutes les lignes sont regroupées : prévenir s'il y en a plusieurs
  if (!bPeriode && NomVarPeriode %in% names(Data)) {
    nPeriode <- length(.lister_periodes(Data[[NomVarPeriode]], NULL))
    if (nPeriode > 1) {
      message("Attention : Data contient ", nPeriode, " p\u00e9riodes, m\u00e9lang\u00e9es dans ",
              "le tableau.\nPour les s\u00e9parer, utiliser bPeriode = TRUE.")
    }
  }

  groupe  <- as.factor(Data[[NomVarGroupe]])
  periode <- if (bPeriode) .lister_periodes(Data[[NomVarPeriode]], lPeriode)

  # Contenu du tableau pour une période (ou pour toutes les données)
  bloc <- function(garder) {
    lignes <- lapply(levels(groupe), function(g) which(garder & groupe == g))
    lignes <- c(lignes, list(which(garder)))  # ligne Total
    t(vapply(lignes, function(l) .ligne_brute(Data, l, lVar, iRound),
             character(1 + 2 * length(lVar))))
  }
  blocs <- if (bPeriode) {
    lapply(periode, function(p) bloc(Data[[NomVarPeriode]] %in% p))
  } else {
    list(bloc(rep(TRUE, nrow(Data))))
  }

  .tableau_resultats(blocs, noms = c(levels(groupe), "Total"), periode = periode,
                     lVar = lVar, bN = TRUE, cCaption = cCaption, couleur = couleur)
}


# ---- Fonctions internes ------------------------------------------------------

# n, puis moyenne et écart-type de chaque variable, pour les lignes l de Data
.ligne_brute <- function(Data, l, lVar, iRound) {
  valeurs <- lapply(lVar, function(v) {
    x <- Data[[v]][l]
    x[!is.na(x)]
  })
  n <- range(lengths(valeurs))
  stats <- vapply(valeurs, function(x) {
    if (length(x) == 0) return(c("", ""))
    .texte_cellule(round(c(mean(x), stats::sd(x)), iRound))
  }, character(2))
  c(paste(unique(n), collapse = "-"), stats)
}
