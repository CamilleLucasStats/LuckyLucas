#' Tableau de résultats d'essai : sorties d'un modèle statistique
#'
#' Met en forme des résultats de modèles déjà calculés : moyennes marginales
#' (µ) avec leurs lettres de significativité en exposant, écarts-types
#' (σ), puis modèle, P-value, SEM et PPDS sous les groupes. Les
#' périodes sont placées côte à côte.
#'
#' @section Colonnes attendues dans Data:
#' Une ligne par groupe, par variable et par période, avec la colonne des
#' groupes, celle des périodes (si `bPeriode = TRUE`) et :
#' - `Variable` : nom de la variable mesurée ("Poids", "GMQ"...)
#' - `emmean` : moyenne marginale
#' - `Lettres` : lettres de significativité
#' - `SD` : écart-type
#' - `Modèle`, `Pvalue`, `SEM`, `PPDS` : résultats du modèle, répétés sur
#'   chaque ligne de la variable (seule la première est lue)
#'
#' @inheritParams fMiseEnForme_DataBrutes
#' @param Data   Les résultats des modèles, une ligne par groupe, par variable
#'               et par période (colonnes détaillées ci-dessous).
#' @param lVar   Variables à afficher, dans l'ordre voulu : des valeurs de la
#'               colonne `Variable`.
#' @param iRound Nombre de décimales des moyennes. Les autres valeurs sont
#'               affichées comme dans `Data`, avec 4 décimales au plus.
#'
#' @return Un tableau kableExtra, que l'on peut continuer à modifier avec les
#'   fonctions de kableExtra.
#' @seealso [fMiseEnForme_DataBrutes()] pour partir des données brutes.
#'
#' @examples
#' # Des résultats fictifs : 3 groupes, 2 variables, 2 périodes
#' resu <- expand.grid(Groupe   = c("Témoin", "Essai A", "Essai B"),
#'                     Variable = c("GMQ", "IC"),
#'                     Periode  = c("J0-J14", "J14-J28"))
#' resu$emmean  <- c(589, 603, 627,  1.59, 1.54, 1.52,
#'                   576, 619, 600,  1.69, 1.58, 1.59)
#' resu$SD      <- c(25, 36, 27,  0.17, 0.16, 0.14,
#'                   21, 39, 27,  0.13, 0.10, 0.09)
#' resu$Lettres <- c("a", "ab", "b",  "a", "a", "a",
#'                   "a", "b", "ab",  "a", "a", "a")
#' resu$Modèle  <- "ANOVA"
#' resu$Pvalue  <- rep(c("0.032", "0.45", "0.018", "0.12"), each = 3)
#' resu$SEM     <- rep(c(10.4, 0.06, 10.7, 0.04), each = 3)
#' resu$PPDS    <- rep(c(30.6, 0.16, 31.5, 0.11), each = 3)
#'
#' # ---- 1. Toutes les périodes ----
#' fMiseEnForme_DataStats(resu, lVar = c("GMQ", "IC"))
#'
#' # ---- 2. Une seule période, avec un titre, en vert ----
#' fMiseEnForme_DataStats(resu, lPeriode = "J14-J28", lVar = c("GMQ", "IC"),
#'                        cCaption = "Résultats de J14 à J28", couleur = "vert")
#'
#' # ---- 3. Un essai avec une seule période : bPeriode = FALSE ----
#' resu_1periode <- subset(resu, Periode == "J0-J14", select = -Periode)
#' fMiseEnForme_DataStats(resu_1periode, bPeriode = FALSE, lVar = c("GMQ", "IC"))
#'
#' @export
fMiseEnForme_DataStats <- function(Data,
                                   NomVarGroupe  = "Groupe",
                                   bPeriode      = TRUE,
                                   NomVarPeriode = "Periode",
                                   lPeriode      = NULL,
                                   lVar          = c("Poids", "GMQ", "CMJ", "IC"),
                                   cCaption      = NULL,
                                   couleur       = "bleu",
                                   iRound        = 2) {
  modele <- c("Mod\u00e8le", "Pvalue", "SEM", "PPDS")
  .verifier_colonnes(Data, c(NomVarGroupe, if (bPeriode) NomVarPeriode,
                             "Variable", "emmean", "Lettres", "SD", modele))
  absentes <- setdiff(lVar, as.character(Data$Variable))
  if (length(absentes) > 0) {
    stop("Absente(s) de la colonne Variable : ", paste(absentes, collapse = ", "),
         "\nVariables disponibles : ",
         paste(unique(as.character(Data$Variable)), collapse = ", "), call. = FALSE)
  }

  groupe  <- as.factor(Data[[NomVarGroupe]])
  periode <- if (bPeriode) .lister_periodes(Data[[NomVarPeriode]], lPeriode)

  # Les deux colonnes (moyenne et écart-type) d'une variable
  colonnes <- function(v, garder) {
    garder <- garder & Data$Variable %in% v
    parGroupe <- vapply(levels(groupe), function(g) {
      l <- which(garder & groupe == g)
      if (length(l) > 1) {
        stop("Plusieurs lignes pour le groupe ", g, " et la variable ", v, ".",
             if (!bPeriode) "\nSi Data contient plusieurs p\u00e9riodes, utiliser bPeriode = TRUE.",
             call. = FALSE)
      }
      if (length(l) == 0) return(c("", ""))
      lettres <- .texte_cellule(Data$Lettres[l])
      c(paste0(.texte_cellule(round(Data$emmean[l], iRound)),
               if (nzchar(lettres)) paste0("<sup>", lettres, "</sup>")),
        .texte_cellule(Data$SD[l]))
    }, character(2))
    premiere <- which(garder)[1]
    resuModele <- vapply(modele, function(m) .texte_cellule(Data[[m]][premiere]), character(1))
    rbind(t(parGroupe), cbind(resuModele, ""))
  }
  bloc <- function(garder) do.call(cbind, lapply(lVar, colonnes, garder = garder))
  blocs <- if (bPeriode) {
    lapply(periode, function(p) bloc(Data[[NomVarPeriode]] %in% p))
  } else {
    list(bloc(rep(TRUE, nrow(Data))))
  }

  .tableau_resultats(blocs,
                     noms = c(levels(groupe), "Mod\u00e8le", "P-value Groupe", "SEM", "PPDS"),
                     periode = periode, lVar = lVar, bN = FALSE,
                     cCaption = cCaption, couleur = couleur)
}
