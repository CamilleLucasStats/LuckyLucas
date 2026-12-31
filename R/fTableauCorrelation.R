#' Tableau de corrélation Pheatmap
#'
#' Calcule les corrélations de Pearson entre toutes les variables numériques
#' d'un tableau et les affiche en couleurs, de -1 à 1, dans l'ordre des
#' colonnes. Les valeurs manquantes sont ignorées paire de variables par paire
#' de variables.
#'
#' @param Data   Le data.frame. Les colonnes non numériques (texte, facteur,
#'               date) sont mises de côté, avec un message.
#' @param cMain  Titre du graphique.
#' @param cColor Couleurs, de la corrélation -1 à la corrélation 1. Par défaut,
#'               du bleu (négative) au rouge (positive) en passant par le jaune.
#'
#' @return Le graphique s'affiche directement. L'objet pheatmap est renvoyé de
#'   façon invisible.
#' @seealso [HTML_CouleursCCPA]
#'
#' @examples
#' # ---- 1. Toutes les variables numériques (Species est mise de côté) ----
#' fTableauCorrelation(iris)
#'
#' # ---- 2. Quelques variables, avec un titre ----
#' fTableauCorrelation(mtcars[, c("mpg", "hp", "wt", "qsec")],
#'                     cMain = "Corrélations entre caractéristiques")
#'
#' # ---- 3. Couleurs CCPA : vert (négative), blanc, bleu (positive) ----
#' couleurs <- colorRampPalette(c(HTML_CouleursCCPA$secondaire, "white",
#'                                HTML_CouleursCCPA$info))(200)
#' fTableauCorrelation(iris, cColor = couleurs)
#'
#' @export
fTableauCorrelation <- function(Data,
                                cMain  = "",
                                cColor = grDevices::colorRampPalette(
                                  rev(RColorBrewer::brewer.pal(n = 7, name = "RdYlBu"))
                                )(200)) {
  Data <- as.data.frame(Data)

  # Garder seulement les colonnes numériques
  numerique <- vapply(Data, function(x) is.numeric(x) || is.logical(x), logical(1))
  if (any(!numerique)) {
    message("Colonne(s) non num\u00e9rique(s) mise(s) de c\u00f4t\u00e9 : ",
            paste(names(Data)[!numerique], collapse = ", "))
  }
  if (sum(numerique) < 2) {
    stop("Il faut au moins deux colonnes num\u00e9riques pour calculer des ",
         "corr\u00e9lations.", call. = FALSE)
  }

  correlations <- stats::cor(Data[, numerique, drop = FALSE],
                             method = "pearson", use = "pairwise.complete.obs")

  # Chiffres blancs sur les cases foncées, bleu foncé sur les cases claires
  case <- pmin(floor((correlations + 1) / 2 * length(cColor)) + 1, length(cColor))
  fond <- ifelse(is.na(case), "#DDDDDD", cColor[case])
  colChiffres <- vapply(fond, .texte_lisible, character(1), USE.NAMES = FALSE)

  pheatmap::pheatmap(
    correlations,
    main            = cMain,
    color           = cColor,
    breaks          = seq(-1, 1, length.out = length(cColor) + 1),
    legend_breaks   = seq(-1, 1, by = 0.2),
    cluster_rows    = FALSE,  # conserver l'ordre des variables
    cluster_cols    = FALSE,
    display_numbers = TRUE,
    number_color    = colChiffres,
    fontsize        = 12,
    fontsize_col    = 10,
    angle_col       = 45
  )
}
