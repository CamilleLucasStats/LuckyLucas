# ==============================================================================
#  EasyLife.R
#  Petites fonctions qui simplifient la vie : %!in% et as.num.char()
# ==============================================================================

#' Opérateur "n'est pas dans"
#'
#' Le contraire de `%in%` : renvoie TRUE pour chaque élément de `x` qui n'est **pas** dans `y`.
#' Plus lisible que `!(x %in% y)`, surtout dans un filtre.
#'
#' @param x Les valeurs à tester.
#' @param y Les valeurs à exclure.
#'
#' @return Un vecteur de TRUE / FALSE, de la même longueur que `x`.
#'
#' @examples
#' c("a", "b", "c") %!in% c("a", "b")
#'
#' # Enlever une espèce d'un tableau
#' sans_setosa <- iris[iris$Species %!in% "setosa", ]
#' table(sans_setosa$Species)
#'
#' # Avec dplyr :
#' # iris %>% filter(Species %!in% c("setosa", "virginica"))
#'
#' @name pas_dans
#' @aliases NULL %!in%
#' @export
`%!in%` <- function(x, y) {
  !(x %in% y)
}


#' Transformer un facteur en numérique
#'
#' Récupère les vraies valeurs d'un facteur dont les niveaux sont des nombres.
#' Utilisé seul, `as.numeric()` renvoie le numéro des niveaux (1, 2, 3...) et
#' non les valeurs, sans aucun message d'erreur.
#'
#' Les valeurs qui ne sont pas des nombres deviennent NA, avec un
#' avertissement. C'est aussi le cas des nombres écrits avec une virgule
#' ("12,5") : R attend un point.
#'
#' @param x Un facteur ou un vecteur de texte.
#'
#' @return Un vecteur numérique, de la même longueur que `x`.
#'
#' @examples
#' dose <- factor(c("10", "20", "50", "10"))
#'
#' as.numeric(dose)     # piège : 1 2 3 1
#' as.num.char(dose)    # correct : 10 20 50 10
#'
#' @export
as.num.char <- function(x) {
  as.numeric(as.character(x))
}
