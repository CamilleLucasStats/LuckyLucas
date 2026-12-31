#' Tableau mis en forme aux couleurs CCPA (HTML)
#'
#' Met en forme un data.frame : ligne de titre colorée, une ligne sur deux
#' teintée, bordures verticales entre les colonnes. Il suffit de choisir
#' `couleur = "bleu"` (par défaut) ou `couleur = "vert"`.
#'
#' @param Data       Le data.frame à mettre en forme.
#' @param cCaption   Titre du tableau (NULL = pas de titre).
#' @param couleur    Couleur du tableau : "bleu" (par défaut) ou "vert" pour les
#'                   couleurs de la charte CCPA (voir [HTML_CouleursCCPA]), ou
#'                   n'importe quelle couleur R ("#E8A33D", "darkred"...). La
#'                   teinte des lignes et la couleur du texte de titre (blanc ou
#'                   bleu foncé) s'adaptent automatiquement.
#' @param colTitre,colLigneImp,colLignePair Pour aller plus loin : couleur de la
#'                   ligne de titre, des lignes impaires et des lignes paires.
#'                   NULL = couleur déduite de `couleur`.
#' @param bRownames  TRUE si le tableau affiche des noms de lignes : ajuste le
#'                   nombre de barres verticales.
#' @param bTitreCol1 TRUE pour mettre la première colonne au format titre.
#'
#' @return Un tableau kableExtra, que l'on peut continuer à modifier avec les
#'   fonctions de kableExtra.
#' @seealso [HTML_CouleursCCPA], [HTML_augmente()]
#'
#' @examples
#' df <- head(iris, 5)
#'
#' # ---- 1. Tableau bleu CCPA (par défaut) ----
#' fBeautifullTableBase(df)
#'
#' # ---- 2. Tableau vert CCPA, avec un titre ----
#' fBeautifullTableBase(df, cCaption = "Mesures des iris", couleur = "vert")
#'
#' # ---- 3. Première colonne au format titre ----
#' resume <- aggregate(Sepal.Length ~ Species, data = iris, FUN = mean)
#' resume$Effectif <- as.vector(table(iris$Species))
#' names(resume) <- c("Espèce", "Longueur moyenne", "Effectif")
#' fBeautifullTableBase(resume, bTitreCol1 = TRUE)
#'
#' # ---- 4. Tableau avec des noms de lignes ----
#' fBeautifullTableBase(head(mtcars[, 1:4]), bRownames = TRUE)
#'
#' # ---- 5. Une autre couleur ----
#' fBeautifullTableBase(df, couleur = "#E8A33D")
#'
#' # Changer seulement la couleur des lignes impaires
#' fBeautifullTableBase(df, colLigneImp = "#F2F2F2")
#'
#' @export
fBeautifullTableBase <- function(Data,
                                 cCaption     = NULL,
                                 couleur      = "bleu",
                                 colTitre     = NULL,
                                 colLigneImp  = NULL,
                                 colLignePair = NULL,
                                 bRownames    = FALSE,
                                 bTitreCol1   = FALSE) {
  # Couleurs : celles de la palette, sauf si elles sont précisées
  palette <- .palette_tableau(couleur)
  if (is.null(colTitre))     colTitre     <- palette$titre
  if (is.null(colLigneImp))  colLigneImp  <- palette$impaire
  if (is.null(colLignePair)) colLignePair <- palette$paire
  colTexteTitre <- .texte_lisible(colTitre)

  nLig <- nrow(Data)
  nCol <- ncol(Data)

  Tableau <- kableExtra::kbl(Data,
                             align   = c("l", rep("c", nCol - 1)),
                             caption = cCaption)
  Tableau <- kableExtra::kable_classic(Tableau, "striped",
                                       full_width = FALSE, html_font = "Cambria")

  # Ligne de titre
  Tableau <- kableExtra::row_spec(Tableau, 0, bold = TRUE, color = colTexteTitre,
                                  background = colTitre, align = "center")

  # Couleurs des lignes (un tableau d'une seule ligne n'a pas de ligne paire)
  if (nLig >= 1) {
    Tableau <- kableExtra::row_spec(Tableau, seq(1, nLig, by = 2),
                                    color = "black", background = colLigneImp)
  }
  if (nLig >= 2) {
    Tableau <- kableExtra::row_spec(Tableau, seq(2, nLig, by = 2),
                                    color = "black", background = colLignePair)
  }

  # Position et bordures verticales
  Tableau <- kableExtra::kable_styling(Tableau, position = "center", font_size = 18)
  if (nLig >= 1 && nCol >= 2) {
    derniere <- if (bRownames) nCol else nCol - 1
    Tableau <- kableExtra::column_spec(Tableau, 2:derniere,
                                       border_left = TRUE, border_right = TRUE)
  }

  # Première colonne au format titre
  if (bTitreCol1 && nLig >= 1) {
    Tableau <- kableExtra::column_spec(Tableau, 1, background = colTitre,
                                       color = colTexteTitre)
  }

  Tableau
}


# ---- Fonctions internes ------------------------------------------------------

# Couleurs du tableau à partir de "bleu", "vert" ou d'une couleur R
.palette_tableau <- function(couleur) {
  if (identical(couleur, "bleu")) {
    list(titre   = HTML_CouleursCCPA$principale,
         impaire = .eclaircir(HTML_CouleursCCPA$info, 0.15),
         paire   = "#FFFFFF")
  } else if (identical(couleur, "vert")) {
    list(titre   = HTML_CouleursCCPA$secondaire,
         impaire = .eclaircir(HTML_CouleursCCPA$secondaire, 0.25),
         paire   = "#FFFFFF")
  } else {
    valide <- is.character(couleur) && length(couleur) == 1 && !is.na(couleur) &&
      !inherits(try(grDevices::col2rgb(couleur), silent = TRUE), "try-error")
    if (!valide) {
      stop("`couleur` doit \u00eatre \"bleu\", \"vert\" ou une couleur R ",
           "(ex. \"#E8A33D\", \"darkred\").", call. = FALSE)
    }
    list(titre = couleur, impaire = .eclaircir(couleur, 0.2), paire = "#FFFFFF")
  }
}

# Mélange une couleur avec du blanc (part = proportion de couleur gardée)
.eclaircir <- function(couleur, part) {
  rgb <- grDevices::col2rgb(couleur)[, 1]
  grDevices::rgb(t(round(255 - (255 - rgb) * part)), maxColorValue = 255)
}

# Texte blanc sur fond foncé, bleu foncé CCPA sur fond clair
.texte_lisible <- function(fond) {
  x <- grDevices::col2rgb(fond)[, 1] / 255
  x <- ifelse(x <= 0.03928, x / 12.92, ((x + 0.055) / 1.055)^2.4)
  luminance <- sum(x * c(0.2126, 0.7152, 0.0722))
  if (luminance > 0.25) HTML_CouleursCCPA$principale else "white"
}
