# ==============================================================================
#  fMiseEnForme_interne.R
#  Fonctions internes communes à fMiseEnForme_DataBrutes() et
#  fMiseEnForme_DataStats() : non visibles par l'utilisateur du package
# ==============================================================================

# Assemble les blocs (une matrice de texte par période) et met en forme.
# periode = NULL : un seul bloc, sans colonne Période. bN : 1ère colonne = n
.tableau_resultats <- function(blocs, noms, periode, lVar, bN, cCaption, couleur) {
  bPeriode <- !is.null(periode)
  contenu <- NULL
  entete  <- NULL   # ligne du haut : largeur de chaque titre
  titres  <- NULL   # ligne colorée
  for (k in seq_along(blocs)) {
    if (bPeriode) {
      contenu <- cbind(contenu, rep("", length(noms)))
      entete  <- c(entete, "P\u00e9riode" = 1)
      titres  <- c(titres, periode[k])
    }
    if (k == 1) {
      contenu <- cbind(contenu, noms)
      entete  <- c(entete, "Groupe" = 1)
      titres  <- c(titres, "")
    }
    contenu <- cbind(contenu, blocs[[k]])
    entete  <- c(entete, if (bN) c(n = 1), stats::setNames(rep(2, length(lVar)), lVar))
    titres  <- c(titres, if (bN) "", rep(c("\u00b5", "\u03c3"), length(lVar)))
  }
  # "<0.001" ou "<5%" : à écrire &lt; car les cellules contiennent du HTML
  contenu <- gsub("<(?=[ =.0-9])", "&lt;", contenu, perl = TRUE)
  dimnames(contenu) <- list(NULL, titres)

  palette <- .palette_tableau(couleur)
  nLig <- nrow(contenu)
  nCol <- ncol(contenu)

  Tableau <- kableExtra::kbl(contenu, align = c("l", rep("c", nCol - 1)),
                             caption = cCaption, escape = FALSE)
  Tableau <- kableExtra::kable_classic(Tableau, "striped",
                                       full_width = FALSE, html_font = "Cambria")
  Tableau <- kableExtra::add_header_above(Tableau, entete, bold = TRUE,
                                          background = "white")
  Tableau <- kableExtra::row_spec(Tableau, 0, bold = TRUE, align = "center",
                                  color = .texte_lisible(palette$titre),
                                  background = palette$titre)
  Tableau <- kableExtra::row_spec(Tableau, seq(1, nLig, by = 2),
                                  color = "black", background = palette$impaire)
  Tableau <- kableExtra::row_spec(Tableau, seq(2, nLig, by = 2),
                                  color = "black", background = palette$paire)
  Tableau <- kableExtra::kable_styling(Tableau, position = "center", font_size = 18)
  kableExtra::column_spec(Tableau, 2:(nCol - 1), border_left = TRUE, border_right = TRUE)
}

# Texte d'une cellule : vide si manquant, 4 décimales au plus pour un nombre
.texte_cellule <- function(x) {
  if (is.numeric(x)) {
    texte <- as.character(round(x, 4))
    texte[!is.na(x) & x > 0 & x < 0.0001] <- "<0.0001"
  } else {
    texte <- as.character(x)
  }
  texte[is.na(x)] <- ""
  texte
}

# Périodes à afficher : celles demandées, sinon toutes
.lister_periodes <- function(x, lPeriode) {
  disponibles <- levels(droplevels(as.factor(x)))
  if (is.null(lPeriode)) return(disponibles)
  absentes <- setdiff(as.character(lPeriode), disponibles)
  if (length(absentes) > 0) {
    stop("P\u00e9riode(s) absente(s) de Data : ", paste(absentes, collapse = ", "),
         "\nP\u00e9riodes disponibles : ", paste(disponibles, collapse = ", "),
         call. = FALSE)
  }
  as.character(lPeriode)
}

# Arrête la fonction si des colonnes manquent
.verifier_colonnes <- function(Data, colonnes) {
  absentes <- setdiff(colonnes, names(Data))
  if (length(absentes) > 0) {
    stop("Colonne(s) absente(s) de Data : ", paste(absentes, collapse = ", "),
         call. = FALSE)
  }
}
