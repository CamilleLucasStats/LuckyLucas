# ==============================================================================
#  HTML_augmente.R
#  Habillage des rapports R Markdown HTML "augmentés" : sommaire dynamique avec
#  titre, titres modifiables, blocs déplaçables, ajout de textes libres,
#  encadrés, sauvegarde des
#  graphiques interactifs (basé sur le modèle V4)
# ==============================================================================

#' Couleurs par défaut du rapport augmenté (charte CCPA)
#'
#' Liste nommée utilisée par [HTML_augmente()]. Pour changer une couleur,
#' passer seulement celle-ci : `HTML_augmente(couleurs = list(principale = "#004D40"))`.
#'
#' - `principale` : titres h1, encadré "À retenir", valeurs des chiffres clés
#' - `secondaire` : titres h2, sommaire actif, encadré "Recommandations"
#' - `info`       : bouton Enregistrer, encadré "Information"
#' - `accent`     : survol du bouton, encadré "Perspectives"
#' - `alerte`     : encadré "Point de vigilance"
#' - `rouge`      : texte mis en rouge avec la barre de mise en forme
#' @export
HTML_CouleursCCPA <- list(
  principale = "#192C5B",  # titres h1, encadré "À retenir", valeurs des chiffres clés
  secondaire = "#8FC781",  # titres h2, sommaire actif, encadré "Recommandations"
  info       = "#0166B4",  # bouton Enregistrer, encadré "Information"
  accent     = "#A6CE39",  # survol du bouton, encadré "Perspectives"
  alerte     = "#E8A33D",  # encadré "Point de vigilance"
  rouge      = "#D32F2F"   # texte mis en rouge (barre de mise en forme)
)


# ==============================================================================
#  FONCTIONS UTILISATEUR
# ==============================================================================

#' Rapport R Markdown HTML "augmenté"
#'
#' A appeler dans un chunk en haut d'un document R Markdown HTML. Ajoute le
#' logo au-dessus du sommaire, les couleurs de la charte et les fonctions
#' interactives : sommaire dynamique avec titre, titres et textes modifiables,
#' blocs déplaçables et supprimables (Ctrl+Z pour annuler), ajout de textes
#' libres sous les titres, graphiques et tableaux (bouton +), mise en forme
#' du texte sélectionné (gras, italique, rouge), tableaux
#' défilants, encadrés colorés et chiffres clés en conclusion.
#'
#' En sortie Word ou PDF, la fonction ne fait rien.
#'
#' @param logo           Chemin vers une image (png, jpg, svg) ou URL http(s).
#'                       NULL = logo CCPA fourni avec le package ; FALSE = pas de logo.
#'                       Une image locale est intégrée au HTML : le rapport reste
#'                       autonome quand on l'envoie.
#' @param couleurs       Liste nommée pour remplacer tout ou partie des couleurs
#'                       par défaut (voir [HTML_CouleursCCPA]).
#' @param profondeur_toc Nombre de niveaux de titres affichés dans le sommaire.
#' @param hauteur_logo   Hauteur du logo au-dessus du sommaire, en pixels.
#' @param titre_sommaire Afficher le titre du document sous le logo, dans le
#'                       sommaire (clic = retour en haut de page).
#' @param taille_texte   Taille du texte courant (paragraphes, listes, tableaux,
#'                       sommaire), en pixels. NULL = taille par défaut de
#'                       R Markdown (14 px).
#'
#' @return Du HTML inséré dans le document (rien à récupérer).
#' @seealso [HTML_BoutonSauvegarde()]
#' @examples
#' \dontrun{
#' # Dans un chunk du .Rmd :
#' HTML_augmente()
#' HTML_augmente(logo = "mon_logo.png",
#'               couleurs = list(principale = "#004D40", secondaire = "#F9A825"))
#' }
#' @export
HTML_augmente <- function(logo = NULL,
                          couleurs = list(),
                          profondeur_toc = 3,
                          hauteur_logo = 100,
                          titre_sommaire = TRUE,
                          taille_texte = 16) {
  # Rien à injecter pour une sortie Word / PDF
  if (!knitr::is_html_output()) return(invisible(NULL))

  if (is.null(logo)) logo <- .logo_defaut()
  if (isFALSE(logo)) logo <- NULL

  inconnues <- setdiff(names(couleurs), names(HTML_CouleursCCPA))
  if (length(inconnues) > 0) {
    warning("Couleur(s) inconnue(s) ignor\u00e9e(s) : ", paste(inconnues, collapse = ", "),
            "\nNoms accept\u00e9s : ", paste(names(HTML_CouleursCCPA), collapse = ", "))
  }
  couleurs <- utils::modifyList(HTML_CouleursCCPA, as.list(couleurs)[names(couleurs) %in% names(HTML_CouleursCCPA)])

  css_taille <- if (is.null(taille_texte)) "" else
    sprintf("body { font-size: %spx; }", taille_texte)
  css <- paste(.css_variables(couleurs), .css_logo(logo, hauteur_logo), css_taille,
               .css_base, sep = "\n")
  js  <- gsub("{{PROFONDEUR_TOC}}", as.integer(profondeur_toc), .js_base, fixed = TRUE)
  js  <- gsub("{{TITRE_SOMMAIRE}}", tolower(isTRUE(titre_sommaire)), js, fixed = TRUE)

  .html_brut(paste0(
    "<style>\n", css, "\n</style>\n",
    '<script src="https://cdnjs.cloudflare.com/ajax/libs/Sortable/1.15.2/Sortable.min.js"></script>\n',
    "<script>\n", js, "\n</script>"
  ))
}


#' Bouton "Enregistrer" du rapport augmenté
#'
#' A appeler dans le dernier chunk du document, après les graphiques. Le
#' bouton télécharge le rapport avec toutes les modifications faites dans le
#' navigateur ; les graphiques interactifs restent interactifs.
#'
#' @param nom_fichier Nom du fichier HTML téléchargé.
#' @param libelle     Texte du bouton.
#'
#' @return Du HTML inséré dans le document (rien à récupérer).
#' @seealso [HTML_augmente()]
#' @export
HTML_BoutonSauvegarde <- function(nom_fichier = "rapport_modifie.html",
                              libelle = "Enregistrer") {
  if (!knitr::is_html_output()) return(invisible(NULL))

  html <- gsub("{{NOM_FICHIER}}", nom_fichier, .html_sauvegarde, fixed = TRUE)
  html <- gsub("{{LIBELLE}}", libelle, html, fixed = TRUE)
  .html_brut(html)
}


# ==============================================================================
#  FONCTIONS INTERNES (ne pas modifier sauf évolution du modèle)
# ==============================================================================

# Logo CCPA fourni avec le package (inst/logo/Logo_CCPA.png), ou rien
.logo_defaut <- function() {
  f <- system.file("logo", "Logo_CCPA.png", package = "LuckyLucas")
  if (nzchar(f)) f else NULL
}

# Bloc HTML brut transmis tel quel à Pandoc (les scripts externes et images
# sont alors intégrés au fichier final, comme avec ```{=html})
.html_brut <- function(html) {
  knitr::asis_output(paste0("\n\n```{=html}\n", html, "\n```\n\n"))
}

# ---- Outils couleur ----
.melanger <- function(col, avec, part) {
  a <- grDevices::col2rgb(col)[, 1]
  b <- grDevices::col2rgb(avec)[, 1]
  m <- round(a * (1 - part) + b * part)
  grDevices::rgb(m[1], m[2], m[3], maxColorValue = 255)
}
.luminance <- function(col) {
  v <- grDevices::col2rgb(col)[, 1] / 255
  sum(v * c(0.299, 0.587, 0.114))
}
# Fond très clair pour les encadrés
.fond <- function(col) .melanger(col, "#FFFFFF", 0.9)
# Couleur de titre lisible : on assombrit les couleurs claires
.titre <- function(col) if (.luminance(col) > 0.45) .melanger(col, "#000000", 0.35) else col

# ---- Variables CSS générées à partir des couleurs ----
.css_variables <- function(couleurs) {
  lignes <- unlist(lapply(names(couleurs), function(n) {
    col <- couleurs[[n]]
    c(sprintf("  --c-%s: %s;",     n, col),
      sprintf("  --fond-%s: %s;",  n, .fond(col)),
      sprintf("  --titre-%s: %s;", n, .titre(col)))
  }))
  paste0(":root {\n", paste(lignes, collapse = "\n"), "\n}")
}

# ---- Logo au-dessus du sommaire ----
.css_logo <- function(logo, hauteur) {
  if (is.null(logo)) return("")
  if (grepl("^https?://", logo)) {
    src <- logo
  } else if (file.exists(logo)) {
    src <- knitr::image_uri(logo)   # image encodée en base64 dans le HTML
  } else {
    warning("Logo introuvable : ", logo)
    return("")
  }
  sprintf(
    '#TOC::before {
  content: "";
  display: block;
  background-image: url("%s");
  background-size: contain;
  background-repeat: no-repeat;
  background-position: center;
  height: %spx;
  margin-bottom: 15px;
}', src, hauteur)
}


# ---- CSS du modèle (les couleurs passent par les variables ci-dessus) ----
.css_base <- r"---(
/* Titres */
h1, #TOC>ul>li { color: var(--c-principale); }
h2 { color: var(--c-secondaire); }
h3 { color: black; }
#TOC { color: black; }

/* Élément actif du sommaire */
.list-group-item.active,
.list-group-item.active:focus,
.list-group-item.active:hover {
  z-index: 2;
  color: #fff;
  background-color: var(--c-secondaire);
  border-color: var(--c-secondaire);
}

/* Titres en gras dans le sommaire */
#TOC > ul > li > a { font-weight: bold; }
#TOC ul ul a { font-weight: normal; }

/* Titre du document sous le logo */
#TOC .toc-titre {
  font-weight: bold;
  font-size: 1.05em;
  color: var(--c-principale);
  text-align: center;
  padding: 0 10px 12px;
  margin-bottom: 10px;
  border-bottom: 2px solid var(--c-secondaire);
  cursor: pointer;
}

#TOC ul ul { display: none; }
#TOC li.ouvert > ul { display: block; }
#TOC a.list-group-item { border: none; padding: 6px 10px; }
#TOC a.active { color: #fff; }

/* ===== BLOCS DEPLAÇABLES ===== */
.bloc-deplacable { position: relative; margin: 10px 0; }
/* Contrôles des blocs en bas à droite (le haut des graphiques plotly a ses propres boutons) */
.bloc-deplacable > .ctrl {
  position: absolute; bottom: 4px; right: 6px; z-index: 5;
  margin-left: 0; padding: 0 8px; line-height: 24px;
  background: rgba(255,255,255,0.92); border-radius: 12px;
  box-shadow: 0 1px 4px rgba(0,0,0,0.15);
}

.ctrl { opacity: 0; margin-left: 10px; font-size: 16px; font-weight: normal;
        color: #999; user-select: none; }
:hover > .ctrl { opacity: 1; }
.poignee { cursor: grab; }
.suppr { cursor: pointer; }
.suppr:hover { color: red; }
.ajout-texte { cursor: pointer; font-weight: bold; }
.ajout-texte:hover { color: var(--c-secondaire); }

/* Barre de mise en forme du texte sélectionné */
.barre-format {
  position: absolute; z-index: 1000; display: none; gap: 2px;
  background: #333; border-radius: 6px; padding: 3px;
  box-shadow: 0 2px 8px rgba(0,0,0,0.3);
}
.barre-format.visible { display: flex; }
.barre-format button {
  background: transparent; color: #fff; border: none; border-radius: 4px;
  min-width: 28px; height: 28px; font-size: 15px; cursor: pointer; padding: 0 6px;
}
.barre-format button:hover { background: rgba(255,255,255,0.2); }
@media print { .barre-format { display: none !important; } }

/* Textes libres ajoutés dans le navigateur */
p.texte-libre { min-height: 1.6em; }
p.texte-libre:empty::before { content: "Saisir le texte\2026"; color: #aaa; font-style: italic; }
.sortable-ghost { opacity: 0.4; }

/* ===== TABLEAUX LARGES ===== */
.tableau-defilant { overflow-x: auto; max-width: 100%; }
.tableau-defilant table { width: max-content; min-width: 100%; }

/* Sommaire reconstruit */
#TOC ul { list-style: none; padding-left: 15px; }
#TOC a { color: inherit; text-decoration: none; }

/* ===== BLOCS MODIFIABLES ===== */
[contenteditable]:hover { outline: 1px dashed #ccc; }
[contenteditable]:focus { outline: 1px solid var(--c-secondaire); }

/* ===== TITRES MODIFIABLES ===== */
.titre-texte { cursor: text; border-radius: 3px; }
.titre-texte:empty::before { content: "Sans titre"; color: #bbb; }

/* ===== CONCLUSION : ENCADRÉS COLORÉS ===== */
.encadre, .btn-ajout,
.encadre.cle,         .btn-ajout.cle         { --c: var(--c-principale); --fond: var(--fond-principale); --titre: var(--titre-principale); }
.encadre.reco,        .btn-ajout.reco        { --c: var(--c-secondaire); --fond: var(--fond-secondaire); --titre: var(--titre-secondaire); }
.encadre.info,        .btn-ajout.info        { --c: var(--c-info);       --fond: var(--fond-info);       --titre: var(--titre-info); }
.encadre.attention,   .btn-ajout.attention   { --c: var(--c-alerte);     --fond: var(--fond-alerte);     --titre: var(--titre-alerte); }
.encadre.perspective, .btn-ajout.perspective { --c: var(--c-accent);     --fond: var(--fond-accent);     --titre: var(--titre-accent); }

.encadre {
  border-left: 6px solid var(--c);
  background: var(--fond);
  border-radius: 0 8px 8px 0;
  padding: 14px 22px 6px 20px;
  -webkit-print-color-adjust: exact; print-color-adjust: exact;
}
.encadre-titre {
  display: flex; align-items: center; gap: 10px;
  font-weight: bold; font-size: 1.15em;
  color: var(--titre);
  margin-bottom: 8px;
}
.encadre-icone { cursor: pointer; font-size: 1.2em; transition: transform 0.15s; }
.encadre-icone:hover { transform: scale(1.25); }
.encadre p:last-child, .encadre ul:last-child { margin-bottom: 8px; }

/* Chiffres clés */
.chiffres-cles {
  display: grid;
  grid-template-columns: repeat(auto-fit, minmax(160px, 1fr));
  gap: 15px;
}
.chiffre {
  background: #fff;
  border: 1px solid #e3e3e3;
  border-top: 4px solid var(--c-secondaire);
  border-radius: 8px;
  padding: 15px 10px;
  text-align: center;
}
.chiffre p { margin: 0; }
.chiffre .valeur  { display: block; font-size: 2.2em; font-weight: bold; color: var(--c-principale); line-height: 1.1; }
.chiffre .libelle { display: block; color: #555; font-size: 0.95em; margin-top: 6px; }

/* Barre d'ajout d'encadrés (non sauvegardée, non imprimée) */
.barre-ajout {
  display: flex; flex-wrap: wrap; gap: 8px;
  margin: 20px 0;
  opacity: 0.4; transition: opacity 0.2s;
}
.barre-ajout:hover, .barre-ajout:focus-within { opacity: 1; }
.btn-ajout {
  border: 1px dashed var(--c); color: var(--titre); background: transparent;
  border-radius: 20px; padding: 4px 12px; font-size: 13px; cursor: pointer;
}
.btn-ajout:hover { background: var(--fond); }
@media print { .barre-ajout { display: none; } }

/* ===== BOUTON SAUVEGARDE ===== */
.zone-save { text-align: center; margin: 50px 0 300px 0; }
#btn-save {
  display: inline-flex; align-items: center; gap: 10px;
  padding: 16px 32px;
  background: var(--c-info); color: #fff;
  border: none; border-radius: 50px;
  font-size: 18px; font-weight: 500; cursor: pointer;
  box-shadow: 0 4px 12px rgba(0,0,0,0.25);
  transition: background 0.2s, transform 0.2s;
}
#btn-save svg { width: 22px; height: 22px; }
#btn-save:hover { background: var(--c-accent); transform: translateY(-2px); }
@media print { .zone-save { display: none; } }
)---"


# ---- JavaScript du modèle ----
.js_base <- r"---(
window.addEventListener("load", function () {
  var PROFONDEUR_TOC = {{PROFONDEUR_TOC}};
  var TITRE_SOMMAIRE = {{TITRE_SOMMAIRE}};
  var forcee = null;
  var pile = [];
  var memo;

  function titre(s) {
    return s.querySelector(":scope > h1, :scope > h2, :scope > h3, :scope > h4");
  }

  function controles(onSuppr, onAjout) {
    var c = document.createElement("span");
    c.className = "ctrl";
    c.innerHTML =
      (onAjout ? '<span class="ajout-texte" title="Ajouter un texte en dessous">+</span> ' : '') +
      '<span class="poignee" title="D\u00E9placer">\u283F</span> ' +
      '<span class="suppr" title="Supprimer">\u2715</span>';
    c.querySelector(".suppr").onclick = onSuppr;
    if (onAjout) c.querySelector(".ajout-texte").onclick = onAjout;
    return c;
  }

  // Ajoute un paragraphe modifiable (déplaçable, supprimable) juste après "apres"
  function ajouterTexte(apres) {
    var p = document.createElement("p");
    p.className = "texte-libre";
    p.setAttribute("contenteditable", "true");
    apres.after(p);
    var bloc = emballer(p);
    activerTri(bloc.parentNode);
    p.focus();
  }

  // Renumérotation (1, 1.1, 1.2, 2...)
  function renumeroter(conteneur, prefixe) {
    var i = 0;
    conteneur.querySelectorAll(":scope > div.section").forEach(function (s) {
      i++;
      var num = prefixe + i;
      var sp = titre(s).querySelector(".header-section-number");
      if (sp) sp.textContent = num;
      renumeroter(s, num + ".");
    });
  }

  // Reconstruction du sommaire
  function construireTOC(conteneur, niveau) {
    if (niveau > PROFONDEUR_TOC) return null;
    var ul = document.createElement("ul");
    conteneur.querySelectorAll(":scope > div.section").forEach(function (s) {
      var h = titre(s).cloneNode(true);
      h.querySelectorAll(".ctrl").forEach(function (e) { e.remove(); });
      var a = document.createElement("a");
      a.href = "#" + s.id;
      a.className = "list-group-item";
      a.textContent = h.textContent.trim();
      var li = document.createElement("li");
      li.appendChild(a);
      var sub = construireTOC(s, niveau + 1);
      if (sub) li.appendChild(sub);
      ul.appendChild(li);
    });
    return ul.children.length ? ul : null;
  }

  var racine = document.querySelector("div.section").parentNode;

  // Surbrillance du sommaire
  function surbrillance() {
    var toc = document.getElementById("TOC");
    if (!toc) return;
    var courante = null;

    document.querySelectorAll("div.section").forEach(function (s) {
      var h = titre(s);
      if (h && h.getBoundingClientRect().top <= 10) courante = s;
    });

    // Tout en bas de la page : dernière section
    if (window.innerHeight + window.scrollY >= document.documentElement.scrollHeight - 5) {
      var toutes = racine.querySelectorAll(":scope > div.section");
      courante = toutes[toutes.length - 1];
    }

    // Titre cliqué dans le sommaire : prioritaire
    if (forcee) {
      var f = document.getElementById(forcee);
      if (f) courante = f;
    }

    toc.querySelectorAll("a.active").forEach(function (a) { a.classList.remove("active"); });
    toc.querySelectorAll("li.ouvert").forEach(function (li) { li.classList.remove("ouvert"); });
    if (!courante) return;
    var a = toc.querySelector('a[href="#' + CSS.escape(courante.id) + '"]');
    if (!a) return;
    a.classList.add("active");
    for (var e = a.parentNode; e && e.id !== "TOC"; e = e.parentNode) {
      if (e.tagName === "LI") e.classList.add("ouvert");
    }
  }

  // Titre du document affiché dans le sommaire
  function titreSommaire() {
    if (!TITRE_SOMMAIRE) return null;
    var t = document.querySelector("#header .title");
    if (!t) return null;
    var d = document.createElement("div");
    d.className = "toc-titre";
    d.textContent = t.textContent.trim();
    d.title = "Revenir en haut";
    d.onclick = function () { window.scrollTo({ top: 0, behavior: "smooth" }); };
    return d;
  }

  function miseAJour() {
    renumeroter(racine, "");
    var toc = document.getElementById("TOC");
    var ul = construireTOC(racine, 1);
    if (toc && ul) {
      toc.innerHTML = "";
      var tt = titreSommaire();
      if (tt) toc.appendChild(tt);
      toc.appendChild(ul);
    }
    surbrillance();
  }

  // Suppression + annulation (Ctrl+Z)
  function supprimer(el) {
    pile.push({ el: el, parent: el.parentNode, suivant: el.nextSibling });
    el.remove();
    miseAJour();
  }

  document.addEventListener("keydown", function (e) {
    if ((e.ctrlKey || e.metaKey) && e.key.toLowerCase() === "z") {
      if (e.target.isContentEditable) return;
      var a = pile.pop();
      if (!a) return;
      e.preventDefault();
      a.parent.insertBefore(a.el, a.suivant);
      miseAJour();
    }
  });

  // 0. Titres et sous-titres modifiables
  //    Seul le texte est modifiable : le numéro et les contrôles restent intacts
  function rendreTitreModifiable(h) {
    if (h.querySelector(".titre-texte")) return;   // fichier déjà sauvegardé
    var num = h.querySelector(":scope > .header-section-number");
    var span = document.createElement("span");
    span.className = "titre-texte";
    Array.from(h.childNodes).forEach(function (n) {
      if (n === num || (n.classList && n.classList.contains("ctrl"))) return;
      span.appendChild(n);
    });
    var premier = span.firstChild;
    if (premier && premier.nodeType === 3) {
      premier.textContent = premier.textContent.replace(/^\s+/, "");
    }
    if (num) num.after(" ", span); else h.prepend(span);
    span.setAttribute("contenteditable", "true");
  }

  document.querySelectorAll("div.section").forEach(function (s) {
    var h = titre(s);
    if (h) rendreTitreModifiable(h);
  });

  // En-tête du document (titre, sous-titre, auteur, date)
  document.querySelectorAll(
    "#header .title, #header .subtitle, #header .author, #header .date"
  ).forEach(function (el) { el.setAttribute("contenteditable", "true"); });

  function estTitre(el) {
    return el && el.nodeType === 1 &&
           (el.classList.contains("titre-texte") || el.closest("#header"));
  }

  // Entrée : valide la saisie au lieu d'ajouter une ligne
  document.addEventListener("keydown", function (e) {
    if (e.key === "Enter" && estTitre(e.target)) {
      e.preventDefault();
      e.target.blur();
    }
  });

  // Mise à jour du sommaire pendant la frappe
  document.addEventListener("input", function (e) {
    if (!estTitre(e.target)) return;
    if (e.target.classList.contains("title")) {
      document.title = e.target.textContent.trim();
      var tt = document.querySelector("#TOC .toc-titre");
      if (tt) tt.textContent = document.title;
    } else {
      miseAJour();
    }
  });

  // Titre vidé : on remet un texte par défaut
  document.addEventListener("focusout", function (e) {
    if (estTitre(e.target) && !e.target.textContent.trim()) {
      e.target.textContent = "Sans titre";
      miseAJour();
    }
  });

  // Collage dans un titre : texte brut uniquement, sur une ligne
  document.addEventListener("paste", function (e) {
    if (!estTitre(e.target.nodeType === 1 ? e.target : e.target.parentElement)) return;
    e.preventDefault();
    var t = (e.clipboardData || window.clipboardData).getData("text/plain");
    document.execCommand("insertText", false, t.replace(/\s+/g, " ").trim());
  });

  // 1. Sections (titre + contenu)
  document.querySelectorAll("div.section").forEach(function (s) {
    titre(s).appendChild(controles(function () {
      if (confirm("Supprimer cette section et tout son contenu ?")) {
        supprimer(s);
      }
    }, function () { ajouterTexte(titre(s)); }));
  });

  // 1.2 Séparer les graphiques groupés dans un même paragraphe
  document.querySelectorAll("p").forEach(function (p) {
    var imgs = p.querySelectorAll(":scope > img");
    if (imgs.length > 1) {
      imgs.forEach(function (img) {
        var np = document.createElement("p");
        p.parentNode.insertBefore(np, p);
        np.appendChild(img);
      });
      if (p.textContent.trim() === "") p.remove();
    }
  });

  // 1.3 Blocs déjà existants (fichier rouvert après sauvegarde)
  document.querySelectorAll(".bloc-deplacable").forEach(function (b) {
    b.prepend(controles(function () { supprimer(b); },
                        function () { ajouterTexte(b); }));
  });

  // 1.4 Tableaux défilants horizontalement
  document.querySelectorAll(".main-container table").forEach(function (t) {
    if (t.parentNode.classList.contains("tableau-defilant")) return;
    var w = document.createElement("div");
    w.className = "tableau-defilant";
    t.parentNode.insertBefore(w, t);
    w.appendChild(t);
  });

  // 1.5 Encadrés de conclusion
  var TYPES_ENCADRE = {
    cle:         { icone: "\uD83D\uDD11", titre: "\u00C0 retenir" },
    reco:        { icone: "\u2705", titre: "Recommandations" },
    info:        { icone: "\u2139\uFE0F", titre: "Information" },
    attention:   { icone: "\u26A0\uFE0F", titre: "Point de vigilance" },
    perspective: { icone: "\uD83D\uDD2D", titre: "Perspectives" }
  };
  var ORDRE_TYPES = Object.keys(TYPES_ENCADRE);

  function typeEncadre(enc) {
    for (var i = 0; i < ORDRE_TYPES.length; i++) {
      if (enc.classList.contains(ORDRE_TYPES[i])) return ORDRE_TYPES[i];
    }
    enc.classList.add("cle");
    return "cle";
  }

  // Clic sur l'icône : passe au style suivant
  function changerType(enc) {
    var ancien = typeEncadre(enc);
    var nouveau = ORDRE_TYPES[(ORDRE_TYPES.indexOf(ancien) + 1) % ORDRE_TYPES.length];
    enc.classList.remove(ancien);
    enc.classList.add(nouveau);
    enc.querySelector(".encadre-icone").textContent = TYPES_ENCADRE[nouveau].icone;
    var txt = enc.querySelector(".encadre-texte");
    // Titre par défaut : on le met à jour ; titre personnalisé : on le garde
    if (txt.textContent.trim() === TYPES_ENCADRE[ancien].titre) {
      txt.textContent = TYPES_ENCADRE[nouveau].titre;
    }
  }

  function preparerEncadre(enc) {
    var t = typeEncadre(enc);
    var entete = enc.querySelector(":scope > .encadre-titre");
    if (!entete) {
      entete = document.createElement("div");
      entete.className = "encadre-titre";
      entete.innerHTML = '<span class="encadre-icone"></span>' +
                         '<span class="encadre-texte" contenteditable="true"></span>';
      entete.querySelector(".encadre-texte").textContent =
        enc.dataset.titre || TYPES_ENCADRE[t].titre;
      enc.prepend(entete);
    }
    var ic = entete.querySelector(".encadre-icone");
    ic.textContent = TYPES_ENCADRE[t].icone;
    ic.title = "Cliquer pour changer le style de l'encadr\u00E9";
    ic.onclick = function () { changerType(enc); };
  }

  document.querySelectorAll(".encadre").forEach(preparerEncadre);

  // Emballe un élément dans un bloc déplaçable/supprimable
  function emballer(el) {
    var bloc = document.createElement("div");
    bloc.className = "bloc-deplacable";
    el.parentNode.insertBefore(bloc, el);
    bloc.appendChild(el);
    bloc.prepend(controles(function () { supprimer(bloc); },
                           function () { ajouterTexte(bloc); }));
    return bloc;
  }

  // Boutons d'ajout d'encadrés dans la conclusion
  document.querySelectorAll("div.section.conclusion").forEach(function (sec) {
    var barre = document.createElement("div");
    barre.className = "barre-ajout";
    ORDRE_TYPES.forEach(function (t) {
      var b = document.createElement("button");
      b.type = "button";
      b.className = "btn-ajout " + t;
      b.textContent = "+ " + TYPES_ENCADRE[t].titre;
      b.onclick = function () {
        var enc = document.createElement("div");
        enc.className = "encadre " + t;
        enc.innerHTML = '<p contenteditable="true">Saisir le texte\u2026</p>';
        sec.insertBefore(enc, barre);
        preparerEncadre(enc);
        emballer(enc);
        var p = enc.querySelector("p");
        p.focus();
        var r = document.createRange();
        r.selectNodeContents(p);
        var sel = window.getSelection();
        sel.removeAllRanges();
        sel.addRange(r);
      };
      barre.appendChild(b);
    });
    // Placée après le contenu direct, avant d'éventuelles sous-sections
    sec.insertBefore(barre, sec.querySelector(":scope > div.section"));
  });

  // 2. Tableaux, graphiques, encadrés et chiffres clés
  var cibles = document.querySelectorAll(
    "table, div.figure, p:has(> img), .html-widget, .encadre, .chiffres-cles"
  );
  cibles.forEach(function (el) {
    // Tableau : on emballe son cadre défilant, pour pouvoir le déplacer dans la section
    if (el.tagName === "TABLE" && el.parentNode.classList.contains("tableau-defilant")) {
      el = el.parentNode;
    }
    if (el.closest(".bloc-deplacable") ||
        (el.closest(".html-widget") && el !== el.closest(".html-widget"))) return;
    emballer(el);
  });

  // 3. Glisser-déposer dans chaque conteneur
  var conteneurs = new Set([racine]);
  document.querySelectorAll("div.section, .bloc-deplacable").forEach(function (e) {
    if (e.parentNode) conteneurs.add(e.parentNode);
  });
  document.querySelectorAll("div.section.conclusion").forEach(function (c) {
    conteneurs.add(c);
  });
  var tries = new Set();
  function activerTri(c) {
    if (!c || tries.has(c)) return;
    tries.add(c);
    new Sortable(c, {
      animation: 150,
      handle: ".poignee",
      draggable: ".bloc-deplacable, div.section",
      onStart: function (evt) {
        memo = { el: evt.item, parent: evt.item.parentNode,
                 suivant: evt.item.nextSibling };
      },
      onEnd: function () {
        pile.push(memo);
        miseAJour();
      }
    });
  }
  conteneurs.forEach(activerTri);

  // 4. Textes modifiables
  document.querySelectorAll(
    ".main-container p, .main-container li, .main-container td, .main-container th"
  ).forEach(function (el) {
    if (el.closest("#TOC") || el.querySelector("img, .html-widget")) return;
    el.setAttribute("contenteditable", "true");
  });

  // 5. Clic dans le sommaire : sélection forcée
  document.addEventListener("click", function (e) {
    var a = e.target.closest("#TOC a");
    if (a) {
      forcee = a.getAttribute("href").slice(1);
      surbrillance();
    }
  });
  ["wheel", "touchmove", "keydown"].forEach(function (ev) {
    window.addEventListener(ev, function () { forcee = null; });
  });

  // 6. Mise en forme du texte sélectionné (gras, italique, rouge)
  var rouge = getComputedStyle(document.documentElement)
                .getPropertyValue("--c-rouge").trim() || "#D32F2F";
  var FORMATS = [
    { label: "<b>G</b>", titre: "Gras (Ctrl+B)", cmd: "bold" },
    { label: "<i>I</i>", titre: "Italique (Ctrl+I)", cmd: "italic" },
    { label: '<b style="border-bottom: 4px solid ' + rouge + '; padding: 0 3px; line-height: 1.1">A</b>',
      titre: "Texte en rouge", cmd: "foreColor", val: rouge },
    { label: '<span style="text-decoration: line-through">T</span>',
      titre: "Texte normal (enlever la mise en forme)", cmd: "removeFormat" }
  ];

  var barreFormat = document.createElement("div");
  barreFormat.className = "barre-format";
  FORMATS.forEach(function (f) {
    var bt = document.createElement("button");
    bt.type = "button";
    bt.innerHTML = f.label;
    bt.title = f.titre;
    // mousedown + preventDefault : la sélection reste active
    bt.addEventListener("mousedown", function (e) {
      e.preventDefault();
      document.execCommand("styleWithCSS", false, true);
      document.execCommand(f.cmd, false, f.val || null);
    });
    barreFormat.appendChild(bt);
  });
  document.body.appendChild(barreFormat);

  function placerBarreFormat() {
    var sel = window.getSelection();
    if (!sel.rangeCount || sel.isCollapsed) { barreFormat.classList.remove("visible"); return; }
    var n = sel.anchorNode;
    var el = n && (n.nodeType === 1 ? n : n.parentElement);
    var ed = el && el.closest('[contenteditable="true"]');
    if (!ed || ed.closest("#TOC")) { barreFormat.classList.remove("visible"); return; }
    var r = sel.getRangeAt(0).getBoundingClientRect();
    barreFormat.classList.add("visible");
    var gauche = r.left + window.scrollX + r.width / 2 - barreFormat.offsetWidth / 2;
    barreFormat.style.left = Math.max(5, gauche) + "px";
    barreFormat.style.top = (r.top + window.scrollY - barreFormat.offsetHeight - 8) + "px";
  }
  document.addEventListener("selectionchange", function () {
    window.requestAnimationFrame(placerBarreFormat);
  });

  window.addEventListener("scroll", surbrillance);
  miseAJour();
});
)---"


# ---- Bouton de sauvegarde ----
.html_sauvegarde <- r"---(
<div class="zone-save">
<button id="btn-save" onclick="sauvegarder()">
  <svg width="18" height="18" viewBox="0 0 24 24" fill="none" stroke="currentColor"
       stroke-width="2" stroke-linecap="round" stroke-linejoin="round">
    <path d="M21 15v4a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2v-4"/>
    <polyline points="7 10 12 15 17 10"/>
    <line x1="12" y1="15" x2="12" y2="3"/>
  </svg>
  {{LIBELLE}}
</button>
</div>

<script>
// Exécuté pendant la lecture de la page, AVANT le dessin des graphiques :
// on garde une copie vierge de chaque widget
var WIDGETS_VIERGES = {};
document.querySelectorAll(".html-widget").forEach(function (w) {
  if (w.id) WIDGETS_VIERGES[w.id] = w.cloneNode(true);
});

function sauvegarder() {
  var copie = document.documentElement.cloneNode(true);
  copie.querySelectorAll(".ctrl, .barre-ajout, .barre-format").forEach(function (e) { e.remove(); });

  // Textes libres laissés vides : non conservés
  copie.querySelectorAll(".texte-libre").forEach(function (p) {
    if (!p.textContent.trim()) (p.closest(".bloc-deplacable") || p).remove();
  });

  // Graphiques interactifs : on remet la version vierge pour qu'ils
  // soient redessinés (et redeviennent interactifs) à l'ouverture
  copie.querySelectorAll(".html-widget").forEach(function (w) {
    var vierge = WIDGETS_VIERGES[w.id];
    if (vierge) {
      w.replaceWith(vierge.cloneNode(true));
    } else {
      w.classList.remove("html-widget-static-bound");
      w.innerHTML = "";
    }
  });

  var blob = new Blob(["<!DOCTYPE html>\n" + copie.outerHTML],
                      { type: "text/html;charset=utf-8" });
  var lien = document.createElement("a");
  lien.href = URL.createObjectURL(blob);
  lien.download = "{{NOM_FICHIER}}";
  lien.click();
  URL.revokeObjectURL(lien.href);
}
</script>
)---"
