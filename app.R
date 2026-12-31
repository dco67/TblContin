library(shiny)
library(bslib)
library(ggplot2)
library(rhandsontable)

# Exemples repris de l’application initiale.
exemple <- function(titre, effectifs, ligne, colonne, description) {
  list(titre = titre, t = as.matrix(effectifs), ligne = ligne,
       colonne = colonne, description = description)
}

exemples <- list(
  cheveux = exemple("Couleur des cheveux × couleur des yeux",
    apply(datasets::HairEyeColor, c(1, 2), sum), "Cheveux", "Yeux",
    "592 étudiants répartis selon leurs couleurs de cheveux et d’yeux. Les effectifs sont regroupés sur les sexes."),
  titanic = exemple("Titanic – classe × sexe",
    apply(datasets::Titanic, c(1, 2), sum), "Classe ou équipage", "Sexe",
    "2 201 personnes à bord. Ce tableau croise la classe ou l’appartenance à l’équipage et le sexe."),
  berkeley = exemple("Berkeley – admission × sexe",
    apply(datasets::UCBAdmissions, c(1, 2), sum), "Admission", "Sexe",
    "Candidatures à Berkeley en 1973. Les six départements sont regroupés dans ce tableau."),
  arthrite = exemple("Arthrite – traitement × amélioration",
    matrix(c(29, 7, 7, 13, 7, 21), 2, byrow = TRUE,
           dimnames = list(c("Placebo", "Traitement"), c("Aucune", "Légère", "Marquée"))),
    "Traitement", "Amélioration",
    "84 patients, classés selon leur traitement et le degré d’amélioration des symptômes (jeu Arthritis du package vcd)."),
  punition = exemple("Scolarité × attitude envers la punition",
    matrix(c(109, 44, 13, 324, 56, 17), 2, byrow = TRUE,
           dimnames = list(c("Positive", "Négative"), c("Primaire", "Secondaire", "Supérieur"))),
    "Attitude", "Scolarité", "Tableau repris de l’application d’origine.")
)

noms_exemples <- c(cheveux = "Cheveux et yeux", titanic = "Titanic",
                   berkeley = "Admissions à Berkeley", arthrite = "Arthrite",
                   punition = "Scolarité et punition")

questions <- c(
  "Où sont les écarts? · Profils" = "profils",
  "Quelle ampleur? · Indices" = "indices",
  "Quels profils se ressemblent? · AFC" = "afc",
  "Comment quantifier? · Dual scaling" = "dual",
  "Indépendance? · Tests" = "tests",
  "Quel modèle? · Log-linéaire" = "loglin",
  "Quelles fréquences comparer? · ANOFA" = "anofa"
)

formats_csv <- c("Tableau d’effectifs" = "tableau",
                 "Données brutes" = "brutes", "Effectifs en format long" = "long")

modeles_csv <- list(
  tableau = c("Traitement;Aucune;Légère;Marquée", "Placebo;29;7;7", "Traitement;13;7;21"),
  brutes = c("Traitement;Amélioration;Centre", "Placebo;Aucune;A", "Placebo;Marquée;A",
             "Traitement;Aucune;A", "Traitement;Marquée;A", "Placebo;Aucune;B",
             "Placebo;Marquée;B", "Traitement;Aucune;B", "Traitement;Marquée;B"),
  long = c("Traitement;Amélioration;Effectif;Centre", "Placebo;Aucune;29;A",
           "Placebo;Marquée;7;A", "Traitement;Aucune;13;A", "Traitement;Marquée;21;A",
           "Placebo;Aucune;12;B", "Placebo;Marquée;5;B", "Traitement;Aucune;4;B", "Traitement;Marquée;16;B")
)

fmt <- function(x, digits = 2) formatC(x, format = "f", digits = digits,
                                      decimal.mark = ",", big.mark = "\u202f")
pct <- function(x, digits = 1) paste0(fmt(100 * x, digits), "\u00a0%")
pval <- function(x) sub(".", ",", format.pval(x, digits = 3, eps = 0.001), fixed = TRUE)
compte <- function(x) fmt(x, 0)

theme_graphiques <- function() {
  theme_minimal(base_size = 17) +
    theme(
      axis.text = element_text(size = 15, colour = "#23334a"),
      axis.title = element_text(size = 16, face = "bold"),
      legend.text = element_text(size = 15),
      legend.title = element_text(size = 16, face = "bold"),
      legend.position = "top",
      plot.subtitle = element_text(size = 14),
      plot.margin = margin(12, 22, 12, 12)
    )
}

etiquettes_categories <- function(x) {
  vapply(x, function(nom) paste(strwrap(nom, width = 16), collapse = "\n"), "")
}

valider_tableau <- function(effectifs, lignes, colonnes) {
  if (nrow(effectifs) < 2 || ncol(effectifs) < 2)
    stop("Le tableau doit compter au moins deux lignes et deux colonnes.")
  lignes <- trimws(as.character(lignes))
  colonnes <- trimws(as.character(colonnes))
  if (anyNA(c(lignes, colonnes)) || any(!nzchar(c(lignes, colonnes))) ||
      anyDuplicated(lignes) || anyDuplicated(colonnes))
    stop("Chaque ligne et chaque colonne doit avoir un nom distinct sur son axe.")
  nombres <- suppressWarnings(as.numeric(effectifs))
  if (any(!is.finite(nombres) | nombres < 0 | nombres != floor(nombres)))
    stop("Saisissez un nombre entier positif ou nul dans chaque cellule.")
  t <- matrix(nombres, nrow(effectifs), ncol(effectifs), dimnames = list(lignes, colonnes))
  if (any(rowSums(t) == 0) || any(colSums(t) == 0))
    stop("Chaque ligne et chaque colonne doit avoir un total positif. Une cellule isolée peut valoir zéro.")
  t
}

lire_csv <- function(chemin, sep) {
  if (!file.exists(chemin)) stop("Le fichier sélectionné est introuvable.")
  d <- read.table(chemin, header = TRUE, sep = sep, quote = "\"",
                  row.names = NULL, colClasses = "character", check.names = FALSE,
                  comment.char = "", fileEncoding = "UTF-8-BOM", fill = FALSE)
  if (!nrow(d) || ncol(d) < 2L) stop("Prévoyez un en-tête, au moins deux colonnes et une ligne de données. Vérifiez le séparateur.")
  noms <- trimws(names(d))
  if (!nzchar(noms[1])) noms[1] <- "Catégorie"
  if (any(!nzchar(noms)) || anyDuplicated(noms))
    stop("Donnez un nom distinct à chaque colonne du CSV.")
  names(d) <- noms
  d
}

aggreger_csv <- function(d, ligne, colonne, effectif = NULL, strate = NULL) {
  champs <- c(ligne, colonne, effectif, strate)
  if (is.null(ligne) || is.null(colonne) || any(!champs %in% names(d)) || anyDuplicated(champs))
    stop("Choisissez des colonnes distinctes pour les variables, l’effectif et la strate.")
  niveaux <- function(nom) {
    x <- trimws(d[[nom]])
    if (anyNA(x) || any(!nzchar(x))) stop(paste("Catégorie manquante dans la colonne «", nom, "»."))
    x
  }
  l <- niveaux(ligne)
  c <- niveaux(colonne)
  poids <- if (is.null(effectif)) rep(1, nrow(d)) else suppressWarnings(as.numeric(d[[effectif]]))
  if (any(!is.finite(poids) | poids < 0 | poids != floor(poids)))
    stop("La colonne des effectifs doit contenir des nombres entiers positifs ou nuls.")
  compter <- function(i) {
    x <- data.frame(Ligne = factor(l[i], levels = unique(l)),
                    Colonne = factor(c[i], levels = unique(c)), Effectif = poids[i])
    as.matrix(xtabs(Effectif ~ Ligne + Colonne, data = x))
  }
  total <- compter(seq_len(nrow(d)))
  couches <- if (!is.null(strate)) {
    g <- niveaux(strate)
    lapply(setNames(unique(g), unique(g)), function(nom) compter(which(g == nom)))
  }
  list(t = total, couches = couches, ligne = ligne, colonne = colonne, strate = strate)
}

redimensionner_grille <- function(saisie, nr, nc, premiere = TRUE) {
  initiale <- matrix(0, 3L, 3L)
  if (premiere) initiale[] <- c(30, 15, 5, 10, 25, 15, 5, 10, 35)
  if (!is.null(saisie) && length(saisie$data)) {
    lignes <- saisie$data
    if (length(unique(lengths(lignes))) != 1L) stop("La grille contient des lignes de longueurs différentes.")
    initiale <- do.call(rbind, lapply(lignes, function(ligne) {
      vapply(ligne, function(cellule) if (is.null(cellule)) NA_real_ else suppressWarnings(as.numeric(cellule)), 0)
    }))
  }
  g <- matrix(0, nr, nc)
  lignes <- seq_len(min(nr, nrow(initiale)))
  colonnes <- seq_len(min(nc, ncol(initiale)))
  g[lignes, colonnes] <- initiale[lignes, colonnes, drop = FALSE]
  g
}

libelles_saisie <- function(texte, n, prefixe) {
  x <- trimws(strsplit(if (is.null(texte)) "" else texte, ";", fixed = TRUE)[[1]])
  valeurs <- paste0(prefixe, seq_len(n))
  renseignes <- which(nzchar(x) & seq_along(x) <= n)
  valeurs[renseignes] <- x[renseignes]
  valeurs
}

statistiques <- function(t) {
  n <- sum(t)
  r <- rowSums(t)
  c <- colSums(t)
  E <- outer(r, c) / n
  R <- (t - E) / sqrt(E)
  positif <- t > 0
  ddl <- prod(dim(t) - 1)
  list(n = n, r = r, c = c, E = E, R = R, X2 = sum(R^2),
       G2 = 2 * sum(t[positif] * log(t[positif] / E[positif])), ddl = ddl)
}

ajuster_afc <- function(t, s = statistiques(t)) {
  decomposition <- svd(s$R / sqrt(s$n))
  actifs <- which(decomposition$d > max(1, decomposition$d[1]) * sqrt(.Machine$double.eps))
  valeurs <- decomposition$d[actifs]^2
  points <- function(u, masses, noms) {
    std <- u[, actifs, drop = FALSE] / sqrt(masses)
    coord <- sweep(std, 2, sqrt(valeurs), "*")
    distance2 <- rowSums(coord^2)
    cos2 <- coord^2 / ifelse(distance2 > .Machine$double.eps, distance2, NA_real_)
    rownames(coord) <- rownames(cos2) <- noms
    list(coord = coord, contrib = 100 * u[, actifs, drop = FALSE]^2, cos2 = cos2)
  }
  list(valeurs = valeurs, inertie = s$X2 / s$n, rang = length(actifs),
       ligne = points(decomposition$u, s$r / s$n, rownames(t)),
       colonne = points(decomposition$v, s$c / s$n, colnames(t)))
}

vue <- function(type, titre, ...) {
  tagList(div(class = "nature", type), h2(titre), ...)
}

bloc <- function(...) div(class = "lecture", ...)
mesure <- function(nom, valeur, note) {
  div(class = "mesure", div(class = "mesure-nom", nom),
      div(class = "mesure-valeur", valeur), p(note))
}
detail <- function(titre, ...) tags$details(tags$summary(titre), ...)
tableau <- function(x, f = identity, axe = NULL) {
  div(class = "table-responsive",
      tags$table(class = "table table-sm tableau",
        tags$thead(tags$tr(tags$th(axe, scope = "col"),
                           lapply(colnames(x), function(nom) tags$th(nom, scope = "col")))),
        tags$tbody(lapply(seq_len(nrow(x)), function(i) {
          tags$tr(tags$th(rownames(x)[i], scope = "row"),
                  lapply(seq_len(ncol(x)), function(j) tags$td(f(x[i, j]))))
        }))))
}

profil_case <- function(t, s) {
  pos <- arrayInd(which.max(s$R^2), dim(t))
  i <- pos[1]
  j <- pos[2]
  if (s$X2 <= .Machine$double.eps)
    return(p("Les effectifs observés coïncident avec ceux du tableau d’indépendance."))
  p("La case « ", rownames(t)[i], " × ", colnames(t)[j],
    " » contribue le plus au khi-deux de Pearson. Elle compte ", compte(t[i, j]),
    " observations, contre ", fmt(s$E[i, j], 1), " attendues. Sa contribution est de ",
    fmt(s$R[i, j]^2, 2), " sur un total de ", fmt(s$X2, 2), ".")
}

style <- "
  body { background: #f4f6f8; color: #23334a; }
  .intro { padding: 1.35rem 0 1rem; }
  .intro h1 { font-weight: 750; margin-bottom: 0.35rem; }
  .intro p { max-width: 76ch; color: #445970; }
  .bslib-sidebar-layout > .main { min-width: 0; }
  .actif { background: #e9f2fb; border-radius: 8px; padding: 0.8rem 1rem; margin-bottom: 1rem; }
  .actif p, .mesure p { margin: .25rem 0 0; }
  .nature { color: #235b65; font-size: .86rem; font-weight: 750; margin-top: .65rem; }
  h2 { font-size: 1.53rem; margin: .35rem 0 .85rem; }
  h3 { font-size: 1.15rem; margin: 1.1rem 0 .55rem; }
  .mesures { display: grid; grid-template-columns: repeat(auto-fit, minmax(min(205px,100%),1fr)); gap: .75rem; margin: .75rem 0; }
  .mesure { background: #fff; border: 1px solid #d4e0e7; border-radius: 8px; padding: .85rem; }
  .mesure-nom { font-size: .93rem; font-weight: 650; }
  .mesure-valeur { color: #0d6570; font-size: 1.6rem; font-weight: 750; }
  .lecture { border-left: 4px solid #40808b; background: #eef6f6; margin: .9rem 0; padding: .75rem .9rem; }
  .lecture p:last-child { margin-bottom: 0; }
  .tableau td, .tableau th:not(:first-child) { text-align: right; }
  .tableau thead th { background: #eef3f7; }
  .tableau { width: auto; min-width: min(100%, 440px); margin-bottom: .5rem; }
  .tableau td, .tableau th { padding: .4rem .8rem; }
  summary { cursor: pointer; font-weight: 650; margin: .7rem 0; }
  .shiny-output-error-validation { color: #7a4020; }
  #question .radio { margin-bottom: .25rem; }
  #question .radio label, #ex .radio label { line-height: 1.25; }
  .saisie-grille { overflow-x: auto; margin-bottom: 1rem; }
"

ui <- page_fluid(
  theme = bs_theme(version = 5, primary = "#146675"),
  tags$head(tags$style(HTML(style))),
  div(class = "intro", div(class = "titre-et-manuel",
        tags$head(tags$style(HTML("
  a.lien-manuel { display: inline-block; padding: 8px 20px !important; border: 2px solid #0d6efd !important; border-radius: 8px !important;
    background: #fff !important; color: #0a58ca !important; font-size: 19px; font-weight: 600; line-height: 1.4; white-space: nowrap; text-decoration: none; }
  a.lien-manuel:hover, a.lien-manuel:focus { background: #0d6efd !important; color: #fff !important; }
  @media (max-width: 600px) { a.lien-manuel { padding: 6px 9px !important; font-size: 16px; } }
  .titre-et-manuel { display: flex; align-items: center; justify-content: space-between; gap: 20px; }
  .titre-et-manuel a.lien-manuel { margin-left: auto; }
  @media (max-width: 600px) { .titre-et-manuel { flex-wrap: wrap; row-gap: 0; } }
"))),
        h1("Un même tableau, plusieurs questions"),
        tags$a("📖 Manuel", class = "lien-manuel", target = "_blank", rel = "noopener",
          title = "Ouvrir le manuel : Un même tableau, plusieurs questions",
          href = "https://dcstats.org/TblContin/")),
      p("Choisissez un tableau de contingence, puis changez de question pour voir ce que chaque méthode révèle sur les mêmes effectifs.")),
  layout_sidebar(
    sidebar = sidebar(
      width = 355,
      radioButtons("source", "Source", c("Exemple" = "ex", "Saisie manuelle" = "manuel", "Fichier CSV" = "csv")),
      uiOutput("liste_exemples"),
      conditionalPanel("input.source === 'csv'",
        selectInput("format_csv", "Structure du CSV", formats_csv),
        fileInput("csv", "Fichier CSV", accept = ".csv", buttonLabel = "Parcourir", placeholder = "Aucun fichier"),
        radioButtons("sep", "Séparateur", c("Point-virgule" = ";", "Virgule" = ","), inline = TRUE)),
      conditionalPanel("input.source !== 'ex'",
        conditionalPanel("input.source === 'manuel' || input.format_csv === 'tableau'",
          textInput("nom_ligne", "Variable en ligne", "Variable en ligne"),
          textInput("nom_colonne", "Variable en colonne", "Variable en colonne")),
        checkboxInput("ordonne", "Les deux variables sont ordonnées"),
        conditionalPanel("input.ordonne", helpText("Pour gamma et Somers, placez les catégories de la plus basse à la plus élevée. En CSV long ou brut, l’ordre suit la première apparition."))),
      radioButtons("question", "Question à examiner", questions),
      downloadButton("telecharger", "Télécharger le tableau actif")
    ),
    conditionalPanel("input.source === 'csv'",
      uiOutput("aide_csv"), uiOutput("champs_csv"), uiOutput("choix_strate")),
    conditionalPanel("input.source === 'manuel'",
      detail("Saisir les effectifs", open = TRUE,
        fluidRow(
          column(3, numericInput("nb_lignes", "Lignes", 3, min = 2, max = 50, step = 1)),
          column(3, numericInput("nb_colonnes", "Colonnes", 3, min = 2, max = 50, step = 1))),
        detail("Nommer les catégories",
          fluidRow(
            column(6, textInput("libelles_lignes", "Lignes, séparées par des points-virgules", placeholder = "L1; L2; L3")),
            column(6, textInput("libelles_colonnes", "Colonnes, séparées par des points-virgules", placeholder = "C1; C2; C3")))),
        checkboxInput("strates_manuelles", "Ajouter une troisième variable"),
        conditionalPanel("input.strates_manuelles",
          fluidRow(
            column(6, textInput("nom_strates", "Nom de la troisième variable", "Strate")),
            column(6, textInput("libelles_strates", "Catégories séparées par des points-virgules", "Groupe A; Groupe B"))),
          uiOutput("choix_strate_manuelle"),
          checkboxInput("grouper_strates", "Analyser toutes les strates regroupées"),
          p("Saisissez un tableau par catégorie de la troisième variable. Le tableau affiché dans la grille reste celui de la catégorie sélectionnée.")),
        p("Saisissez ou collez un bloc d’effectifs depuis un tableur. Agrandissez la grille avant de coller si nécessaire."),
        div(class = "saisie-grille", uiOutput("grille_active")))),
    uiOutput("entete_active"),
    detail("Voir le tableau d’effectifs actif", uiOutput("table_active")),
    uiOutput("analyse")
  )
)

server <- function(input, output, session) {
  dernier_exemple <- reactiveVal(names(exemples)[1])
  observeEvent(input$ex, {
    if (identical(input$source, "ex") && input$ex %in% names(exemples))
      dernier_exemple(input$ex)
  })
  output$liste_exemples <- renderUI({
    if (!identical(input$source, "ex")) return(NULL)
    radioButtons("ex", "Exemple", setNames(names(noms_exemples), noms_exemples),
                 selected = isolate(dernier_exemple()))
  })

  dimensions <- reactive({
    n <- c(input$nb_lignes, input$nb_colonnes)
    req(length(n) == 2L)
    validate(need(all(is.finite(n) & n >= 2 & n <= 50 & n == floor(n)),
                  "Choisissez de 2 à 50 lignes et colonnes."))
    n
  })
  noms_grille <- reactive({
    n <- dimensions()
    list(libelles_saisie(input$libelles_lignes, n[1], "L"),
         libelles_saisie(input$libelles_colonnes, n[2], "C"))
  })
  strates_manuelles <- reactive({
    if (!isTRUE(input$strates_manuelles)) return(NULL)
    noms <- trimws(strsplit(req(input$libelles_strates), ";", fixed = TRUE)[[1]])
    noms <- noms[nzchar(noms)]
    validate(need(length(noms) >= 2L && length(noms) <= 20L && !anyDuplicated(noms),
                  "Indiquez de 2 à 20 noms de strates distincts."))
    noms
  })
  id_grille <- function(i) if (i == 1L) "grille" else paste0("grille_", i)
  strate_manuelle <- reactive({
    i <- suppressWarnings(as.integer(input$strate_manuelle))
    if (length(i) == 1L && !is.na(i) && i >= 1L && i <= length(strates_manuelles())) i else 1L
  })
  output$choix_strate_manuelle <- renderUI({
    noms <- strates_manuelles()
    req(length(noms))
    selectInput("strate_manuelle", "Tableau à saisir", setNames(seq_along(noms), noms),
                selected = isolate(strate_manuelle()))
  })
  output$grille_active <- renderUI(rHandsontableOutput(id_grille(strate_manuelle())))
  grille_strate <- function(i) {
    n <- dimensions()
    g <- redimensionner_grille(input[[id_grille(i)]], n[1], n[2], premiere = i == 1L)
    dimnames(g) <- noms_grille()
    g
  }
  grille <- reactive(grille_strate(strate_manuelle()))
  for (i in seq_len(20L)) local({
    index <- i
    output[[id_grille(index)]] <- renderRHandsontable({
      n <- dimensions()
      g <- isolate(redimensionner_grille(input[[id_grille(index)]], n[1], n[2], premiere = index == 1L))
      dimnames(g) <- noms_grille()
      rhandsontable(g, rowHeaderWidth = 105, stretchH = "none", width = "100%",
                    height = min(560, 65 + 26 * n[1])) |>
        hot_cols(format = "0", colWidths = 92) |>
        hot_context_menu(allowRowEdit = FALSE, allowColEdit = FALSE)
    })
  })

  output$aide_csv <- renderUI({
    format <- input$format_csv
    req(format)
    contenu <- switch(format,
      tableau = "Première ligne : noms des colonnes. Première colonne : catégories des lignes. Les autres cellules contiennent les effectifs, sans ligne ou colonne de totaux.",
      brutes = "Une ligne par observation. Choisissez ensuite les deux colonnes à croiser. Une troisième variable peut servir à séparer les tableaux.",
      long = "Une ligne par combinaison de catégories, avec une colonne d’effectifs. Les combinaisons répétées sont additionnées. Une troisième variable peut servir à séparer les tableaux.")
    lignes <- modeles_csv[[format]]
    if (identical(input$sep, ",")) lignes <- gsub(";", ",", lignes, fixed = TRUE)
    bloc(p(contenu), detail("Voir un exemple de fichier", tags$pre(paste(lignes, collapse = "\n"))),
         downloadButton("modele_csv", "Télécharger ce modèle CSV"))
  })
  output$modele_csv <- downloadHandler(
    filename = function() paste0("modele-", input$format_csv, ".csv"),
    content = function(file) {
      lignes <- modeles_csv[[input$format_csv]]
      if (identical(input$sep, ",")) lignes <- gsub(";", ",", lignes, fixed = TRUE)
      writeLines(enc2utf8(lignes), file, useBytes = TRUE)
    }
  )
  donnees_csv <- reactive({
    if (is.null(input$csv)) stop("Choisissez un fichier CSV.")
    lire_csv(input$csv$datapath, input$sep)
  })
  output$champs_csv <- renderUI({
    req(input$format_csv %in% c("brutes", "long"), input$csv)
    d <- tryCatch(donnees_csv(), error = function(e) NULL)
    req(d)
    noms <- names(d)
    if (input$format_csv == "long" && length(noms) < 3L)
      return(bloc(p("Le format long doit contenir au moins trois colonnes : les deux variables et l’effectif.")))
    poids <- if (input$format_csv == "long") {
      index <- match(TRUE, tolower(noms) %in% c("effectif", "fréquence", "frequence", "frequency", "count", "n"))
      if (is.na(index)) noms[min(3L, length(noms))] else noms[index]
    }
    axes <- setdiff(noms, poids)
    tagList(
      fluidRow(
        column(6, selectInput("csv_ligne", "Variable en ligne", noms, selected = axes[1])),
        column(6, selectInput("csv_colonne", "Variable en colonne", noms, selected = axes[2]))),
      fluidRow(
        if (!is.null(poids)) column(6, selectInput("csv_effectif", "Colonne des effectifs", noms, selected = poids)),
        column(6, selectInput("csv_strate", "Troisième variable (facultative)",
                              c("Aucune" = "", setNames(noms, noms)))))
    )
  })
  tableaux_csv <- reactive({
    d <- donnees_csv()
    format <- input$format_csv
    req(format)
    if (format == "tableau") {
      t <- as.matrix(d[, -1, drop = FALSE])
      return(list(t = valider_tableau(t, d[[1]], names(d)[-1]),
                  ligne = if (identical(input$nom_ligne, "Variable en ligne")) names(d)[1] else input$nom_ligne,
                  colonne = input$nom_colonne))
    }
    req(input$csv_ligne, input$csv_colonne)
    if (format == "long") {
      if (ncol(d) < 3L) stop("Ajoutez une colonne d’effectifs ou choisissez le format Données brutes.")
      req(input$csv_effectif)
    }
    aggreger_csv(d, input$csv_ligne, input$csv_colonne,
                 effectif = if (format == "long") input$csv_effectif,
                 strate = if (isTruthy(input$csv_strate)) input$csv_strate)
  })
  output$choix_strate <- renderUI({
    req(input$csv, input$format_csv %in% c("brutes", "long"), isTruthy(input$csv_strate))
    d <- tryCatch(tableaux_csv(), error = function(e) NULL)
    req(length(d$couches))
    choices <- c("Toutes strates regroupées" = "",
                 setNames(paste(d$strate, names(d$couches), sep = " = "), names(d$couches)))
    tagList(selectInput("strate_active", paste("Tableau par", d$strate), choices),
            p("Chaque analyse utilise le tableau à deux variables de la strate choisie."))
  })
  actif <- reactive({
    req(input$source)
    tryCatch({
      if (input$source == "ex") return(exemples[[dernier_exemple()]])
      if (input$source == "manuel") {
        noms <- strates_manuelles()
        g <- grille()
        description <- NULL
        if (length(noms)) {
          if (isTRUE(input$grouper_strates)) {
            g <- Reduce(`+`, lapply(seq_along(noms), grille_strate))
            description <- paste("Tableaux regroupés pour", input$nom_strates)
          } else {
            description <- paste("Tableau pour", input$nom_strates, "=", noms[strate_manuelle()])
          }
        }
        t <- valider_tableau(g, rownames(g), colnames(g))
        return(exemple("Saisie manuelle", t, input$nom_ligne, input$nom_colonne, description))
      }
      d <- tableaux_csv()
      i <- match(input$strate_active, paste(d$strate, names(d$couches), sep = " = "))
      t <- d$t
      titre <- input$csv$name
      description <- if (length(d$couches)) paste("Toutes les catégories de", d$strate, "sont regroupées.")
      if (length(i) == 1L && !is.na(i) && i > 0L && i <= length(d$couches)) {
        t <- d$couches[[i]]
        t <- t[rowSums(t) > 0, colSums(t) > 0, drop = FALSE]
        description <- paste("Tableau pour", d$strate, "=", names(d$couches)[i])
      }
      exemple(titre, valider_tableau(t, rownames(t), colnames(t)), d$ligne, d$colonne, description)
    }, shiny.silent.error = function(e) stop(e),
       error = function(e) validate(need(FALSE, conditionMessage(e))))
  })
  tab <- reactive(actif()$t)
  stats <- reactive(statistiques(tab()))
  output$entete_active <- renderUI({
    d <- actif()
    div(class = "actif", strong(d$titre),
        paste0(" · ", nrow(d$t), " × ", ncol(d$t), " · n = ", compte(sum(d$t))),
        p(d$description))
  })
  output$table_active <- renderUI({
    d <- actif()
    tableau(rbind(cbind(d$t, Total = rowSums(d$t)), Total = c(colSums(d$t), sum(d$t))), compte,
            paste(d$ligne, "×", d$colonne))
  })
  output$telecharger <- downloadHandler(
    filename = function() "tableau-actif.csv",
    content = function(file) {
      t <- tab()
      write.csv2(cbind(Catégorie = rownames(t), as.data.frame(t, optional = TRUE)),
                 file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )

  output$analyse <- renderUI({
    req(actif(), input$question)
    switch(input$question,
      profils = vue("Lecture descriptive", "Où se trouvent les écarts à l’indépendance?",
                    radioButtons("vue_tableau", "Affichage",
                                 c("Profils en ligne" = "ligne", "Profils en colonne" = "colonne",
                                   "Effectifs attendus" = "attendus", "Résidus de Pearson" = "residus"),
                                 inline = TRUE),
                    uiOutput("profils"), uiOutput("comparaison_profils")),
      indices = vue("Lecture descriptive", "Quelle est l’ampleur de l’association?", uiOutput("indices")),
      afc = vue("Analyse factorielle des correspondances · Description", "Quels profils se ressemblent?",
                uiOutput("axes_afc"), plotOutput("carte_afc", height = "480px"), uiOutput("lecture_afc")),
      dual = vue("Dual scaling · Description", "Comment quantifier les catégories?",
                 uiOutput("choix_dual"), uiOutput("lecture_dual"), uiOutput("carte_dual_ui")),
      tests = vue("Inférence", "Les écarts sont-ils compatibles avec l’indépendance?", uiOutput("tests")),
      loglin = vue("Modélisation des effectifs", "Que change le terme d’association?", uiOutput("loglin")),
      anofa = vue("ANOFA · Inférence", "Quelles fréquences comparer?",
                  uiOutput("resultats_anofa"), uiOutput("controle_contrastes"), uiOutput("contrastes"))
    )
  })
  output$profils <- renderUI({
    d <- actif(); t <- d$t; s <- stats()
    mode <- input$vue_tableau
    req(mode)
    affichage <- switch(mode,
      ligne = tableau(prop.table(t, 1), pct, d$ligne),
      colonne = tableau(prop.table(t, 2), pct, d$ligne),
      attendus = { dimnames(s$E) <- dimnames(t); tableau(s$E, fmt, d$ligne) },
      residus = { dimnames(s$R) <- dimnames(t); tableau(s$R, fmt, d$ligne) })
    tagList(p(switch(mode,
      ligne = paste("Chaque ligne est rapportée à son propre total. Comparez les profils de", d$colonne, "entre les lignes."),
      colonne = paste("Chaque colonne est rapportée à son propre total. Comparez les profils de", d$ligne, "entre les colonnes."),
      attendus = "Les effectifs attendus forment un tableau d’indépendance avec les mêmes totaux marginaux.",
      residus = "Un résidu positif indique un excès d’observations par rapport au tableau d’indépendance. Un résidu négatif indique un déficit.")),
      affichage, bloc(profil_case(t, s)))
  })
  familles_profils <- reactive({
    req(input$vue_tableau %in% c("ligne", "colonne"))
    d <- actif()
    if (input$vue_tableau == "ligne") list(t = d$t, groupe = d$ligne, modalite = d$colonne)
    else list(t = t(d$t), groupe = d$colonne, modalite = d$ligne)
  })
  output$comparaison_profils <- renderUI({
    f <- familles_profils()
    noms <- rownames(f$t)
    tagList(
      h3("Comparer deux profils"),
      fluidRow(column(6, selectInput("profil_a", paste("Premier profil –", f$groupe), noms, selected = noms[1])),
               column(6, selectInput("profil_b", paste("Deuxième profil –", f$groupe), noms, selected = noms[length(noms)]))),
      plotOutput("graph_profils", height = "350px"),
      uiOutput("lecture_profils"))
  })
  profils_selectionnes <- reactive({
    f <- familles_profils()
    noms <- c(input$profil_a, input$profil_b)
    req(length(noms) == 2L, all(noms %in% rownames(f$t)))
    validate(need(noms[1] != noms[2], "Choisissez deux catégories différentes pour comparer leurs profils."))
    prop.table(f$t[noms, , drop = FALSE], margin = 1)
  })
  output$graph_profils <- renderPlot({
    f <- familles_profils()
    d <- as.data.frame(as.table(profils_selectionnes()))
    names(d) <- c("Profil", "Catégorie", "Proportion")
    ggplot(d, aes(Catégorie, Proportion, fill = Profil)) +
      geom_col(position = "dodge", width = .75) +
      scale_fill_manual(values = c("#146675", "#a34b28")) +
      scale_x_discrete(labels = etiquettes_categories) +
      scale_y_continuous(labels = function(x) pct(x, 0), limits = c(0, 1)) +
      labs(x = f$modalite, y = "Pourcentage dans le profil", fill = f$groupe) +
      theme_graphiques()
  })
  output$lecture_profils <- renderUI({
    p <- profils_selectionnes()
    j <- which.max(abs(p[1, ] - p[2, ]))
    if (abs(p[1, j] - p[2, j]) < .Machine$double.eps)
      return(bloc(tags$p("Ces deux profils présentent les mêmes proportions pour toutes les catégories.")))
    bloc(tags$p("Le plus grand écart entre ces profils concerne « ", colnames(p)[j], " ». Cette catégorie représente ",
                pct(p[1, j]), " dans « ", rownames(p)[1], " » et ", pct(p[2, j]), " dans « ", rownames(p)[2], " ».",
                " Comparez ensuite la position de ces deux profils dans la carte AFC."))
  })

  output$indices <- renderUI({
    d <- actif(); t <- d$t; s <- stats()
    r <- nrow(t); c <- ncol(t)
    avant <- c(s$n - max(s$c), s$n - max(s$r))
    apres <- c(s$n - sum(apply(t, 1, max)), s$n - sum(apply(t, 2, max)))
    lambda <- 1 - apres / avant
    note_lambda <- function(variable, i) paste0(variable, " permet de passer de ", compte(avant[i]), " à ",
      compte(apres[i]), " erreurs dans ce tableau, en choisissant la catégorie la plus fréquente dans chaque groupe.")
    tau <- function(t) {
      p <- colSums(t) / sum(t)
      base <- 1 - sum(p^2)
      groupe <- 1 - sum((rowSums(t) / sum(t)) * rowSums(prop.table(t, 1)^2))
      (base - groupe) / base
    }
    ordinaux <- if (input$source != "ex" && isTRUE(input$ordonne)) {
      P <- Q <- 0
      for (i in seq_len(r - 1L)) for (j in seq_len(c)) {
        if (j < c) P <- P + t[i, j] * sum(t[(i + 1):r, (j + 1):c, drop = FALSE])
        if (j > 1L) Q <- Q + t[i, j] * sum(t[(i + 1):r, seq_len(j - 1L), drop = FALSE])
      }
      net <- P - Q
      gamma <- if (P + Q > 0) fmt(net / (P + Q), 3) else "Indéterminé"
      tagList(h3("Association ordinale"),
        div(class = "mesures",
          mesure("Gamma", gamma, paste(compte(P), "paires concordantes et", compte(Q),
                                      "discordantes. Gamma rapporte leur différence à leur total.")),
          mesure(paste("Somers –", d$colonne), fmt(net / (choose(s$n, 2) - sum(choose(s$r, 2))), 3),
                 "Le dénominateur comprend toutes les paires qui diffèrent sur la variable en ligne."),
          mesure(paste("Somers –", d$ligne), fmt(net / (choose(s$n, 2) - sum(choose(s$c, 2))), 3),
                 "Le dénominateur comprend toutes les paires qui diffèrent sur la variable en colonne.")))
    }
    tagList(div(class = "mesures",
      mesure("V de Cramér", fmt(sqrt(s$X2 / (s$n * (min(r, c) - 1))), 3),
             "Résume l’écart global à l’indépendance sur une échelle de 0 à 1."),
      mesure(paste("λ – classer", d$colonne), fmt(lambda[1], 3), note_lambda(d$ligne, 1)),
      mesure(paste("λ – classer", d$ligne), fmt(lambda[2], 3), note_lambda(d$colonne, 2))),
      detail("Autres indices d’association",
        div(class = "mesures",
          mesure("C de contingence", fmt(sqrt(s$X2 / (s$X2 + s$n)), 3),
                 paste("Plafond selon les dimensions du tableau :", fmt(sqrt(1 - 1 / min(r, c)), 3))),
          mesure("T de Tschuprow", fmt(sqrt(s$X2 / (s$n * sqrt((r - 1) * (c - 1)))), 3),
                 "Normalise le khi-deux en utilisant les deux dimensions du tableau."),
          if (all(dim(t) == 2L))
            mesure("φ signé", fmt((t[1, 1] * t[2, 2] - t[1, 2] * t[2, 1]) / sqrt(prod(s$r) * prod(s$c)), 3),
                   "En 2 × 2, sa valeur absolue égale le V. Son signe dépend de l’ordre des catégories."),
          mesure("λ symétrique", fmt(1 - sum(apres) / sum(avant), 3),
                 "Regroupe les erreurs dans les deux sens du classement."),
          mesure(paste("Tau de Goodman–Kruskal –", d$colonne), fmt(tau(t), 3),
                 "Compare les erreurs attendues en classant au hasard selon les proportions globales, puis selon les proportions de chaque ligne."),
          mesure(paste("Tau de Goodman–Kruskal –", d$ligne), fmt(tau(t(t)), 3),
                 "Effectue cette comparaison en utilisant les proportions de chaque colonne."))),
      ordinaux)
  })

  afc <- reactive(ajuster_afc(tab(), stats()))
  output$axes_afc <- renderUI({
    a <- afc()
    if (!a$rang) return(bloc(p("Les profils coïncident. Ce tableau ne fournit aucun axe d’inertie.")))
    axes <- setNames(seq_len(a$rang), paste("Axe", seq_len(a$rang)))
    if (a$rang == 1L) return(p("Ce tableau fournit un seul axe. Les deux familles de catégories sont alignées sur des rangées séparées."))
    fluidRow(column(6, selectInput("axe_x", "Axe horizontal", axes, selected = 1)),
             column(6, selectInput("axe_y", "Axe vertical", c("Carte sur un axe" = 0, axes), selected = 2)))
  })
  axes_afc <- reactive({
    rang <- afc()$rang
    req(rang > 0L)
    if (rang == 1L) return(1L)
    x <- as.integer(input$axe_x)
    y <- as.integer(input$axe_y)
    if (length(x) != 1 || is.na(x) || !x %in% seq_len(rang)) x <- 1L
    if (length(y) != 1 || is.na(y) || !y %in% 0:rang) y <- 2L
    if (y == 0L || x == y) return(x)
    c(x, y)
  })
  output$carte_afc <- renderPlot({
    a <- afc()
    axes <- axes_afc()
    sur_un_axe <- length(axes) == 1L
    points <- function(m, famille, indice) data.frame(
      X = m$coord[, axes[1]], Y = if (sur_un_axe) indice else m$coord[, axes[2]],
      Catégorie = rownames(m$coord), Famille = famille)
    d <- actif()
    pts <- rbind(points(a$ligne, "Lignes", 1), points(a$colonne, "Colonnes", 0))
    axe <- function(i) paste0("Axe ", i, " (", pct(a$valeurs[i] / a$inertie), " de l’inertie)")
    p <- ggplot(pts, aes(X, Y, colour = Famille, label = Catégorie)) +
      geom_vline(xintercept = 0, colour = "#9aa6b5", linetype = 2) +
      geom_point(size = 3) +
      scale_colour_manual(values = c(Lignes = "#146675", Colonnes = "#a34b28")) +
      labs(x = axe(axes[1]), y = if (sur_un_axe) NULL else axe(axes[2]), colour = NULL) +
      theme_graphiques()
    if (requireNamespace("ggrepel", quietly = TRUE)) {
      p <- p + ggrepel::geom_text_repel(seed = 42, size = 5.2, max.overlaps = Inf, show.legend = FALSE,
                                        direction = if (sur_un_axe) "x" else "both",
                                        nudge_y = if (sur_un_axe) .17 else 0)
    } else {
      p <- p + geom_text(size = 5.2, vjust = -0.7, check_overlap = TRUE, show.legend = FALSE)
    }
    if (sur_un_axe) {
      p + scale_y_continuous(limits = c(-.25, 1.38), breaks = c(0, 1), labels = c(d$colonne, d$ligne)) +
        theme(legend.position = "none", panel.grid.major.y = element_blank(), panel.grid.minor.y = element_blank())
    } else {
      p + geom_hline(yintercept = 0, colour = "#9aa6b5", linetype = 2) + coord_equal()
    }
  })
  output$lecture_afc <- renderUI({
    a <- afc()
    axes <- axes_afc()
    d <- actif()
    inertie <- a$valeurs / a$inertie
    resume <- function(m) {
      resultat <- cbind(m$coord[, axes, drop = FALSE], m$contrib[, axes, drop = FALSE],
                        rowSums(m$cos2[, axes, drop = FALSE]))
      colnames(resultat) <- c(paste("Coord. axe", axes), paste0("Contrib. axe ", axes, " (%)"), "Cos² affiché")
      resultat[order(m$contrib[, axes[1]], decreasing = TRUE), , drop = FALSE]
    }
    lignes <- resume(a$ligne); colonnes <- resume(a$colonne)
    taux <- matrix(cbind(a$valeurs, 100 * inertie, 100 * cumsum(inertie)), ncol = 3,
                   dimnames = list(paste("Axe", seq_len(a$rang)), c("Inertie", "Part (%)", "Cumul (%)")))
    tagList(
      bloc(p("La carte représente ", pct(sum(inertie[axes])), " de l’écart à l’indépendance mesuré par l’inertie."),
           p("Sur l’axe ", axes[1], ", les contributions les plus élevées sont celles de « ", rownames(lignes)[1],
             " » (", fmt(lignes[1, length(axes) + 1L], 1), " %) parmi les lignes et de « ", rownames(colonnes)[1], " » (",
             fmt(colonnes[1, length(axes) + 1L], 1), " %) parmi les colonnes."),
           p("Comparez les distances entre points d’une même famille. Le cos² indique la qualité de représentation du point sur les axes affichés.")),
      detail("Inertie, contributions et cos²",
        p("Inertie totale = khi-deux de Pearson non corrigé / n = ", fmt(a$inertie, 4), "."),
        tableau(taux, function(x) fmt(x, 3)),
        h3(d$ligne), tableau(lignes, function(x) if (is.na(x)) "—" else fmt(x, 3)),
        h3(d$colonne), tableau(colonnes, function(x) if (is.na(x)) "—" else fmt(x, 3))))
  })

  output$choix_dual <- renderUI({
    a <- afc()
    if (!a$rang) return(bloc(p("Les profils coïncident. Ce tableau ne fournit aucune solution non triviale.")))
    if (!requireNamespace("dualScale", quietly = TRUE))
      return(bloc(p("Installez le package R dualScale pour ouvrir cette analyse.")))
    selectInput("solutions", "Nombre de solutions", seq_len(a$rang), selected = min(2L, a$rang))
  })
  dual <- reactive({
    req(requireNamespace("dualScale", quietly = TRUE))
    a <- afc()
    req(a$rang > 0L)
    k <- as.integer(input$solutions)
    if (length(k) != 1 || is.na(k) || !k %in% seq_len(a$rang)) k <- min(2L, a$rang)
    tryCatch(dualScale::ds_cf(tab(), solutions = k),
             error = function(e) validate(need(FALSE, conditionMessage(e))))
  })
  output$lecture_dual <- renderUI({
    res <- dual(); t <- tab()
    poids <- function(x, noms) {
      x <- as.matrix(x)
      if (nrow(x) != length(noms) && ncol(x) == length(noms)) x <- t(x)
      validate(need(nrow(x) == length(noms), "Les dimensions des scores ne correspondent pas aux catégories du tableau."))
      rownames(x) <- noms
      colnames(x) <- paste("Solution", seq_len(ncol(x)))
      x
    }
    l <- poids(res$norm_sub, rownames(t))
    c <- poids(res$norm_opt, colnames(t))
    extremes <- function(x) paste0("« ", rownames(x)[which.min(x[, 1])], " » et « ",
                                    rownames(x)[which.max(x[, 1])], " »")
    d <- actif()
    tagList(
      bloc(p("Sur la première solution, les catégories les plus éloignées selon leurs scores sont ",
             extremes(l), " parmi les lignes et ", extremes(c), " parmi les colonnes."),
           p("Comparez ces oppositions à celles de l’AFC sur le même tableau. L’orientation d’un axe peut être inversée dans son ensemble.")),
      h3(d$ligne), tableau(l, function(x) fmt(x, 3)),
      h3(d$colonne), tableau(c, function(x) fmt(x, 3)),
      detail("Sortie de dualScale", verbatimTextOutput("details_dual")))
  })
  output$details_dual <- renderPrint(print(dual()))
  output$carte_dual_ui <- renderUI({
    res <- dual()
    if (res$solutions >= 2L)
      detail("Carte du dual scaling", plotOutput("carte_dual", height = "470px"))
  })
  output$carte_dual <- renderPlot({
    res <- dual()
    req(res$solutions >= 2L)
    t <- tab()
    points <- function(x, noms, famille) {
      data.frame(X = x[[1]], Y = x[[2]], Catégorie = noms, Famille = famille)
    }
    d <- rbind(points(res$norm_sub, rownames(t), "Lignes"),
               points(res$proj_opt, colnames(t), "Colonnes"))
    p <- ggplot(d, aes(X, Y, colour = Famille, label = Catégorie)) +
      geom_hline(yintercept = 0, colour = "#9aa6b5", linetype = 2) +
      geom_vline(xintercept = 0, colour = "#9aa6b5", linetype = 2) +
      geom_point(size = 3) + coord_equal() +
      scale_colour_manual(values = c(Lignes = "#146675", Colonnes = "#a34b28")) +
      labs(x = "Solution 1", y = "Solution 2", colour = NULL,
           subtitle = "Scores normalisés des lignes et scores projetés des colonnes") +
      theme_graphiques()
    if (requireNamespace("ggrepel", quietly = TRUE))
      p + ggrepel::geom_text_repel(seed = 42, size = 5.2, show.legend = FALSE)
    else p + geom_text(size = 5.2, vjust = -.7, check_overlap = TRUE, show.legend = FALSE)
  })

  output$tests <- renderUI({
    s <- stats()
    alpha <- 0.05
    pX <- pchisq(s$X2, s$ddl, lower.tail = FALSE)
    pG <- pchisq(s$G2, s$ddl, lower.tail = FALSE)
    n5 <- sum(s$E < 5)
    peu <- any(s$E < 1) || n5 / length(s$E) > 0.2
    conclusion <- function(p) {
      if (peu) "Approximation asymptotique à interpréter avec prudence."
      else if (p < alpha) "Au seuil de 5 %, les données conduisent à rejeter l’hypothèse d’indépendance."
      else "Au seuil de 5 %, les données ne suffisent pas à rejeter l’hypothèse d’indépendance."
    }
    tagList(p("Les deux tests confrontent les effectifs observés au même tableau d’indépendance. ",
              s$ddl, " degrés de liberté. Les valeurs p utilisent l’approximation du khi-deux."),
      div(class = "mesures",
        mesure("Khi-deux de Pearson, non corrigé", fmt(s$X2),
               paste0("p = ", pval(pX), ". ", conclusion(pX))),
        mesure("Rapport de vraisemblance G²", fmt(s$G2),
               paste0("p = ", pval(pG), ". ", conclusion(pG)))),
      bloc(p(n5, " des ", length(s$E), " effectifs attendus sont inférieurs à 5. Le plus petit attendu est ",
             fmt(min(s$E)), "."),
           p("La lecture des tests suppose notamment des observations indépendantes.",
             if (peu) " La rareté des effectifs invite à examiner une méthode exacte ou par simulation.")),
      detail("D’où viennent les deux statistiques?",
        p("Pearson additionne les carrés des résidus de Pearson. G² additionne 2 × observé × log(observé / attendu) sur les cases dont l’effectif observé est positif."),
        profil_case(tab(), s)))
  })

  output$loglin <- renderUI({
    s <- stats(); d <- actif(); t <- d$t
    colnames(s$E) <- colnames(t)
    rownames(s$E) <- rownames(t)
    tagList(
      div(class = "mesures",
        mesure("Modèle d’indépendance", paste0("G² = ", fmt(s$G2)),
               paste0("Les effets de ligne et de colonne reproduisent les marges du tableau. Écart résiduel sur ", s$ddl, " degrés de liberté.")),
        mesure("Modèle saturé", "G² = 0",
               "Le terme ligne × colonne permet au modèle de reproduire chacun des effectifs observés.")),
      bloc(p("L’ajout du terme d’association réduit la déviance de ", fmt(s$G2),
             " sur ", s$ddl, " degrés de liberté. C’est le même G² que dans la question sur les tests d’indépendance."),
           p("Valeur p asymptotique : ", pval(pchisq(s$G2, s$ddl, lower.tail = FALSE)), ".",
             if (any(s$E < 1) || mean(s$E < 5) > 0.2)
               " Les petits effectifs attendus invitent à interpréter cette approximation avec prudence.")),
      h3("Effectifs ajustés par le modèle d’indépendance"),
      tableau(s$E, fmt, d$ligne),
      detail("Effectifs ajustés par le modèle saturé", tableau(t, compte, d$ligne)))
  })

  anofa <- reactive({
    t <- tab()
    data <- expand.grid(Ligne = factor(rownames(t), levels = rownames(t)),
                        Colonne = factor(colnames(t), levels = colnames(t)))
    data$Effectif <- as.vector(t)
    tryCatch(ANOFA::anofa(Effectif ~ Ligne * Colonne, data = data),
             error = function(e) validate(need(FALSE, conditionMessage(e))))
  })
  output$resultats_anofa <- renderUI({
    if (!requireNamespace("ANOFA", quietly = TRUE))
      return(bloc(p("Installez le package R ANOFA pour ouvrir cette analyse.")))
    d <- actif(); t <- d$t
    pos <- arrayInd(which.max(t), dim(t))
    tagList(
      bloc(p("Comparez d’abord les fréquences selon « ", d$ligne, " » et « ", d$colonne, " ». ",
             "La cellule la plus fréquente, « ", rownames(t)[pos[1]], " × ", colnames(t)[pos[2]],
             " », compte ", compte(t[pos[1], pos[2]]), " observations."),
           p("Choisissez ensuite la distribution à comparer. Un contraste marginal porte sur les totaux d’une variable. Un contraste conditionnel se lit à l’intérieur de chaque catégorie de l’autre variable.")),
      radioButtons("type_graph_anofa", "Graphique",
                   c("Effectifs observés" = "effectifs", "Proportions et intervalles à 95 %" = "intervalle"),
                   inline = TRUE),
      conditionalPanel("input.type_graph_anofa === 'intervalle'",
        p("Les intervalles binomiaux à 95 % portent sur la part du total que représente chaque case.")),
      plotOutput("graph_anofa", height = "380px"),
      detail("Table de l’ANOFA", verbatimTextOutput("resume_anofa")),
      detail("Effets simples", verbatimTextOutput("simples_anofa")))
  })
  output$resume_anofa <- renderPrint({
    req(requireNamespace("ANOFA", quietly = TRUE))
    print(summary(anofa()))
  })
  output$simples_anofa <- renderPrint({
    req(requireNamespace("ANOFA", quietly = TRUE))
    m <- anofa()
    tryCatch({
      print(summary(ANOFA::emFrequencies(m, ~ Ligne | Colonne)))
      print(summary(ANOFA::emFrequencies(m, ~ Colonne | Ligne)))
    }, error = function(e) cat("Calcul des effets simples :", conditionMessage(e)))
  })
  output$graph_anofa <- renderPlot({
    req(requireNamespace("ANOFA", quietly = TRUE))
    d <- actif(); t <- d$t
    pts <- as.data.frame(as.table(t))
    names(pts) <- c("Ligne", "Colonne", "Effectif")
    p <- ggplot(pts, aes(Ligne, fill = Colonne)) +
      labs(x = d$ligne, fill = d$colonne) +
      scale_x_discrete(labels = etiquettes_categories) +
      theme_graphiques()
    if (identical(input$type_graph_anofa, "intervalle")) {
      n <- sum(t)
      pts$Proportion <- pts$Effectif / n
      intervalles <- vapply(pts$Effectif, function(x) binom.test(x, n)$conf.int, numeric(2))
      pts$Bas <- intervalles[1, ]
      pts$Haut <- intervalles[2, ]
      decalage <- position_dodge(width = .8)
      p %+% pts +
        geom_col(aes(y = Proportion), position = decalage, width = .74) +
        geom_errorbar(aes(ymin = Bas, ymax = Haut), position = decalage, width = .18) +
        scale_y_continuous(labels = pct) + labs(y = "Part du total")
    } else {
      p + geom_col(aes(y = Effectif), position = "dodge", width = .74) +
        labs(y = "Effectif observé")
    }
  })
  output$controle_contrastes <- renderUI({
    req(requireNamespace("ANOFA", quietly = TRUE))
    d <- actif()
    selectInput("type_contraste", "Distribution à comparer", setNames(
      c("ligne", "colonne", "ligne_cond", "colonne_cond"),
      c(paste(d$ligne, "– marginale"), paste(d$colonne, "– marginale"),
        paste(d$ligne, "pour chaque niveau de", d$colonne),
        paste(d$colonne, "pour chaque niveau de", d$ligne))))
  })
  output$contrastes <- renderUI({
    req(input$type_contraste, requireNamespace("ANOFA", quietly = TRUE))
    d <- actif()
    categories <- if (startsWith(input$type_contraste, "ligne")) rownames(d$t) else colnames(d$t)
    tagList(p("Ordre des catégories : ", paste(categories, collapse = " · ")),
            textInput("poids_contraste", "Coefficients séparés par des virgules",
                      paste(c(1, -1, rep(0, length(categories) - 2L)), collapse = ", ")),
            actionButton("contraste_go", "Calculer le contraste", class = "btn-primary"),
            verbatimTextOutput("resultat_contraste"))
  })
  contraste <- eventReactive(input$contraste_go, {
    d <- actif(); type <- input$type_contraste
    req(type)
    lignes <- startsWith(type, "ligne")
    categories <- if (lignes) rownames(d$t) else colnames(d$t)
    poids <- suppressWarnings(as.numeric(strsplit(input$poids_contraste, ",", fixed = TRUE)[[1]]))
    validate(need(length(poids) == length(categories) && all(is.finite(poids)) &&
                  any(poids != 0) && abs(sum(poids)) < 1e-10,
                  "Saisissez un poids numérique par catégorie. Les poids doivent totaliser zéro et au moins un poids doit être non nul."))
    tryCatch({
      modele <- switch(type,
        ligne = ANOFA::anofa(Effectif ~ Ligne, data.frame(Ligne = factor(categories, levels = categories), Effectif = rowSums(d$t))),
        colonne = ANOFA::anofa(Effectif ~ Colonne, data.frame(Colonne = factor(categories, levels = categories), Effectif = colSums(d$t))),
        ligne_cond = ANOFA::emFrequencies(anofa(), ~ Ligne | Colonne),
        colonne_cond = ANOFA::emFrequencies(anofa(), ~ Colonne | Ligne))
      list(details = summary(ANOFA::contrastFrequencies(modele, list(Contraste = poids))),
           tableau = d$t, type = type, saisie = input$poids_contraste,
           termes = paste(paste(categories, poids, sep = " : "), collapse = " · "))
    }, error = function(e) validate(need(FALSE, conditionMessage(e))))
  })
  output$resultat_contraste <- renderPrint({
    r <- contraste()
    req(identical(r$tableau, tab()), identical(r$type, input$type_contraste),
        identical(r$saisie, input$poids_contraste))
    cat(r$termes, "\n\n")
    print(r$details)
  })
}

shinyApp(ui, server)
