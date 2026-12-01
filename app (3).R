library(shiny)
library(ggplot2)
library(dplyr)
library(readr)
library(stringr)
library(tidyr)

# Donnees nationales INSEE : fichier ZIP officiel, millesime 2025
url_insee <- "https://www.insee.fr/fr/statistiques/fichier/8595130/prenoms-2025-nat_csv.zip"
dossier_data <- "data"
fichier_csv <- file.path(dossier_data, "prenoms_national.csv")

charger_donnees <- function() {
  if (!dir.exists(dossier_data)) dir.create(dossier_data, recursive = TRUE)

  if (!file.exists(fichier_csv)) {
    fichier_zip <- tempfile(fileext = ".zip")
    tryCatch(
      download.file(url_insee, fichier_zip, mode = "wb", quiet = TRUE),
      error = function(e) stop("Impossible de télécharger les données INSEE. Vérifiez votre connexion internet. ", e$message)
    )

    contenu_zip <- unzip(fichier_zip, list = TRUE)$Name
    csv_zip <- contenu_zip[str_detect(tolower(contenu_zip), "\\.csv$")]
    if (length(csv_zip) == 0) stop("Aucun fichier CSV trouvé dans l'archive INSEE.")
    unzip(fichier_zip, files = csv_zip[1], exdir = dossier_data, overwrite = TRUE)
    file.rename(file.path(dossier_data, csv_zip[1]), fichier_csv)
    unlink(fichier_zip)
  }

  donnees <- read_delim(
    fichier_csv,
    delim = ";",
    col_types = cols(.default = col_character()),
    locale = locale(encoding = "UTF-8"),
    show_col_types = FALSE,
    name_repair = "minimal"
  )

  names(donnees) <- toupper(names(donnees))
  # Les noms de colonnes ont evolue selon les millesimes INSEE.
  if ("PREUSUEL" %in% names(donnees) && !"PRENOM" %in% names(donnees)) donnees <- rename(donnees, PRENOM = PREUSUEL)
  if ("ANNAIS" %in% names(donnees) && !"PERIODE" %in% names(donnees)) donnees <- rename(donnees, PERIODE = ANNAIS)
  if ("NOMBRE" %in% names(donnees) && !"VALEUR" %in% names(donnees)) donnees <- rename(donnees, VALEUR = NOMBRE)

  colonnes_requises <- c("SEXE", "PRENOM", "PERIODE", "VALEUR")
  if (!all(colonnes_requises %in% names(donnees))) {
    stop("Le format du fichier INSEE a changé. Colonnes reçues : ", paste(names(donnees), collapse = ", "))
  }

  donnees %>%
    mutate(
      PRENOM = str_to_title(str_trim(PRENOM)),
      SEXE = as.character(SEXE),
      ANNEE = suppressWarnings(as.integer(PERIODE)),
      NOMBRE = parse_number(VALEUR, locale = locale(decimal_mark = ",", grouping_mark = " "))
    ) %>%
    filter(!is.na(ANNEE), !is.na(NOMBRE), PRENOM != "", PRENOM != "_PRENOMS_RARES") %>%
    filter(ANNEE >= 1900, ANNEE <= 2025, SEXE %in% c("1", "2")) %>%
    mutate(SEXE = recode(SEXE, `1` = "Garçons", `2` = "Filles"))
}

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { background-color: #f5f7fb; color: #202b3c; }
    .titre { color: #17365d; font-weight: 700; margin-bottom: 4px; }
    .sous-titre { color: #64748b; margin-bottom: 22px; }
    .well { background: white; border: 1px solid #e3e8ef; box-shadow: none; }
    .bloc { background: white; border: 1px solid #e3e8ef; border-radius: 8px; padding: 16px; margin-bottom: 16px; }
    .valeur { font-size: 25px; font-weight: 700; color: #17365d; }
    .legende { color: #64748b; font-size: 12px; }
  "))),
  titlePanel(div(class = "titre", "Les prénoms en France depuis 1900")),
  p(class = "sous-titre", "Explorer l'évolution des prénoms attribués aux enfants nés en France · Source : INSEE"),
  sidebarLayout(
    sidebarPanel(
      h4("Filtres"),
      selectInput("sexe", "Catégorie", choices = c("Tous", "Filles", "Garçons"), selected = "Tous"),
      selectizeInput("prenoms", "Prénom(s) à comparer", choices = NULL, multiple = TRUE,
                     options = list(placeholder = "Ex. : Marie, Louise, Gabriel...", maxItems = 8)),
      sliderInput("annees", "Période étudiée", min = 1900, max = 2025, value = c(1950, 2025), sep = ""),
      numericInput("annee_top", "Année du classement", value = 2025, min = 1900, max = 2025, step = 1),
      numericInput("nb_top", "Nombre de prénoms dans le classement", value = 10, min = 5, max = 20, step = 1),
      hr(),
      p(class = "legende", "Les effectifs INSEE sont arrondis au multiple de 5 le plus proche. Les années antérieures à 2012 ne comprennent pas Mayotte dans ce fichier national.")
    ),
    mainPanel(
      fluidRow(
        column(4, div(class = "bloc", div(class = "legende", "Naissances portant les prénoms sélectionnés"), textOutput("kpi_total", inline = TRUE))),
        column(4, div(class = "bloc", div(class = "legende", "Année la plus récente disponible"), div(class = "valeur", "2025"))),
        column(4, div(class = "bloc", div(class = "legende", "Prénoms comparables simultanément"), textOutput("kpi_prenoms", inline = TRUE)))
      ),
      tabsetPanel(
        tabPanel("Évolution", br(), h4("Évolution du nombre d'attributions"),
                 plotOutput("graph_evolution", height = "420px"),
                 p(class = "legende", "Lecture : chaque point représente le nombre d'attributions du prénom pour une année donnée.")),
        tabPanel("Classement", br(), h4("Prénoms les plus attribués pour l'année choisie"),
                 plotOutput("graph_top", height = "500px"),
                 p(class = "legende", "Le classement est calculé à partir des effectifs arrondis publiés par l'INSEE.")),
        tabPanel("Données", br(), h4("Données correspondant aux filtres"),
                 tableOutput("table_donnees"), downloadButton("telecharger", "Télécharger les données filtrées")),
        tabPanel("Méthode", br(),
                 h4("Source et précautions d'interprétation"),
                 p("Les données proviennent du fichier national des prénoms de l'INSEE, établi à partir des bulletins d'état civil des naissances en France."),
                 p("Le fichier décrit les naissances enregistrées, et non les personnes vivantes à une date donnée. Les effectifs diffusés sont arrondis au multiple de 5. Les prénoms très rares peuvent ne pas être diffusés."),
                 p("La couverture géographique n'est pas strictement identique sur toute la période : Mayotte est incluse à partir de 2012 dans ce fichier national. Les comparaisons de long terme doivent tenir compte de cette limite."),
                 p("Pour les graphiques, les séries temporelles sont représentées par des courbes et les classements par des barres partant de zéro. Les couleurs des catégories restent constantes et aucune double échelle n'est utilisée."),
                 p(tags$a(href = "https://www.insee.fr/fr/statistiques/8595130", "Consulter la publication INSEE", target = "_blank")))
      )
    )
  )
)

server <- function(input, output, session) {
  donnees <- reactiveVal(NULL)

  observe({
    tryCatch({
      d <- charger_donnees()
      donnees(d)
      updateSelectizeInput(session, "prenoms", choices = sort(unique(d$PRENOM)), server = TRUE)
    }, error = function(e) {
      showNotification(paste("Erreur de chargement :", e$message), type = "error", duration = NULL)
    })
  })

  donnees_filtrees <- reactive({
    req(donnees())
    d <- donnees() %>% filter(ANNEE >= input$annees[1], ANNEE <= input$annees[2])
    if (input$sexe != "Tous") d <- d %>% filter(SEXE == input$sexe)
    d
  })

  output$kpi_total <- renderText({
    req(donnees_filtrees())
    if (length(input$prenoms) == 0) return("—")
    total <- donnees_filtrees() %>% filter(PRENOM %in% input$prenoms) %>% summarise(x = sum(NOMBRE, na.rm = TRUE)) %>% pull(x)
    format(round(total), big.mark = " ", scientific = FALSE)
  })

  output$kpi_prenoms <- renderText({
    if (length(input$prenoms) == 0) "0" else as.character(length(input$prenoms))
  })

  output$graph_evolution <- renderPlot({
    req(donnees_filtrees())
    validate(need(length(input$prenoms) > 0, "Sélectionnez au moins un prénom dans les filtres."))
    d <- donnees_filtrees() %>% filter(PRENOM %in% input$prenoms) %>%
      group_by(ANNEE, PRENOM) %>% summarise(NOMBRE = sum(NOMBRE), .groups = "drop")
    validate(need(nrow(d) > 0, "Aucune donnée pour cette sélection."))
    ggplot(d, aes(x = ANNEE, y = NOMBRE, color = PRENOM)) +
      geom_line(linewidth = 0.9) + geom_point(size = 1.2) +
      scale_x_continuous(limits = input$annees, breaks = scales::pretty_breaks(8)) +
      scale_y_continuous(limits = c(0, NA), labels = scales::label_number(big.mark = " ")) +
      labs(x = "Année de naissance", y = "Nombre d'attributions", color = "Prénom") +
      theme_minimal(base_size = 13) + theme(legend.position = "bottom", panel.grid.minor = element_blank())
  })

  output$graph_top <- renderPlot({
    req(donnees())
    d <- donnees() %>% filter(ANNEE == input$annee_top)
    if (input$sexe != "Tous") d <- d %>% filter(SEXE == input$sexe)
    d <- d %>% group_by(PRENOM) %>% summarise(NOMBRE = sum(NOMBRE), .groups = "drop") %>%
      arrange(desc(NOMBRE), PRENOM) %>% slice_head(n = input$nb_top) %>%
      mutate(PRENOM = reorder(PRENOM, NOMBRE))
    validate(need(nrow(d) > 0, "Aucune donnée disponible pour cette année."))
    ggplot(d, aes(x = PRENOM, y = NOMBRE)) +
      geom_col(fill = "#315a83", width = 0.72) + coord_flip() +
      scale_y_continuous(limits = c(0, NA), labels = scales::label_number(big.mark = " ")) +
      labs(x = NULL, y = "Nombre d'attributions") +
      theme_minimal(base_size = 13) + theme(panel.grid.minor = element_blank())
  })

  output$table_donnees <- renderTable({
    req(donnees_filtrees())
    d <- donnees_filtrees()
    if (length(input$prenoms) > 0) d <- d %>% filter(PRENOM %in% input$prenoms)
    d %>% group_by(ANNEE, PRENOM, SEXE) %>% summarise(Effectif = sum(NOMBRE), .groups = "drop") %>%
      arrange(desc(ANNEE), desc(Effectif)) %>% head(500)
  }, striped = TRUE, bordered = FALSE, spacing = "s", digits = 0)

  output$telecharger <- downloadHandler(
    filename = function() paste0("donnees_prenoms_", Sys.Date(), ".csv"),
    content = function(file) {
      d <- donnees_filtrees()
      if (length(input$prenoms) > 0) d <- d %>% filter(PRENOM %in% input$prenoms)
      write_csv(d, file)
    }
  )
}

shinyApp(ui = ui, server = server)
