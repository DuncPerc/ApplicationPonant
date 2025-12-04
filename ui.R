

fluidPage(
   
    navbarPage(
      title = "Application Ponant", 
      theme = bs_theme(bootswatch = "cerulean"),
      # Activation de Font Awesome pour les icônes
      tags$head(
        tags$link(
          rel = "stylesheet",
          href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.5.0/css/all.min.css"
        )
      ),
      
      ## Onglet A propos
      tabPanel("A propos",
               div(
                 class = "d-flex align-items-center",
                 img(src = "logo_PONANT.png", height = "80px", class = "me-3"),
                 h2("Bienvenue sur l'application Ponant !", class = "mb-0")
               ),
               br(),
               column(
                 width = 12,
                 h3("Présentation"),
                 p("Cette application permet d’explorer l’évolution du logement sur les îles du Ponant 
         à travers plusieurs indicateurs clés (nombre d'habitants, taux de résidences secondaires et 
         prix médian au m²)."),
                 p("Elle propose deux pages principales :"),
                 
                 tags$ul(
                   tags$li(strong("Suivi dans le temps : "), "visualiser l’évolution des indicateurs"),
                   tags$li(strong("Comparaison : "), "comparer les valeurs selon les îles pour l’année la plus récente")
                 ),
                 
                 br(),
                 h3("Les îles du Ponant"),
                 p("Les îles du Ponant regroupent une quinzaine d’îles françaises situées sur les côtes 
         de la Manche et de l’Atlantique. Vous pouvez les localiser sur la carte ci-dessous.")
                 
               ),
               
               # Carte interactive
               leafletOutput("map", height = 500),
               
               br(),
               
               column(
                 width = 12,
                 # Lien cliquable
                 p("Pour en savoir plus, rendez-vous sur le site officiel des îles du Ponant : ",
                   tags$a(href = "https://www.iles-du-ponant.com/", "https://www.iles-du-ponant.com/",
                          target = "_blank")
                 )
               ),
               
               br(),
               hr(),  # Ligne de séparation
               p(em("Application réalisée par : Amadou Bocoum & Anya Levêque"))
               
      ),
      
      ## Onglet Evolution avec sidebar rétractable
      nav_panel(
        "Evolution",
        page_sidebar(
          title = uiOutput("titre_evolution"),
          sidebar = sidebar(
            # Sélection unique pour l'indicateur
            selectInput("indicateur_evo", "Choix de l'indicateur : ", 
                        choices = setNames(names(noms_indicateurs), noms_indicateurs)),
            # Sélection multiple pour les iles
            checkboxGroupInput("ile_evo", "Choix des îles : ", 
                        choices = sort(unique(df_ponant_long$ile)),
                        selected = "Aix")
          ),
          # Contenu principal
          fluidRow(
            div(
              class = "info-box-container",
              uiOutput("box_iles"),
              uiOutput("box_evol"),
              uiOutput("box_max"),
              uiOutput("box_min")
            )
          ),
          tags$style(HTML("
            .info-box-container {
              display: flex;
              flex-wrap: wrap;
              gap: 10px;
              justify-content: space-between;
            }
            .info-box {
              flex: 1 1 250px;   /* largeur minimale de 250px */
              max-width: 300px;  /* largeur maximale */
            }
          ")),
          tabsetPanel(
            tabPanel("Graphique", plotlyOutput("plot_evolution")),
            tabPanel("Tableau", tableOutput("table_evolution"))
          )
        )
      ),
      
      ## Onglet Comparaison avec sidebar rétractable
      tabPanel(
        "Comparaison",
        
        page_sidebar(
          title = uiOutput("titre_comparaison"),
          
          sidebar = sidebar(
            # Sélection unique pour l'indicateur
            selectInput("indicateur_comp", "Choix de l'indicateur : ", 
              choices = setNames(names(noms_indicateurs), noms_indicateurs)),
                   
            # Sélection multiple pour les iles
            checkboxGroupInput("ile_comp", "Choix des îles : ", 
              choices = sort(unique(df_ponant_long$ile)),
              selected = sort(unique(df_ponant_long$ile))),
            
            # Sélection unique pour l'année selon l'indicateur
            uiOutput("select_choix_annee")
            ),
            # Contenu principal
            mainPanel(
              tabsetPanel(
                tabPanel("Graphique", plotlyOutput("plot_comparaison")),
                tabPanel("Tableau", tableOutput("table_comparaison"))
              ),
              br(),
              plotlyOutput("donut_pop")
            )
          )
        )
   )
)
