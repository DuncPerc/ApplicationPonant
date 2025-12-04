
function(input, output, session) {
  
    # Fonction de formatage des entiers
    format_entier <- function(x) {
      formatted <- scales::number(x, accuracy = 1, big.mark = " ", trim = TRUE)
      formatted <- sub("\\.00$", "", formatted)
      return(formatted)
    }
    
    # Fonction de formatage des valeurs selon l'indicateur
    formater_valeurs <- function(df, indicateur) {
      df %>%
        mutate(
          # Formatage des valeurs affichées
          valeur_affichee = case_when(
            indicateur %in% c("nb_dhabitants", "prix_median_du_bati_au_m2") ~ format_entier(df$valeur), # Pour les entiers
            indicateur == "taux_residences_secondaires" ~ scales::percent(df$valeur, accuracy = 0.01),  # Pour les taux (format pourcentage)
            TRUE ~ as.character(df$valeur)  # Pour les autres indicateurs, afficher tel quel
          )
        )
    }
    
    nom_AxeColonne <- reactive({

    })
    
    # Fonction pour générer la box stylisée
    box_custom <- function(icon, couleur, valeur, titre) {
      div(
        style = paste0("
        display: inline-flex; align-items: center;
        background-color:", couleur, ";
        color: white; border-radius: 10px;
        padding: 10px 15px; box-shadow: 1px 1px 3px rgba(0,0,0,0.2);
        white-space: nowrap;
      "),
        # icône à gauche
        tags$i(class = icon, style = "font-size: 35px; margin-right: 15px; opacity: 0.9;"),
        # barre verticale
        div(style = "width: 2px; height: 40px; background-color: rgba(255,255,255,0.4); margin-right: 15px;"),
        # valeur + titre
        div(
          tags$div(style = "font-size: 20px; font-weight: bold;", valeur),
          tags$div(style = "font-size: 14px; opacity: 0.9;", titre)
        )
      )
    }
    
    # Fonction pour filtrer selon l'indicateur et les iles
    filter_indic_ile <- function(df, indic, iles){
      df_filtered <- df %>% 
        filter(categorie == indic, # Filtrer sur l'indicateur choisi par l'utilisateur
               ile %in% iles)  # Filtrer si l'ile est dans la liste des iles sélectionnées 
      
      return(df_filtered)
    }
    
    
    ###########################  PARTIE "A PROPOS"  ###########################
    
    ## Carte interactive
    output$map <- renderLeaflet({
      leaflet(data = iles_ponant) %>%
        addTiles() %>%
        addMarkers(
          ~long, ~lat,
          popup = ~paste0(
            "<b>", ile, "</b><br>",
            "Région : ", region, "<br>",
            "Département : ", departement
          )
        )
    })
  
    ############################  PARTIE EVOLUTION  ############################
  
    ## Fonction réactive pour la sélection du périmètre choisi par l'utilisateur
    perimetre_evolution <- reactive({
      
      # Filtrage sur l'indicateur et les iles choisies par l'utilisateur
      df_ponant_evolution <- filter_indic_ile(df_ponant_long, input$indicateur_evo, input$ile_evo) 
      
      if (input$indicateur_evo=="nb_dhabitants") {
        # Somme des valeurs par année pour les indicateurs numériques
        df_ponant_evolution <- df_ponant_evolution %>%
          group_by(annee) %>%
          summarise(valeur = sum(valeur, na.rm = TRUE))
      } else {
        # Pour les taux et les valeurs représentant une médiane, on fait la moyenne simple
        df_ponant_evolution <- df_ponant_evolution %>%
          group_by(annee) %>%
          summarise(valeur = mean(valeur, na.rm = TRUE))
      }

      return(df_ponant_evolution)
        
      })
    
    
    ## Titre de la page évolution
    output$titre_evolution <- renderUI({
      
      titre <- paste0("Evolution du ", tolower(noms_indicateurs[input$indicateur_evo]))
      
      sousTitre <- paste0(
        if (length(input$ile_evo) <= 1) {
          "Île : "
        } else if (input$indicateur_evo == "nb_dhabitants") {
          "Somme sur les îles : "
        } else {
          "Moyenne sur les îles : "
        }, 
        paste(input$ile_evo, collapse = ", ") 
      )
      
      div(
        class = "d-flex align-items-center",
        img(src = "logo_PONANT.png", height = "80px", class = "me-3"),
        div(
          h3(titre, class = "mb-0"),
          h5(sousTitre, class = "mb-0")
        )
      )
      
    })
    
    ## Box : nombre d'îles sélectionnées
    output$box_iles <- renderUI({
      valeur <- length(input$ile_evo)
      titre <- if (valeur > 1) "Îles sélectionnées" else "Île sélectionnée"
      
      box_custom(icon = "fa-solid fa-water", couleur = "#f5a623", valeur = valeur, titre = titre)
    })
    
    ## Box : évolution de l'indicateur au cours du temps
    output$box_evol <- renderUI({
      
      if (length(input$ile_evo)>0){
      
        df <- perimetre_evolution()
        # Tri par année
        df <- df %>% arrange(annee)
        
        # Sélection première et dernière année
        first <- df$valeur[1]
        last  <- df$valeur[nrow(df)]
        variation <- last - first
        var_pct <- 100 * (last / first - 1)
        
        titre <- switch(input$indicateur_evo,
                        "nb_dhabitants" = "Évolution population entre 1999 et 2019",
                        "prix_median_du_bati_au_m2" = "Évolution prix au m² entre 2019 et 2023",
                        "taux_residences_secondaires" = "Évolution taux logements secondaires entre 1999 et 2019")
        valeur_txt <- paste0(sprintf("%+.1f", var_pct), "%")
        couleur <- if (variation >= 0) "#00a65a" else "#e74c3c"
        icone <- if (variation >= 0) "fa-solid fa-arrow-up" else "fa-solid fa-arrow-down"
        
        box_custom(icon = icone, couleur = couleur, valeur = valeur_txt, titre = titre)
      }
    })
    
    ## Box : valeur maximale de l'indicateur
    output$box_max <- renderUI({
      
      if (length(input$ile_evo)>0){
        
        # Filtrage sur l'indicateur et les iles choisies par l'utilisateur
        df_ponant_evolution <- filter_indic_ile(df_ponant_long, input$indicateur_evo, input$ile_evo) 
        
        # Ligne contenant la plus grande valeur
        df_max <- df_ponant_evolution %>%
          slice_max(order_by = valeur, n = 1)
        
        valeur_txt <- paste0(switch(input$indicateur_evo,
                        "nb_dhabitants" = paste0(df_max$valeur, " habitants"),
                        "prix_median_du_bati_au_m2" = paste0(df_max$valeur," €/m²"),
                        "taux_residences_secondaires" = paste0(round(df_max$valeur*100, 2),"%")))
        titre <- paste0("Maximum", " - ", df_max$ile, " (", df_max$annee, ")")
        
        box_custom(icon = "fa-solid fa-circle-up", couleur = "#66B2FF", valeur = valeur_txt, titre = titre)
      }
    })
    
    ## Box : valeur minimale de l'indicateur
    output$box_min <- renderUI({
      
      if (length(input$ile_evo)>0){
        
        # Filtrage sur l'indicateur et les iles choisies par l'utilisateur
        df_ponant_evolution <- filter_indic_ile(df_ponant_long, input$indicateur_evo, input$ile_evo) 
        
        # Ligne contenant la plus petite valeur
        df_min <- df_ponant_evolution %>%
          slice_min(order_by = valeur, n = 1)
        
        valeur_txt <- paste0(switch(input$indicateur_evo,
                                    "nb_dhabitants" = paste0(df_min$valeur, " habitants"),
                                    "prix_median_du_bati_au_m2" = paste0(df_min$valeur," €/m²"),
                                    "taux_residences_secondaires" = paste0(round(df_min$valeur*100, 2),"%")))
        titre <- paste0("Minimum", " - ", df_min$ile, " (", df_min$annee, ")")
        
        box_custom(icon = "fa-solid fa-circle-down", couleur = "#66B2FF", valeur = valeur_txt, titre = titre)
      }
    })
    
    ## Graphique sur l'évolution de l'indicateur au fil des années
    output$plot_evolution <- renderPlotly({
      
      df <- perimetre_evolution()
      
      validate(need(nrow(df)>0, "Veuillez sélectionner une île !"))

      graphique_evolution <- df %>%
        arrange(annee) %>% 
        ggplot(aes(x = annee, y = valeur)) +
         geom_line(size=1.2, color= "#66B2FF")+
         geom_point()+
         labs(x = "", y = noms_indicateurs[input$indicateur_evo])
      
      ggplotly(graphique_evolution)
      
    })
    
    ## Tableau sur l'évolution de l'indicateur au fil des années
    output$table_evolution <- renderUI({
      tagList(
        # Style CSS pour le tableau
        tags$style(HTML("
          table {
            width: 100%;
            border-collapse: collapse;
          }
          th, td {
            text-align: center !important; /* Centre les valeurs et les noms des colonnes */
            padding: 10px;      /* Espacement autour du texte dans la cellule */
            border: 1px solid #ddd; /* Bordure */
          }
          
          th {
            background-color: #66B2FF; /* Couleur de fond pour les en-têtes */
          }
        ")),
        
        DT::renderDataTable({
          formater_valeurs(perimetre_evolution(), input$indicateur_evo) %>%
            select(annee, valeur_affichee) %>%
            rename(!!"Année" := annee) %>%
            rename(!!noms_indicateurs[input$indicateur_evo] := valeur_affichee) 
        },
        # Désactivation de certaines options
          options = list(
            paging = FALSE,         
            lengthChange = FALSE,   
            searching = FALSE,      
            ordering = FALSE,       
            info = FALSE            
          )
        )
      )
    })
    
    
    ###########################  PARTIE COMPARAISON  ###########################
    
    ## Fonction réactive pour la sélection du périmètre choisi par l'utilisateur
    perimetre_comparaison <- reactive({
      
      # Filtrage sur l'indicateur et les iles choisies par l'utilisateur
      df_ponant_comparaison <- filter_indic_ile(df_ponant_long,input$indicateur_comp, input$ile_comp)
      
      df_ponant_comparaison <- df_ponant_comparaison %>% 
        filter(annee == input$choix_annee) %>% # Filtre sur l'année sélectionnée
        arrange(valeur)  # Tri les valeurs dans un ordre croissant
      
      return(list(data = df_ponant_comparaison, annee=input$choix_annee))
      
    })
    
    ## Input à choix unique pour l'année selon l'indicateur
    output$select_choix_annee <- renderUI({
      
      # Filtrage sur l'indicateur et les iles choisies par l'utilisateur
      df_ponant_comp <- filter_indic_ile(df_ponant_long,input$indicateur_comp, input$ile_comp)
      # Année la plus récente pour l'indicateur choisie
      max_annee <- max(df_ponant_comp$annee, na.rm = TRUE)
      # Sélection unique de l'année
      selectInput(inputId = "choix_annee", label = "Choix de l'année :", choices = unique(df_ponant_comp$annee), selected=max_annee)
    })
      
    ## Titre de la page comparaison
    output$titre_comparaison <- renderUI({
      
      titre <- paste0(
        noms_indicateurs[input$indicateur_comp], 
        if(!is.null(input$ile_comp) && !is.null(input$choix_annee)) paste0(" par île en ", perimetre_comparaison()$annee) else " par île"
      )
      
      div(
        class = "d-flex align-items-center",
        img(src = "logo_PONANT.png", height = "80px", class = "me-3"),
        h3(titre, class = "mb-0")
      )

    })
    
    ## Graphique comparant l'indicateur choisi par île sur l'année la plus récente
    output$plot_comparaison <- renderPlotly({
      
      graphique_comparaison <- perimetre_comparaison()$data %>%
        mutate(ile = factor(ile, levels = .$ile)) %>%
        ggplot() +
        geom_col(aes(x = ile, y = valeur), fill = "#66B2FF") +
        labs(x = "", y = noms_indicateurs[input$indicateur_comp]) +
        theme(axis.text.x = element_text(angle = 45, hjust = 1))  # Rotation des labels
      
      # Conversion en graphique interactif plotly
      ggplotly(graphique_comparaison)
      
    })

    ## Tableau comparant l'indicateur choisi par îles sur l'année la plus récente
    output$table_comparaison <- renderUI({
      
      tagList(
  
        # Style CSS pour le tableau
        tags$style(HTML("
          table {
            width: 100%;
            border-collapse: collapse;
          }
          th, td {
            text-align: center !important;
            padding: 10px;     
            border: 1px solid #ddd; 
          }
          
          th {
            background-color: #66B2FF; 
          }
        ")),
        
        DT::renderDataTable({
          formater_valeurs(perimetre_comparaison()$data, input$indicateur_comp) %>%
            select(ile, valeur_affichee) %>%  
            rename(!!"Île" := ile) %>% 
            rename(!!noms_indicateurs[input$indicateur_comp] := valeur_affichee) 
        },
        # Désactivation de certaines options
          options = list(
            paging = FALSE,        
            lengthChange = FALSE,   
            searching = FALSE,      
            ordering = FALSE,       
            info = FALSE            
          )
        )
      )
    })
    
    ## Représentation graphique supplémentaire adapté à l'indicateur
    output$donut_pop <- renderPlotly({
      
      # Donut représentant la répartition du nombre d'habitants des îles du Ponant
      if (input$indicateur_comp == "nb_dhabitants") {
      
        # Récupèration du total population par île
        data_pop <- df_ponant_long %>%
          filter(categorie == "nb_dhabitants",
                 annee == input$choix_annee) %>% 
          group_by(ile) %>%
          summarise(pop_total = sum(valeur, na.rm = TRUE))
        
        total_pop <- sum(data_pop$pop_total, na.rm = TRUE)
        
        # Catégorise les îles sélectionnées et "Autres"
        ile_sel <- input$ile_comp
        
        data_plot <- data_pop %>%
          mutate(cat = ifelse(ile %in% ile_sel, ile, "Autres")) %>%
          group_by(cat) %>%
          summarise(pop = sum(pop_total))
        
        # Création du donut
        fig <- plot_ly(
          data_plot,
          labels = ~cat,
          values = ~pop,
          type = 'pie',
          hole = 0.5,
          textinfo = 'label',
          insidetextorientation = 'radial'
        ) %>%
          layout(
            title = paste0("Répartition des habitants en ", input$choix_annee),
            showlegend = FALSE,
            margin = list(t = 40),
            annotations = list(
              text = paste0("<b>", format(total_pop, big.mark = " "), "</b><br>Total"),
              showarrow = FALSE,
              x = 0.5,
              y = 0.5
            )
         )
        return (fig)
      }
        
      # Répartition des logements sur les îles sélectionnées
      else if (length(input$ile_comp)>0 & input$indicateur_comp == "taux_residences_secondaires") {
        
        # Filtrage des données pour l'année et les îles sélectionnées
        df_sel <- df_ponant_long %>%
          filter(annee == input$choix_annee, ile %in% input$ile_comp, 
                 categorie %in% c("taux_residences_secondaires", "taux_de_logements_vacants")) %>%
          select(ile, categorie, valeur)

        # Moyenne par catégorie
        df_moy <- df_sel %>%
          group_by(categorie) %>%
          summarise(valeur = mean(valeur, na.rm = TRUE)) %>%
          ungroup()
        
        # Extraction des moyennes
        taux_res <- round(df_moy$valeur[df_moy$categorie == "taux_residences_secondaires"],4)
        taux_vac <- round(df_moy$valeur[df_moy$categorie == "taux_de_logements_vacants"],4)
        # Calcul du taux de logements principaux par différence
        taux_princ <- 1 - taux_res - taux_vac
        
        # Création du dataframe pour le donut
        df_moy_taux <- tibble(
          cat = c("Résidences secondaires", "Logements vacants", "Logements principaux"),
          valeur = c(taux_res, taux_vac, taux_princ)
        )
        
        # Création du donut
        fig <- plot_ly(
          data = df_moy_taux,
          labels = ~cat,
          values = ~valeur,
          type = "pie",
          hole = 0.5,
          textinfo = "label",
          insidetextorientation = "radial"
        ) %>%
          layout(
            title = paste0("Répartition moyenne des types de logements en ", input$choix_annee, " sur les îles sélectionnées"),
            showlegend = FALSE,
            margin = list(t = 40)
          )
        
        return (fig)
      }
      else{
        
        return(NULL)
      }
            
    })
    

}
