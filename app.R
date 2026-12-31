library(shiny)
library(bslib)
library(DT)
library(lmtest)
library(shinyjs)
library(ggplot2)
library(VennDiagram)
library(gridExtra)

# source("linkTest.R")

# Interface utilisateur
ui <- fluidPage(
  useShinyjs(),
  page_navbar(
    id = "main_navbar",
  title = "Erreurs de Spécification en Régression Multiple",
  
  # Onglet Introduction
  nav_panel("Introduction",
            navset_tab(
           # Sous-onglet 1 : Concepts théoriques
           nav_panel("Concepts théoriques",
                     div(
                       style = "max-width: 1000px; margin: 0 auto; padding: 20px;",
                       
                       card(
                         card_header("Les Erreurs de Spécification en Régression Multiple"),
                         div(
                           style = "padding: 20px; line-height: 1.6;",
                           
                  
                  h3("Qu'est-ce qu'une erreur de spécification ?", style = "color: #2c3e50;"),
                  p("Une erreur de spécification survient lorsque le modèle économétrique estimé diffère du vrai modèle générateur des données. Ces erreurs peuvent prendre plusieurs formes :"),
                  
                  tags$ul(
                    tags$li(strong("Variables omises : "), "exclusion de variables pertinentes"),
                    tags$li(strong("Variables superflues : "), "inclusion de variables non pertinentes"),
                    tags$li(strong("Forme fonctionnelle incorrecte : "), "modèle linéaire vs non-linéaire"),
                    tags$li(strong("Erreurs sur les termes d'erreur : "), "hétéroscédasticité, autocorrélation")
                  ),
                  
                  hr(),
                  
                  h3("Exemple Concret : Analyse de la Performance Scolaire", style = "color: #2c3e50;"),
                  
                  div(
                    style = "background-color: #e8f4fd; padding: 20px; border-radius: 8px; margin: 20px 0;",
                    h4("Contexte :", style = "color: #1565c0; margin-bottom: 15px;"),
                    p("Un chercheur en sciences de l'éducation souhaite analyser les facteurs qui influencent la ", 
                      strong("note finale en mathématiques (Y)"), " d'élèves de terminale."),
                    
                    p("Le ", strong("vrai modèle"), " sous-jacent est :"),
                    div(
                      style = "text-align: center; margin: 15px 0; background-color: white; padding: 10px; border-radius: 4px;",
                      withMathJax("$$\\text{Note} = \\beta_0 + \\beta_1 \\times \\text{Heures d'étude} + \\beta_2 \\times \\text{Niveau socio-économique} + \\varepsilon$$")
                    ),
                    
                    tags$ul(
                      tags$li(strong("X₁ (Heures d'étude) : "), "nombre d'heures d'étude hebdomadaires"),
                      tags$li(strong("X₂ (Niveau socio-économique) : "), "indice composite du statut familial"),
                      tags$li("Ces variables sont ", strong("corrélées"), " car les familles aisées peuvent offrir de meilleures conditions d'étude")
                    )
                  ),
                  
                  h4("Scénarios d'erreurs de spécification :", style = "color: #495057; margin-top: 25px;"),
                  
                  div(
                    style = "display: grid; grid-template-columns: 1fr 1fr; gap: 20px; margin: 20px 0;",
                    
                    # Scénario 1 : Variable omise
                    div(
                      style = "background-color: #ffebee; padding: 15px; border-radius: 6px; border-left: 4px solid #e53935;",
                      h5("🚨 Variable Omise", style = "color: #c62828; margin-bottom: 10px;"),
                      p(strong("Modèle estimé : "), "Note ~ Heures d'étude"),
                      p("Le chercheur ignore le niveau socio-économique faute de données."),
                      p(strong("Conséquence : "), "L'effet des heures d'étude sera ", tags$em("surestimé"), 
                        " car il capte aussi l'effet du niveau socio-économique."),
                      
                      p(style = "font-size: 0.9em; font-style: italic;", 
                        "Biais = β₂ × cor(Heures, Niveau SES)")
                    ),
                    
                    # Scénario 2 : Variable superflue
                    div(
                      style = "background-color: #fff3e0; padding: 15px; border-radius: 6px; border-left: 4px solid #ff9800;",
                      h5("⚠️ Variable Superflue", style = "color: #ef6c00; margin-bottom: 10px;"),
                      p(strong("Modèle estimé : "), "Note ~ Heures d'étude + Niveau SES + Couleur cheveux"),
                      p("Le chercheur ajoute une variable non pertinente (couleur des cheveux)."),
                      p(strong("Conséquence : "), "Pas de biais, mais ", tags$em("perte d'efficacité"), 
                        " et risque de collinéarité."),
                      p(style = "font-size: 0.9em; font-style: italic;", 
                        "Erreurs-types gonflées, R² artificiellement élevé, risque de collinéarité")
                    )
                  ),
                  
                  div(
                    style = "background-color: #e8f5e8; padding: 15px; border-radius: 6px; margin: 20px 0;",
                    h5("✅ Modèle Bien Spécifié", style = "color: #2e7d32; margin-bottom: 10px;"),
                    p(strong("Modèle estimé : "), "Note ~ Heures d'étude + Niveau socio-économique"),
                    p("Toutes les variables pertinentes sont incluses, aucune variable superflue."),
                    p(strong("Résultat : "), "Estimations non biaisées et efficaces, inférences valides.")
                  ),
                  
                  hr(),
                  
                  h3("Le Biais de Variable Omise", style = "color: #2c3e50;"),
                  p("Le cas le plus critique est l'omission d'une variable pertinente. Considérons le vrai modèle :"),
                  
                  div(
                    style = "text-align: center; margin: 20px 0;",
                    withMathJax("$$Y = \\beta_0 + \\beta_1 X_1 + \\beta_2 X_2 + \\varepsilon$$")
                  ),
                  
                  p("Si nous estimons le modèle réduit (omettant X₂) :"),
                  
                  div(
                    style = "text-align: center; margin: 20px 0;",
                    withMathJax("$$Y = \\gamma_0 + \\gamma_1 X_1 + u$$")
                  ),
                  
                  p("Alors l'estimateur de β₁ sera biaisé. Le biais théorique est :"),
                  
                  div(
                    style = "text-align: center; margin: 20px 0; background-color: #f8f9fa; padding: 15px; border-left: 4px solid #007bff;",
                    withMathJax("$$E[\\hat{\\gamma}_1] - \\beta_1 = \\beta_2 \\times \\text{cor}(X_1, X_2)$$")
                  ),
                  
                  h4("Conditions pour un biais significatif :", style = "color: #495057;"),
                  tags$ol(
                    tags$li(strong("β₂ ≠ 0 : "), "la variable omise doit avoir un effet sur Y"),
                    tags$li(strong("cor(X₁,X₂) ≠ 0 : "), "les variables explicatives doivent être corrélées")
                  ),
                  
                  div(
                    style = "background-color: #e7f3ff; padding: 15px; border-radius: 5px; margin: 15px 0;",
                    p(strong("Point clé : "), "Si cor(X₁,X₂) = 0, il n'y a pas de biais même si X₂ est omise ! L'omission cause alors une perte d'efficacité mais pas de biais.")
                  ),
                  
                  hr(),
                  
                  h3("L'Inclusion de Variables Superflues", style = "color: #2c3e50;"),
                  p("L'inclusion d'une variable non pertinente (β₃ = 0) dans le modèle :"),
                  
                  div(
                    style = "text-align: center; margin: 20px 0;",
                    withMathJax("$$Y = \\beta_0 + \\beta_1 X_1 + \\beta_2 X_2 + \\beta_3 X_3 + \\varepsilon$$")
                  ),
                  
                  p("alors que le vrai modèle est :"),
                  
                  div(
                    style = "text-align: center; margin: 20px 0;",
                    withMathJax("$$Y = \\beta_0 + \\beta_1 X_1 + \\beta_2 X_2 + \\varepsilon$$")
                  ),
                  
                  h4("Conséquences de l'inclusion de variables superflues :", style = "color: #495057;"),
                  tags$ul(
                    tags$li(strong("Pas de biais : "), "E[β̂₁] = β₁, E[β̂₂] = β₂, E[β̂₃] = 0"),
                    tags$li(strong("R² artificiellement élevé : "), "sur-ajustement possible"),
                    tags$li(strong("Multicollinéarité : "), "si X₃ fortement corrélée avec X₁ ou X₂"),
                    tags$li(strong("Instabilité des coefficients : "), "estimations sensibles aux changements d'échantillon")
                  ),
                  
                  div(
                    style = "background-color: #fff3cd; padding: 15px; border-radius: 5px; margin: 15px 0;",
                    p(strong("Principe de parcimonie : "), "Il vaut mieux un modèle simple et correct qu'un modèle complexe avec des variables inutiles.")
                  ),
                  
                  hr(),
                  
                  h3("Tests de Spécification", style = "color: #2c3e50;"),
                  p("Comment détecter les erreurs de spécification en pratique ? Plusieurs tests statistiques permettent d'évaluer la validité du modèle spécifié :"),
                  
                  h4("1. Test RESET de Ramsey", style = "color: #495057;"),
                  div(
                    style = "background-color: #f8f9fa; padding: 15px; border-radius: 5px; margin: 15px 0;",
                    tags$ul(
                      tags$li(strong("Objectif : "), "détecter les erreurs de forme fonctionnelle"),
                      tags$li(strong("Principe : "), "ajouter les puissances des valeurs prédites au modèle"),
                      tags$li(strong("H₀ : "), "forme fonctionnelle correcte"),
                      tags$li(strong("Limitation : "), "peu sensible aux variables omises corrélées linéairement")
                    ),
                    p(style = "font-style: italic; margin-top: 10px;", 
                      "Dans notre exemple éducation : RESET pourrait détecter si la relation entre heures d'étude et note n'est pas linéaire (effet de saturation par exemple).")
                  ),
                  
                  h4("2. Test de Link", style = "color: #495057;"),
                  div(
                    style = "background-color: #f8f9fa; padding: 15px; border-radius: 5px; margin: 15px 0;",
                    tags$ul(
                      tags$li(strong("Objectif : "), "tester la linéarité de E[Y|X]"),
                      tags$li(strong("Principe : "), "régression de Y sur ŷ et ŷ²"),
                      tags$li(strong("H₀ : "), "E[Y|X] est linéaire en X"),
                      tags$li(strong("Avantage : "), "peut détecter certaines variables omises")
                    ),
                    p(style = "font-style: italic; margin-top: 10px;", 
                      "Dans notre exemple : Link pourrait révéler l'omission du niveau socio-économique si cette omission crée une non-linéarité apparente.")
                  ),
                  
                  h4("3. Test F pour Variables Omises", style = "color: #495057;"),
                  div(
                    style = "background-color: #f8f9fa; padding: 15px; border-radius: 5px; margin: 15px 0;",
                    tags$ul(
                      tags$li(strong("Objectif : "), "tester la significativité de variables supplémentaires"),
                      tags$li(strong("Principe : "), "comparer modèle restreint vs modèle complet"),
                      tags$li(strong("H₀ : "), "coefficients des variables supplémentaires = 0"),
                      tags$li(strong("Note : "), "requiert de connaître les variables potentiellement omises")
                    ),
                    p(style = "font-style: italic; margin-top: 10px;", 
                      "Dans notre exemple : si le chercheur soupçonne l'importance du niveau socio-économique, il peut tester sa significativité.")
                  ),
                  
                  div(
                    style = "background-color: #fff3cd; padding: 15px; border-radius: 5px; margin: 20px 0;",
                    h5("⚠️ Limites des Tests de Spécification", style = "color: #856404;"),
                    tags$ul(
                      tags$li("Les tests ne peuvent pas identifier ", tags$em("quelle"), " variable est omise"),
                      tags$li("Un test non significatif ne garantit pas l'absence d'erreur de spécification"),
                      tags$li("La puissance des tests dépend de la taille de l'échantillon"),
                      tags$li("Certains types d'erreurs sont plus difficiles à détecter que d'autres")
                    )
                  ),
                  
                  hr(),
                  
                  h3("Utilisation de cette Application", style = "color: #2c3e50;"),
                  p("Cette application vous permet de :"),
                  tags$ul(
                    tags$li("Définir les paramètres du vrai modèle (β₀, β₁, β₂)"),
                    tags$li("Contrôler la corrélation entre X₁ et X₂"),
                    tags$li("Choisir quelles variables inclure dans le modèle estimé"),
                    tags$li("Observer l'impact sur les estimations et les tests"),
                    tags$li("Comparer les résultats théoriques et empiriques")
                  ),
                  
                  div(
                    style = "background-color: #d4edda; padding: 15px; border-radius: 5px; margin: 20px 0;",
                    p(strong("Conseil d'utilisation : "), "Commencez par le modèle complet, puis omettez une variable et observez l'évolution du biais selon la corrélation entre les variables.")
                  )
                )
              )
                     )
           
  ),
  
  
  # Sous-onglet 2 : Visualisation de la variance  
  nav_panel("Décomposition de la variance",
            page_sidebar(
              sidebar = sidebar(
                width = 300,
                h4("Paramètres pour le diagramme"),
                
                # Première ligne : β₁ et β₂
                fluidRow(
                  column(6,
                         sliderInput("venn_b1", "β₁:", value = 1.5, min = 0, max = 3, step = 0.1)
                  ),
                  column(6,
                         sliderInput("venn_b2", "β₂:", value = 2.0, min = 0, max = 3, step = 0.1)
                  )
                ),
                
                # Deuxième ligne : corrélation et écart-type
                fluidRow(
                  column(6,
                         sliderInput("venn_correlation", "ρ(X₁,X₂):", value = 0.5, min = 0, max = 0.9, step = 0.1)
                  ),
                  column(6,
                         sliderInput("venn_sigma", "σ:", value = 1.0, min = 0.5, max = 2, step = 0.1)
                  )
                ),
                
                hr(),
                
                h4("Affichage des cercles"),
                div(
                  style = "background-color: #f8f9fa; padding: 10px; border-radius: 5px;",
                  fluidRow(
                    column(6,
                           checkboxInput("show_x1", "Afficher X₁", value = TRUE)
                    ),
                    column(6,
                           checkboxInput("show_x2", "Afficher X₂", value = TRUE)
                    )
                  )
                ),
                
                hr(),
                
                div(
                  style = "background-color: #e8f4fd; padding: 10px; border-radius: 5px; font-size: 12px;",
                  h5("💡 Utilisation pédagogique :"),
                  tags$ul(
                    tags$li("Masquez X₂ pour voir l'effet d'omission"),
                    tags$li("Masquez X₁ pour voir l'effet inverse"),
                    tags$li("Observez comment les zones se redistribuent")
                  )
                )
              ),
              
              navset_tab(
                # Sous-onglet : Représentation graphique
                nav_panel("Représentation graphique",
                          div(
                            layout_columns(
                              # Diagramme de Venn
                              card(
                                card_header("Variance de Y"),
                                plotOutput("venn_diagram", height = "500px")
                              ),
                              
                              # Explication du biais
                              card(
                                card_header("Impact de l'Omission de Variable"),
                                div(
                                  style = "padding: 15px;",
                                  uiOutput("venn_explanation")
                                )
                              ),
                              
                              col_widths = c(6, 6)
                            )
                          )
                ),
                
                # Sous-onglet : Analyses numériques
                nav_panel("Analyses numériques",
                          div(
                            style = "max-width: 1200px; margin: 0 auto; padding: 20px;",
                            
                            # Tableau récapitulatif enrichi
                            card(
                              card_header("Analyses Détaillées"),
                              div(
                                layout_columns(
                                  # Colonne 1 : Tableau des R²
                                  div(
                                    h5("Comparaison des R²", style = "color: #495057; margin-bottom: 10px;"),
                                    DTOutput("venn_calculations"),
                                    
                                    hr(style = "margin: 15px 0;"),
                                    
                                    h5("Formules du biais", style = "color: #495057;"),
                                    div(
                                      style = "background-color: #f8f9fa; padding: 10px; border-radius: 4px; font-size: 12px;",
                                      withMathJax("Si X₂ omise : $$E[\\hat{\\beta}_1] = \\beta_1 + \\beta_2 \\times \\rho_{12}$$"),
                                      withMathJax("Si X₁ omise : $$E[\\hat{\\beta}_2] = \\beta_2 + \\beta_1 \\times \\rho_{12}$$")
                                    )
                                  ),
                                  
                                  # Colonne 2 : Métriques additionnelles
                                  div(
                                    div(
                                      style = "display: flex; align-items: center; gap: 8px; margin-bottom: 10px;",
                                      h5("Métriques de Performance", style = "color: #495057; margin: 0;"),
                                      actionButton("show_interpretation", "", 
                                                   icon = icon("info-circle"), 
                                                   style = "background: none; border: none; color: #007bff; font-size: 16px; padding: 2px;",
                                                   title = "Cliquez pour voir l'interprétation des métriques")
                                    ),
                                    
                                    uiOutput("performance_metrics"),
                                    
                                    hr(style = "margin: 15px 0;"),
                                    
                                    h5("Impact de la Corrélation", style = "color: #495057;"),
                                    uiOutput("correlation_impact")
                                  ),
                                  
                                  col_widths = c(6, 6)
                                )
                              )
                            )
                          )
                )
              )
            )
  )  

  )
  ),
  
  # Onglet Simulation
  nav_panel("Simulation",
            page_sidebar(
              sidebar = sidebar(
                width = 300,
                tags$style(HTML("
          .sidebar .form-group { margin-bottom: 8px; }
          .sidebar h4 { margin-bottom: 10px; margin-top: 5px; font-size: 16px; }
          .sidebar hr { margin: 8px 0; }
          .sidebar .shiny-input-container { margin-bottom: 5px; }
          .sidebar label { font-size: 14px; margin-bottom: 2px; }
        #bias_analysis {
          white-space: pre-wrap !important;
          word-wrap: break-word !important;
          overflow-wrap: break-word !important;
          max-width: 100% !important;
          font-size: 11px;
          line-height: 1.4;
        }
        ")),
                h4("Paramètres de la Population"),
                
                # Première ligne : n
                numericInput("n", "Taille échantillon (n):", value = 100, min = 30, max = 1000, step = 10, width = "100%"),
                
                # Deuxième ligne : coefficients de régression
                fluidRow(
                  column(6, sliderInput("b1", "β₁:", value = 1.5, min = -5, max = 5, step = 0.1)),
                  column(6, sliderInput("b2", "β₂:", value = 2, min = -5, max = 5, step = 0.1))
                ),
                
                # Troisième ligne : sigma et R12
                fluidRow(
                  column(6, sliderInput("sigma", "σ:", value = 1, min = 0.1, max = 5, step = 0.1)),
                  column(6, sliderInput("correlation", "ρ(X₁,X₂):", value = 0.5, min = 0, max = 0.9, step = 0.05))
                ),
                
                hr(),
                h4("Variable superflue"),
                checkboxInput("include_x3", "Ajouter X₃ (β₃ = 0)", value = FALSE),
                conditionalPanel(
                  condition = "input.include_x3",
                  fluidRow(
                    column(6, sliderInput("correlation_x3_x1", "ρ(X₃,X₁):", value = 0, min = -0.9, max = 0.9, step = 0.1)),
                    column(6, sliderInput("correlation_x3_x2", "ρ(X₃,X₂):", value = 0, min = -0.9, max = 0.9, step = 0.1))
                  )
                ),
                
                hr(),
                h4("Variables à inclure"),
                fluidRow(
                  column(4, checkboxInput("include_x1", "X₁", value = TRUE)),
                  column(4, checkboxInput("include_x2", "X₂", value = TRUE)),
                  column(4, conditionalPanel(
                    condition = "input.include_x3",
                    checkboxInput("include_x3_model", "X₃", value = FALSE)
                  ))
                ),
                hr(),
                
                actionButton("generate", "Nouvelles données", class = "btn-primary btn-sm", 
                             style = "width: 100%; font-size: 12px;"),
#                br(),
                downloadButton("download_data", "Télécharger données", class = "btn-secondary btn-sm",
                               style = "width: 100%; font-size: 12px; margin-top: 8px;"),
#                br(), 
                actionButton("reset_params", "Réinitialiser", 
                             class = "btn-warning btn-sm", 
                             style = "width: 100%; font-size: 12px;"),
                hr(),
                h4("Configuration actuelle", style = "font-size: 14px; color: #495057;"),
                div(
                  style = "background-color: #f8f9fa; padding: 8px; border-radius: 4px; font-size: 11px;",
                  verbatimTextOutput("current_params")
                )
              ),
              
              div(
                style = "display: flex; flex-direction: column; height: 80vh;",
                
                layout_columns(
                  # Colonne de gauche : Modèles théorique et estimé
                  div(
                    card(
                      card_header("Modèle théorique"),
                      div(
                        style = "padding: 8px 15px;",
                        withMathJax("$$Y = \\beta_0 + \\beta_1 X_1 + \\beta_2 X_2 + \\varepsilon$$"),
                        uiOutput("theoretical_values")
                      )
                    ),
                    br(),
                    card(
                      card_header("Modèle estimé"),
                      div(
                        style = "padding: 8px 15px;",
                        uiOutput("model_equation"),
                        hr(style = "margin: 8px 0;"),
                        DTOutput("regression_summary")
                      )
                    )
                  ),
                  
                  # Colonne de droite : Analyse du biais
                  card(
                    card_header("Analyse du biais"),
                    div(
                      style = "padding: 8px 15px; word-wrap: break-word; white-space: pre-wrap; overflow-wrap: break-word; max-width: 100%;",
                      verbatimTextOutput("bias_analysis")
                    )
                  ),
                  
                  col_widths = c(6, 6)
                )
              )
            )
  ),

  # Onglet Laboratoire d'exercices
  nav_panel("Laboratoire",
            div(
              style = "max-width: 1200px; margin: 0 auto; padding: 20px;",
              
              card(
                card_header("Laboratoire d'Exercices Guidés"),
                div(
                  style = "padding: 20px;",
                  
                  h4("Choisissez un exercice :", style = "color: #2c3e50;"),
                  
                  fluidRow(
                    column(6,
                           selectInput("exercise_choice", 
                                       label = "Exercice :",
                                       choices = list(
                                         "Introduction générale" = "intro",
                                         "Exercice 1: Modèle bien spécifié" = "ex1",
                                         "Exercice 2: Variables orthogonales" = "ex2", 
                                         "Exercice 3: Biais de variable omise (forte corrélation)" = "ex3",
                                         "Exercice 4: Biais de variable omise (faible corrélation)" = "ex4",
                                         "Exercice 5: Variable superflue non corrélée" = "ex5",
                                         "Exercice 6: Variable superflue corrélée" = "ex6",
                                         "Exercice 7: Double erreur de spécification" = "ex7",
                                         "Exercice 8A: Effet taille échantillon (petit)" = "ex8a",  # MODIFIÉ
                                         "Exercice 8B: Effet taille échantillon (grand)" = "ex8b"  # AJOUTÉ
                                       ),
                                       selected = "intro",
                                       width = "100%")
                    ),
                    column(6,
                           conditionalPanel(
                             condition = "input.exercise_choice != 'intro'",
                             div(
                               style = "margin-top: 25px;",
                               actionButton("apply_exercise", "Appliquer les paramètres", 
                                            class = "btn-success",
                                            style = "width: 100%; font-size: 14px;"),
                               br(), br(),
                               actionButton("goto_simulation", "Aller à la simulation →", 
                                            class = "btn-primary",
                                            style = "width: 100%; font-size: 14px;")
                             )
                           )
                    )
                  ),
                  
                  hr(),
                  
                  # Contenu de l'exercice sélectionné
                  uiOutput("exercise_content")
                )
              )
            )
  ),
  # Lien vers le manuel
  nav_spacer(),
  nav_item(tags$head(tags$style(HTML("
  a.lien-manuel { display: inline-block; padding: 8px 20px !important; border: 2px solid #0d6efd !important; border-radius: 8px !important;
    background: #fff !important; color: #0a58ca !important; font-size: 19px; font-weight: 600; line-height: 1.4; white-space: nowrap; text-decoration: none; }
  a.lien-manuel:hover, a.lien-manuel:focus { background: #0d6efd !important; color: #fff !important; }
  @media (max-width: 600px) { a.lien-manuel { padding: 6px 9px !important; font-size: 16px; } }
  li:has(> a.lien-manuel), .nav-item:has(> a.lien-manuel) { margin-left: auto; }
  .navbar a.lien-manuel, .nav a.lien-manuel { padding: 4px 14px !important; font-size: 18px; }
"))),
    tags$a("📖 Manuel", class = "lien-manuel", target = "_blank", rel = "noopener",
      title = "Ouvrir le manuel : Le modèle linéaire et le diagnostic",
      href = "https://dcstats.org/simRegDiag/chapters/01-cadre.html"))

  )
)

# Logique serveur
server <- function(input, output, session) {
  
  # Données réactives
  data <- reactiveVal()
  
  # Générer les données initiales
  observe({
    generate_data()
  })
  
  # Générer nouvelles données quand le bouton est cliqué
  observeEvent(input$generate, {
    generate_data()
  })
  
  # Fonction pour générer les données
  generate_data <- function() {
    set.seed(sample(1:10000, 1))
    
    # Générer X1 et X2 avec corrélation contrôlée
    x1 <- rnorm(input$n, mean = 0, sd = 1)
    
    # Générer X2 corrélé avec X1 selon le paramètre de corrélation
    rho <- input$correlation
    x2 <- rho * x1 + sqrt(1 - rho^2) * rnorm(input$n, mean = 0, sd = 1)
    
    # Générer β₀ aléatoirement entre 0 et 10
    b0_random <- runif(1, min = 0, max = 10)
    
    # Générer Y selon le modèle théorique
    y <- b0_random + input$b1 * x1 + input$b2 * x2 + rnorm(input$n, mean = 0, sd = input$sigma)
    
    # Générer X3 (variable superflue) si nécessaire
    if (input$include_x3) {
      rho_x3_x1 <- input$correlation_x3_x1
      rho_x3_x2 <- input$correlation_x3_x2
      
      # Générer X3 avec corrélations partielles contrôlées
      # Utiliser la décomposition de Cholesky pour contrôler les corrélations multiples
      epsilon_x3 <- rnorm(input$n, mean = 0, sd = 1)
      
      # Méthode simplifiée : combiner les effets de X1 et X2
      x3 <- rho_x3_x1 * x1 + rho_x3_x2 * x2 + 
        sqrt(1 - rho_x3_x1^2 - rho_x3_x2^2 + 2*rho_x3_x1*rho_x3_x2*rho) * epsilon_x3
      
      df <- data.frame(Y = y, X1 = x1, X2 = x2, X3 = x3)
    } else {
      df <- data.frame(Y = y, X1 = x1, X2 = x2)
    }
    
    data(df)
  }

  
  # Tableau des résultats de régression
  output$model_equation <- renderUI({
    req(data())
    df <- data()
    
    # Construire la formule selon les variables sélectionnées
    vars_selected <- c()
    if (input$include_x1) vars_selected <- c(vars_selected, "X1")
    if (input$include_x2) vars_selected <- c(vars_selected, "X2")
    if (input$include_x3 && input$include_x3_model) vars_selected <- c(vars_selected, "X3")
    
    if (length(vars_selected) == 0) {
      model_spec <- lm(Y ~ 1, data = df)
      model_type <- "Intercept seulement"
      coefs <- coef(model_spec)
      equation_numeric <- sprintf("$$\\hat{Y} = %.3f$$", coefs[1])
    } else {
      formula_str <- paste("Y ~", paste(vars_selected, collapse = " + "))
      model_spec <- lm(as.formula(formula_str), data = df)
      
      # Déterminer le type de modèle
      if ("X3" %in% vars_selected) {
        model_type <- "Modèle avec variable superflue X₃"
      } else if (length(vars_selected) == 2 && "X1" %in% vars_selected && "X2" %in% vars_selected) {
        model_type <- "Modèle complet"
      } else {
        omitted <- setdiff(c("X1", "X2"), vars_selected)
        if (length(omitted) > 0) {
          model_type <- paste("Variable(s)", paste(omitted, collapse = ", "), "omise(s)")
        } else {
          model_type <- "Modèle partiel"
        }
      }
      
      # Construire l'équation
      coefs <- coef(model_spec)
      terms <- paste(sprintf("%.3f %s", coefs[-1], names(coefs)[-1]), collapse = " + ")
      equation_numeric <- sprintf("$$\\hat{Y} = %.3f + %s$$", coefs[1], terms)
    }
    
    div(
      h5(model_type, style = "color: #0066cc;"),
      withMathJax(equation_numeric)
    )
  })
  
  output$regression_summary <- renderDT({
    req(data())
    df <- data()
    
    # Construire la formule selon les variables sélectionnées
    vars_selected <- c()
    if (input$include_x1) vars_selected <- c(vars_selected, "X1")
    if (input$include_x2) vars_selected <- c(vars_selected, "X2")
    if (input$include_x3 && input$include_x3_model) vars_selected <- c(vars_selected, "X3")
    
    if (length(vars_selected) == 0) {
      model_spec <- lm(Y ~ 1, data = df)
    } else {
      formula_str <- paste("Y ~", paste(vars_selected, collapse = " + "))
      model_spec <- lm(as.formula(formula_str), data = df)
    }
    
    # Créer le tableau des résultats
    coef_data <- summary(model_spec)$coefficients
    results <- data.frame(
      Coefficient = rownames(coef_data),
      Estimation = round(coef_data[,1], 3),
      `Erreur Standard` = round(coef_data[,2], 3),
      `Valeur t` = round(coef_data[,3], 3),
      `Pr(>|t|)` = round(coef_data[,4], 4),
      check.names = FALSE
    )
    
    datatable(results, 
              options = list(dom = 't', pageLength = 10, ordering = FALSE),
              rownames = FALSE)
  })
  
  # Analyse du biais - AVEC TEST STATISTIQUE RIGOUREUX
  output$bias_analysis <- renderText({
    req(data())
    df <- data()
    
    if (input$include_x1 && input$include_x2) {
      model_spec <- lm(Y ~ X1 + X2, data = df)
      
      analysis <- paste0(
        "═══════════════════════════════════════════════\n",
        "MODÈLE COMPLET - TESTS DE VALIDATION\n",
        "═══════════════════════════════════════════════\n\n",
        
        "AJUSTEMENT DU MODÈLE:\n",
        "────────────────────\n",
        sprintf("R² ajusté:                       %8.3f\n", summary(model_spec)$adj.r.squared),
        sprintf("Erreur standard résiduelle:      %8.3f\n", summary(model_spec)$sigma),
        
        "✅ Modèle complet estimé.\n   Aucun biais de variable omise attendu."
      )
      
        analysis <- paste0(analysis, "\n\n",
                           "TESTS DE SPÉCIFICATION AVANCÉS:\n",
                           "──────────────────────────────\n")
        
        # Test RESET de Ramsey
        tryCatch({
          reset_test <- resettest(model_spec, power = 2:3, type = "fitted")
          analysis <- paste0(analysis,
                             sprintf("Test RESET de Ramsey:\n"),
                             sprintf("  H₀: Forme fonctionnelle correcte\n"),
                             sprintf("  Statistique F = %.3f\n", reset_test$statistic),
                             sprintf("  p-value       = %.4f\n", reset_test$p.value),
                             if (reset_test$p.value < 0.05) {
                               "  ⚠️ Erreur de spécification détectée!\n"
                             } else {
                               "  ✅ Forme fonctionnelle acceptable.\n"
                             }, "\n"
          )
        }, error = function(e) {
          analysis <- paste0(analysis, "Test RESET non disponible.\n\n")
        })
        
        # Test de Link
        tryCatch({
          # Créer les variables pour le linktest manuellement
          y_hat <- fitted(model_spec)
          y_hat_squared <- y_hat^2
          
          # Régression auxiliaire pour le linktest
          link_model <- lm(df$Y ~ y_hat + y_hat_squared)
          link_summary <- summary(link_model)
          
          # Test de significativité de y_hat²
          t_stat_link <- link_summary$coefficients["y_hat_squared", "t value"]
          p_value_link <- link_summary$coefficients["y_hat_squared", "Pr(>|t|)"]
          
          analysis <- paste0(analysis,
                             sprintf("Test de Link:\n"),
                             sprintf("  H₀: E[Y|X] est linéaire en X\n"),
                             sprintf("  Coefficient ŷ²: %.4f\n", link_summary$coefficients["y_hat_squared", "Estimate"]),
                             sprintf("  Statistique t = %.3f\n", t_stat_link),
                             sprintf("  p-value       = %.4f\n", p_value_link),
                             if (p_value_link < 0.05) {
                               "  ⚠️ Non-linéarité détectée!\n"
                             } else {
                               "  ✅ Forme linéaire acceptable.\n"
                             }, "\n"
          )
        }, error = function(e) {
          analysis <- paste0(analysis, "Test de Link non disponible.\n\n")
        })
      
      
      return(analysis)
      
    } else if (input$include_x1 && !input$include_x2) {
      model_spec <- lm(Y ~ X1, data = df)
      
      # Analyse du biais (code existant avec nouveau formatage)
      beta1_true <- input$b1
      beta1_estimated <- coef(model_spec)["X1"]
      bias <- beta1_estimated - beta1_true
      se_beta1 <- summary(model_spec)$coefficients["X1", "Std. Error"]
      t_stat <- bias / se_beta1
      p_value <- 2 * pt(abs(t_stat), df = model_spec$df.residual, lower.tail = FALSE)
      cor_x1x2 <- cor(df$X1, df$X2)
      bias_theorique <- input$b2 * cor_x1x2
      
      analysis <- paste0(
        "═══════════════════════════════════════════════\n",
        "ANALYSE DU BIAIS DE VARIABLE OMISE (X₂ omise)\n",
        "═══════════════════════════════════════════════\n\n",
        
        "COMPARAISON DES COEFFICIENTS:\n",
        "─────────────────────────────\n",
        sprintf("Vraie valeur de β₁ (population): %8.3f\n", beta1_true),
        sprintf("Coefficient β₁ estimé:           %8.3f\n", beta1_estimated),
        sprintf("Biais observé:                   %8.3f\n", bias),
        sprintf("Erreur standard:                 %8.3f\n\n", se_beta1),
        
        "TEST STATISTIQUE DU BIAIS:\n",
        "──────────────────────────\n",
        "H₀: β̂₁ = β₁ (pas de biais)\n",
        "H₁: β̂₁ ≠ β₁ (biais présent)\n\n",
        sprintf("Statistique t = %.3f\n", t_stat),
        sprintf("p-value       = %.4f\n\n", p_value),
        
        "CORRÉLATIONS ET BIAIS THÉORIQUE:\n",
        "────────────────────────────────\n",
        sprintf("ρ théorique (population):        %8.1f\n", input$correlation),
        sprintf("r observé (échantillon):         %8.3f\n\n", cor_x1x2),
        
        "Formule du biais théorique:\n",
        "E[β̂₁] - β₁ = β₂ × cor(X₁,X₂)\n\n",
        sprintf("Biais théorique attendu:\n"),
        sprintf("%.3f × %.3f = %.3f\n\n", input$b2, cor_x1x2, bias_theorique),
        
        "CONCLUSION:\n",
        "───────────\n",
        if (abs(input$correlation) < 0.1) {
          "📝 Note: ρ théorique ≈ 0 → biais théorique ≈ 0\n   Le biais observé provient de la variabilité d'échantillonnage.\n\n"
        } else {
          ""
        },
        if (p_value < 0.05) {
          "⚠️ BIAIS STATISTIQUEMENT SIGNIFICATIF (p < 0.05)!\n   L'omission de X₂ biaise significativement l'estimation de β₁."
        } else {
          "✅ Pas de biais statistiquement significatif (p ≥ 0.05)."
        }
      )
      
      # Tests avancés 
        model_full <- lm(Y ~ X1 + X2, data = df)
        
        analysis <- paste0(analysis, "\n\n",
                           "TESTS DE SPÉCIFICATION AVANCÉS:\n",
                           "──────────────────────────────\n")
        
        # Test RESET
        tryCatch({
          reset_test <- resettest(model_spec, power = 2:3, type = "fitted")
          analysis <- paste0(analysis,
                             sprintf("Test RESET de Ramsey:\n"),
                             sprintf("  H₀: Forme fonctionnelle correcte\n"),
                             sprintf("  Statistique F = %.3f\n", reset_test$statistic),
                             sprintf("  p-value       = %.4f\n", reset_test$p.value),
                             if (reset_test$p.value < 0.05) {
                               "  ⚠️ Erreur de spécification détectée!\n"
                             } else {
                               "  ⚠️ RESET ne détecte pas l'omission de X₂\n     (limitation du test pour variables omises)\n"
                             }, "\n"
          )
        }, error = function(e) {
          analysis <- paste0(analysis, "Test RESET non disponible.\n\n")
        })
        
        # Test de Link
        tryCatch({
          y_hat <- fitted(model_spec)
          y_hat_squared <- y_hat^2
          link_model <- lm(df$Y ~ y_hat + y_hat_squared)
          link_summary <- summary(link_model)
          t_stat_link <- link_summary$coefficients["y_hat_squared", "t value"]
          p_value_link <- link_summary$coefficients["y_hat_squared", "Pr(>|t|)"]
          
          analysis <- paste0(analysis,
                             sprintf("Test de Link:\n"),
                             sprintf("  H₀: E[Y|X] est linéaire\n"),
                             sprintf("  Coefficient ŷ²: %.4f\n", link_summary$coefficients["y_hat_squared", "Estimate"]),
                             sprintf("  Statistique t = %.3f\n", t_stat_link),
                             sprintf("  p-value       = %.4f\n", p_value_link),
                             if (p_value_link < 0.05) {
                               "  ⚠️ Non-linéarité détectée!\n     (peut indiquer variable omise)\n"
                             } else {
                               "  ⚠️ Link ne détecte pas l'omission\n"
                             }, "\n"
          )
        }, error = function(e) {
          analysis <- paste0(analysis, "Test de Link non disponible.\n\n")
        })
        
        # Test F pour variable omise
        tryCatch({
          f_test <- anova(model_spec, model_full)
          analysis <- paste0(analysis,
                             sprintf("Test F pour variable omise:\n"),
                             sprintf("  H₀: β₁ = 0 (X₁ non significatif)\n"),
                             sprintf("  Statistique F = %.3f\n", f_test$F[2]),
                             sprintf("  p-value       = %.4f\n", f_test$`Pr(>F)`[2]),
                             "\n",
                             "INTERPRÉTATION:\n",
                             if (f_test$`Pr(>F)`[2] < 0.05) {
                               sprintf("  ⚠️ X₁ est statistiquement significatif!\n") %+%
                                 if (abs(input$correlation) < 0.1) {
                                   "     Bien que ρ ≈ 0, β₁ ≠ 0 dans le vrai modèle.\n" %+%
                                     "     L'omission cause une perte d'information mais\n" %+%
                                     "     peu de biais sur β₂ (car cor(X₁,X₂) ≈ 0).\n"
                                 } else {
                                   sprintf("     L'omission de X₁ cause un DOUBLE problème:\n") %+%
                                     sprintf("     1) Perte d'information (β₁ = %.1f ≠ 0)\n", input$b1) %+%
                                     sprintf("     2) Biais sur β₂ (car cor(X₁,X₂) = %.1f ≠ 0)\n", input$correlation)
                                 }
                             } else {
                               "  ✅ X₁ n'est pas statistiquement significatif.\n" %+%
                                 "     (Rare: cela suggère β₁ ≈ 0 ou variance élevée)\n"
                             }
          )
        }, error = function(e) {
          analysis <- paste0(analysis, "Test F non disponible.\n")
        })
      
      
      return(analysis)
      
    } else if (!input$include_x1 && input$include_x2) {
      model_spec <- lm(Y ~ X2, data = df)
      
      # COMPARER avec la vraie valeur de β₂ (paramètre de population)
      beta2_true <- input$b2
      beta2_estimated <- coef(model_spec)["X2"]
      bias <- beta2_estimated - beta2_true
      
      # TEST STATISTIQUE DU BIAIS
      se_beta2 <- summary(model_spec)$coefficients["X2", "Std. Error"]
      t_stat <- bias / se_beta2
      p_value <- 2 * pt(abs(t_stat), df = model_spec$df.residual, lower.tail = FALSE)
      
      # Corrélation observée et biais théorique
      cor_x1x2 <- cor(df$X1, df$X2)
      bias_theorique <- input$b1 * cor_x1x2
      
      analysis <- paste0(
        "═══════════════════════════════════════════════\n",
        "ANALYSE DU BIAIS DE VARIABLE OMISE (X₁ omise)\n",
        "═══════════════════════════════════════════════\n\n",
        
        "COMPARAISON DES COEFFICIENTS:\n",
        "─────────────────────────────\n",
        sprintf("Vraie valeur de β₂ (population): %8.3f\n", beta2_true),
        sprintf("Coefficient β₂ estimé:           %8.3f\n", beta2_estimated),
        sprintf("Biais observé:                   %8.3f\n", bias),
        sprintf("Erreur standard:                 %8.3f\n\n", se_beta2),
        
        "TEST STATISTIQUE DU BIAIS:\n",
        "──────────────────────────\n",
        "H₀: β̂₂ = β₂ (pas de biais)\n",
        "H₁: β̂₂ ≠ β₂ (biais présent)\n\n",
        sprintf("Statistique t = %.3f\n", t_stat),
        sprintf("p-value       = %.4f\n\n", p_value),
        
        "CORRÉLATIONS ET BIAIS THÉORIQUE:\n",
        "────────────────────────────────\n",
        sprintf("ρ théorique (population):        %8.1f\n", input$correlation),
        sprintf("r observé (échantillon):         %8.3f\n\n", cor_x1x2),
        
        "Formule du biais théorique:\n",
        "E[β̂₂] - β₂ = β₁ × cor(X₁,X₂)\n\n",
        sprintf("Biais théorique attendu:\n"),
        sprintf("%.3f × %.3f = %.3f\n\n", input$b1, cor_x1x2, bias_theorique),
        
        "CONCLUSION:\n",
        "───────────\n",
        if (abs(input$correlation) < 0.1) {
          "📝 Note: ρ théorique ≈ 0 → biais théorique ≈ 0\n   Le biais observé provient de la variabilité d'échantillonnage.\n\n"
        } else {
          ""
        },
        if (p_value < 0.05) {
          "⚠️ BIAIS STATISTIQUEMENT SIGNIFICATIF (p < 0.05)!\n   L'omission de X₁ biaise significativement l'estimation de β₂."
        } else {
          "✅ Pas de biais statistiquement significatif (p ≥ 0.05)."
        }
      )
      
      # Tests avancés 
        model_full <- lm(Y ~ X1 + X2, data = df)
        
        analysis <- paste0(analysis, "\n\n",
                           "TESTS DE SPÉCIFICATION AVANCÉS:\n",
                           "──────────────────────────────\n")
        
        # Test RESET
        tryCatch({
          reset_test <- resettest(model_spec, power = 2:3, type = "fitted")
          analysis <- paste0(analysis,
                             sprintf("Test RESET de Ramsey:\n"),
                             sprintf("  H₀: Forme fonctionnelle correcte\n"),
                             sprintf("  Statistique F = %.3f\n", reset_test$statistic),
                             sprintf("  p-value       = %.4f\n", reset_test$p.value),
                             if (reset_test$p.value < 0.05) {
                               "  ⚠️ Erreur de spécification détectée!\n"
                             } else {
                               "  ⚠️ RESET ne détecte pas l'omission de X₁\n     (limitation du test pour variables omises)\n"
                             }, "\n"
          )
        }, error = function(e) {
          analysis <- paste0(analysis, "Test RESET non disponible.\n\n")
        })
        
        # Test de Link
        tryCatch({
          y_hat <- fitted(model_spec)
          y_hat_squared <- y_hat^2
          link_model <- lm(df$Y ~ y_hat + y_hat_squared)
          link_summary <- summary(link_model)
          t_stat_link <- link_summary$coefficients["y_hat_squared", "t value"]
          p_value_link <- link_summary$coefficients["y_hat_squared", "Pr(>|t|)"]
          
          analysis <- paste0(analysis,
                             sprintf("Test de Link:\n"),
                             sprintf("  H₀: E[Y|X] est linéaire\n"),
                             sprintf("  Coefficient ŷ²: %.4f\n", link_summary$coefficients["y_hat_squared", "Estimate"]),
                             sprintf("  Statistique t = %.3f\n", t_stat_link),
                             sprintf("  p-value       = %.4f\n", p_value_link),
                             if (p_value_link < 0.05) {
                               "  ⚠️ Non-linéarité détectée!\n     (peut indiquer variable omise)\n"
                             } else {
                               "  ⚠️ Link ne détecte pas l'omission\n"
                             }, "\n"
          )
        }, error = function(e) {
          analysis <- paste0(analysis, "Test de Link non disponible.\n\n")
        })
        
        # Test F pour variable omise
        tryCatch({
          f_test <- anova(model_spec, model_full)
          analysis <- paste0(analysis,
                             sprintf("Test F pour variable omise:\n"),
                             sprintf("  H₀: β₂ = 0 (X₂ non significatif)\n"),
                             sprintf("  Statistique F = %.3f\n", f_test$F[2]),
                             sprintf("  p-value       = %.4f\n", f_test$`Pr(>F)`[2]),
                             "\n",
                             "INTERPRÉTATION:\n",
                             if (f_test$`Pr(>F)`[2] < 0.05) {
                               sprintf("  ⚠️ X₂ est statistiquement significatif!\n") %+%
                                 if (abs(input$correlation) < 0.1) {
                                   "     Bien que ρ ≈ 0, β₂ ≠ 0 dans le vrai modèle.\n" %+%
                                     "     L'omission cause une perte d'information mais\n" %+%
                                     "     peu de biais sur β₁ (car cor(X₁,X₂) ≈ 0).\n"
                                 } else {
                                   sprintf("     L'omission de X₂ cause un DOUBLE problème:\n") %+%
                                     sprintf("     1) Perte d'information (β₂ = %.1f ≠ 0)\n", input$b2) %+%
                                     sprintf("     2) Biais sur β₁ (car cor(X₁,X₂) = %.1f ≠ 0)\n", input$correlation)
                                 }
                             } else {
                               "  ✅ X₂ n'est pas statistiquement significatif.\n" %+%
                                 "     (Rare: cela suggère β₂ ≈ 0 ou variance élevée)\n"
                             }
          )
        }, error = function(e) {
          analysis <- paste0(analysis, "Test F non disponible.\n")
        })
      
      
      return(analysis)
    } else if (input$include_x1 && input$include_x2 && input$include_x3 && input$include_x3_model) {
      model_spec <- lm(Y ~ X1 + X2 + X3, data = df)
      
      analysis <- paste0(
        "═══════════════════════════════════════════════\n",
        "ANALYSE DE VARIABLE SUPERFLUE (X₃ incluse)\n",
        "═══════════════════════════════════════════════\n\n",
        
        "IMPACT SUR LES ESTIMATIONS:\n",
        "──────────────────────────\n",
        sprintf("β̂₁ estimé:     %8.3f (vraie valeur: %.3f)\n", coef(model_spec)["X1"], input$b1),
        sprintf("β̂₂ estimé:     %8.3f (vraie valeur: %.3f)\n", coef(model_spec)["X2"], input$b2),
        sprintf("β̂₃ estimé:     %8.3f (vraie valeur: 0.000)\n\n", coef(model_spec)["X3"]),
        
        "TEST DE SIGNIFICATIVITÉ DE X₃:\n",
        "─────────────────────────────\n",
        sprintf("H₀: β₃ = 0 (X₃ non pertinente)\n"),
        sprintf("Statistique t = %.3f\n", summary(model_spec)$coefficients["X3", "t value"]),
        sprintf("p-value       = %.4f\n\n", summary(model_spec)$coefficients["X3", "Pr(>|t|)"]),
        
        if (summary(model_spec)$coefficients["X3", "Pr(>|t|)"] > 0.05) {
          "✅ X₃ n'est pas significative (comme attendu).\n   La variable superflue est correctement identifiée."
        } else {
          "⚠️ X₃ apparaît significative par hasard!\n   Risque de Type I (faux positif)."
        }
      )
      
      return(analysis)
      
    } else if (input$include_x3 && input$include_x3_model && !input$include_x1 && !input$include_x2) {
      # Cas X3 seule
      model_spec <- lm(Y ~ X3, data = df)
      
      analysis <- paste0(
        "═══════════════════════════════════════════════\n",
        "ANALYSE : VARIABLE SUPERFLUE SEULE (X₃ uniquement)\n",
        "═══════════════════════════════════════════════\n\n",
        
        "ESTIMATION AVEC VARIABLE SUPERFLUE UNIQUEMENT :\n",
        "─────────────────────────────────────────────\n",
        sprintf("β̂₃ estimé:     %8.3f (vraie valeur: 0.000)\n", coef(model_spec)["X3"]),
        sprintf("R² du modèle:  %8.3f\n\n", summary(model_spec)$r.squared),
        
        "⚠️ MODÈLE TRÈS MAL SPÉCIFIÉ !\n",
        "Les variables pertinentes X₁ et X₂ sont omises.\n",
        "X₃ capture artificiellement une partie de la variation de Y.\n"
      )
      
      return(analysis)
      
    } else if (input$include_x1 && input$include_x3 && input$include_x3_model && !input$include_x2) {
      # Cas X1 + X3
      model_spec <- lm(Y ~ X1 + X3, data = df)
      
      analysis <- paste0(
        "═══════════════════════════════════════════════\n",
        "ANALYSE : X₁ + VARIABLE SUPERFLUE (X₂ omise)\n",
        "═══════════════════════════════════════════════\n\n",
        
        "DOUBLE PROBLÈME DE SPÉCIFICATION :\n",
        "────────────────────────────────\n",
        "1. Variable pertinente X₂ omise → BIAIS sur β̂₁\n",
        "2. Variable superflue X₃ incluse → PERTE D'EFFICACITÉ\n\n",
        
        sprintf("β̂₁ estimé:     %8.3f (vraie valeur: %.3f)\n", coef(model_spec)["X1"], input$b1),
        sprintf("β̂₃ estimé:     %8.3f (vraie valeur: 0.000)\n\n", coef(model_spec)["X3"]),
        
        "⚠️ SPÉCIFICATION TRÈS PROBLÉMATIQUE !\n",
        "L'inclusion de X₃ ne compense pas l'omission de X₂.\n"
      )
      
      return(analysis)
      
    } else if (input$include_x2 && input$include_x3 && input$include_x3_model && !input$include_x1) {
      # Cas X2 + X3  
      model_spec <- lm(Y ~ X2 + X3, data = df)
      
      analysis <- paste0(
        "═══════════════════════════════════════════════\n",
        "ANALYSE : X₂ + VARIABLE SUPERFLUE (X₁ omise)\n",
        "═══════════════════════════════════════════════\n\n",
        
        "DOUBLE PROBLÈME DE SPÉCIFICATION :\n",
        "────────────────────────────────\n",
        "1. Variable pertinente X₁ omise → BIAIS sur β̂₂\n",
        "2. Variable superflue X₃ incluse → PERTE D'EFFICACITÉ\n\n",
        
        sprintf("β̂₂ estimé:     %8.3f (vraie valeur: %.3f)\n", coef(model_spec)["X2"], input$b2),
        sprintf("β̂₃ estimé:     %8.3f (vraie valeur: 0.000)\n\n", coef(model_spec)["X3"]),
        
        "⚠️ SPÉCIFICATION TRÈS PROBLÉMATIQUE !\n",
        "L'inclusion de X₃ ne compense pas l'omission de X₁.\n"
      )
      
      return(analysis)
      
    } else {
      return("Aucune variable explicative incluse.\nModèle intercept seulement.")
    }
  })
  
  
  output$theoretical_values <- renderUI({
    req(data())
    df <- data()
    
    # Récupérer β₀ à partir des données générées (approximation par régression complète)
    model_full <- lm(Y ~ X1 + X2, data = df)
    b0_estimated <- coef(model_full)[1]
    
    div(
      style = "margin: 5px 0 0 0; padding: 0;",
      withMathJax(sprintf("$$Y = %.1f + %.1f X_1 + %.1f X_2 + \\varepsilon$$", 
                          b0_estimated, input$b1, input$b2))
    )
  })
  
  # Dans la fonction server, ajouter après les autres outputs :
  
  # Contenu des exercices
  output$exercise_content <- renderUI({
    switch(input$exercise_choice,
           "intro" = div(
             h3("Bienvenue au Laboratoire d'Exercices", style = "color: #2c3e50;"),
             p("Ce laboratoire vous propose des exercices guidés pour explorer systématiquement les erreurs de spécification en régression multiple."),
             
             h4("Structure des exercices :", style = "color: #495057;"),
             tags$ol(
               tags$li("Lisez l'objectif pédagogique et la configuration proposée"),
               tags$li("Cliquez sur 'Appliquer les paramètres' pour configurer automatiquement la simulation"),
               tags$li("Allez à l'onglet Simulation pour observer les résultats"),
               tags$li("Revenez ici pour lire l'interprétation et passer à l'exercice suivant")
             ),
             
             div(
               style = "background-color: #e8f4fd; padding: 15px; border-radius: 5px; margin: 15px 0;",
               p(strong("Conseil : "), "Prenez le temps d'observer les résultats de chaque exercice avant de passer au suivant. Les concepts se construisent progressivement.")
             )
           ),
           
           "ex1" = div(
             h3("Exercice 1 : Modèle Bien Spécifié", style = "color: #28a745;"),
             
             h4("Objectif pédagogique :"),
             p("Comprendre le comportement d'un modèle correctement spécifié comme référence."),
             
             h4("Configuration :"),
             tags$ul(
               tags$li("n = 200 (échantillon de taille moyenne)"),
               tags$li("β₁ = 2.0, β₂ = 1.5 (effets modérés)"),
               tags$li("ρ(X₁,X₂) = 0.3 (corrélation modérée)"),
               tags$li("σ = 1.5 (bruit modéré)"),
               tags$li("Variables incluses : X₁ et X₂")
             ),
             
             h4("À observer :"),
             tags$ul(
               tags$li("Les estimations β̂₁ et β̂₂ sont-elles proches des vraies valeurs ?"),
               tags$li("Les tests de spécification (RESET, Link) acceptent-ils le modèle ?"),
               tags$li("Les coefficients sont-ils significatifs ?")
             ),
             
             h4("Interprétation attendue :"),
             div(
               style = "background-color: #d4edda; padding: 15px; border-radius: 5px;",
               p("✅ Modèle bien spécifié : estimations non biaisées, tests de spécification acceptent le modèle, inférences valides.")
             )
           ),
           
           "ex2" = div(
             h3("Exercice 2 : Variables Orthogonales", style = "color: #17a2b8;"),
             
             h4("Objectif pédagogique :"),
             p("Démontrer l'absence de biais quand les variables explicatives sont orthogonales."),
             
             h4("Configuration :"),
             tags$ul(
               tags$li("n = 150"),
               tags$li("β₁ = 2.5, β₂ = -1.8"),
               tags$li("ρ(X₁,X₂) = 0.0 (variables orthogonales)"),
               tags$li("σ = 1.0"),
               tags$li("Variables incluses : X₁ seulement (X₂ omise)")
             ),
             
             h4("À observer :"),
             tags$ul(
               tags$li("Y a-t-il un biais sur β̂₁ malgré l'omission de X₂ ?"),
               tags$li("Le biais théorique calculé est-il proche de zéro ?"),
               tags$li("Que dit le test statistique du biais ?")
             ),
             
             h4("Interprétation attendue :"),
             div(
               style = "background-color: #cce5ff; padding: 15px; border-radius: 5px;",
               p("📘 Théorème important : Quand ρ(X₁,X₂) = 0, l'omission de X₂ ne biaise pas β̂₁, même si β₂ ≠ 0. Il y a perte d'efficacité mais pas de biais.")
             )
           ),
           
           "ex3" = div(
             h3("Exercice 3 : Biais de Variable Omise (Forte Corrélation)", style = "color: #dc3545;"),
             
             h4("Objectif pédagogique :"),
             p("Observer un biais important causé par une forte corrélation entre les variables."),
             
             h4("Configuration :"),
             tags$ul(
               tags$li("n = 100"),
               tags$li("β₁ = 1.0, β₂ = 3.0 (effet important de X₂)"),
               tags$li("ρ(X₁,X₂) = 0.8 (forte corrélation positive)"),
               tags$li("σ = 0.8 (bruit faible pour mieux voir le biais)"),
               tags$li("Variables incluses : X₁ seulement")
             ),
             
             h4("À observer :"),
             tags$ul(
               tags$li("Comparer β̂₁ estimé avec la vraie valeur β₁ = 1.0"),
               tags$li("Le biais observé correspond-il au biais théorique ?"),
               tags$li("Le test statistique détecte-t-il le biais ?")
             ),
             
             h4("Interprétation attendue :"),
             div(
               style = "background-color: #f8d7da; padding: 15px; border-radius: 5px;",
               p("⚠️ Biais important : β̂₁ surestimé car β₂ > 0 et ρ > 0. Biais théorique ≈ 3.0 × 0.8 = 2.4")
             )
           ),
           
           "ex4" = div(
             h3("Exercice 4 : Biais de Variable Omise (Faible Corrélation)", style = "color: #fd7e14;"),
             
             h4("Objectif pédagogique :"),
             p("Montrer que la corrélation faible réduit le biais, même avec un effet important."),
             
             h4("Configuration :"),
             tags$ul(
               tags$li("n = 100"),
               tags$li("β₁ = 1.0, β₂ = 3.0 (même effet que l'exercice 3)"),
               tags$li("ρ(X₁,X₂) = 0.1 (faible corrélation)"),
               tags$li("σ = 0.8"),
               tags$li("Variables incluses : X₁ seulement")
             ),
             
             h4("À comparer avec l'exercice 3 :"),
             tags$ul(
               tags$li("Le biais est-il plus faible malgré le même β₂ ?"),
               tags$li("Le biais théorique est-il cohérent : 3.0 × 0.1 = 0.3 ?"),
               tags$li("L'impact de la corrélation sur le biais est-il visible ?")
             ),
             
             h4("Interprétation attendue :"),
             div(
               style = "background-color: #fff3cd; padding: 15px; border-radius: 5px;",
               p("📊 La corrélation faible atténue considérablement le biais. Même effet (β₂), mais biais réduit.")
             )
           ),
           
           "ex5" = div(
             h3("Exercice 5 : Variable Superflue Non Corrélée", style = "color: #6610f2;"),
             
             h4("Objectif pédagogique :"),
             p("Étudier l'impact d'une variable superflue orthogonale aux variables pertinentes."),
             
             h4("Configuration :"),
             tags$ul(
               tags$li("n = 150"),
               tags$li("β₁ = 1.5, β₂ = 2.5"),
               tags$li("ρ(X₁,X₂) = 0.4"),
               tags$li("σ = 1.2"),
               tags$li("X₃ ajoutée avec ρ(X₃,X₁) = 0.0 et ρ(X₃,X₂) = 0.0"),
               tags$li("Variables incluses : X₁, X₂ et X₃")
             ),
             
             h4("À observer :"),
             tags$ul(
               tags$li("Les estimations de β₁ et β₂ sont-elles biaisées ?"),
               tags$li("X₃ est-elle détectée comme non significative ?"),
               tags$li("Y a-t-il une perte d'efficacité (erreurs-types plus élevées) ?")
             ),
             
             h4("Interprétation attendue :"),
             div(
               style = "background-color: #e8e3ff; padding: 15px; border-radius: 5px;",
               p("🔍 Variable superflue orthogonale : pas de biais mais perte d'efficacité mineure. X₃ devrait être non significative.")
             )
           ),
           
           "ex6" = div(
             h3("Exercice 6 : Variable Superflue Corrélée", style = "color: #e83e8c;"),
             
             h4("Objectif pédagogique :"),
             p("Montrer l'aggravation des problèmes quand la variable superflue est corrélée."),
             
             h4("Configuration :"),
             tags$ul(
               tags$li("n = 120"),
               tags$li("β₁ = 2.0, β₂ = 1.8"),
               tags$li("ρ(X₁,X₂) = 0.3"),
               tags$li("σ = 1.0"),
               tags$li("X₃ ajoutée avec ρ(X₃,X₁) = 0.7 et ρ(X₃,X₂) = 0.2"),
               tags$li("Variables incluses : X₁, X₂ et X₃")
             ),
             
             h4("À observer :"),
             tags$ul(
               tags$li("Les erreurs-types sont-elles plus élevées qu'en ex5 ?"),
               tags$li("Y a-t-il des problèmes de collinéarité ?"),
               tags$li("X₃ pourrait-elle apparaître significative par hasard ?")
             ),
             
             h4("Interprétation attendue :"),
             div(
               style = "background-color: #ffe8f0; padding: 15px; border-radius: 5px;",
               p("⚠️ Collinéarité : erreurs-types gonflées, risque de faux positifs. Variable superflue corrélée plus problématique.")
             )
           ),
           
           "ex7" = div(
             h3("Exercice 7 : Double Erreur de Spécification", style = "color: #dc3545;"),
             
             h4("Objectif pédagogique :"),
             p("Combiner les erreurs : variable pertinente omise ET variable superflue incluse."),
             
             h4("Configuration :"),
             tags$ul(
               tags$li("n = 100"),
               tags$li("β₁ = 2.2, β₂ = -1.5"),
               tags$li("ρ(X₁,X₂) = 0.6 (forte corrélation)"),
               tags$li("σ = 0.9"),
               tags$li("X₃ ajoutée avec ρ(X₃,X₁) = 0.4"),
               tags$li("Variables incluses : X₁ et X₃ seulement (X₂ omise)")
             ),
             
             h4("À observer :"),
             tags$ul(
               tags$li("Le biais sur β₁ à cause de l'omission de X₂"),
               tags$li("L'inefficacité causée par l'inclusion de X₃"),
               tags$li("X₃ peut-elle \"masquer\" le problème d'omission ?")
             ),
             
             h4("Interprétation attendue :"),
             div(
               style = "background-color: #f8d7da; padding: 15px; border-radius: 5px;",
               p("💥 Pire scénario : biais ET inefficacité. La variable superflue ne corrige pas l'omission de la variable pertinente.")
             )
           ),
           
           "ex8a" = div(
             h3("Exercice 8A : Petit Échantillon", style = "color: #20c997;"),
             
             h4("Objectif pédagogique :"),
             p("Observer la détection des erreurs de spécification avec un petit échantillon."),
             
             h4("Configuration :"),
             tags$ul(
               tags$li("n = 30 (petit échantillon)"),
               tags$li("β₁ = 1.8, β₂ = 2.5"),
               tags$li("ρ(X₁,X₂) = 0.5"),
               tags$li("σ = 1.5"),
               tags$li("Variables incluses : X₁ seulement (X₂ omise)")
             ),
             
             h4("À observer :"),
             tags$ul(
               tags$li("La p-value du test statistique du biais"),
               tags$li("La précision des estimations (erreurs-types)"),
               tags$li("La performance des tests de spécification")
             ),
             
             h4("Interprétation attendue :"),
             div(
               style = "background-color: #fff3cd; padding: 15px; border-radius: 5px;",
               p("⚠️ Petit échantillon : détection difficile du biais malgré sa présence théorique.")
             )
           ),
           
           "ex8b" = div(
             h3("Exercice 8B : Grand Échantillon", style = "color: #20c997;"),
             
             h4("Objectif pédagogique :"),
             p("Comparer avec l'exercice 8A - même biais mais grand échantillon."),
             
             h4("Configuration :"),
             tags$ul(
               tags$li("n = 500 (grand échantillon)"),
               tags$li("β₁ = 1.8, β₂ = 2.5 (identique à 8A)"),
               tags$li("ρ(X₁,X₂) = 0.5 (identique à 8A)"),
               tags$li("σ = 1.5 (identique à 8A)"),
               tags$li("Variables incluses : X₁ seulement (X₂ omise)")
             ),
             
             h4("À comparer avec l'exercice 8A :"),
             tags$ul(
               tags$li("La p-value du biais est-elle plus petite ?"),
               tags$li("Les erreurs-types sont-elles plus petites ?"),
               tags$li("Les tests RESET/Link détectent-ils mieux l'erreur ?")
             ),
             
             h4("Interprétation attendue :"),
             div(
               style = "background-color: #d1ecf1; padding: 15px; border-radius: 5px;",
               p("📈 Grand échantillon : meilleure détection des erreurs de spécification, estimations plus précises, tests plus puissants.")
             )
           )
    )  # Fermeture du switch()
  })
  
  output$current_params <- renderText({
    paste0(
      "Configuration actuelle:\n",
      "n=", input$n, ", σ=", input$sigma, ", ρ=", input$correlation,
      ", β₁=", input$b1, ", β₂=", input$b2
    )
  })
  
  # Navigation vers l'onglet Simulation
  observeEvent(input$goto_simulation, {
    updateNavbarPage(session, inputId = "main_navbar", selected = "Simulation")
  })
  
  # Réinitialiser les paramètres
  observeEvent(input$reset_params, {
    updateNumericInput(session, "n", value = 100)
    updateSliderInput(session, "sigma", value = 1)
    updateSliderInput(session, "correlation", value = 0.5)
    updateSliderInput(session, "b1", value = 1.5)
    updateSliderInput(session, "b2", value = 2)
    updateCheckboxInput(session, "include_x3", value = FALSE)
    updateCheckboxInput(session, "include_x1", value = TRUE)
    updateCheckboxInput(session, "include_x2", value = TRUE)
    
    showNotification(
      "Paramètres réinitialisés aux valeurs par défaut", 
      type = "message", 
      duration = 2
    )
  })
    
  # Downloadhandler pour sauvegarder les données
  output$download_data <- downloadHandler(
    filename = function() {
      paste0("donnees_regression_", format(Sys.Date(), "%Y%m%d"), "_", 
             format(Sys.time(), "%H%M%S"), ".csv")
    },
    content = function(file) {
      req(data())
      df <- data()
      
      # Ajouter des métadonnées sur les paramètres utilisés
      metadata <- data.frame(
        Parametre = c("n", "sigma", "correlation", "beta0", "beta1", "beta2", 
                      "include_x1", "include_x2"),
        Valeur = c(input$n, input$sigma, input$correlation, input$b0, input$b1, input$b2,
                   input$include_x1, input$include_x2),
        stringsAsFactors = FALSE
      )
      
      # Créer un fichier temporaire pour combiner métadonnées et données
      temp_file <- tempfile(fileext = ".csv")
      
      # Écrire les métadonnées
      write.csv(metadata, temp_file, row.names = FALSE)
      write("", temp_file, append = TRUE)  # Ligne vide
      write("# DONNEES GENEREES:", temp_file, append = TRUE)
      
      # Ajouter les données
      write.table(df, temp_file, append = TRUE, sep = ",", 
                  row.names = FALSE, col.names = TRUE)
      
      # Copier vers le fichier de destination
      file.copy(temp_file, file, overwrite = TRUE)
    }
  )
  
  # Remplacer cette section dans le serveur :
  
  # Appliquer les paramètres d'exercice
  observeEvent(input$apply_exercise, {
    switch(input$exercise_choice,
           "ex1" = {
             updateNumericInput(session, "n", value = 200)
             updateSliderInput(session, "sigma", value = 1.5)
             updateSliderInput(session, "correlation", value = 0.3)
             updateSliderInput(session, "b1", value = 2.0)
             updateSliderInput(session, "b2", value = 1.5)
             updateCheckboxInput(session, "include_x3", value = FALSE)
             updateCheckboxInput(session, "include_x1", value = TRUE)
             updateCheckboxInput(session, "include_x2", value = TRUE)
           },
           "ex2" = {
             updateNumericInput(session, "n", value = 150)
             updateSliderInput(session, "sigma", value = 1.0)
             updateSliderInput(session, "correlation", value = 0.0)
             updateSliderInput(session, "b1", value = 2.5)
             updateSliderInput(session, "b2", value = -1.8)
             updateCheckboxInput(session, "include_x3", value = FALSE)
             updateCheckboxInput(session, "include_x1", value = TRUE)
             updateCheckboxInput(session, "include_x2", value = FALSE)
           },
           "ex3" = {
             updateNumericInput(session, "n", value = 100)
             updateSliderInput(session, "sigma", value = 0.8)
             updateSliderInput(session, "correlation", value = 0.8)
             updateSliderInput(session, "b1", value = 1.0)
             updateSliderInput(session, "b2", value = 3.0)
             updateCheckboxInput(session, "include_x3", value = FALSE)
             updateCheckboxInput(session, "include_x1", value = TRUE)
             updateCheckboxInput(session, "include_x2", value = FALSE)
           },
           "ex4" = {
             updateNumericInput(session, "n", value = 100)
             updateSliderInput(session, "sigma", value = 0.8)
             updateSliderInput(session, "correlation", value = 0.1)
             updateSliderInput(session, "b1", value = 1.0)
             updateSliderInput(session, "b2", value = 3.0)
             updateCheckboxInput(session, "include_x3", value = FALSE)
             updateCheckboxInput(session, "include_x1", value = TRUE)
             updateCheckboxInput(session, "include_x2", value = FALSE)
           },
           "ex5" = {
             updateNumericInput(session, "n", value = 150)
             updateSliderInput(session, "sigma", value = 1.2)
             updateSliderInput(session, "correlation", value = 0.4)
             updateSliderInput(session, "b1", value = 1.5)
             updateSliderInput(session, "b2", value = 2.5)
             updateCheckboxInput(session, "include_x3", value = TRUE)
             updateSliderInput(session, "correlation_x3_x1", value = 0.0)
             updateSliderInput(session, "correlation_x3_x2", value = 0.0)
             updateCheckboxInput(session, "include_x1", value = TRUE)
             updateCheckboxInput(session, "include_x2", value = TRUE)
             updateCheckboxInput(session, "include_x3_model", value = TRUE)
           },
           "ex6" = {
             updateNumericInput(session, "n", value = 120)
             updateSliderInput(session, "sigma", value = 1.0)
             updateSliderInput(session, "correlation", value = 0.3)
             updateSliderInput(session, "b1", value = 2.0)
             updateSliderInput(session, "b2", value = 1.8)
             updateCheckboxInput(session, "include_x3", value = TRUE)
             updateSliderInput(session, "correlation_x3_x1", value = 0.7)
             updateSliderInput(session, "correlation_x3_x2", value = 0.2)
             updateCheckboxInput(session, "include_x1", value = TRUE)
             updateCheckboxInput(session, "include_x2", value = TRUE)
             updateCheckboxInput(session, "include_x3_model", value = TRUE)
           },
           "ex7" = {
             updateNumericInput(session, "n", value = 100)
             updateSliderInput(session, "sigma", value = 0.9)
             updateSliderInput(session, "correlation", value = 0.6)
             updateSliderInput(session, "b1", value = 2.2)
             updateSliderInput(session, "b2", value = -1.5)
             updateCheckboxInput(session, "include_x3", value = TRUE)
             updateSliderInput(session, "correlation_x3_x1", value = 0.4)
             updateSliderInput(session, "correlation_x3_x2", value = 0.0)
             updateCheckboxInput(session, "include_x1", value = TRUE)
             updateCheckboxInput(session, "include_x2", value = FALSE)
             updateCheckboxInput(session, "include_x3_model", value = TRUE)
           },
           "ex8a" = {
             # Étape A - petit échantillon
             updateNumericInput(session, "n", value = 30)
             updateSliderInput(session, "sigma", value = 1.5)
             updateSliderInput(session, "correlation", value = 0.5)
             updateSliderInput(session, "b1", value = 1.8)
             updateSliderInput(session, "b2", value = 2.5)
             updateCheckboxInput(session, "include_x3", value = FALSE)
             updateCheckboxInput(session, "include_x1", value = TRUE)
             updateCheckboxInput(session, "include_x2", value = FALSE)
           },
           "ex8b" = {
             # Étape B - grand échantillon
             updateNumericInput(session, "n", value = 500)  # SEULE DIFFÉRENCE
             updateSliderInput(session, "sigma", value = 1.5)
             updateSliderInput(session, "correlation", value = 0.5)
             updateSliderInput(session, "b1", value = 1.8)
             updateSliderInput(session, "b2", value = 2.5)
             updateCheckboxInput(session, "include_x3", value = FALSE)
             updateCheckboxInput(session, "include_x1", value = TRUE)
             updateCheckboxInput(session, "include_x2", value = FALSE)
           }
    )
    
    shinyjs::delay(100, {
      generate_data()
      showNotification(
        "Paramètres appliqués avec succès!", 
        type = "default", 
        duration = 3
      )
    })
  })
  
  # Navigation vers l'onglet Simulation
  observeEvent(input$goto_simulation, {
    updateNavbarPage(session, inputId = NULL, selected = "Simulation")
  })

  # Résumé des paramètres actuels
  output$current_params <- renderText({
    req(input$n, input$sigma, input$correlation, input$b1, input$b2)
    
    params <- paste0(
      "n = ", input$n, "\n",
      "σ = ", input$sigma, "\n", 
      "ρ(X₁,X₂) = ", input$correlation, "\n",
      "β₁ = ", input$b1, "\n",
      "β₂ = ", input$b2
    )
    
    if (input$include_x3) {
      params <- paste0(params, "\n",
                       "X₃ incluse:\n",
                       "ρ(X₃,X₁) = ", input$correlation_x3_x1, "\n",
                       "ρ(X₃,X₂) = ", input$correlation_x3_x2)
    }
    
    variables <- c()
    if (input$include_x1) variables <- c(variables, "X₁")
    if (input$include_x2) variables <- c(variables, "X₂") 
    if (input$include_x3 && input$include_x3_model) variables <- c(variables, "X₃")
    
    params <- paste0(params, "\n\nVariables: ", 
                     if(length(variables) == 0) "Aucune" else paste(variables, collapse = ", "))
    
    return(params)
  })
  
  observe({
    if (is.null(input$venn_b1)) {
      updateSliderInput(session, "venn_b1", value = 1.5)
    }
    if (is.null(input$venn_b2)) {
      updateSliderInput(session, "venn_b2", value = 2.0)
    }
    if (is.null(input$venn_correlation)) {
      updateSliderInput(session, "venn_correlation", value = 0.5)
    }
    if (is.null(input$venn_sigma)) {
      updateSliderInput(session, "venn_sigma", value = 1.0)
    }
  })
  
  # Calcul des R² partiels et du biais
  venn_calculations <- reactive({
    b1 <- input$venn_b1
    b2 <- input$venn_b2
    rho <- input$venn_correlation
    sigma <- input$venn_sigma
    
    # Variances théoriques (assumant var(X1) = var(X2) = 1)
    var_x1 <- 1
    var_x2 <- 1
    var_error <- sigma^2
    
    # Variance totale de Y
    var_y_total <- b1^2 * var_x1 + b2^2 * var_x2 + 2 * b1 * b2 * rho * sqrt(var_x1 * var_x2) + var_error
    
    # R² du modèle complet
    r2_complet <- (b1^2 * var_x1 + b2^2 * var_x2 + 2 * b1 * b2 * rho * sqrt(var_x1 * var_x2)) / var_y_total
    
    # R² si on régresse Y sur X1 seulement
    # Dans ce cas, β̂₁ = β₁ + β₂ × ρ (biais)
    beta1_biaise <- b1 + b2 * rho
    r2_x1_seul <- beta1_biaise^2 * var_x1 / var_y_total
    
    # R² si on régresse Y sur X2 seulement  
    beta2_biaise <- b2 + b1 * rho
    r2_x2_seul <- beta2_biaise^2 * var_x2 / var_y_total
    
    # Décomposition de la variance (approximation pour le diagramme)
    # Partie unique à X1
    unique_x1 <- (b1^2 * var_x1 * (1 - rho^2)) / var_y_total
    # Partie unique à X2
    unique_x2 <- (b2^2 * var_x2 * (1 - rho^2)) / var_y_total
    # Partie commune (interaction)
    commune <- (2 * b1 * b2 * rho * sqrt(var_x1 * var_x2) + (b1^2 * var_x1 + b2^2 * var_x2) * rho^2) / var_y_total
    # Erreur
    erreur <- var_error / var_y_total
    
    # Biais théorique
    biais_omission_x2 <- b2 * rho
    biais_omission_x1 <- b1 * rho
    
    list(
      r2_complet = r2_complet,
      r2_x1_seul = r2_x1_seul,
      r2_x2_seul = r2_x2_seul,
      unique_x1 = unique_x1,
      unique_x2 = unique_x2,
      commune = commune,
      erreur = erreur,
      biais_omission_x2 = biais_omission_x2,
      biais_omission_x1 = biais_omission_x1,
      beta1_biaise = beta1_biaise,
      beta2_biaise = beta2_biaise
    )
  })
  
  # Générer le diagramme de Venn
  output$venn_diagram <- renderPlot({
    calc <- venn_calculations()
    
    library(ggplot2)
    
    # Paramètres pour Y (grand rectangle englobant)
    y_rect <- data.frame(
      x = c(-4, 4, 4, -4),
      y = c(-3.5, -3.5, 3.5, 3.5)
    )
    
    # Paramètres des cercles X1 et X2
    center_x1 <- -0.8
    center_x2 <- 0.8
    radius <- 1.8
    
    # Créer les points pour dessiner les cercles
    theta <- seq(0, 2*pi, length.out = 100)
    
    # Cercle X1
    circle_x1 <- data.frame(
      x = center_x1 + radius * cos(theta),
      y = 0 + radius * sin(theta)
    )
    
    # Cercle X2
    circle_x2 <- data.frame(
      x = center_x2 + radius * cos(theta),
      y = 0 + radius * sin(theta)
    )
    
    # Créer le plot de base
    p <- ggplot() +
      # Rectangle englobant pour Y
      geom_polygon(data = y_rect, aes(x = x, y = y), 
                   fill = "#f8f8f8", alpha = 0.3, color = "#666666", size = 2, linetype = "dashed") +
      
      # Label pour Y
      annotate("text", x = -3.3, y = 3, label = "Y", 
               size = 10, fontface = "bold", color = "#333333")
    
    # Ajouter les cercles selon les choix de l'utilisateur
    if (input$show_x1) {
      p <- p +
        # Cercle X1
        geom_polygon(data = circle_x1, aes(x = x, y = y), 
                     fill = "#1f77b4", alpha = 0.4, color = "#1f77b4", size = 2) +
        
        # Label X1
        annotate("text", x = center_x1, y = 2.2, label = "X₁", 
                 size = 8, fontface = "bold", color = "#1f77b4")
    }
    
    if (input$show_x2) {
      p <- p +
        # Cercle X2
        geom_polygon(data = circle_x2, aes(x = x, y = y),
                     fill = "#ff7f0e", alpha = 0.2, color = "#ff7f0e", size = 2) +
        
        # Label X2
        annotate("text", x = center_x2, y = 2.2, label = "X₂", 
                 size = 8, fontface = "bold", color = "#ff7f0e")
    }
    
    # Ajouter les annotations selon les cercles affichés
    if (input$show_x1 && input$show_x2) {
      # Les deux cercles : afficher toutes les zones
      p <- p +
        annotate("text", x = -1.7, y = 0, 
                 label = paste0("X₁ seul\n", sprintf("%.1f%%", calc$unique_x1 * 100)),
                 size = 5, fontface = "bold", color = "#1f77b4") +
        
        annotate("text", x = 0, y = 0, 
                 label = paste0("Commune\n", sprintf("%.1f%%", calc$commune * 100)),
                 size = 5, fontface = "bold", color = "#2ca02c") +
        
        annotate("text", x = 1.7, y = 0, 
                 label = paste0("X₂ seul\n", sprintf("%.1f%%", calc$unique_x2 * 100)),
                 size = 5, fontface = "bold", color = "#ff7f0e")
      
    } else if (input$show_x1 && !input$show_x2) {
      # X1 seulement
      p <- p +
        annotate("text", x = -0.8, y = 0, 
                 label = paste0("X₁ explique\n", sprintf("%.1f%%", calc$r2_x1_seul * 100)),
                 size = 5, fontface = "bold", color = "#1f77b4") +
        
        annotate("text", x = 2.2, y = -1, 
                 label = paste0("X₂ expliquerait\n", sprintf("%.1f%%", (calc$unique_x2 + calc$commune) * 100)),
                 size = 6, fontface = "bold", color = "#6c757d")
      
    } else if (!input$show_x1 && input$show_x2) {
      # X2 seulement
      p <- p +
        annotate("text", x = 0.8, y = 0, 
                 label = paste0("X₂ explique\n", sprintf("%.1f%%", calc$r2_x2_seul * 100)),
                 size = 5, fontface = "bold", color = "#ff7f0e") +
        
        annotate("text", x = -2.2, y = -1, 
                 label = paste0("X₁ expliquerait\n", sprintf("%.1f%%", (calc$unique_x1 + calc$commune) * 100)),
                 size = 6, fontface = "bold", color = "#6c757d")
      
    } else {
      # Aucun cercle
      p <- p +
        annotate("text", x = 0, y = 0, 
                 label = "Aucune variable\nexplicative!\n100% non expliqué",
                 size = 6, fontface = "bold", color = "#dc3545")
    }
    
    # Zone d'erreur (toujours affichée)
    error_pct <- if (input$show_x1 && input$show_x2) {
      calc$erreur * 100
    } else if (input$show_x1) {
      (1 - calc$r2_x1_seul) * 100
    } else if (input$show_x2) {
      (1 - calc$r2_x2_seul) * 100
    } else {
      100
    }
    
    p <- p +
      annotate("text", x = 0, y = -2.5, 
               label = paste0("Variance non expliquée: ", sprintf("%.1f%%", error_pct)),
               size = 5.5, fontface = "bold", color = "#d62728") +
      
      # Titre dynamique
      labs(title = paste0("Décomposition de la Variance de Y",
                          if (!input$show_x1 && !input$show_x2) " (Modèle vide)" else
                            if (!input$show_x1) " (X₁ omise)" else
                              if (!input$show_x2) " (X₂ omise)" else " (Modèle complet)"),
           subtitle = sprintf("R² affiché = %.3f | β₁ = %.1f, β₂ = %.1f, ρ = %.1f", 
                              if (input$show_x1 && input$show_x2) calc$r2_complet else
                                if (input$show_x1) calc$r2_x1_seul else
                                  if (input$show_x2) calc$r2_x2_seul else 0,
                              input$venn_b1, input$venn_b2, input$venn_correlation)) +
      
      coord_fixed(ratio = 1) +
      xlim(-4, 4) + ylim(-3.5, 3.5) +
      theme_void() +
      theme(
        plot.title = element_text(size = 18, face = "bold", hjust = 0.5),
        plot.subtitle = element_text(size = 16, hjust = 0.5),
        plot.margin = margin(10, 10, 10, 10)
      )
    
    print(p)
  }, height = 525)
  
  # Explication du biais - VERSION DYNAMIQUE
  output$venn_explanation <- renderUI({
    calc <- venn_calculations()
    
    # Contenu différent selon les cercles affichés
    if (input$show_x1 && input$show_x2) {
      # Modèle complet
      div(
        h4("✅ Modèle Complet (X₁ + X₂)", style = "color: #28a745;"),
        
        div(
          style = "background-color: #d4edda; padding: 15px; border-radius: 5px; margin: 10px 0;",
          h5("Situation idéale", style = "color: #155724;"),
          p("Toutes les variables pertinentes sont incluses dans le modèle."),
          
          tags$ul(
            tags$li(strong("Pas de biais : "), "E[β̂₁] = β₁ et E[β̂₂] = β₂"),
            tags$li(strong("Efficacité maximale : "), "erreurs-types minimales"),
            tags$li(strong("Inférences valides : "), "tests statistiques fiables"),
            tags$li(strong("R² optimal : "), sprintf("%.1f%% de variance expliquée", calc$r2_complet * 100))
          )
        ),
        
        h4("Décomposition de la variance :", style = "color: #495057;"),
        tags$ul(
          tags$li(sprintf("🔵 X₁ seul explique %.1f%% de la variance de Y", calc$unique_x1 * 100)),
          tags$li(sprintf("🟠 X₂ seul explique %.1f%% de la variance de Y", calc$unique_x2 * 100)),
          tags$li(sprintf("🟢 Partie commune (corrélation) : %.1f%%", calc$commune * 100)),
          tags$li(sprintf("🔴 Variance non expliquée : %.1f%%", calc$erreur * 100))
        )
      )
      
    } else if (input$show_x1 && !input$show_x2) {
      # X₂ omise
      div(
        h4("⚠️ Variable X₂ Omise", style = "color: #dc3545;"),
        
        div(
          style = "background-color: #f8d7da; padding: 15px; border-radius: 5px; margin: 10px 0;",
          h5("Problème : Biais de Variable Omise", style = "color: #721c24;"),
          p("X₁ va \"capturer\" artificiellement l'effet de X₂ via leur corrélation."),
          
          withMathJax(sprintf("$$\\text{Biais sur } \\hat{\\beta}_1 = \\beta_2 \\times \\rho(X_1,X_2) = %.1f \\times %.1f = %.3f$$",
                              input$venn_b2, input$venn_correlation, calc$biais_omission_x2)),
          
          withMathJax(sprintf("$$\\hat{\\beta}_1 \\text{ biaisé} = %.1f + %.3f = %.2f \\text{ (au lieu de } %.1f\\text{)}$$",
                              input$venn_b1, calc$biais_omission_x2, calc$beta1_biaise, input$venn_b1))
        ),
        
        h4("Conséquences observables :", style = "color: #495057;"),
        tags$ul(
          tags$li(sprintf("R² apparent : %.1f%% (semble bon mais trompeur)", calc$r2_x1_seul * 100)),
          tags$li(sprintf("X₁ explique %.1f%% au lieu de %.1f%% réellement", 
                          calc$r2_x1_seul * 100, calc$unique_x1 * 100)),
          tags$li("Attribution erronée de l'effet de X₂ à X₁"),
          tags$li("Tests statistiques et intervalles de confiance invalides")
        ),
        
        div(
          style = "background-color: #fff3cd; padding: 15px; border-radius: 5px; margin: 15px 0;",
          h5("🎓 Exemple éducation", style = "color: #856404;"),
          if (input$venn_correlation > 0) {
            p("L'effet des heures d'étude apparaît surestimé car on lui attribue aussi l'effet du niveau socio-économique (corrélation positive).")
          } else if (input$venn_correlation < 0) {
            p("L'effet des heures d'étude apparaît sous-estimé car le niveau socio-économique a un effet opposé (corrélation négative).")
          } else {
            p("Pas de biais car les variables ne sont pas corrélées, mais perte d'information sur l'effet de X₂.")
          }
        )
      )
      
    } else if (!input$show_x1 && input$show_x2) {
      # X₁ omise
      div(
        h4("⚠️ Variable X₁ Omise", style = "color: #dc3545;"),
        
        div(
          style = "background-color: #f8d7da; padding: 15px; border-radius: 5px; margin: 10px 0;",
          h5("Problème : Biais de Variable Omise", style = "color: #721c24;"),
          p("X₂ va \"capturer\" artificiellement l'effet de X₁ via leur corrélation."),
          
          withMathJax(sprintf("$$\\text{Biais sur } \\hat{\\beta}_2 = \\beta_1 \\times \\rho(X_1,X_2) = %.1f \\times %.1f = %.3f$$",
                              input$venn_b1, input$venn_correlation, calc$biais_omission_x1)),
          
          withMathJax(sprintf("$$\\hat{\\beta}_2 \\text{ biaisé} = %.1f + %.3f = %.2f \\text{ (au lieu de } %.1f\\text{)}$$",
                              input$venn_b2, calc$biais_omission_x1, calc$beta2_biaise, input$venn_b2))
        ),
        
        h4("Conséquences observables :", style = "color: #495057;"),
        tags$ul(
          tags$li(sprintf("R² apparent : %.1f%%", calc$r2_x2_seul * 100)),
          tags$li(sprintf("X₂ explique %.1f%% au lieu de %.1f%% réellement", 
                          calc$r2_x2_seul * 100, calc$unique_x2 * 100)),
          tags$li("Attribution erronée de l'effet de X₁ à X₂"),
          tags$li("Interprétation causale incorrecte")
        ),
        
        div(
          style = "background-color: #fff3cd; padding: 15px; border-radius: 5px; margin: 15px 0;",
          h5("🎓 Exemple éducation", style = "color: #856404;"),
          if (input$venn_correlation > 0) {
            p("L'effet du niveau socio-économique apparaît surestimé car on lui attribue aussi l'effet des heures d'étude.")
          } else if (input$venn_correlation < 0) {
            p("L'effet du niveau socio-économique apparaît sous-estimé à cause de la corrélation négative avec les heures d'étude.")
          } else {
            p("Pas de biais sur X₂ car pas de corrélation, mais perte d'information sur l'effet de X₁.")
          }
        )
      )
      
    } else {
      # Aucune variable
      div(
        h4("🚨 Modèle Vide", style = "color: #dc3545;"),
        
        div(
          style = "background-color: #f8d7da; padding: 15px; border-radius: 5px; margin: 10px 0;",
          h5("Problème Critique", style = "color: #721c24;"),
          p("Aucune variable explicative dans le modèle !"),
          
          tags$ul(
            tags$li("100% de la variance non expliquée"),
            tags$li("Aucune information sur les relations"),
            tags$li("Modèle inutile pour la prédiction"),
            tags$li("Impossibilité de comprendre les mécanismes")
          )
        ),
        
        div(
          style = "background-color: #d1ecf1; padding: 15px; border-radius: 5px;",
          h5("💡 Utilité pédagogique", style = "color: #0c5460;"),
          p("Ce cas extrême illustre l'importance d'inclure des variables explicatives pertinentes dans un modèle de régression.")
        )
      )
    }
  })
  
  # Tableau récapitulatif des calculs
  output$venn_calculations <- renderDT({
    calc <- venn_calculations()
    
    # Créer le tableau des résultats
    results <- data.frame(
      "Modèle" = c(
        "Complet (X₁ + X₂)",
        "X₁ seulement",
        "X₂ seulement"
      ),
      "R²" = c(
        round(calc$r2_complet, 3),
        round(calc$r2_x1_seul, 3),
        round(calc$r2_x2_seul, 3)
      ),
      "β̂₁" = c(
        sprintf("%.2f", input$venn_b1),
        sprintf("%.2f (biaisé)", calc$beta1_biaise),
        "N/A"
      ),
      "β̂₂" = c(
        sprintf("%.2f", input$venn_b2),
        "N/A", 
        sprintf("%.2f (biaisé)", calc$beta2_biaise)
      ),
      "Biais théorique" = c(
        "Aucun",
        sprintf("%.3f", calc$biais_omission_x2),
        sprintf("%.3f", calc$biais_omission_x1)
      ),
      check.names = FALSE
    )
    
    datatable(results,
              options = list(
                dom = 't',
                pageLength = 10,
                ordering = FALSE,
                columnDefs = list(list(className = 'dt-center', targets = "_all"))
              ),
              rownames = FALSE) %>%
      formatStyle(columns = 1:5, fontSize = '14px')
  }, server = FALSE)
  
  # Métriques de performance
  output$performance_metrics <- renderUI({
    calc <- venn_calculations()
    
    # Calculs additionnels
    efficiency_loss_x1 <- (calc$r2_complet - calc$r2_x1_seul) / calc$r2_complet * 100
    efficiency_loss_x2 <- (calc$r2_complet - calc$r2_x2_seul) / calc$r2_complet * 100
    
    div(
      style = "background-color: #e8f4fd; padding: 12px; border-radius: 4px; font-size: 13px;",
      
      div(
        style = "display: flex; justify-content: space-between; margin: 5px 0;",
        span("R² maximal possible :"),
        span(sprintf("%.1f%%", calc$r2_complet * 100), style = "font-weight: bold;")
      ),
      
      div(
        style = "display: flex; justify-content: space-between; margin: 5px 0;",
        span("Perte si X₂ omise :"),
        span(sprintf("%.1f%%", efficiency_loss_x1), style = "font-weight: bold; color: #dc3545;")
      ),
      
      div(
        style = "display: flex; justify-content: space-between; margin: 5px 0;",
        span("Perte si X₁ omise :"),
        span(sprintf("%.1f%%", efficiency_loss_x2), style = "font-weight: bold; color: #dc3545;")
      ),
      
      hr(style = "margin: 8px 0;"),
      
      div(
        style = "display: flex; justify-content: space-between; margin: 5px 0;",
        span("Variance expliquée commune :"),
        span(sprintf("%.1f%%", calc$commune * 100), style = "font-weight: bold; color: #2ca02c;")
      )
    )
  })
  
  # Impact de la corrélation
  output$correlation_impact <- renderUI({
    calc <- venn_calculations()
    
    # Classification de la corrélation
    rho_abs <- abs(input$venn_correlation)
    correlation_level <- if (rho_abs < 0.1) {
      "Très faible"
    } else if (rho_abs < 0.3) {
      "Faible"
    } else if (rho_abs < 0.6) {
      "Modérée"
    } else if (rho_abs < 0.8) {
      "Forte"
    } else {
      "Très forte"
    }
    
    div(
      style = "background-color: #fff3cd; padding: 12px; border-radius: 4px; font-size: 13px;",
      
      div(
        style = "display: flex; justify-content: space-between; margin: 5px 0;",
        span("Corrélation actuelle :"),
        span(sprintf("%.2f (%s)", input$venn_correlation, correlation_level), 
             style = "font-weight: bold;")
      ),
      
      div(
        style = "display: flex; justify-content: space-between; margin: 5px 0;",
        span("Biais maximal possible :"),
        span(sprintf("%.2f", max(abs(calc$biais_omission_x1), abs(calc$biais_omission_x2))), 
             style = "font-weight: bold; color: #dc3545;")
      ),
      
      hr(style = "margin: 8px 0;"),
      
      div(
        style = "font-size: 12px; font-style: italic; text-align: center;",
        if (rho_abs < 0.1) {
          "✅ Corrélation faible → biais négligeable"
        } else if (rho_abs > 0.6) {
          "⚠️ Corrélation forte → risque de biais important"
        } else {
          "📊 Corrélation modérée → surveiller le biais"
        }
      )
    )
  })
  
  # Dans la section serveur, remplacez l'observeEvent(input$show_interpretation) par :
  observeEvent(input$show_interpretation, {
    # Récupérer les valeurs actuelles calculées
    calc <- venn_calculations()
    
    # Calculs des métriques actuelles
    efficiency_loss_x1 <- (calc$r2_complet - calc$r2_x1_seul) / calc$r2_complet * 100
    efficiency_loss_x2 <- (calc$r2_complet - calc$r2_x2_seul) / calc$r2_complet * 100
    biais_max <- max(abs(calc$biais_omission_x1), abs(calc$biais_omission_x2))
    
    # Classification de la corrélation actuelle
    rho_abs <- abs(input$venn_correlation)
    correlation_level <- if (rho_abs < 0.1) {
      "très faible"
    } else if (rho_abs < 0.3) {
      "faible"
    } else if (rho_abs < 0.6) {
      "modérée"
    } else if (rho_abs < 0.8) {
      "forte"
    } else {
      "très forte"
    }
    
    showModal(modalDialog(
      title = div(
        style = "display: flex; align-items: center; gap: 10px;",
        icon("chart-line", style = "color: #007bff;"),
        "Interprétation des Métriques de Performance"
      ),
      size = "l",
      
      div(
        style = "padding: 15px; line-height: 1.6;",
        
        h4("📊 Métriques de Performance", style = "color: #2c3e50; margin-bottom: 15px;"),
        
        div(
          style = "background-color: #e8f4fd; padding: 15px; border-radius: 8px; margin: 15px 0;",
          h5("R² maximal possible", style = "color: #1565c0; margin-bottom: 8px;"),
          p("C'est le ", strong("R² théorique du modèle complet"), " (X₁ + X₂). Il représente la meilleure performance atteignable avec ces variables et sert de ", strong("référence absolue"), " pour mesurer la 'perte d'information' des modèles mal spécifiés.")
        ),
        
        div(
          style = "background-color: #ffebee; padding: 15px; border-radius: 8px; margin: 15px 0;",
          h5("Perte si variable omise", style = "color: #c62828; margin-bottom: 8px;"),
          p(strong("Pourcentage de variance perdue"), " en omettant chaque variable."),
          p("Formule : ", code("(R²_complet - R²_partiel) / R²_complet × 100")),
          tags$ul(
            tags$li("Perte < 10% → Impact ", span("modéré", style = "color: #28a745; font-weight: bold;"), " de l'omission"),
            tags$li("Perte 10-30% → Impact ", span("notable", style = "color: #ffc107; font-weight: bold;")),
            tags$li("Perte > 30% → Impact ", span("majeur", style = "color: #dc3545; font-weight: bold;"), " sur la capacité explicative")
          )
        ),
        
        div(
          style = "background-color: #e8f5e8; padding: 15px; border-radius: 8px; margin: 15px 0;",
          h5("Variance expliquée commune", style = "color: #2e7d32; margin-bottom: 8px;"),
          p("Part de variance ", strong("attribuable à la corrélation"), " entre X₁ et X₂. C'est la 'zone de chevauchement' dans le diagramme de Venn."),
          p("Plus cette zone est grande, plus le ", strong("risque de biais"), " est élevé en cas d'omission d'une variable.")
        ),
        
        hr(),
        
        h4("🔗 Impact de la Corrélation", style = "color: #2c3e50; margin-bottom: 15px;"),
        
        div(
          style = "background-color: #fff3cd; padding: 15px; border-radius: 8px;",
          h5("Classification automatique", style = "color: #856404; margin-bottom: 8px;"),
          tags$ul(
            tags$li(span("Très faible", style = "font-weight: bold;"), " (< 0.1) → ", span("✅ Biais négligeable", style = "color: #28a745;"), " même si omission"),
            tags$li(span("Faible", style = "font-weight: bold;"), " (0.1-0.3) → ", span("🟡 Biais modéré", style = "color: #ffc107;"), " selon l'effet"),
            tags$li(span("Modérée", style = "font-weight: bold;"), " (0.3-0.6) → ", span("🟠 Surveiller", style = "color: #fd7e14;"), " le biais"),
            tags$li(span("Forte", style = "font-weight: bold;"), " (0.6-0.8) → ", span("⚠️ Risque important", style = "color: #dc3545;")),
            tags$li(span("Très forte", style = "font-weight: bold;"), " (> 0.8) → ", span("🚨 Biais critique", style = "color: #dc3545;"))
          ),
          
          div(
            style = "background-color: white; padding: 10px; border-radius: 4px; margin-top: 10px;",
            p(strong("Biais maximal possible :"), " Plus grande valeur absolue entre les deux biais possibles (omission X₁ ou X₂). Indique le ", strong("pire scénario"), " d'omission de variable.")
          )
        ),
        
        hr(),
        
        h4("💡 Interprétation de VOS Paramètres Actuels", style = "color: #2c3e50; margin-bottom: 10px;"),
        
        div(
          style = "background-color: #f8f9fa; padding: 15px; border-radius: 8px; border-left: 4px solid #007bff;",
          p(strong("Avec vos paramètres actuels :")),
          tags$ul(
            tags$li(strong("R² maximal"), sprintf(" = %.1f%%", calc$r2_complet * 100)),
            tags$li(strong("Perte si X₂ omise"), sprintf(" = %.1f%%", efficiency_loss_x1)),
            tags$li(strong("Perte si X₁ omise"), sprintf(" = %.1f%%", efficiency_loss_x2)),
            tags$li(strong("Corrélation"), sprintf(" = %.2f (%s)", input$venn_correlation, correlation_level)),
            tags$li(strong("Biais maximal"), sprintf(" = %.2f", biais_max))
          ),
          
          div(
            style = "background-color: #e9ecef; padding: 10px; border-radius: 4px; margin-top: 10px; font-style: italic;",
            p(strong("Interprétation dynamique : "), 
              sprintf("Le modèle complet explique %.1f%% de la variance. ", calc$r2_complet * 100),
              
              # Interprétation de la perte la plus importante
              if (efficiency_loss_x1 > efficiency_loss_x2) {
                sprintf("L'omission de X₂ ferait perdre %.1f%% de cette capacité explicative. ", efficiency_loss_x1)
              } else {
                sprintf("L'omission de X₁ ferait perdre %.1f%% de cette capacité explicative. ", efficiency_loss_x2)
              },
              
              # Interprétation de la corrélation
              sprintf("La corrélation %s (%.2f) entre les variables ", correlation_level, input$venn_correlation),
              
              if (rho_abs < 0.1) {
                "crée un risque de biais négligeable. "
              } else if (rho_abs < 0.3) {
                "crée un risque de biais modéré. "
              } else if (rho_abs < 0.6) {
                "crée un risque de biais qu'il faut surveiller. "
              } else {
                "crée un risque de biais important. "
              },
              
              sprintf("Le biais maximal possible est de %.2f unités. ", biais_max),
              
              # Conclusion globale
              if (rho_abs < 0.1 && max(efficiency_loss_x1, efficiency_loss_x2) < 20) {
                "Cette configuration est relativement robuste aux erreurs d'omission."
              } else if (rho_abs > 0.6 || max(efficiency_loss_x1, efficiency_loss_x2) > 30) {
                "Cette configuration est problématique pour l'inférence statistique."
              } else {
                "Cette configuration nécessite une attention particulière lors de la spécification du modèle."
              }
            )
          )
        )
      ),
      
      easyClose = TRUE,
      footer = modalButton("Fermer")
    ))
  })
  
}

# Lancer l'application
shinyApp(ui = ui, server = server)