library(shiny)
library(shinydashboard)
library(shinydashboardPlus)
library(DBI)
library(RSQLite)
library(DT)
library(shinyWidgets)
library(shinyjs)
library(httr2)
library(jsonlite)
library(gemini.R)
library(ggplot2)
source('cle.R')
# --- CONFIGURATION INITIALE & BASE DE DONNÉES ---
# On s'assure que le dossier existe
if(!dir.exists("baseDeDonnees")) dir.create("baseDeDonnees")
# Création de la liste des produits du supermarché
liste_produits <- list(
  "Fruits et Legumes" = c("Pommes", "Bananes", "Carottes", "Courgettes", "Salade"),
  "Produits Laitiers" = c("Lait demi-écrémé", "Yaourt nature", "Beurre salé", "Emmental", "Crème fraîche"),
  "Boucherie et Poissonnerie" = c("Blanc de poulet", "Steak haché", "Filet de saumon", "Jambon blanc"),
  "Epicerie Sucrée" = c("Farine de blé", "Sucre en poudre", "Chocolat noir", "Biscuits", "Confiture de fraise"),
  "Epicerie Serrée" = c("Pâtes Penne", "Riz Basmati", "Conserve de tomates", "Huile d'olive", "Sel fin"),
  "Boissons" = c("Eau minérale", "Jus d'orange", "Café moulu", "Thé vert", "Soda")
)

# Connexion globale
con <- dbConnect(RSQLite::SQLite(), "baseDeDonnees/dataBase1.db")

# Création de la table avec TOUTES les colonnes nécessaires pour l'app
dbExecute(con, "
    CREATE TABLE IF NOT EXISTS users (
    id_transaction INTEGER PRIMARY KEY AUTOINCREMENT,
    name_user VARCHAR(100),
    email_user VARCHAR(100),
    product_name VARCHAR(100),
    product_price FLOAT,
    quantity INTEGER,
    total_price FLOAT,
    date_transaction DATETIME DEFAULT CURRENT_TIMESTAMP
    )")

# --- INTERFACE UTILISATEUR (UI) ---
ui <- dashboardPage(
  title = "Facturation App",
  header = dashboardHeader(title = tagList(icon("file-invoice"), "Facturation")),
  sidebar = dashboardSidebar(
    sidebarMenu(
      menuItem("Nouvelle transaction", tabName = "add", icon = icon("plus-circle")),
      menuItem("Historique", tabName = "list", icon = icon("table")),
      menuItem("Analyse", tabName = "help", icon = icon("question-circle"))
    )
  ),
  body = dashboardBody(
    useShinyjs(),
    tags$head(tags$style(HTML(".box {border-radius: 15px;} .btn-block {margin-top: 10px;}"))),
    tabItems(
      # Onglet AJOUT
      tabItem(tabName = "add",
      selectInput("category", "Catégorie de produit", choices = names(liste_produits)),
        fluidRow(
          box(title = "Nouvelle transaction", width = 6, status = "primary", solidHeader = TRUE,
            textInput("name", "Nom du client"),
            textInput("email", "Email"),
            selectInput("product", "Produit", choices = NULL),
            numericInput("price", "Prix unitaire (FCFA)", value = 0, min = 0),
            numericInput("qty", "Quantité", value = 1, min = 1),
            hr(),
            h4(strong(textOutput("total"))),
            actionButton("save", "Enregistrer la transaction", icon = icon("save"), class = "btn-success btn-block")
          ),
          box(title = "Aperçu en direct", width = 6, status = "info", solidHeader = TRUE,
            htmlOutput("preview")
          )
        )
      ),
      # Onglet LISTE
      tabItem(tabName = "list",
        fluidRow(
          box(title = "Historique des transactions", width = 12, status = "success", solidHeader = TRUE,
            DT::dataTableOutput("table")
          )
        )
      ),
      # Onglet AIDE
      tabItem(tabName = "help",
        fluidRow(
          box(title = "Aide", width = 12, status = "info", solidHeader = TRUE,
            htmlOutput("reponse"),
            textInput("question", "Entrer votre besoin d'analyse "),
            actionButton("ask", "Envoyer la question")
          )
        )
      )
    )
  )
)

# --- SERVEUR ---
server <- function(input, output, session) {
  
  refresh_table <- reactiveVal(0)

  total_val <- reactive({
    req(input$price, input$qty)
    input$price * input$qty
  })

  output$total <- renderText({
    paste("Total à payer :", format(total_val(), big.mark=" "), "FCFA")
  })

  output$preview <- renderUI({
    HTML(paste0(
      "<b>Client :</b> ", input$name, "<br>",
      "<b>Produit :</b> ", input$product, "<br>",
      "<b>Quantité :</b> ", input$qty, "<br>",
      "<b>Total :</b> <span style='color:green;'>", format(total_val(), big.mark=" "), " FCFA</span>"
    ))
  })
  # --- Dans la fonction server ---
observeEvent(input$category, {
  # 1. Récupérer les produits de la catégorie sélectionnée
  choix_produits <- liste_produits[[input$category]]
  
  # 2. Mettre à jour le second menu déroulant
  updateSelectInput(session, "product",
                    choices = choix_produits)
})

  observeEvent(input$save, {
    req(input$name, input$product)
    
    if(input$price <= 0) {
      sendSweetAlert(session, title = "Attention", text = "Le prix doit être supérieur à 0", type = "warning")
      return()
    }

    tryCatch({
      dbExecute(con,
        "INSERT INTO users (name_user, email_user, product_name, product_price, quantity, total_price)
         VALUES (?, ?, ?, ?, ?, ?)",
        params = list(input$name, input$email, input$product, input$price, input$qty, total_val())
      )
      showNotification("Enregistrement réussi !", type = "message")
      updateTextInput(session, "name", value = "")
      updateTextInput(session, "email", value = "")
      updateNumericInput(session, "price", value = 0)
      refresh_table(refresh_table() + 1)
    }, error = function(e) {
      showNotification(paste("Erreur SQL :", e$message), type = "error")
    })
  })

  output$table <- DT::renderDataTable({
    refresh_table() 
    df <- dbGetQuery(con, "SELECT name_user AS Client, product_name AS Produit, quantity AS Qté, total_price AS Total, date_transaction AS Date FROM users ORDER BY date_transaction DESC")
    DT::datatable(df, options = list(pageLength = 10, scrollX = TRUE))
  })

  # Logique Aide simple
  observeEvent(input$ask, {
    res_ia <- ask_gemini_json(input$question)
  
  # 2. Exécution du SQL généré
  #print(colnames(data_result))
  #res_ia$sql<-paste(substr(res_ia$sql, 1, nchar(res_ia$sql) - 1),"from users;")
  print(res_ia$sql)
  data_result <- dbGetQuery(con, res_ia$sql)
  # 3. Rendu dynamique de l'UI selon le choix de l'IA
  output$reponse <- renderUI({
    tagList(
      tags$p(res_ia$explanation, style="font-style: italic;"),
      
      if (res_ia$viz_type == "table") {
        DT::renderDataTable(data_result)
      } else if (res_ia$viz_type == "bar") {
        renderPlot({
          # Exemple avec ggplot2
          ggplot(data_result, aes(x=reorder(!!sym(names(data_result)[1]), !!sym(names(data_result)[2])), 
                                  y=!!sym(names(data_result)[2]))) +
            geom_col(fill="#3498db") + coord_flip() + theme_minimal()
        })
      } else if (res_ia$viz_type == "line") {
        cols <- colnames(data_result)
        renderPlot({
          if(length(cols) < 2) {
    showNotification("Pas assez de colonnes pour tracer un graphique", type = "error")
    return(NULL)
  }

  # Tentative de conversion de la première colonne en Date (si ce n'est pas déjà fait)
  try({
    data_result[[cols[1]]] <- as.Date(data_result[[cols[1]]])
  }, silent = TRUE)

  # Utilisation de .data[[cols[i]]] pour mapper les colonnes dynamiquement
  ggplot(data_result, aes(x = .data[[cols[1]]], y = .data[[cols[2]]])) +
    geom_line(color = "#2c3e50", size = 1) +
    geom_point(color = "#e74c3c", size = 3) +
    theme_minimal() +
    labs(
      title = "Analyse",
      x = cols[1], # Utilise le nom réel de la colonne SQL comme label
      y = cols[2]
    )
        })
      }
    )
  })
  })
  
  onStop(function() {
    dbDisconnect(con)
  })
}

shinyApp(ui, server)