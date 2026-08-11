library(shiny)
library(shinybulma)
library(shiny.semantic)
library(dplyr)
library(highcharter)
library(bsicons)
library(DT)
library(shinydashboard)
library(googlesheets4)
library(shinyjs)
library(htmltools)
library(zoo)
library(reactable)

gs4_deauth()

risa_data <- read_sheet("https://docs.google.com/spreadsheets/d/1AoCsxvUf7HrZaYYJriOpcLHpJ8lNf9pv5VL-Ykz9GJ0/edit?usp=sharing", sheet = "RISA")
rental_data <- read_sheet("https://docs.google.com/spreadsheets/d/1AoCsxvUf7HrZaYYJriOpcLHpJ8lNf9pv5VL-Ykz9GJ0/edit?usp=sharing", sheet = "Asset Rental")
pengelolaan_data <- read_sheet("https://docs.google.com/spreadsheets/d/1AoCsxvUf7HrZaYYJriOpcLHpJ8lNf9pv5VL-Ykz9GJ0/edit?usp=sharing", sheet = "Jasa Pengelolaan")



ui <- fluidPage(
  
  bulmaHero(
    tags$head(
      tags$style(HTML("
        body {
          background-color: #444F3F;
          color: #F7F7F7;
          font-family: 'Helvetica Neue', sans-serif;
          text-align: center;
          height: 100vh;
        }
        h1 {
          font-weight: bold;
          font-size: 2.5em;
        }
        p {
          color: black;
        }
        h3 {
          color: black;
        }
        .display-card {
          display: flex;
          gap: 25px;
          justify-content: center;
          padding: 0 auto !important;
          flex-wrap: wrap;
          width: 100%;
        }
        .feature-card {
          background-color: white;
          color: black;
          border-radius: 30px;
          overflow: hidden;
          width: 100%;
          max-width: 260px;
          flex-shrink: 0;
          box-shadow: 0 4px 15px rgba(0, 0, 0, 0.15);
          flex-direction: column;
          transition: transform 0.3s ease;
        }
        .feature-card:hover {
          transform: translateY(-5px);
          box-shadow: 0 6px 20px rgba(0, 0, 0, 0.2);
        }
        .feature-card img {
          width: 100%;
          height: 180px;
          object-fit: cover;
        }
        .feature-card .content {
          padding: 20px;
          border-radius: 20px;
          flex-grow: 1;
          display: flex;
          flex-direction: column;
          justify-content: space-between;
        }
        .feature-card h3 {
          font-size: 1.5em;
          color: #437057;
          font-weight: 600;
          margin-bottom: 20px;
        }
        .learn-more {
          color: #1a0dab;
          font-weight: bold;
          text-decoration: none;
          align-self: flex-end;
          margin-top: 10px;
        }
        #showModal_graha_sapta_indra, #showModal_bhimasena_power, #showModal_risa, #showModal_cyber_2, #showModal_menara_karya, #showModal_rental_aset {
          background-color: #444F3F;
          color: white;
          border: none;
          border-radius: 20px;
          padding: 10px 20px;
          cursor: pointer;
          transition: background-color 0.3s ease, color 0.3s ease;
        }
        #showModal_graha_sapta_indra:hover, #showModal_bhimasena_power:hover, #showModal_risa:hover, #showModal_cyber_2:hover, #showModal_menara_karya:hover, #showModal_rental_aset:hover {
          background-color: #F7F7F7;
          color: #444F3F;
        }
        .column.is-8 {
          flex: 0 0 66%;
          max-width: 66%;
        }
        .column.is-4 {
          flex: 0 0 34%;
          max-width: 34%;
        }
        .horizontal{
          display: flex;
        }
        .reactable {
          background-color: white !important;
        }
      "))
    ),
    br(),
    h1("Asset Operation General Information"),
    br(),
    br(),
    
    div(class = "display-card",
        # Card 1: Graha Sapta Indra
        div(class = "feature-card",
            img(src = "https://encrypted-tbn0.gstatic.com/images?q=tbn:ANd9GcRRD60NnC5T4_b6PgTwnIeOLwK6Fnxl7Q7J2A&s"),
            div(class = "content",
                h3("Graha Sapta Indra"),
                semanticPage(
                  title = "graha_sapta_indra",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_graha_sapta_indra", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_graha_sapta_indra",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Graha Sapta Indra"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", style = "margin-left: 5%; margin-right: 5%", div(uiOutput("GSI_desc"))), br(), br(),
                          
                          bulmaColumn(class = "column is-12",
                                      h2("Pilih Lantai GSI", style = "color: #000; margin-bottom: 20px; text-align: center;"),
                                        tags$style(HTML("
                                          #gsi_filter {
                                            color: black !important;
                                            background-color: white !important;
                                          }
                                        ")),
                                      selectInput("gsi_filter", label = NULL,
                                                  choices = c("Lantai 1",
                                                              "Lantai 2", 
                                                              "Lantai 3",
                                                              "Lantai 5",
                                                              "Lantai 6",
                                                              "Lantai 7",
                                                              "Lantai 8",
                                                              "Lantai 9",
                                                              "Lantai 10"),
                                                              
                                                  width = "100%")
                          ),
                          
                          conditionalPanel(
                            condition = "input.gsi_filter != ''",
                            bulmaColumn(class = "column is-12",
                                        div(uiOutput("GSI_lantai_filtered"))
                            )
                          ),
                          
                          conditionalPanel(
                            condition = "input.gsi_filter == ''",
                            bulmaColumn(class = "column is-12",
                                        div(style = "text-align: center; padding: 50px; background: #f8f9fa; border-radius: 10px;",
                                            h3("Pilih lantai untuk melihat denah", style = "color: #7f8c8d;"))
                            )
                          )
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_graha_sapta_indra", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 2: Bhimasena Power Indonesia
        div(class = "feature-card",
            img(src = "https://www.bhimasenapower.co.id/upload/20220907100508-Announcement.jpg"),
            div(class = "content",
                h3("BPI"),
                semanticPage(
                  title = "bhimasena_power",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_bhimasena_power", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_bhimasena_power",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Bhimasena Power Indonesia"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", style = "margin-left: 5%; margin-right: 5%", div(uiOutput("BPI_desc"))), br(), br(),
                          bulmaColumn(class = "column is-12", div(uiOutput("BPI")))
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_bhimasena_power", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 3: RISA
        div(class = "feature-card",
            img(src = "https://encrypted-tbn0.gstatic.com/images?q=tbn:ANd9GcSYRoSMz2V7iOv_ay37gxocY3cWr9JlX9yxEA&s"),
            div(class = "content",
                h3("RISA"),
                semanticPage(
                  title = "risa",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_risa", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_risa",
                    style = "min-width: 90%; margin-left: auto !important; margin-right: auto !important; top: 5% !important;",
                    div(class = "header", "RISA"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12",
                                      h2("RISA Area Information", style = "color: #000; margin-bottom: 20px; text-align: center;"),
                                      
                                      tags$style(HTML("
                                        .risa-valuebox {
                                          background: linear-gradient(135deg, #3C7D22, #4CAF50);
                                          color: white;
                                          border-radius: 15px;
                                          padding: 20px;
                                          margin: 10px;
                                          text-align: center;
                                          box-shadow: 0 4px 8px rgba(0,0,0,0.1);
                                          min-height: 120px;
                                          display: flex;
                                          flex-direction: column;
                                          justify-content: center;
                                        }
                                        .risa-valuebox h3 {
                                          font-size: 2.2em;
                                          font-weight: bold;
                                          margin: 0;
                                          color: white !important;
                                        }
                                        .risa-valuebox p {
                                          font-size: 1em;
                                          margin: 5px 0 0 0;
                                          color: #E8F5E8 !important;
                                          font-weight: 500;
                                        }
                                        .risa-valuebox-row {
                                          display: flex;
                                          flex-wrap: wrap;
                                          gap: 15px;
                                          justify-content: center;
                                          margin-bottom: 30px;
                                        }
                                        .risa-valuebox-item {
                                          flex: 1;
                                          min-width: 200px;
                                          max-width: 250px;
                                        }
                                      ")),
                                      
                                      div(class = "risa-valuebox-row",
                                          div(class = "risa-valuebox-item",
                                              div(class = "risa-valuebox",
                                                  h3("366,000"),
                                                  p("Occupied (rented) m²")
                                              )
                                          ),
                                          div(class = "risa-valuebox-item",
                                              div(class = "risa-valuebox",
                                                  h3("75,000"),
                                                  p("Open m²")
                                              )
                                          ),
                                          div(class = "risa-valuebox-item",
                                              div(class = "risa-valuebox",
                                                  h3("441,000"),
                                                  p("Total Area Kavling m²")
                                              )
                                          )
                                      ),
                                      
                                      div(class = "risa-valuebox-row",
                                          div(class = "risa-valuebox-item",
                                              div(class = "risa-valuebox",
                                                  h3("454,200"),
                                                  p("Area Hijau dan Sarpras m²")
                                              )
                                          ),
                                          div(class = "risa-valuebox-item",
                                              div(class = "risa-valuebox",
                                                  h3("618,800"),
                                                  p("RISA Future Development m²")
                                              )
                                          ),
                                          div(class = "risa-valuebox-item",
                                              div(class = "risa-valuebox",
                                                  h3("1,514,000"),
                                                  p("TOTAL AREA RISA m²")
                                              )
                                          )
                                      )
                          ),
                          
                          bulmaColumn(class = "column is-12", 
                                      div(uiOutput("risa"))
                          ), 
                          
                          br(), br(),
                          bulmaColumn(class = "column is-12", 
                                      h2("RISA Data Table", style = "color: #000; margin-bottom: 20px; text-align: center;"),
                                      div(reactableOutput("table_risa"))
                          )
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_risa", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 4: Cyber 2
        div(class = "feature-card",
            img(src = "https://encrypted-tbn0.gstatic.com/images?q=tbn:ANd9GcR8oR51i6YTcfdhnxSOb7aWet6XUPsmBiKhRw&s"),
            div(class = "content",
                h3("Cyber 2"),
                semanticPage(
                  title = "cyber_2",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_cyber_2", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_cyber_2",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Layout Cyber 2"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12",
                                      h2("Pilih Lantai Cyber 2", style = "color: #000; margin-bottom: 20px; text-align: center;"),
                                      tags$style(HTML("
                                        #cyber2_filter {
                                          color: black !important;
                                          background-color: white !important;
                                        }
                                      ")),
                                      selectInput("cyber2_filter", label = NULL,
                                                  choices = c(
                                                              "Lantai 23",
                                                              "Lantai 24", 
                                                              "Lantai 25",
                                                              "Lantai 26",
                                                              "Lantai 34"),
                                                  width = "100%")
                          ),
                          
                          conditionalPanel(
                            condition = "input.cyber2_filter != ''",
                            bulmaColumn(class = "column is-12",
                                        div(uiOutput("cyber2_lantai_filtered"))
                            )
                          ),
                          
                          conditionalPanel(
                            condition = "input.cyber2_filter == ''",
                            bulmaColumn(class = "column is-12",
                                        div(style = "text-align: center; padding: 50px; background: #f8f9fa; border-radius: 10px;",
                                            h3("Pilih lantai untuk melihat denah", style = "color: #7f8c8d;"))
                            )
                          )
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_cyber_2", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 5: Menara Karya
        div(class = "feature-card",
            img(src = "https://www.sewakantor.info/wp-content/uploads/2022/09/Menara-karya.jpg"),
            div(class = "content",
                h3("Menara Karya"),
                semanticPage(
                  title = "menara_karya",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_menara_karya", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_menara_karya",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Layout Menara Karya"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12",
                                      h2("Pilih Lantai Menara Karya", style = "color: #000; margin-bottom: 20px; text-align: center;"),
                                      tags$style(HTML("
                                        #mk_filter {
                                          color: black !important;
                                          background-color: white !important;
                                        }
                                      ")),
                                      selectInput("mk_filter", label = NULL,
                                                  choices = c(
                                                    "Lantai 11",
                                                    "Lantai 18", 
                                                    "Lantai 22",
                                                    "Lantai 23",
                                                    "Lantai 27"),
                                                  width = "100%")
                          ),
                          
                          conditionalPanel(
                            condition = "input.cyber2_filter != ''",
                            bulmaColumn(class = "column is-12",
                                        div(uiOutput("mk_lantai_filtered"))
                            )
                          ),
                          
                          conditionalPanel(
                            condition = "input.mk_filter == ''",
                            bulmaColumn(class = "column is-12",
                                        div(style = "text-align: center; padding: 50px; background: #f8f9fa; border-radius: 10px;",
                                            h3("Pilih lantai untuk melihat denah", style = "color: #7f8c8d;"))
                            )
                          )
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_menara_karya", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 6: Rental Aset
        div(class = "feature-card",
            img(src = "https://encrypted-tbn0.gstatic.com/images?q=tbn:ANd9GcQDbXPB9kuNUFoP1I12nXHfAgXrJD8cKxUhBCvcbl0NmJt0eQl53_doXo-ChdQ3p6XINaA&usqp=CAU"),
            div(class = "content",
                h3("Rental Aset"),
                semanticPage(
                  title = "rental_aset",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_rental_aset", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_rental_aset",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Rental Aset"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", h2("Asset Rental", style = "color: #000000;"), div(reactableOutput("table_rental"))), br(), br(),
                          bulmaColumn(class = "column is-12", h2("Jasa Pengelolaan", style = "color: #000000;"), div(reactableOutput("table_pengelolaan")))
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_rental_aset", "Close", style = "float: right;")
                    )
                  )
                )
            )
        )
    )
  )
)

server <- function(input, output, session) {
  
  observeEvent(input$showModal_graha_sapta_indra, {
    shinyjs::runjs("$('#myModal_graha_sapta_indra').modal('show');")
  })
  observeEvent(input$closeModal_graha_sapta_indra, {
    shinyjs::runjs("$('#myModal_graha_sapta_indra').modal('hide');")
  })
  
  observeEvent(input$showModal_bhimasena_power, {
    shinyjs::runjs("$('#myModal_bhimasena_power').modal('show');")
  })
  observeEvent(input$closeModal_bhimasena_power, {
    shinyjs::runjs("$('#myModal_bhimasena_power').modal('hide');")
  })
  
  observeEvent(input$showModal_risa, {
    shinyjs::runjs("$('#myModal_risa').modal('show');")
  })
  observeEvent(input$closeModal_risa, {
    shinyjs::runjs("$('#myModal_risa').modal('hide');")
  })
  
  observeEvent(input$showModal_cyber_2, {
    shinyjs::runjs("$('#myModal_cyber_2').modal('show');")
  })
  observeEvent(input$closeModal_cyber_2, {
    shinyjs::runjs("$('#myModal_cyber_2').modal('hide');")
  })

  observeEvent(input$showModal_menara_karya, {
    shinyjs::runjs("$('#myModal_menara_karya').modal('show');")
  })
  observeEvent(input$closeModal_menara_karya, {
    shinyjs::runjs("$('#myModal_menara_karya').modal('hide');")
  })

  observeEvent(input$showModal_rental_aset, {
    shinyjs::runjs("$('#myModal_rental_aset').modal('show');")
  })
  observeEvent(input$closeModal_rental_aset, {
    shinyjs::runjs("$('#myModal_rental_aset').modal('hide');")
  })
  
  #card 1
  output$GSI_desc <- renderUI({
    tags$img(
      src = "GSI_desc.png", 
      alt = "gsi", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$GSI_lantai_filtered <- renderUI({
    req(input$gsi_filter)
    
    image_mapping <- list(
      "Lantai 1" = "GSI_lantai1.png",
      "Lantai 2" = "GSI_lantai2.png",
      "Lantai 3" = "GSI_lantai3.png",
      "Lantai 5" = "GSI_lantai5.png",
      "Lantai 6" = "GSI_lantai6.png",
      "Lantai 7" = "GSI_lantai7.png",
      "Lantai 8" = "GSI_lantai8.png",
      "Lantai 9" = "GSI_lantai9.png",
      "Lantai 10" = "GSI_lantai10.png"
    )
    
    selected_image <- image_mapping[[input$gsi_filter]]
    
    if (!is.null(selected_image)) {
      div(
        style = "text-align: center; padding: 20px;",
        h3(paste("Denah", input$gsi_filter), style = "color: #000; margin-bottom: 20px;"),
        tags$img(
          src = selected_image, 
          alt = paste("GSI", input$gsi_filter), 
          style = "width:100%; height:auto; display:block; object-fit:cover; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);"
        )
      )
    } else {
      div(style = "text-align: center; padding: 50px;", 
          h3("Gambar tidak tersedia", style = "color: #7f8c8d;"))
    }
  })
  
  # Card 2
  output$BPI_desc <- renderUI({
    tags$img(
      src = "BPI_desc.png", 
      alt = "bpi", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$BPI <- renderUI({
    tags$img(
      src = "BPI.png", 
      alt = "bpi", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  # Card 3
  output$risa <- renderUI({
    tags$img(
      src = "risa.jpg", 
      alt = "risa", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$table_risa <- renderReactable({
    reactable(
      risa_data,
      striped = FALSE,
      bordered = FALSE,
      searchable = TRUE,
      highlight = TRUE,
      pagination = FALSE,
      defaultColDef = colDef(
        align = "center",
        style = list(
          background = "white",
          color = "black"
        )
      ),
      theme = reactableTheme(
        headerStyle = list(
          background = "#3C7D22",    
          color = "white",
          fontWeight = "600",
          textAlign = "center",
          "padding-top" = "8px",
          "padding-bottom" = "8px"
        ),
        tableStyle = list(borderCollapse = "collapse"),
        inputStyle = list(color = "black"),
        paginationStyle = list(color = "black"),
        pageButtonStyle = list(color = "black")
      )
    )
  })
  
  # Card 4 
  output$cyber2_lantai_filtered <- renderUI({
    req(input$cyber2_filter)
    
    image_mapping <- list(
      "Lantai 23" = "cyber2_lantai23.png",
      "Lantai 24" = "cyber2_lantai24.png", 
      "Lantai 25" = "cyber2_lantai25.png",
      "Lantai 26" = "cyber2_lantai26.png",
      "Lantai 34" = "cyber2_lantai34.png"
    )
    
    selected_image <- image_mapping[[input$cyber2_filter]]
    
    if (!is.null(selected_image)) {
      div(
        style = "text-align: center; padding: 20px;",
        h3(paste("Denah Cyber 2 -", input$cyber2_filter), style = "color: #000; margin-bottom: 20px;"),
        tags$img(
          src = selected_image, 
          alt = paste("Cyber 2", input$cyber2_filter), 
          style = "width:100%; height:auto; display:block; object-fit:cover; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);"
        )
      )
    } else {
      div(style = "text-align: center; padding: 50px;", 
          h3("Gambar tidak tersedia", style = "color: #7f8c8d;"))
    }
  })
  
  # Card 5 
  output$mk_lantai_filtered <- renderUI({
    req(input$mk_filter)
    
    image_mapping <- list(
      "Lantai 11" = "mk_lantai11.png",
      "Lantai 18" = "mk_lantai18.png", 
      "Lantai 22" = "mk_lantai22.png",
      "Lantai 23" = "mk_lantai23.png",
      "Lantai 27" = "mk_lantai27.png"
    )
    
    selected_image <- image_mapping[[input$mk_filter]]
    
    if (!is.null(selected_image)) {
      div(
        style = "text-align: center; padding: 20px;",
        h3(paste("Denah Menara Karya -", input$mk_filter), style = "color: #000; margin-bottom: 20px;"),
        tags$img(
          src = selected_image, 
          alt = paste("Menara Karya", input$mk_filter), 
          style = "width:100%; height:auto; display:block; object-fit:cover; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);"
        )
      )
    } else {
      div(style = "text-align: center; padding: 50px;", 
          h3("Gambar tidak tersedia", style = "color: #7f8c8d;"))
    }
  })
  
  # Card 6
  output$table_rental <- renderReactable({
    reactable(
      rental_data,
      striped = FALSE,
      bordered = FALSE,
      searchable = TRUE,
      highlight = TRUE,
      pagination = TRUE,
      defaultColDef = colDef(
        align = "center",
        style = list(
          background = "white",
          color = "black"
        )
      ),
      theme = reactableTheme(
        headerStyle = list(
          background = "#3C7D22",    
          color = "white",
          fontWeight = "600",
          textAlign = "center",
          "padding-top" = "8px",
          "padding-bottom" = "8px"
        ),
        tableStyle = list(borderCollapse = "collapse"),
        inputStyle = list(color = "black"),
        paginationStyle = list(color = "black"),
        pageButtonStyle = list(color = "black")
      )
    )
  })
  
  output$table_pengelolaan <- renderReactable({
    reactable(
      pengelolaan_data,
      striped = FALSE,
      bordered = FALSE,
      searchable = TRUE,
      highlight = TRUE,
      pagination = TRUE,
      defaultColDef = colDef(
        align = "center",
        style = list(
          background = "white",
          color = "black"
        )
      ),
      theme = reactableTheme(
        headerStyle = list(
          background = "#3C7D22",    
          color = "white",
          fontWeight = "600",
          textAlign = "center",
          "padding-top" = "8px",
          "padding-bottom" = "8px"
        ),
        tableStyle = list(borderCollapse = "collapse"),
        inputStyle = list(color = "black"),
        paginationStyle = list(color = "black"),
        pageButtonStyle = list(color = "black")
      )
    )
  })
}

shinyApp(ui, server)