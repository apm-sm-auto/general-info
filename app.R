library(shiny)
library(shinybulma)
library(shiny.semantic)
library(dplyr)
library(highcharter)
library(bsicons)
library(DT)
library(googlesheets4)
library(shinyjs)
library(zoo)
library(reactable)
library(flextable)
library(officer)
library(htmltools)

gs4_deauth()

action_plan_tjg <-  read_sheet("https://docs.google.com/spreadsheets/d/1lL5KF3vnfb3p_1OAUX89aQT1wXUhllXSOslbnsHJw78/edit?usp=sharing", sheet = "Action Plan TJG")
jenis_bangunan_tjg <-  read_sheet("https://docs.google.com/spreadsheets/d/1lL5KF3vnfb3p_1OAUX89aQT1wXUhllXSOslbnsHJw78/edit?usp=sharing", sheet = "Jenis Bangunan TJG")
tipe_bangunan_hlg <-  read_sheet("https://docs.google.com/spreadsheets/d/1lL5KF3vnfb3p_1OAUX89aQT1wXUhllXSOslbnsHJw78/edit?usp=sharing", sheet = "Tipe Bangunan HLG")
aset <-  read_sheet("https://docs.google.com/spreadsheets/d/1lL5KF3vnfb3p_1OAUX89aQT1wXUhllXSOslbnsHJw78/edit?usp=sharing", sheet = "Asset")
hgu_tanjung <-  read_sheet("https://docs.google.com/spreadsheets/d/1lL5KF3vnfb3p_1OAUX89aQT1wXUhllXSOslbnsHJw78/edit?usp=sharing", sheet = "hgu_tanjung")
hgu_halong <-  read_sheet("https://docs.google.com/spreadsheets/d/1lL5KF3vnfb3p_1OAUX89aQT1wXUhllXSOslbnsHJw78/edit?usp=sharing", sheet = "hgu_halong")
unit <-  read_sheet("https://docs.google.com/spreadsheets/d/1lL5KF3vnfb3p_1OAUX89aQT1wXUhllXSOslbnsHJw78/edit?usp=sharing", sheet = "Unit")
listrik <-  read_sheet("https://docs.google.com/spreadsheets/d/1lL5KF3vnfb3p_1OAUX89aQT1wXUhllXSOslbnsHJw78/edit?usp=sharing", sheet = "Listrik")
wtp <-  read_sheet("https://docs.google.com/spreadsheets/d/1lL5KF3vnfb3p_1OAUX89aQT1wXUhllXSOslbnsHJw78/edit?usp=sharing", sheet = "WTP")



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
        #showModal_kebun_tjg, #showModal_kebun_halong, #showModal_asset {
          background-color: #444F3F;
          color: white;
          border: none;
          border-radius: 20px;
          padding: 10px 20px;
          cursor: pointer;
          transition: background-color 0.3s ease, color 0.3s ease;
        }
        #showModal_kebun_tjg:hover, #showModal_kebun_halong:hover, #showModal_asset:hover {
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
          justify-content: space-between;
        }
        .reactable {
          background-color: white !important;
        }
      "))
    ),
    br(),
    h1("Plantation General Info"),
    br(),
    br(),
    
    div(class = "display-card",
        # Card 1: Kebun Tanjung
        div(class = "feature-card",
            img(src = "emplacement_tjg_1.jpg"),
            div(class = "content",
                h3("Kebun Tanjung"),
                semanticPage(
                  title = "Kebun Tanjung",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_kebun_tjg", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_kebun_tjg",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Kebun Tanjung"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", 
                                      h2("HGU Kebun Tanjung", style = "color: #000000; margin-bottom: 20px;")
                          ),
                          bulmaColumn(class = "column is-12", div(uiOutput("hgu_tjg"))), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Tabel HGU", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("hgu_tanjung")
                                      )
                          )
                        ), br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", 
                                      h2("Area Kebun Tanjung", style = "color: #000000; margin-bottom: 20px;")
                          ),
                          bulmaColumn(class = "column is-12", div(uiOutput("kebun_tjg_1"))), br(),
                          bulmaColumn(class = "column is-12", div(uiOutput("kebun_tjg_2"))), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Jenis Bangunan", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("jenis_bangunan_tanjung")
                                      )
                          )
                        ),
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", 
                                      h2("Perumahan Tanjung", style = "color: #000000; margin-bottom: 20px;")
                          ),
                          bulmaColumn(class = "column is-12", div(uiOutput("rumah_tjg_1"))), br(),
                          bulmaColumn(class = "column is-12", div(uiOutput("rumah_tjg_2"))), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Jenis Bangunan Halong", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("action_plan")
                                      )
                          )
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_kebun_tjg", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 2: Kebun Halong
        div(class = "feature-card",
            img(src = "rumah_hlg_2.jpg"),
            div(class = "content",
                h3("Kebun Halong"),
                semanticPage(
                  title = "Kebun Halong",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_kebun_halong", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_kebun_halong",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Kebun Halong"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", 
                                      h2("HGU Kebun Halong", style = "color: #000000; margin-bottom: 20px;")
                          ),
                          bulmaColumn(class = "column is-12", div(uiOutput("hgu_hlg"))), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Tabel HGU", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("hgu_halong")
                                      )
                          )
                        ), br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", 
                                      h2("Perumahan Halong", style = "color: #000000; margin-bottom: 20px;")
                          ),
                          bulmaColumn(class = "column is-12", div(uiOutput("rumah_hlg_1"))), br(),
                          bulmaColumn(class = "column is-12", div(uiOutput("rumah_hlg_2"))), br(),
                          bulmaColumn(class = "column is-12", 
                                      div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                          h4("Jenis Bangunan", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("rumah_halong")
                                      )
                          )
                        ),
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_kebun_halong", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 3: Asset
        div(class = "feature-card",
            img(src = "https://storage.googleapis.com/storage-ajaib-prd-platform-wp-artifact/2022/08/Adaro-Energy-IDX-ADRO-800x445-1.jpeg"),
            div(class = "content",
                h3("Asset"),
                semanticPage(
                  title = "Asset",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_asset", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_asset",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Asset Management"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", h2("Sarana Prasarana", style = "color: #000000; margin-bottom: 20px;"),
                                      bulmaColumn(class = "column is-12", 
                                                  div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                                      h4("Unit Sarana", style = "color: #000; margin-bottom: 20px;"),
                                                      reactableOutput("unit")
                                                  )
                                      ), br(),
                                      bulmaColumn(class = "column is-12", 
                                                  div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                                      h4("Listrik", style = "color: #000; margin-bottom: 20px;"),
                                                      reactableOutput("listrik")
                                                  )
                                      ), br(),
                                      bulmaColumn(class = "column is-12", 
                                                  div(style = "background: white; padding: 20px; border-radius: 10px; box-shadow: 0 4px 8px rgba(0,0,0,0.1);",
                                                      h4("Water Treatment Plan", style = "color: #000; margin-bottom: 20px;"),
                                                      reactableOutput("wtp")
                                                  )
                                      )
                          )
                        ), br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", h2("Asset", style = "color: #000000; margin-bottom: 20px;"),
                                      reactableOutput("asset") 
                          )
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_asset", "Close", style = "float: right;")
                    )
                  )
                )
            )
        )
    )
  )
)

server <- function(input, output, session) {
  
  observeEvent(input$showModal_kebun_tjg, {
    shinyjs::runjs("$('#myModal_kebun_tjg').modal('show');")
  })
  observeEvent(input$closeModal_kebun_tjg, {
    shinyjs::runjs("$('#myModal_kebun_tjg').modal('hide');")
  })
  
  observeEvent(input$showModal_kebun_halong, {
    shinyjs::runjs("$('#myModal_kebun_halong').modal('show');")
  })
  observeEvent(input$closeModal_kebun_halong, {
    shinyjs::runjs("$('#myModal_kebun_halong').modal('hide');")
  })
  
  observeEvent(input$showModal_asset, {
    shinyjs::runjs("$('#myModal_asset').modal('show');")
  })
  observeEvent(input$closeModal_asset, {
    shinyjs::runjs("$('#myModal_asset').modal('hide');")
  })
  
  # kebun tanjung
  output$hgu_tanjung <- renderReactable({
    reactable(
      hgu_tanjung,
      striped = FALSE,
      bordered = FALSE,
      searchable = FALSE,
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
  
  output$hgu_tjg <- renderUI({
    tags$img(
      src = "hgu_tjg.png", 
      alt = "hgu-tjg", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$kebun_tjg_1 <- renderUI({
    tags$img(
      src = "emplacement_tjg_1.jpg", 
      alt = "emplacement_tjg_1", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$kebun_tjg_2 <- renderUI({
    tags$img(
      src = "emplacement_tjg_2.png", 
      alt = "emplacement_tjg_2", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$jenis_bangunan_tanjung <- renderReactable({
    
    data_main <- jenis_bangunan_tjg %>%
      filter(row_number() != n())
    
    total_emplasment <- sum(data_main$`Emplasment Induk`, na.rm = TRUE)
    total_afdl <- sum(data_main$`Afdl Charlie`, na.rm = TRUE)  
    total_rumah <- sum(data_main$`Total Rumah`, na.rm = TRUE)
    
    reactable(
      data_main,
      defaultColDef = colDef(
        align = "center",
        footerStyle = list(fontWeight = "bold", backgroundColor = "#e9ecef", color = "black"),
        style = list(
          background = "white",
          color = "black"
        )
      ),
      columns = list(
        "No." = colDef(footer = "", width = 60),
        "Jenis Bangunan" = colDef(footer = "GRAND TOTAL", align = "left", width = 150),
        "Tahun Pembangunan" = colDef(footer = "", width = 140),
        "Emplasment Induk" = colDef(footer = total_emplasment, width = 120),
        "Afdl Charlie" = colDef(footer = total_afdl, width = 100),
        "Total Rumah" = colDef(footer = total_rumah, width = 100)
      ),
      striped = TRUE,
      highlight = TRUE,
      bordered = FALSE,
      theme = reactableTheme(
        headerStyle = list(
          backgroundColor = "#437057",
          color = "white",
          fontWeight = "bold"
        )
      )
    )
  })
  
  output$rumah_tjg_1 <- renderUI({
    tags$img(
      src = "rumah_tjg_1.jpg", 
      alt = "rumah_tjg_1", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$rumah_tjg_2 <- renderUI({
    tags$img(
      src = "rumah_tjg_2.jpg", 
      alt = "rumah_tjg_2", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$action_plan <- renderReactable({
    reactable(
      action_plan_tjg,
      striped = FALSE,
      bordered = FALSE,
      searchable = FALSE,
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
  
  # kebun halong
  output$hgu_hlg <- renderUI({
    tags$img(
      src = "hgu_hlg.png", 
      alt = "hgu-hlg", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$hgu_halong <- renderReactable({
    reactable(
      hgu_halong,
      striped = FALSE,
      bordered = FALSE,
      searchable = FALSE,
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
  
  output$rumah_hlg_1 <- renderUI({
    tags$img(
      src = "rumah_hlg_1.png", 
      alt = "rumah_hlg_1", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$rumah_hlg_2 <- renderUI({
    tags$img(
      src = "rumah_hlg_2.jpg", 
      alt = "rumah_hlg_2", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$rumah_halong <- renderReactable({
    reactable(
      tipe_bangunan_hlg,
      striped = FALSE,
      bordered = FALSE,
      searchable = FALSE,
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
  
  # aset
  output$asset <- renderReactable({
    reactable(
      aset,
      striped = FALSE,
      bordered = FALSE,
      searchable = FALSE,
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

  output$unit <- renderReactable({
    reactable(
      unit,
      striped = FALSE,
      bordered = FALSE,
      searchable = FALSE,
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
  
  output$listrik <- renderReactable({
    reactable(
      listrik,
      striped = FALSE,
      bordered = FALSE,
      searchable = FALSE,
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
  
  output$wtp <- renderReactable({
    reactable(
      wtp,
      striped = FALSE,
      bordered = FALSE,
      searchable = FALSE,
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
}

shinyApp(ui, server)