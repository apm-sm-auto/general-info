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

gs4_deauth()

project_category_data <- read_sheet("https://docs.google.com/spreadsheets/d/1YTP3XM-D7xeP6oSaoFNU5N-4pwObsi3pI87gDPNQxXI/edit?usp=sharing", sheet = "Kategorisasi_Project")
area_detail_data <- read_sheet("https://docs.google.com/spreadsheets/d/1YTP3XM-D7xeP6oSaoFNU5N-4pwObsi3pI87gDPNQxXI/edit?usp=sharing", sheet = "Detail Petak")
summary_resources_data <- read_sheet("https://docs.google.com/spreadsheets/d/1YTP3XM-D7xeP6oSaoFNU5N-4pwObsi3pI87gDPNQxXI/edit?usp=sharing", sheet = "Summary Resources")
detail_vendor_data <- read_sheet("https://docs.google.com/spreadsheets/d/1YTP3XM-D7xeP6oSaoFNU5N-4pwObsi3pI87gDPNQxXI/edit?usp=sharing", sheet = "Detail Vendor")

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
        #showModal_project_category, #showModal_area_detail, #showModal_summary_resources, #showModal_detail_vendor {
          background-color: #444F3F;
          color: white;
          border: none;
          border-radius: 20px;
          padding: 10px 20px;
          cursor: pointer;
          transition: background-color 0.3s ease, color 0.3s ease;
        }
        #showModal_project_category:hover, #showModal_area_detail:hover, #showModal_summary_resources:hover, #showModal_detail_vendor:hover {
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
    h1("Discover More Activities"),
    br(),
    br(),
    
    div(class = "display-card",
        # Card 1: Project Category
        div(class = "feature-card",
            img(src = "https://cdn.antaranews.com/cache/1200x800/2024/01/22/Foto-DAS-Adaro.jpeg"),
            div(class = "content",
                h3("Project Category"),
                semanticPage(
                  title = "project_category",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_project_category", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_project_category",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Project Category"),
                    div(class = "content",
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", div(class = "box", reactableOutput("project_category_section1")))
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_project_category", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 2: Area Detail
        div(class = "feature-card",
            img(src = "https://www.technogis.co.id/wp-content/uploads/2024/06/Aplikasi-Peta-Kawasan-Hutan-Memanfaatkan-Teknologi-untuk-Pengelolaan-Hutan.webp"),
            div(class = "content",
                h3("Area Detail"),
                semanticPage(
                  title = "area_detail",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_area_detail", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_area_detail",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Area Detail"),
                    div(class = "content",
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", div(class = "box", reactableOutput("area_detail_main")))
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_area_detail", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 3: Summary Resources
        div(class = "feature-card",
            img(src = "https://akcdn.detik.net.id/visual/2015/05/28/dac4cddc-4bc0-433a-9a50-e41ff01c133a_169.jpg?w=1200"),
            div(class = "content",
                h3("Summary Resources"),
                semanticPage(
                  title = "summary_resources",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_summary_resources", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_summary_resources",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Summary Resources"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", div(class = "box", reactableOutput("summary_resources_section")))
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_summary_resources", "Close", style = "float: right;")
                    )
                  )
                )
            )
        ),
        
        # Card 4: Detail Vendor
        div(class = "feature-card",
            img(src = "https://assetd.kompas.id/rcs7pX7CGTp5SUfEzPkhAh236XI=/fit-in/1024x855/filters:format(webp):quality(80)/https://asset.kgnewsroom.com/photo/pre/2020/11/08/4ecb30c2-2163-49fc-b16d-755c680be144_JPG.jpg"),
            div(class = "content",
                h3("Detail Vendor"),
                semanticPage(
                  title = "detail_vendor",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_detail_vendor", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_detail_vendor",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "Detail Vendor"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", div(class = "box", reactableOutput("detail_vendor")))
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_detail_vendor", "Close", style = "float: right;")
                    )
                  )
                )
            )
        )
    )
  )
)

server <- function(input, output, session) {

  observeEvent(input$showModal_project_category, {
    shinyjs::runjs("$('#myModal_project_category').modal('show');")
  })
  observeEvent(input$closeModal_project_category, {
    shinyjs::runjs("$('#myModal_project_category').modal('hide');")
  })
  
  observeEvent(input$showModal_area_detail, {
    shinyjs::runjs("$('#myModal_area_detail').modal('show');")
  })
  observeEvent(input$closeModal_area_detail, {
    shinyjs::runjs("$('#myModal_area_detail').modal('hide');")
  })
  
  observeEvent(input$showModal_summary_resources, {
    shinyjs::runjs("$('#myModal_summary_resources').modal('show');")
  })
  observeEvent(input$closeModal_summary_resources, {
    shinyjs::runjs("$('#myModal_summary_resources').modal('hide');")
  })
  
  observeEvent(input$showModal_detail_vendor, {
    shinyjs::runjs("$('#myModal_detail_vendor').modal('show');")
  })
  observeEvent(input$closeModal_detail_vendor, {
    shinyjs::runjs("$('#myModal_detail_vendor').modal('hide');")
  })
  
  # Card 1
  modified_project_data <- project_category_data %>%
    select(-`Luas Total (Ha)`)  
  
  output$project_category_section1 <- renderReactable({
    reactable(
      modified_project_data,
      striped = FALSE,
      bordered = FALSE,
      searchable = TRUE,
      highlight = TRUE,
      pagination = FALSE,
      groupBy = "Kategori",  
      defaultColDef = colDef(
        align = "center",
        style = list(
          background = "white",
          color = "black"
        )
      ),
      columns = list(
        Kategori = colDef(
          aggregate = "unique",
          style = list(
            fontWeight = "bold",
            background = "white",   
            color = "black"        
          )
        ),
        DAS = colDef(aggregate = "unique"),
        Pemangku = colDef(aggregate = "unique"),
        `Blok Tanam` = colDef(aggregate = "unique"),
        `Luas Blok (Ha)` = colDef(
          aggregate = "sum",  
          format = colFormat(digits = 2),
          style = function(value, index) {
            if (is.na(index)) {
              list(
                fontWeight = "bold",
                background = "white",  
                color = "black",       
                borderTop = "2px solid #3C7D22"
              )
            } else {
              list(
                background = "white", 
                color = "black"        
              )
            }
          }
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
        pageButtonStyle = list(color = "black"),
        groupHeaderStyle = list(
          background = "#e8f5e8",
          fontWeight = "bold",
          borderBottom = "1px solid #3C7D22"
        ),
        rowGroupStyle = list(
          background = "white",
          color = "black"
        )
      )
    )
  })
  
  # Card 2
  num_cols <- c("Luas RKP (Ha)", "Area Terkendala (Ha)",
                "Luas Efektif (Ha)", "Sisa Belum Serah Terima")
  
  area_detail_data <- area_detail_data %>%
    mutate(across(all_of(num_cols), ~ as.numeric(as.character(.)), .names = "{.col}"))
  
  area_with_totals <- area_detail_data %>%
    group_by(Blok) %>%
    group_modify(~ {
      dat <- .x
      total_row_list <- lapply(dat, function(col) {
        if (is.numeric(col)) sum(col, na.rm = TRUE) else NA
      })
      total_row_list[["Blok"]] <- unique(dat$Blok)
      total_row_list[["Kategori"]] <- "TOTAL"         
      total_row_list[["is_total"]] <- TRUE
      total_row <- as_tibble(total_row_list)
      
      dat <- dat %>% mutate(is_total = FALSE)
      bind_rows(dat, total_row)
    }) %>%
    ungroup()
  
  output$area_detail_main <- renderReactable({
    reactable(
      area_with_totals,
      pagination = TRUE,
      searchable = TRUE,
      highlight = TRUE,
      style = list(
        background = "white",
        color = "black"
      ),
      defaultColDef = colDef(align = "center"),
      rowStyle = function(index) {
        row <- area_with_totals[index, ]
        if (isTRUE(row$is_total)) {
          list(
            color = "black", 
            backgroundColor = "#f8f9fa",
            borderTop = "1px solid #dee2e6",
            borderBottom = "1px solid #dee2e6")
        } else {
          list()
        }
      },
      columns = list(
        `Luas RKP (Ha)` = colDef(format = colFormat(digits = 2)),
        `Area Terkendali (Ha)` = colDef(format = colFormat(digits = 2)),
        `Luas Efektif (Ha)` = colDef(format = colFormat(digits = 2)),
        `Sisa Belum Serah Terima` = colDef(format = colFormat(digits = 2)),
        User = colDef(show = FALSE),
        is_total = colDef(show = FALSE)
      ),
      theme = reactableTheme(
        headerStyle = list(background = "#3C7D22", color = "white", fontWeight = "600")
      )
    )
  })
  
  # Card 3
  main_categories <- c("Sewa Rumah", "Tenaga Kerja", "Mobil", "Vendor Pelaksanaan Rehab DAS")
  
  is_main_category <- function(item_name) {
    return(item_name %in% main_categories)
  }

  summary_resources_data <- summary_resources_data %>%
    mutate(
      is_category = is_main_category(Item),
      row_type = ifelse(is_category, "category", "detail")
    )
  
  output$summary_resources_section <- renderReactable({
    reactable(
      summary_resources_data,
      striped = FALSE,
      bordered = FALSE,
      searchable = TRUE,
      style = list(
        background = "white",
        color = "black"
      ),
      highlight = TRUE,
      pagination = FALSE,
      defaultColDef = colDef(
        align = "center",
        style = list(
          background = "white",
          color = "black"
        )
      ),
      columns = list(
        is_category = colDef(show = FALSE),
        row_type = colDef(show = FALSE),
        
        Item = colDef(
          align = "left",
          style = function(value, index) {
            if (summary_resources_data$is_category[index]) {
              list(
                fontWeight = "bold",
                backgroundColor = "#f8f9fa",
                borderBottom = "1px solid #dee2e6"
              )
            } else {
              list(
                paddingLeft = "20px",
                fontWeight = "normal"
              )
            }
          }
        ),
        `Kalsel (AI)` = colDef(
          style = function(value, index) {
            if (summary_resources_data$is_category[index]) {
              list(
                fontWeight = "bold",
                backgroundColor = "#f8f9fa",
                borderBottom = "1px solid #dee2e6"
              )
            } else {
              list(fontWeight = "normal")
            }
          }
        ),
        
        `Kalteng (MC)` = colDef(
          style = function(value, index) {
            if (summary_resources_data$is_category[index]) {
              list(
                fontWeight = "bold",
                backgroundColor = "#f8f9fa",
                borderBottom = "1px solid #dee2e6"
              )
            } else {
              list(fontWeight = "normal")
            }
          }
        ),
        
        `Menoreh (AI)` = colDef(
          style = function(value, index) {
            if (summary_resources_data$is_category[index]) {
              list(
                fontWeight = "bold",
                backgroundColor = "#f8f9fa",
                borderBottom = "1px solid #dee2e6"
              )
            } else {
              list(fontWeight = "normal")
            }
          }
        ),
        
        `Jabar (AI)` = colDef(
          style = function(value, index) {
            if (summary_resources_data$is_category[index]) {
              list(
                fontWeight = "bold",
                backgroundColor = "#f8f9fa",
                borderBottom = "1px solid #dee2e6"
              )
            } else {
              list(fontWeight = "normal")
            }
          }
        ),
        Keterangan = colDef(
          align = "left",
          style = function(value, index) {
            if (summary_resources_data$is_category[index]) {
              list(
                fontWeight = "bold",
                backgroundColor = "#f8f9fa",
                borderBottom = "1px solid #dee2e6"
              )
            } else {
              list(fontWeight = "normal")
            }
          }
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
  output$detail_vendor <- renderReactable({
    reactable(
      detail_vendor_data,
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