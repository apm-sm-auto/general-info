library(shiny)
library(shinybulma)
library(shiny.semantic)
library(bslib)
library(dplyr)
library(highcharter)
library(purrr)
library(bsicons)
library(DT)
library(googlesheets4)
library(shinyjs)
library(zoo)
library(reactable)
library(flextable)
library(htmltools)
library(officer)

gs4_deauth()

kapasitas_box <- read_sheet("https://docs.google.com/spreadsheets/d/1eXmpXfa6T0VZCa-uFO83eNjKC3R2K6hqzJk5LK_bHR0/edit#gid=0", sheet = "Kapasitas Box")
data_spasial <- read_sheet("https://docs.google.com/spreadsheets/d/1eXmpXfa6T0VZCa-uFO83eNjKC3R2K6hqzJk5LK_bHR0/edit#gid=0", sheet = "Data Spasial BU")
penyimpanan_data_spasial <- read_sheet("https://docs.google.com/spreadsheets/d/1eXmpXfa6T0VZCa-uFO83eNjKC3R2K6hqzJk5LK_bHR0/edit#gid=0", sheet = "Penyimpanan Data Spasial")
produk <- read_sheet("https://docs.google.com/spreadsheets/d/1eXmpXfa6T0VZCa-uFO83eNjKC3R2K6hqzJk5LK_bHR0/edit#gid=0", sheet = "Produk")
land_acq <- read_sheet("https://docs.google.com/spreadsheets/d/1LlZ-mprcpXeK-4NjVFoR2664Zs6-eLit-Ank6ciqmHY/edit?usp=sharing", sheet = "Land Acq 2025")

cols_left <- c("BU", "Project", "Target 2025\n (Ha)")
cols_right <- c("YTD", "% YTD")
actual_plan_cols <- setdiff(names(land_acq), c(cols_left, cols_right))
month_names <- unique(sub(" (Plan|Actual|%)$", "", actual_plan_cols))

ui <- fluidPage(
  
  
  bulmaHero(
    tags$head(
      tags$style(HTML("
        body {
          background: linear-gradient(135deg, #3A4436 0%, #444F3F 50%, #4F5B48 100%);
          color: #F7F7F7;
          font-family: 'Helvetica Neue', sans-serif;
          text-align: center;
          min-height: 100vh;
        }

        @keyframes fadeInUp {
          from {
            opacity: 0;
            transform: translateY(30px);
          }
          to {
            opacity: 1;
            transform: translateY(0);
          }
        }

        @keyframes fadeInDown {
          from { opacity: 0; transform: translateY(-20px); }
          to { opacity: 1; transform: translateY(0); }
        }

        h1 {
          font-weight: bold;
          font-size: 2.5em;
          margin-top: 30px;
          animation: fadeInDown 0.8s ease-out;
        }
        p {
          font-size: 1.1em;
          color: #dddddd;
          margin-bottom: 40px;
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
          box-shadow: 0 8px 25px rgba(0, 0, 0, 0.2);
          flex-direction: column;
          transition: transform 0.35s cubic-bezier(0.34, 1.56, 0.64, 1), box-shadow 0.35s ease;
          animation: fadeInUp 0.6s ease-out backwards;
        }
        .display-card .feature-card:nth-child(1) { animation-delay: 0.05s; }
        .display-card .feature-card:nth-child(2) { animation-delay: 0.2s; }
        .display-card .feature-card:nth-child(3) { animation-delay: 0.35s; }
        .feature-card:hover {
          transform: translateY(-10px) scale(1.02);
          box-shadow: 0 14px 30px rgba(0, 0, 0, 0.3);
        }
        .feature-card img {
          width: 100%;
          height: 180px;
          object-fit: cover;
          transition: transform 0.5s ease;
        }
        .feature-card:hover img {
          transform: scale(1.08);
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
        #showModal_aldas, #showModal_almis, #showModal_laser {
          position: relative;
          overflow: hidden;
          background-color: #444F3F;
          color: white;
          border: none;
          border-radius: 20px;
          padding: 10px 20px;
          cursor: pointer;
          transition: background-color 0.3s ease, color 0.3s ease, transform 0.2s ease;
        }
        #showModal_aldas::before, #showModal_almis::before, #showModal_laser::before {
          content: '';
          position: absolute;
          top: 0; left: -75%;
          width: 50%; height: 100%;
          background: linear-gradient(120deg, transparent, rgba(255,255,255,0.4), transparent);
          transform: skewX(-20deg);
          transition: left 0.5s ease;
        }
        #showModal_aldas:hover, #showModal_almis:hover, #showModal_laser:hover {
          background-color: #F7F7F7;
          color: #444F3F;
          transform: translateY(-2px);
        }
        #showModal_aldas:hover::before, #showModal_almis:hover::before, #showModal_laser:hover::before {
          left: 130%;
        }
        .ui.modal {
          animation: modalPopIn 0.35s ease-out;
        }
        .actions {
          display: flex;
          justify-content: flex-end;
          padding: 15px 20px !important;
        }
        .actions .ui.button {
          background-color: #444F3F !important;
          color: white !important;
          border: none;
          border-radius: 20px;
          padding: 10px 30px;
          min-width: 120px;
          text-align: center;
          cursor: pointer;
          transition: background-color 0.3s ease, color 0.3s ease, transform 0.2s ease;
        }
        .actions .ui.button:hover {
          background-color: #F7F7F7 !important;
          color: #444F3F !important;
          transform: translateY(-2px);
        }
        .rt-search input {
          color: black !important;
        }
        .horizontal{
          display: flex;
        }
        .column.is-12 {
          max-width: 100%;
        }
        .column.is-3 {
          max-width: 20%;
        }
        .column.is-9 {
          max-width: 80%;
        }

        .scrollable-table {
          max-width: 100%;
          overflow-x: auto;
          white-space: nowrap;
        }
      "))
    ),
    br(),
    h1("Discover More About Land Services Activities"),
    br(),
    
    div(class = "display-card",
        div(class = "feature-card",
            img(src = "https://encrypted-tbn0.gstatic.com/images?q=tbn:ANd9GcRki_1ouOadIuyAd4thAZRCOER_NFQ_ALAHAg&s"),  
            div(class = "content",
                h3("ALDAS"),
                semanticPage(
                  title = "aldas",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_aldas", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_aldas",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "ALDAS"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", div(uiOutput("picture_layout_gedung"))),
                          br(),
                          br(),
                          bulmaColumn(class = "column is-12", h2("Layanan ALDAS", style = "color: #000000; margin-bottom: 0px;"), div(reactableOutput("table_kapasitas_box")))  
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_aldas", "Close")
                    )
                  )
                )
            )
        ),
        div(class = "feature-card",
            img(src = "https://asset.kompas.com/crops/G7aIkb66V8n8RDOLrL94L5gyDzE=/298x0:1599x867/1200x800/data/photo/2021/11/06/618640f35db0d.jpg"),  
            div(class = "content",
                h3("ALMIS"),
                semanticPage(
                  title = "almis",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_almis", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_almis",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "ALMIS"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", h2("Project ALMIS", style = "color: #000000; margin-bottom: 0px;"), div(reactableOutput("table_jenis_data_spas"))),
                          br(),
                          br(),
                          bulmaColumn(class = "column is-12", h2("Layanan ALMIS", style = "color: #000000; margin-bottom: 0px;"), div(reactableOutput("table_penyimpanan_data_spas")))
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_almis", "Close")
                    )
                  )
                )
            )
        ),
        div(class = "feature-card",
            img(src = "https://www.wsp.com/-/media/service/global/image/bnr-land-services-hero.jpg"),  
            div(class = "content",
                h3("LMS"),
                semanticPage(
                  title = "laser",
                  shinyjs::useShinyjs(),
                  bulmaActionButton("showModal_laser", tags$b("More Information"), wrap = FALSE),
                  div(
                    class = "ui modal",
                    id = "myModal_laser",
                    style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
                    div(class = "header", "LMS"),
                    div(class = "content",
                        br(),
                        bulmaColumns(
                          bulmaColumn(class = "column is-12", h2("Project BPN LASER", style = "color: #000000; margin-bottom: 0px;"), div(reactableOutput("table_forecast_bpn_product"))),
                          br(),
                          br(),
                          bulmaColumns(class = "horizontal",
                                       bulmaColumn(
                                         class = "column is-3", 
                                         div(
                                           style = "background-color: #f0f0f0; padding: 10px; border-radius: 2px; margin-right: 20px; color: #000000",
                                           tags$style(HTML("
                                           #month_select input[type='checkbox'] {
                                            appearance: none;
                                            margin-top: 10px;
                                            border: 1px solid #833C0C;
                                            border-radius: 2px;
                                            cursor: pointer;
                                            position: relative;
                                           }
                                          
                                          #month_select input[type='checkbox']:checked {
                                            background-color: #833C0C;
                                          }
                                          
                                          #month_select input[type='checkbox']:checked::after {
                                            content: '\\2713';
                                            color: white;
                                            font-size: 12px;
                                            position: absolute;
                                            top: 0;
                                            left: 10px;
                                          }

                                          ")),
                                           checkboxGroupInput(
                                             "month_select",
                                             "Pilih Bulan",
                                             choices = month_names,
                                             selected = month_names[1]
                                           )
                                         )
                                       ),
                                       bulmaColumn(class = "column is-9", h2("Progres Project LASER", style = "color: #000000; margin-bottom: 0px;"), br(), div(class = "scrollable-table", uiOutput("table_ui")))
                          )
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_laser", "Close")
                    )
                  )
                )
            )
        )
    )
  )
)

server <- function(input, output, session) {
  observeEvent(input$showModal_aldas, {
    shinyjs::runjs("$('#myModal_aldas').modal({transition: 'scale', duration: 300}).modal('show');")
  })
  observeEvent(input$closeModal_aldas, {
    shinyjs::runjs("$('#myModal_aldas').modal('hide');")
  })
  observeEvent(input$showModal_almis, {
    shinyjs::runjs("$('#myModal_almis').modal({transition: 'scale', duration: 300}).modal('show');")
  })
  observeEvent(input$closeModal_almis, {
    shinyjs::runjs("$('#myModal_almis').modal('hide');")
  })
  observeEvent(input$showModal_laser, {
    shinyjs::runjs("$('#myModal_laser').modal({transition: 'scale', duration: 300}).modal('show');")
  })
  observeEvent(input$closeModal_laser, {
    shinyjs::runjs("$('#myModal_laser').modal('hide');")
  })
  
  # Card 1: ALDAS
  output$picture_layout_gedung <- renderUI({
    tags$img(
      src = "https://lh3.googleusercontent.com/d/1UosfAk5tXoZkYjh7dePinFD052Nth9WV", 
      alt = "Sapta", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$table_kapasitas_box <- renderReactable({
    reactable(
      kapasitas_box,
      columns = list(
        'Harga/boks/bulan (Rp)' = colDef(
          format = colFormat(
            separators = TRUE
          )
        )
      ),
      striped = FALSE,
      bordered = FALSE,
      highlight = TRUE,
      pagination = FALSE,
      searchable = TRUE,
      defaultColDef = colDef(
        align = "center",
        style = list(
          background = "white",
          color = "black")
      ),
      rowStyle = function(index) {
        val <- kapasitas_box$NO[index]
        if (is.na(val)) return(NULL)
        if (val == "TOTAL") {
          list(fontWeight = "600")
        } else if (val == "Kapasitas Box") {
          list(fontStyle = "italic")
        } else {
          NULL
        }
      },
      theme = reactableTheme(
        headerStyle = list(
          background = "#833C0C",    
          color = "white",
          fontWeight = "600",
          textAlign = "center",
          "padding-top" = "8px",
          "padding-bottom" = "8px"
        ),
        tableStyle = list(borderCollapse = "collapse"),
        inputStyle = list(color = "black")
      )
    )
  })
  
  # Card 2: ALMIS
  output$table_jenis_data_spas <- renderReactable({
    reactable(
      data_spasial,
      striped = FALSE,
      bordered = FALSE,
      highlight = TRUE,
      searchable = TRUE,
      pagination = FALSE,
      defaultColDef = colDef(
        align = "center",
        style = list(
          color = "black"
        )
      ),
      theme = reactableTheme(
        headerStyle = list(
          background = "#833C0C",
          color = "white",
          fontWeight = "bold",
          textAlign = "center",
          padding = "8px"
        ),
        tableStyle = list(borderCollapse = "collapse"),
        inputStyle = list(color = "black")
      )
    )
  })
  
  output$table_penyimpanan_data_spas <- renderReactable({
    reactable(
      penyimpanan_data_spasial,
      striped = FALSE,
      bordered = FALSE,
      highlight = TRUE,
      searchable = TRUE,
      pagination = FALSE,
      defaultColDef = colDef(
        align = "center",
        style = list(
          background = "white",
          color = "black")
      ),
      theme = reactableTheme(
        headerStyle = list(
          background = "#833C0C",    
          color = "white",
          fontWeight = "600",
          textAlign = "center",
          "padding-top" = "8px",
          "padding-bottom" = "8px"
        ),
        tableStyle = list(borderCollapse = "collapse"),
        inputStyle = list(color = "black")
      )
    )
  })
  
  # Card 3: LASER
  output$table_forecast_bpn_product <- renderReactable({
    reactable(
      produk,
      striped = FALSE,
      bordered = FALSE,
      searchable = TRUE,
      highlight = TRUE,
      pagination = TRUE,
      defaultPageSize = 5,  
      defaultColDef = colDef(
        align = "center",
        style = list(
          background = "white",
          color = "black"
        )
      ),
      theme = reactableTheme(
        headerStyle = list(
          background = "#833C0C",    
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
  
  output$table_ui <- renderUI({
    month_cols <- unlist(lapply(
      input$month_select,
      function(month) {
        grep(
          pattern = paste0("^", month, " (Plan|Actual|%)$"),
          names(land_acq),
          value = TRUE
        )
      }
    ))
    
    selected_cols <- c(cols_left, cols_right, month_cols)
    filtered_data <- land_acq %>% select(all_of(selected_cols))
    
    filtered_data <- filtered_data %>%
      mutate(
        across(ends_with(" Actual"), as.numeric),
        across("Target 2025\n (Ha)", as.numeric)
      )
    
    actual_cols <- month_cols[grepl(" Actual$", month_cols)]
    if (length(actual_cols) > 0) {
      filtered_data <- filtered_data %>%
        mutate(
          YTD = rowSums(select(., all_of(actual_cols)), na.rm = TRUE),
          `% YTD` = ifelse(YTD == 0, 0, ifelse(`Target 2025\n (Ha)` == 0, 1, YTD / `Target 2025\n (Ha)`))
        ) %>%
        relocate(YTD, `% YTD`, .after = "Target 2025\n (Ha)")
    } else {
      filtered_data <- filtered_data %>%
        mutate(
          YTD = 0,
          `% YTD` = 0
        ) %>%
        relocate(YTD, `% YTD`, .after = "Target 2025\n (Ha)")
    }
    
    pct_cols <- grep("%", names(filtered_data), value = TRUE)
    num_cols <- setdiff(names(filtered_data), pct_cols)
    
    
    filtered_data[num_cols] <- lapply(filtered_data[num_cols], function(x) {
      if (is.numeric(x)) round(x, 2) else x
    })
    filtered_data[pct_cols] <- lapply(filtered_data[pct_cols], function(x) {
      if (is.numeric(x)) round(x * 100, 2) else x
    })
    
    group1 <- c(
      rep("", length(cols_left) + length(cols_right)),
      rep(input$month_select, each = 3)
    )
    
    group2 <- c(
      cols_left, cols_right,
      rep(c("Plan", "Actual", "%"), times = length(input$month_select))  
    )
    
    header_df <- data.frame(
      col_keys = colnames(filtered_data),
      group1 = group1,
      group2 = group2,
      stringsAsFactors = FALSE
    )
    
    with_border <- fp_border(color = "white", width = 1)
    no_border <- fp_border(width = 0)
    
    ft <- flextable(filtered_data) %>%
      set_header_df(mapping = header_df, key = "col_keys") %>%
      merge_h(part = "header") %>%
      align(align = "center", part = "all") %>%
      colformat_num(j = num_cols, digits = 2, na_str = "") %>%
      colformat_num(j = pct_cols, digits = 2, na_str = "", suffix = "%") %>%
      bg(part = "header", bg = "#833C0C") %>%
      color(part = "header", color = "white") %>%
      border_inner_h(part = "header", border = with_border) %>%
      border_inner_v(part = "header", border = no_border) %>%
      autofit()
    
    div(class = "scrollable-table", flextable::htmltools_value(ft))
  })
  
}

shinyApp(ui, server)
