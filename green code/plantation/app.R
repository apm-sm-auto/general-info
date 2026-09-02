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

# ---- Helper: safely coerce list-columns returned by read_sheet() ----------
# googlesheets4::read_sheet() can return list-columns when a column has
# blank cells, mixed types, or formula errors. sum(), reactable(), etc. all
# break on list-columns, so we flatten every list-column element-by-element
# (never using a blind unlist() on the whole column, which can silently
# drop NULL entries and shift row counts).
fix_list_cols <- function(df) {
  df[] <- lapply(df, function(col) {
    if (is.list(col)) {
      
      # Case 1: elements are Date / POSIXct (date-formatted sheet cells) ----
      is_date_elem <- vapply(col, function(x) {
        !is.null(x) && length(x) > 0 && inherits(x[[1]], c("Date", "POSIXct", "POSIXt"))
      }, logical(1))
      
      if (any(is_date_elem)) {
        return(vapply(col, function(x) {
          if (is.null(x) || length(x) == 0) {
            NA_character_
          } else if (inherits(x[[1]], c("Date", "POSIXct", "POSIXt"))) {
            format(as.Date(x[[1]]), "%Y-%m-%d")
          } else {
            as.character(x[[1]])
          }
        }, character(1)))
      }
      
      # Case 2: try numeric ---------------------------------------------
      num_vals <- vapply(col, function(x) {
        if (is.null(x) || length(x) == 0) NA_real_
        else suppressWarnings(as.numeric(x[[1]]))
      }, numeric(1))
      
      if (all(is.na(num_vals)) && !all(vapply(col, is.null, logical(1)))) {
        # numeric conversion failed but there is real data -> keep as character
        vapply(col, function(x) {
          if (is.null(x) || length(x) == 0) NA_character_
          else as.character(x[[1]])
        }, character(1))
      } else {
        num_vals
      }
    } else {
      col
    }
  })
  df
}

sheet_url <- "https://docs.google.com/spreadsheets/d/1lL5KF3vnfb3p_1OAUX89aQT1wXUhllXSOslbnsHJw78/edit?usp=sharing"

action_plan_tjg     <- read_sheet(sheet_url, sheet = "Action Plan TJG")     %>% fix_list_cols()
jenis_bangunan_tjg  <- read_sheet(sheet_url, sheet = "Jenis Bangunan TJG")  %>% fix_list_cols()
jenis_bangunan_hlg  <- read_sheet(sheet_url, sheet = "Jenis Bangunan HLG")  %>% fix_list_cols()
aset                <- read_sheet(sheet_url, sheet = "Asset")              %>% fix_list_cols()
hgu_tanjung         <- read_sheet(sheet_url, sheet = "hgu_tanjung")        %>% fix_list_cols()
hgu_halong          <- read_sheet(sheet_url, sheet = "hgu_halong")        %>% fix_list_cols()
unit                <- read_sheet(sheet_url, sheet = "Unit")               %>% fix_list_cols()
listrik             <- read_sheet(sheet_url, sheet = "Listrik")            %>% fix_list_cols()
wtp                 <- read_sheet(sheet_url, sheet = "WTP")                %>% fix_list_cols()

# Keterangan tanggal update per card (sheet name: "keterangan").
# Expected columns: "Kartu" (key: tanjung, halong, asset) and
# "Tanggal Update" (free text, e.g. "29/07/2026").
keterangan_data     <- read_sheet(sheet_url, sheet = "keterangan")         %>% fix_list_cols()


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
          animation: fadeInDown 0.8s ease-out;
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
        .update-date {
          display: inline-block;
          font-size: 0.7em;
          font-weight: 600;
          color: #2e6b1f;
          background-color: #e6f4ea;
          border: 1px solid #b7dfb0;
          border-radius: 12px;
          padding: 3px 12px;
          margin-top: -10px;
          margin-bottom: 15px;
        }
        .learn-more {
          color: #1a0dab;
          font-weight: bold;
          text-decoration: none;
          align-self: flex-end;
          margin-top: 10px;
        }
        #showModal_kebun_tjg, #showModal_kebun_halong, #showModal_asset {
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
        #showModal_kebun_tjg::before, #showModal_kebun_halong::before, #showModal_asset::before {
          content: '';
          position: absolute;
          top: 0; left: -75%;
          width: 50%; height: 100%;
          background: linear-gradient(120deg, transparent, rgba(255,255,255,0.4), transparent);
          transform: skewX(-20deg);
          transition: left 0.5s ease;
        }
        #showModal_kebun_tjg:hover, #showModal_kebun_halong:hover, #showModal_asset:hover {
          background-color: #F7F7F7;
          color: #444F3F;
          transform: translateY(-2px);
        }
        #showModal_kebun_tjg:hover::before, #showModal_kebun_halong:hover::before, #showModal_asset:hover::before {
          left: 130%;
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
      "))
    ),
    br(),
    h1("Plantation General Info"),
    br(),
    br(),
    
    div(class = "display-card",
        # Card 1: Kebun Tanjung
        div(class = "feature-card",
            img(src = "https://lh3.googleusercontent.com/d/1C9KYxw20askwwES4oYVZo68lGzpRITsr"),
            div(class = "content",
                h3("Kebun Tanjung"),
                uiOutput("update_date_tanjung"),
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
                                          h4("Action Plan Kebun Tanjung", style = "color: #000; margin-bottom: 20px;"),
                                          reactableOutput("action_plan")
                                      )
                          )
                        )
                    ),
                    div(
                      class = "actions",
                      div(class = "ui button", id = "closeModal_kebun_tjg", "Close")
                    )
                  )
                )
            )
        ),
        
        # Card 2: Kebun Halong
        div(class = "feature-card",
            img(src = "https://lh3.googleusercontent.com/d/13g5TrYcEtDjhuTvVBlEk4g9TFOx_aOI9"),
            div(class = "content",
                h3("Kebun Halong"),
                uiOutput("update_date_halong"),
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
                          bulmaColumn(class = "column is-12",
                                      div(
                                        style = "display: flex; flex-wrap: wrap; gap: 10px; justify-content: center;",
                                        div(style = "width: calc(33.33% - 10px); min-width: 150px;", uiOutput("rumah_hlg_1")),
                                        div(style = "width: calc(33.33% - 10px); min-width: 150px;", uiOutput("rumah_hlg_2")),
                                        div(style = "width: calc(33.33% - 10px); min-width: 150px;", uiOutput("rumah_hlg_3")),
                                        div(style = "width: calc(33.33% - 10px); min-width: 150px;", uiOutput("rumah_hlg_4")),
                                        div(style = "width: calc(33.33% - 10px); min-width: 150px;", uiOutput("rumah_hlg_5"))
                                      )
                          ), br(),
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
                      div(class = "ui button", id = "closeModal_kebun_halong", "Close")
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
                uiOutput("update_date_asset"),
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
                      div(class = "ui button", id = "closeModal_asset", "Close")
                    )
                  )
                )
            )
        )
    )
  )
)

server <- function(input, output, session) {
  
  # ---- Keterangan tanggal update per card ----
  # Looks up the "Tanggal Update" value for a given card key ("tanjung",
  # "halong", "asset") from the "keterangan" sheet. Returns NULL if the key
  # isn't found or is blank, in which case the caller should render nothing.
  get_update_date <- function(card_key) {
    row <- keterangan_data[keterangan_data$Kartu == card_key, ]
    if (nrow(row) == 0) return(NULL)
    
    raw_val <- row$`Tanggal Update`[[1]]  # [[1]] safely unwraps list-column elements
    
    if (is.null(raw_val) || (length(raw_val) == 1 && is.na(raw_val))) return(NULL)
    
    # Convert whatever type comes back into a proper date string
    if (inherits(raw_val, "POSIXct") || inherits(raw_val, "Date")) {
      date_str <- format(as.Date(raw_val), "%d/%m/%Y")
    } else if (is.numeric(raw_val)) {
      # Epoch seconds (googlesheets4 sometimes returns this when the column
      # is a list-column of datetimes)
      date_str <- format(as.Date(as.POSIXct(raw_val, origin = "1970-01-01", tz = "UTC")), "%d/%m/%Y")
    } else {
      date_str <- trimws(as.character(raw_val))
    }
    
    if (nchar(date_str) == 0) return(NULL)
    date_str
  }
  
  render_update_date <- function(card_key) {
    date_str <- get_update_date(card_key)
    if (is.null(date_str)) return(NULL)
    div(class = "update-date", paste("Last Updated:", date_str))
  }
  
  output$update_date_tanjung <- renderUI({ render_update_date("tanjung") })
  output$update_date_halong  <- renderUI({ render_update_date("halong") })
  output$update_date_asset   <- renderUI({ render_update_date("asset") })
  
  observeEvent(input$showModal_kebun_tjg, {
    shinyjs::runjs("$('#myModal_kebun_tjg').modal({transition: 'scale', duration: 300}).modal('show');")
  })
  observeEvent(input$closeModal_kebun_tjg, {
    shinyjs::runjs("$('#myModal_kebun_tjg').modal('hide');")
  })
  
  observeEvent(input$showModal_kebun_halong, {
    shinyjs::runjs("$('#myModal_kebun_halong').modal({transition: 'scale', duration: 300}).modal('show');")
  })
  observeEvent(input$closeModal_kebun_halong, {
    shinyjs::runjs("$('#myModal_kebun_halong').modal('hide');")
  })
  
  observeEvent(input$showModal_asset, {
    shinyjs::runjs("$('#myModal_asset').modal({transition: 'scale', duration: 300}).modal('show');")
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
      src = "https://lh3.googleusercontent.com/d/18rmLjK9FSpo7OVyT9nUQ1lqIWLKyUFTi",
      alt = "hgu-tjg",
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$kebun_tjg_1 <- renderUI({
    tags$img(
      src = "https://lh3.googleusercontent.com/d/1IiAzdl2Vzmh-GQQEETfgWi2eUQRV_5tj", 
      alt = "emplacement_tjg_1", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$jenis_bangunan_tanjung <- renderReactable({
    
    # jenis_bangunan_tjg is already sanitized by fix_list_cols() at load time,
    # so the numeric columns here are plain vectors and sum() just works.
    data_main <- jenis_bangunan_tjg %>%
      filter(row_number() != n())
    
    total_emplasment <- sum(data_main$`Emplasment Induk`, na.rm = TRUE)
    total_afdl       <- sum(data_main$`Afdl Charlie`, na.rm = TRUE)  
    total_rumah      <- sum(data_main$`Total Rumah`, na.rm = TRUE)
    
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
      src = "https://lh3.googleusercontent.com/d/12iC4vPS312lsHKm2oo42s5fLUYrToYBs", 
      alt = "rumah_tjg_1", 
      style = "width:100%; height:100%; display:block; object-fit:cover;"
    )
  })
  
  output$rumah_tjg_2 <- renderUI({
    tags$img(
      src = "https://lh3.googleusercontent.com/d/1p-VEjH3iz6UWpmQwuakBF3an7UrP4VfB", 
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
      src = "https://lh3.googleusercontent.com/d/1eCighCvm0LuoVABdZ-fjrWpRnVtm9vh0", 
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
      src = "https://lh3.googleusercontent.com/d/124BeiwyFQ5yOC1WiwMcHTjPpJpuYPBvG", 
      alt = "rumah_hlg_1", 
      style = "width:100%; height:180px; display:block; object-fit:contain; background: #f0f0f0; border-radius: 8px;"
    )
  })
  
  output$rumah_hlg_2 <- renderUI({
    tags$img(
      src = "https://lh3.googleusercontent.com/d/19NLDI7YgQTaTJSbb_EJtbC3pbQHf2UUu", 
      alt = "rumah_hlg_2", 
      style = "width:100%; height:180px; display:block; object-fit:contain; background: #f0f0f0; border-radius: 8px;"
    )
  })
  
  output$rumah_hlg_3 <- renderUI({
    tags$img(
      src = "https://lh3.googleusercontent.com/d/1sS0UFHGhPZM7y1DTlanR0u5P41tD_nB6", 
      alt = "rumah_hlg_3", 
      style = "width:100%; height:180px; display:block; object-fit:contain; background: #f0f0f0; border-radius: 8px;"
    )
  })
  
  output$rumah_hlg_4 <- renderUI({
    tags$img(
      src = "https://lh3.googleusercontent.com/d/1vADSQ6Xh10H2llgMw872LX36toW22Lvd", 
      alt = "rumah_hlg_4", 
      style = "width:100%; height:180px; display:block; object-fit:contain; background: #f0f0f0; border-radius: 8px;"
    )
  })
  
  output$rumah_hlg_5 <- renderUI({
    tags$img(
      src = "https://lh3.googleusercontent.com/d/1kjn2G6wx4qCGys_nD5-PwuUIJB96ttgx", 
      alt = "rumah_hlg_5", 
      style = "width:100%; height:180px; display:block; object-fit:contain; background: #f0f0f0; border-radius: 8px;"
    )
  })
  
  output$rumah_halong <- renderReactable({
    reactable(
      jenis_bangunan_hlg,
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
