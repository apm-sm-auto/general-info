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

# ---- Data ------------------------------------------------------------------

SHEET_URL <- "https://docs.google.com/spreadsheets/d/1YTP3XM-D7xeP6oSaoFNU5N-4pwObsi3pI87gDPNQxXI/edit?usp=sharing"

project_category_data <- read_sheet(SHEET_URL, sheet = "Kategorisasi_Project")
area_detail_data      <- read_sheet(SHEET_URL, sheet = "Detail Petak")
summary_resources_data <- read_sheet(SHEET_URL, sheet = "Summary Resources")
detail_vendor_data    <- read_sheet(SHEET_URL, sheet = "Detail Vendor")

# ---- Area Detail: pre-compute totals + category list ------------------------
# TOTAL row must land at the end of each "Kategori Rehab DAS" group. Rows are
# sorted by that column first so they're contiguous, then grouped/summed by
# it (not Blok) so the TOTAL always lands at the bottom of its own category
# instead of mid-group. Done at top-level (not inside server) since the
# resulting category list is also needed to build the UI's filter dropdown.
GROUP_COL <- "Kategori Rehab DAS"

area_num_cols <- c("Luas RKP (Ha)", "Area Terkendala (Ha)", "Luas Efektif (Ha)", "Sisa Belum Serah Terima")

area_detail_data <- area_detail_data %>%
  mutate(across(all_of(area_num_cols), ~ as.numeric(as.character(.))))

if (!GROUP_COL %in% names(area_detail_data)) {
  warning(sprintf(
    "Column '%s' not found in Detail Petak sheet (columns present: %s). Falling back to grouping by 'Blok'.",
    GROUP_COL, paste(names(area_detail_data), collapse = ", ")
  ))
  GROUP_COL <- "Blok"
}

area_with_totals <- area_detail_data %>%
  arrange(.data[[GROUP_COL]]) %>%
  group_by(.data[[GROUP_COL]]) %>%
  group_modify(~ {
    dat <- .x
    total_row <- as_tibble(lapply(dat, function(col) if (is.numeric(col)) sum(col, na.rm = TRUE) else NA))
    total_row[[GROUP_COL]] <- unique(dat[[GROUP_COL]])
    if (GROUP_COL != "Blok") total_row$Blok <- "TOTAL"
    total_row$is_total <- TRUE
    bind_rows(dat %>% mutate(is_total = FALSE), total_row)
  }) %>%
  ungroup()

kategori_choices <- sort(unique(area_with_totals[[GROUP_COL]]))

# Modal IDs used throughout the UI and to wire up show/hide observers.
MODAL_IDS <- c("project_category", "area_detail", "summary_resources", "detail_vendor")


# ---- Shared reactable styling -----------------------------------------------

# Standard theme reused by every table in the app.
app_theme <- reactableTheme(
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

# Default per-cell style: white background, black text, centered.
default_cell_def <- colDef(
  align = "center",
  style = list(background = "white", color = "black")
)

# Wraps a plain reactable() call with the shared theme/defaults, so each
# card's server block only needs to specify what's actually different
# about that table (columns, grouping, row styling, etc.).
make_table <- function(data, ..., bordered = FALSE, pagination = FALSE, searchable = TRUE) {
  reactable(
    data,
    striped = FALSE,
    bordered = bordered,
    searchable = searchable,
    highlight = TRUE,
    pagination = pagination,
    defaultColDef = default_cell_def,
    theme = app_theme,
    ...
  )
}

# Style helper for "Summary Resources": category rows (from main_categories)
# are bolded with a light background + bottom border; detail rows are plain
# (with a left indent on the Item column). Avoids repeating this function
# body once per column.
category_row_style <- function(is_category_vec, indent_first_col = FALSE) {
  function(value, index) {
    if (isTRUE(is_category_vec[index])) {
      list(
        color = "black",
        fontWeight = "bold",
        backgroundColor = "#f8f9fa",
        borderBottom = "1px solid #dee2e6"
      )
    } else if (indent_first_col) {
      list(color = "black", paddingLeft = "20px", fontWeight = "normal")
    } else {
      list(color = "black", fontWeight = "normal")
    }
  }
}


# ---- UI ----------------------------------------------------------------------

# One "feature card" (image + title + modal trigger) so each of the four
# cards below is a single declarative call instead of ~25 lines of
# hand-nested divs each.
feature_card <- function(modal_id, title, img_src, modal_content) {
  div(class = "feature-card",
      img(src = img_src),
      div(class = "content",
          h3(title),
          semanticPage(
            title = modal_id,
            shinyjs::useShinyjs(),
            bulmaActionButton(paste0("showModal_", modal_id), tags$b("More Information"), wrap = FALSE),
            div(
              class = "ui modal",
              id = paste0("myModal_", modal_id),
              style = "min-width: 80%; margin-left: auto !important; margin-right: auto !important; top: 10% !important;",
              div(class = "header", title),
              div(class = "content", br(), modal_content),
              div(
                class = "actions",
                div(class = "ui button", id = paste0("closeModal_", modal_id), "Close", style = "float: right;")
              )
            )
          )
      )
  )
}

# A single full-width reactable inside the white "box" wrapper used in every modal.
table_box <- function(output_id) {
  bulmaColumns(
    bulmaColumn(class = "column is-12", div(class = "box", reactableOutput(output_id)))
  )
}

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
        h1 { font-weight: bold; font-size: 2.5em; }
        p  { color: black; }
        h3 { color: black; }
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
        .column.is-8 { flex: 0 0 66%; max-width: 66%; }
        .column.is-4 { flex: 0 0 34%; max-width: 34%; }
        .horizontal { display: flex; }
        .reactable { background-color: white !important; }
        /* Safety net: reactable body cells always render black text,
           regardless of whether a colDef's style() function remembered to
           set `color` explicitly. Without this, cells that omit `color`
           silently inherit body's near-white (#F7F7F7) text color and
           become nearly invisible on the white table background. Scoped
           to .rt-td (body cells) only, so header text stays white. */
        .reactable .rt-td { color: black !important; }
        /* Fix Shiny selectInput/textInput text rendering white-on-white
           (inherited from body's white color) inside the Area Detail
           filter bar. Wildcard + higher specificity to beat Shiny's
           bundled Selectize theme CSS, which otherwise wins the cascade
           tie against a plain .option rule. */
        .selectize-control.single .selectize-input,
        .selectize-control.single .selectize-input input,
        .selectize-dropdown.single,
        .selectize-dropdown.single .selectize-dropdown-content,
        select, .form-control {
          color: black !important;
          background-color: white !important;
        }
        .selectize-dropdown.single .selectize-dropdown-content .option,
        .selectize-dropdown.single .selectize-dropdown-content .option * {
          color: black !important;
          background-color: white !important;
        }
        .selectize-dropdown.single .selectize-dropdown-content .option.active {
          background-color: #f0f0f0 !important;
        }
        .selectize-control.single .selectize-input .item,
        .selectize-control.single .selectize-input .item * {
          color: black !important;
        }
      "))
    ),
    br(),
    h1("Discover More Activities"),
    br(),
    br(),
    
    div(class = "display-card",
        feature_card(
          "project_category", "Project Category",
          "https://cdn.antaranews.com/cache/1200x800/2024/01/22/Foto-DAS-Adaro.jpeg",
          table_box("project_category_section1")
        ),
        feature_card(
          "area_detail", "Area Detail",
          "https://www.technogis.co.id/wp-content/uploads/2024/06/Aplikasi-Peta-Kawasan-Hutan-Memanfaatkan-Teknologi-untuk-Pengelolaan-Hutan.webp",
          bulmaColumns(
            bulmaColumn(class = "column is-12",
                        div(class = "box",
                            div(class = "horizontal",
                                style = "gap: 10px; justify-content: flex-end; margin-bottom: 12px; flex-wrap: wrap;",
                                textInput(
                                  "area_search", label = NULL,
                                  placeholder = "Search...", width = "220px"
                                )
                            ),
                            reactableOutput("area_detail_main")
                        )
            )
          )
        ),
        feature_card(
          "summary_resources", "Summary Resources",
          "https://akcdn.detik.net.id/visual/2015/05/28/dac4cddc-4bc0-433a-9a50-e41ff01c133a_169.jpg?w=1200",
          table_box("summary_resources_section")
        ),
        feature_card(
          "detail_vendor", "Detail Vendor",
          "https://assetd.kompas.id/rcs7pX7CGTp5SUfEzPkhAh236XI=/fit-in/1024x855/filters:format(webp):quality(80)/https://asset.kgnewsroom.com/photo/pre/2020/11/08/4ecb30c2-2163-49fc-b16d-755c680be144_JPG.jpg",
          table_box("detail_vendor")
        )
    )
  )
)


# ---- Server ------------------------------------------------------------------

server <- function(input, output, session) {
  
  # Wire up show/hide for every modal in one loop instead of 4 repeated pairs.
  lapply(MODAL_IDS, function(id) {
    observeEvent(input[[paste0("showModal_", id)]], {
      shinyjs::runjs(sprintf("$('#myModal_%s').modal('show');", id))
    })
    observeEvent(input[[paste0("closeModal_", id)]], {
      shinyjs::runjs(sprintf("$('#myModal_%s').modal('hide');", id))
    })
  })
  
  # ---- Card 1: Project Category ----
  # Kategorisasi_Project sheet: Kategori | Wilayah | Lokasi DAS | Pemangku |
  # Jumlah Blok | Luas Total (Ha). Each row is already one Kategori, so this
  # is a plain table -- no grouping/aggregation needed.
  output$project_category_section1 <- renderReactable({
    make_table(
      project_category_data,
      bordered = TRUE,
      columns = list(
        Kategori = colDef(align = "left", style = list(fontWeight = "bold", background = "white", color = "black")),
        Wilayah = colDef(align = "center"),
        `Lokasi DAS` = colDef(align = "left"),
        Pemangku = colDef(align = "left"),
        `Jumlah Blok` = colDef(align = "center"),
        `Luas Total (Ha)` = colDef(align = "center", format = colFormat(digits = 2))
      )
    )
  })
  
  # ---- Card 2: Area Detail ----
  # Kategori dropdown + free-text search live outside the table (in the UI,
  # above reactableOutput) instead of reactable's built-in per-column filter
  # row / search box, so both controls sit inline together. This reactive
  # applies both to the pre-computed area_with_totals (see top-level data
  # prep) and feeds the filtered result straight into the table.
  area_filtered <- reactive({
    dat <- area_with_totals
    
    if (!is.null(input$area_kategori_filter) && nzchar(input$area_kategori_filter)) {
      dat <- dat[dat[[GROUP_COL]] == input$area_kategori_filter, , drop = FALSE]
    }
    
    if (!is.null(input$area_search) && nzchar(trimws(input$area_search))) {
      term <- trimws(input$area_search)
      match_rows <- apply(dat, 1, function(row) any(grepl(term, row, ignore.case = TRUE)))
      dat <- dat[match_rows, , drop = FALSE]
    }
    
    dat
  })
  
  output$area_detail_main <- renderReactable({
    dat <- area_filtered()
    
    make_table(
      dat,
      pagination = TRUE,
      searchable = FALSE,
      rowStyle = function(index) {
        if (isTRUE(dat$is_total[index])) {
          list(
            color = "black",
            backgroundColor = "#f8f9fa",
            borderTop = "1px solid #dee2e6",
            borderBottom = "1px solid #dee2e6",
            fontWeight = "bold"
          )
        } else {
          list()
        }
      },
      columns = list(
        `Luas RKP (Ha)` = colDef(format = colFormat(digits = 2)),
        `Area Terkendala (Ha)` = colDef(format = colFormat(digits = 2)),
        `Luas Efektif (Ha)` = colDef(format = colFormat(digits = 2)),
        `Sisa Belum Serah Terima` = colDef(format = colFormat(digits = 2)),
        User = colDef(show = FALSE),
        is_total = colDef(show = FALSE)
      )
    )
  })
  
  # ---- Card 3: Summary Resources ----
  main_categories <- c("Sewa Rumah", "Tenaga Kerja", "Mobil", "Vendor Pelaksanaan Rehab DAS")
  
  summary_resources_data <- summary_resources_data %>%
    mutate(is_category = Item %in% main_categories)
  
  cat_style <- category_row_style(summary_resources_data$is_category)
  item_style <- category_row_style(summary_resources_data$is_category, indent_first_col = TRUE)
  
  output$summary_resources_section <- renderReactable({
    make_table(
      summary_resources_data,
      columns = list(
        is_category = colDef(show = FALSE),
        Item = colDef(align = "left", style = item_style),
        `Kalsel (AI)` = colDef(style = cat_style),
        `Kalteng (MC)` = colDef(style = cat_style),
        `Menoreh (AI)` = colDef(style = cat_style),
        `Jabar (AI)` = colDef(style = cat_style),
        Keterangan = colDef(align = "left", style = cat_style)
      )
    )
  })
  
  # ---- Card 4: Detail Vendor ----
  output$detail_vendor <- renderReactable({
    make_table(detail_vendor_data, pagination = TRUE)
  })
  
}

shinyApp(ui, server)
