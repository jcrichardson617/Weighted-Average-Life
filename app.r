library(shiny)
library(dplyr)
library(tidyr)
library(tidyverse)

wal <- read_rds("outputs/wal.Rds")

all_years <- 2014:2024
year_cols <- as.character(sort(all_years, decreasing = TRUE))



ui <- fluidPage(
  titlePanel("WAL Explorer"),
  uiOutput("main_tabs_ui")
)

server <- function(input, output, session) {
  output$main_tabs_ui <- renderUI({
    mrt_tabs <- lapply(sort(unique(wal$MortgageRateType)), function(mrt) {
      mrt_data <- wal %>% filter(MortgageRateType == mrt)
      asset_tabs <- lapply(sort(unique(mrt_data$AssetSubClass)), function(asc) {
        asc_data <- mrt_data %>% filter(AssetSubClass == asc)
        arm_tabs <- lapply(sort(unique(asc_data$MortgageArmType)), function(mat) {
          mat_data <- asc_data %>% filter(MortgageArmType == mat)
          term_tabs <- lapply(sort(unique(mat_data$LOAN_TERM)), function(term) {
            tab_id <- paste0("table_", mrt, "_", asc, "_", mat, "_", term)
            count_id <- paste0("count_", mrt, "_", asc, "_", mat, "_", term)
            tabPanel(
              title = paste("Term:", term),
              uiOutput(tab_id),
              uiOutput(count_id)
            )
          })
          tabPanel(
            title = paste("ARM Type:", mat),
            tabsetPanel(!!!term_tabs)
          )
        })
        tabPanel(
          title = paste("Asset:", asc),
          tabsetPanel(!!!arm_tabs)
        )
      })
      tabPanel(
        title = paste("Rate Type:", mrt),
        tabsetPanel(!!!asset_tabs)
      )
    })
    do.call(tabsetPanel, mrt_tabs)
  })
  
  observe({
    for (mrt in unique(wal$MortgageRateType)) {
      mrt_data <- wal %>% filter(MortgageRateType == mrt)
      for (asc in unique(mrt_data$AssetSubClass)) {
        asc_data <- mrt_data %>% filter(AssetSubClass == asc)
        for (mat in unique(asc_data$MortgageArmType)) {
          mat_data <- asc_data %>% filter(MortgageArmType == mat)
          for (term in unique(mat_data$LOAN_TERM)) {
            local({
              mrt_local <- mrt
              asc_local <- asc
              mat_local <- mat
              term_local <- term
              tab_id <- paste0("table_", mrt_local, "_", asc_local, "_", mat_local, "_", term_local)
              count_id <- paste0("count_", mrt_local, "_", asc_local, "_", mat_local, "_", term_local)
              
              term_data <- wal %>%
                filter(MortgageRateType == mrt_local,
                       AssetSubClass == asc_local,
                       MortgageArmType == mat_local,
                       LOAN_TERM == term_local)
              
              if (nrow(term_data) == 0) return(NULL)
              
              # WAL_mr Table
              wal_pivot <- term_data %>%
                select(coupon, VintageYear, WAL_mr) %>%
                pivot_wider(names_from = VintageYear, values_from = WAL_mr)
              
              bal_pivot <- term_data %>%
                select(coupon, VintageYear, Init_Bal) %>%
                pivot_wider(names_from = VintageYear, values_from = Init_Bal)
              
              for (col in year_cols) {
                if (!(col %in% names(wal_pivot))) wal_pivot[[col]] <- NA
                if (!(col %in% names(bal_pivot))) bal_pivot[[col]] <- NA
              }
              
              wal_pivot <- wal_pivot[, c("coupon", year_cols)]
              bal_pivot <- bal_pivot[, c("coupon", year_cols)]
              
              wal_pivot$WeightedAvg <- round(
                rowSums(wal_pivot[year_cols] * bal_pivot[year_cols], na.rm = TRUE) /
                  rowSums(bal_pivot[year_cols], na.rm = TRUE), 2
              )
              
              wal_pivot <- wal_pivot[order(wal_pivot$coupon), ]
              bal_pivot <- bal_pivot[order(bal_pivot$coupon), ]
              
              output[[tab_id]] <- renderUI({
                html <- "<h4>WAL_mr Table</h4><div class='table-wrapper'><table class='table table-bordered wal-table'>"
                html <- paste0(html, "<thead><tr><th>coupon</th>",
                               paste0("<th>", year_cols, "</th>", collapse = ""),
                               "<th>Weighted Avg</th></tr></thead><tbody>")
                for (i in seq_len(nrow(wal_pivot))) {
                  html <- paste0(html, "<tr><td>", wal_pivot$coupon[i], "</td>")
                  for (col in year_cols) {
                    val <- wal_pivot[[col]][i]
                    bal <- bal_pivot[[col]][i]
                    style <- if (!is.na(bal) && bal == 0) " style='background-color:#fce5cd'" else ""
                    cell <- ifelse(is.na(val), "", format(round(val, 2), nsmall = 2))
                    html <- paste0(html, "<td", style, ">", cell, "</td>")
                  }
                  avg <- wal_pivot$WeightedAvg[i]
                  html <- paste0(html, "<td><b>", format(avg, nsmall = 2), "</b></td></tr>")
                }
                html <- paste0(html, "</tbody></table></div>")
                HTML(html)
              })
              
              # Loan Count Table
              count_data <- term_data %>%
                mutate(count_display = paste0(`Initial Loan Count`, " ⇒ ", `Current Loan Count`)) %>%
                select(coupon, VintageYear, count_display) %>%
                pivot_wider(names_from = VintageYear, values_from = count_display)
              
              initial_counts <- term_data %>%
                select(coupon, VintageYear, `Initial Loan Count`) %>%
                pivot_wider(names_from = VintageYear, values_from = `Initial Loan Count`)
              
              current_counts <- term_data %>%
                select(coupon, VintageYear, `Current Loan Count`) %>%
                pivot_wider(names_from = VintageYear, values_from = `Current Loan Count`)
              
              for (col in year_cols) {
                if (!(col %in% names(count_data))) count_data[[col]] <- NA
                if (!(col %in% names(initial_counts))) initial_counts[[col]] <- NA
                if (!(col %in% names(current_counts))) current_counts[[col]] <- NA
              }
              
              count_data <- count_data[, c("coupon", year_cols)]
              initial_counts <- initial_counts[, c("coupon", year_cols)]
              current_counts <- current_counts[, c("coupon", year_cols)]
              
              total_initial <- rowSums(initial_counts[, year_cols], na.rm = TRUE)
              total_current <- rowSums(current_counts[, year_cols], na.rm = TRUE)
              count_data$Total <- paste0(round(total_initial), " ⇒ ", round(total_current))
              
              count_data <- count_data[order(count_data$coupon), ]
              initial_counts <- initial_counts[order(initial_counts$coupon), ]
              current_counts <- current_counts[order(current_counts$coupon), ]
              
              output[[count_id]] <- renderUI({
                html <- "<h4>Loan Count Table</h4><div class='table-wrapper'><table class='table table-bordered count-table'>"
                html <- paste0(html, "<thead><tr><th>coupon</th>",
                               paste0("<th>", year_cols, "</th>", collapse = ""),
                               "<th>Total</th></tr></thead><tbody>")
                for (i in seq_len(nrow(count_data))) {
                  html <- paste0(html, "<tr><td>", count_data$coupon[i], "</td>")
                  for (col in year_cols) {
                    val <- count_data[[col]][i]
                    cell <- ifelse(is.na(val), "", val)
                    html <- paste0(html, "<td>", cell, "</td>")
                  }
                  html <- paste0(html, "<td><b>", count_data$Total[i], "</b></td></tr>")
                }
                html <- paste0(html, "</tbody></table></div>")
                HTML(html)
              })
            })
          }
        }
      }
    }
  })
}

shinyApp(ui = ui, server = server)
