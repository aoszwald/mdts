# app.R

library(shiny)
library(DT)
library(ggplot2)
library(data.table)
library(dplyr)

ui <- fluidPage(
  tags$h3("VCF annotator / viewer - FOR CONCEPT DEMONSTRATION ONLY"),
  fileInput(
    inputId = "vcf",
    label = "Upload a .vcf file",
    accept = c(".vcf", ".vcf.gz")
  ),
  uiOutput("status"),
  br(),
  plotOutput("vaf_plot", height = "350px"),
  br(),
  DTOutput("tbl")
)

server <- function(input, output, session) {
  
  annotated_dt <- eventReactive(input$vcf, {
    req(input$vcf)
    
    showModal(
      modalDialog(
        title = "Processing",
        "Annotating variants and loading results…",
        tags$div(style = "margin-top: 12px;", tags$em("Please wait.")),
        footer = NULL,
        easyClose = FALSE
      )
    )
    on.exit(removeModal(), add = TRUE)
    
    in_path  <- input$vcf$datapath
    out_path <- paste0(in_path, ".variant.tsv")
    
    annotate_variants(in_path)
    
    if (!file.exists(out_path)) {
      stop("Expected output file not found: ", out_path)
    }
    
    dt <- data.table::fread(out_path, sep = "\t", skip = "uid\tchrom")
    
    required <- c("hugo", "cchange", "achange", "so", "vcfinfo.af", "chrom")
    missing <- setdiff(required, names(dt))
    if (length(missing) > 0) {
      stop("Missing columns: ", paste(missing, collapse = ", "))
    }
    
    dt
  })
  
  output$status <- renderUI({
    if (is.null(input$vcf)) return(NULL)
    tags$p(tags$b("Uploaded: "), input$vcf$name)
  })
  
  # -------------------------
  # 📊 Plot
  # -------------------------
  output$vaf_plot <- renderPlot({
    variants <- annotated_dt()
    
    variants %>%
      ggplot(aes(x = chrom, y = vcfinfo.af)) +
      geom_jitter(alpha = 0.33) +
      scale_y_continuous(breaks = c(0, 0.25, 0.33, 0.5, 0.66, 0.75, 1)) +
      theme_bw() +
      labs(
        x = "Chromosome",
        y = "Variant Allele Frequency"
      )
  })
  
  # -------------------------
  # 📋 Table
  # -------------------------
  output$tbl <- renderDT({
    dt <- annotated_dt()
    
    keep <- c("hugo", "cchange", "achange", "so", "vcfinfo.af")
    dt_table <- dt[, ..keep]
    
    so_vals <- sort(unique(dt_table$so))
    so_cols <- grDevices::hcl.colors(length(so_vals), palette = "Set 2")
    
    datatable(
      dt_table,
      filter = "top",
      rownames = FALSE,
      options = list(pageLength = 25, scrollX = TRUE)
    ) |>
      formatRound(columns = "vcfinfo.af", digits = 4) |>
      formatStyle(
        "so",
        backgroundColor = styleEqual(so_vals, so_cols)
      )
  })
  
}

shinyApp(ui, server)