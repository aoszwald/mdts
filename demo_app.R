# app.R
# Minimal Shiny demo:
# - upload .vcf
# - show a blocking modal while annotate_variants() runs + TSV is loaded
# - read "<input_file>.variant.tsv"
# - DT with column filters
# - color "so" cells by "so" value

library(shiny)
library(DT)

ui <- shiny::fluidPage(
  shiny::tags$h3("VCF annotator / viewer (CONCEPT DEMO, NOT A DIAGNOSTIC TOOL!)"),
  shiny::fileInput(
    inputId = "vcf",
    label = "Upload a .vcf file",
    accept = c(".vcf", ".vcf.gz")
  ),
  shiny::uiOutput("status"),
  DT::DTOutput("tbl")
)

server <- function(input, output, session) {
  
  annotated_dt <- shiny::eventReactive(input$vcf, {
    req(input$vcf)
    
    # Blocking modal while we work
    shiny::showModal(
      shiny::modalDialog(
        title = "Processing",
        "Annotating variants and loading results…",
        shiny::tags$div(style = "margin-top: 12px;", shiny::tags$em("Please wait.")),
        footer = NULL,
        easyClose = FALSE
      )
    )
    on.exit(shiny::removeModal(), add = TRUE)
    
    in_path  <- input$vcf$datapath
    out_path <- paste0(in_path, ".variant.tsv")
    
    # Run your annotation step (expected to write: paste0(input_file, ".variant.tsv"))
    annotate_variants(in_path)
    
    if (!base::file.exists(out_path)) {
      base::stop("Expected output file not found: ", out_path)
    }
    
    dt <- data.table::fread(out_path, sep = "\t", skip = "uid\tchrom")
    
    
    keep <- c("hugo", "cchange", "achange", "so", "clinvar.sig", "vcfinfo.af")
    missing <- base::setdiff(keep, base::names(dt))
    if (base::length(missing) > 0) {
      base::stop("Missing expected columns in output TSV: ", base::paste(missing, collapse = ", "))
    }
    
    dt <- dt[, ..keep]
    
    # Stable value->color mapping for "so"
    so_vals <- base::sort(base::unique(dt$so))
    so_cols <- grDevices::hcl.colors(base::length(so_vals), palette = "Set 2")
    attr(dt, "so_vals") <- so_vals
    attr(dt, "so_cols") <- so_cols
    
    dt
  })
  
  output$status <- shiny::renderUI({
    if (is.null(input$vcf)) return(NULL)
    shiny::tags$p(shiny::tags$b("Uploaded: "), input$vcf$name)
  })
  
  output$tbl <- DT::renderDT({
    dt <- annotated_dt()
    
    so_vals <- attr(dt, "so_vals")
    so_cols <- attr(dt, "so_cols")
    
    DT::datatable(
      dt,
      filter = "top",
      rownames = FALSE,
      options = list(pageLength = 25, scrollX = TRUE)
    ) |>
      DT::formatRound(columns = "vcfinfo.af", digits = 4) |>
      DT::formatStyle(
        "so",
        backgroundColor = DT::styleEqual(so_vals, so_cols)
      )
  })
  
  
}

shiny::shinyApp(ui, server)