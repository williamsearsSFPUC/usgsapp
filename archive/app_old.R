library(shiny)
library(showtext)
font_add_google("Fira Sans", "fira")
showtext_auto()
library(dataRetrieval)
library(dplyr)
library(ggplot2)
library(gridExtra)
library(cowplot)
library(purrr)
library(future.apply)
plan(multisession)

fetch_usgs_data <- function(siteNo, pCode, date.start, date.end, tz = "America/Los_Angeles", rename_col = NULL) {
  tryCatch({
    df <- readNWISuv(siteNo, pCode, date.start, date.end, tz = tz)
    if (nrow(df) == 0) stop("No data returned")
    df <- renameNWISColumns(df)
    if (!is.null(rename_col) && length(df) >= 4) {
      names(df)[4] <- rename_col
    }
    return(df)
  }, error = function(e) {
    message(sprintf("Error loading site %s (pCode: %s): %s", siteNo, pCode, e$message))
    return(NULL)
  })
}

calc_diff_flow <- function(df1, df2, join_col = "dateTime") {
  if (is.null(df1) || is.null(df2)) return(NULL)
  tryCatch({
    joined <- inner_join(df1, df2, by = join_col)
    joined$diff_flow <- joined[["Flow_Inst.y"]] - joined[["Flow_Inst.x"]]
    return(joined)
  }, error = function(e) {
    message("Error in calc_diff_flow: ", e$message)
    return(NULL)
  })
}

plot_line <- function(df, xvar, yvar, title, ylab, color = "blue", hline = NULL) {
  if (is.null(df) || !all(c(xvar, yvar) %in% names(df))) return(NULL)
  xvar_sym <- rlang::sym(xvar)
  yvar_sym <- rlang::sym(yvar)
  p <- ggplot(df, aes(x = !!xvar_sym, y = !!yvar_sym)) +
    geom_line(color = color) +
    xlab("Date") + ylab(ylab) + ggtitle(title) + theme_minimal(base_size = 20, base_family = "fira") + theme(plot.title = element_text(face = "bold", hjust = 0.5), axis.title = element_text(face = "bold"), panel.grid.major = element_line(color = "#DDDDDD"), panel.grid.minor = element_blank())
  if (!is.null(hline)) {
    p <- p + geom_hline(yintercept = hline, linetype = "dashed", color = "red")
  }
  return(p)
}

ui <- fluidPage(
  titlePanel("USGS Tuolumne River Stream Gage Summary Plots"),
  sidebarLayout(
    sidebarPanel(
      dateRangeInput("dates", "Select Date Range:", start = Sys.Date() - 5, end = Sys.Date()),
      checkboxGroupInput("plots", "Select Plots to Display:", choices = NULL),
      actionButton("run", "Generate Plots"),
      br(),
      downloadButton("download", "Download PDF")
    ),
    mainPanel(
      plotOutput("gagePlots", height = "1200px")
    )
  )
)

server <- function(input, output, session) {
  sites <- list(
    ABVHH      = list(siteNo = "11274790", pCode = "00060"),
    HHRES      = list(siteNo = "11275500", pCode = "00054", rename_col = "ResElev"),
    BLWHH      = list(siteNo = "11276500", pCode = "00060"),
    ABVEI      = list(siteNo = "11276600", pCode = "00060"),
    ABVEItemp  = list(siteNo = "11276600", pCode = "00010"),
    BLWEI      = list(siteNo = "11276900", pCode = "00060"),
    CBLWVD     = list(siteNo = "11277300", pCode = "00060"),
    ELEANORCK  = list(siteNo = "11278000", pCode = "00060"),
    CCNREI     = list(siteNo = "11278300", pCode = "00060"),
    CCBLWHPH   = list(siteNo = "11278400", pCode = "00060"),
    LG         = list(siteNo = "11289650", pCode = "00060"),
    MOD        = list(siteNo = "11290000", pCode = "00060"),
    ELRES      = list(siteNo = "11277500", pCode = "00054", rename_col = "ResElev"),
    CHERRYRES  = list(siteNo = "11277200", pCode = "00054", rename_col = "ResElev"),
    DONPEDRO   = list(siteNo = "11287500", pCode = "62614", rename_col = "ResElev")
  )
  
  site_labels <- c(
    ABVHH = "Above Hetch Hetchy",
    HHRES = "Hetch Hetchy Reservoir",
    BLWHH = "Below Hetch Hetchy",
    ABVEI = "Above Early Intake",
    ABVEItemp = "Temperature Above Early Intake",
    BLWEI = "Below Early Intake",
    CBLWVD = "Cherry Cr Below Valley Dam",
    ELEANORCK = "Eleanor Creek",
    CCNREI = "Cherry Cr Above HPH",
    CCBLWHPH = "Cherry Cr Below HPH",
    LG = "La Grange",
    MOD = "Modesto",
    ELRES = "Lake Eleanor Storage",
    CHERRYRES = "Cherry Lake Storage",
    DONPEDRO = "Don Pedro Reservoir",
    EI = "Accretion OSH to EI",
    KPH = "KPH Spill",
    HPH = "HPH Spill",
    BLWCHERRY = "Below Cherry Confluence",
    LTR = "Accretion La Grange to Modesto"
  )
  updateCheckboxGroupInput(session, "plots", choices = setNames(names(site_labels), site_labels), selected = names(site_labels))
  
  all_data <- reactiveVal(NULL)
  plot_list <- reactiveVal(NULL)
  
  observeEvent(input$run, {
    start_date <- input$dates[1]
    end_date <- input$dates[2]
    
    withProgress(message = "Loading USGS data...", value = 0, {
      site_data <- lapply(seq_along(sites), function(i) {
        meta <- sites[[i]]
        incProgress(1 / length(sites))
        fetch_usgs_data(meta$siteNo, meta$pCode, start_date, end_date, tz = "America/Los_Angeles", rename_col = meta$rename_col)
      })
    })
    names(site_data) <- names(sites)
    all_data(site_data)
    
    EIaccretion <- calc_diff_flow(site_data$BLWHH, site_data$ABVEI)
    KPHspill    <- calc_diff_flow(site_data$ABVEI, site_data$BLWEI)
    HPHspill    <- calc_diff_flow(site_data$CCNREI, site_data$CCBLWHPH)
    BlwCherry   <- if (!is.null(site_data$CCBLWHPH) && !is.null(site_data$BLWEI)) {
      inner_join(site_data$CCBLWHPH, site_data$BLWEI, by = "dateTime") %>% mutate(diff_flow = Flow_Inst.x + Flow_Inst.y)
    } else NULL
    LTRaccretion <- calc_diff_flow(site_data$LG, site_data$MOD)
    
    plot_config <- list(
      ABVHH      = list(site_data$ABVHH,      "dateTime", "Flow_Inst",   "Above Hetch Hetchy",            "cfs"),
      HHRES      = list(site_data$HHRES,      "dateTime", "ResElev",     "Hetch Hetchy Reservoir",        "StorageAF", "gray", 360000),
      BLWHH      = list(site_data$BLWHH,      "dateTime", "Flow_Inst",   "Below Hetch Hetchy",             "cfs"),
      EI         = list(EIaccretion,          "dateTime", "diff_flow",   "Accretion OSH to EI",            "cfs", "orange"),
      ABVEI      = list(site_data$ABVEI,      "dateTime", "Flow_Inst",   "Above Early Intake",             "cfs"),
      ABVEItemp  = list(site_data$ABVEItemp,  "dateTime", "Wtemp_Inst",  "Temp Above Early Intake",        "°C", "red"),
      KPH        = list(KPHspill,             "dateTime", "diff_flow",   "KPH Spill",                      "cfs", "orange"),
      BLWEI      = list(site_data$BLWEI,      "dateTime", "Flow_Inst",   "Below Early Intake",             "cfs"),
      CHERRYRES  = list(site_data$CHERRYRES,  "dateTime", "ResElev",     "Cherry Lake Storage",            "StorageAF", "gray"),
      CBLWVD     = list(site_data$CBLWVD,     "dateTime", "Flow_Inst",   "Cherry Creek below Valley Dam",  "cfs"),
      ELRES      = list(site_data$ELRES,      "dateTime", "ResElev",     "Lake Eleanor Storage",           "StorageAF", "gray"),
      ELEANORCK  = list(site_data$ELEANORCK,  "dateTime", "Flow_Inst",   "Eleanor Creek",                  "cfs"),
      CCNREI     = list(site_data$CCNREI,     "dateTime", "Flow_Inst",   "Cherry Cr above HPH",            "cfs"),
      HPH        = list(HPHspill,             "dateTime", "diff_flow",   "HPH Spill",                      "cfs", "orange"),
      CCBLWHPH   = list(site_data$CCBLWHPH,   "dateTime", "Flow_Inst",   "Cherry Cr below HPH",            "cfs"),
      BLWCHERRY  = list(BlwCherry,            "dateTime", "diff_flow",   "Below Cherry Confluence",        "cfs", "orange"),
      LG         = list(site_data$LG,         "dateTime", "Flow_Inst",   "La Grange",                      "cfs"),
      MOD        = list(site_data$MOD,        "dateTime", "Flow_Inst",   "Modesto",                        "cfs"),
      LTR        = list(LTRaccretion,         "dateTime", "diff_flow",   "Accretion La Grange to Modesto", "cfs", "orange"),
      DONPEDRO   = list(site_data$DONPEDRO,   "dateTime", "ResElev",     "Don Pedro Reservoir",            "Reservoir Elevation", "gray", 830)
    )
    
    selected <- input$plots
    filtered_config <- plot_config[names(plot_config) %in% selected]
    plot_objs <- purrr::map(filtered_config, ~ do.call(plot_line, .x))
    plot_list(Filter(Negate(is.null), plot_objs))
    
    output$gagePlots <- renderPlot({
      valid_plots <- Filter(Negate(is.null), plot_list())
      cowplot::plot_grid(plotlist = valid_plots, ncol = 3)
    })
    
    output$download <- downloadHandler(
      filename = function() paste0("usgs_summary_", Sys.Date(), ".pdf"),
      content = function(file) {
        pdf(file, width = 11, height = 8.5)
        cowplot::plot_grid(plotlist = plot_list(), ncol = 3)
        dev.off()
      }
    )
  })
}

shinyApp(ui, server)
