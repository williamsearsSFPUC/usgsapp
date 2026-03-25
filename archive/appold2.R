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
library(stringr)  # ✅ Required for title wrapping

showtext_auto()
showtext_opts(dpi = 96)  # Match browser DPI rendering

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

flow_temp_weighted <- function(flow1, temp1, flow2, temp2) {
  if (any(sapply(list(flow1, temp1, flow2, temp2), is.null))) return(NULL)
  tryCatch({
    join1 <- inner_join(flow1, temp1, by = "dateTime")
    join2 <- inner_join(flow2, temp2, by = "dateTime")
    both <- inner_join(join1, join2, by = "dateTime", suffix = c(".ei", ".hph"))
    both$flow_weighted_temp <- (both$Flow_Inst.ei * both$Wtemp_Inst.ei + 
                                  both$Flow_Inst.hph * both$Wtemp_Inst.hph) / 
      (both$Flow_Inst.ei + both$Flow_Inst.hph)
    return(both)
  }, error = function(e) {
    message("Error in flow_temp_weighted: ", e$message)
    return(NULL)
  })
}

plot_line <- function(df, xvar, yvar, title, ylab, color = "blue", hline = NULL, wrap_width = 35) {
  if (is.null(df) || !all(c(xvar, yvar) %in% names(df))) return(NULL)
  
  title_wrapped <- str_wrap(title, width = wrap_width)
  xvar_sym <- rlang::sym(xvar)
  yvar_sym <- rlang::sym(yvar)
  
  p <- ggplot(df, aes(x = !!xvar_sym, y = !!yvar_sym)) +
    geom_line(color = color) +
    xlab("Date") + ylab(ylab) + ggtitle(title_wrapped) +
    theme_minimal(base_size = 18, base_family = "fira") +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5),
      axis.title = element_text(face = "bold"),
      panel.grid.major = element_line(color = "#DDDDDD"),
      panel.grid.minor = element_blank()
    )
  if (!is.null(hline)) {
    p <- p + geom_hline(yintercept = hline, linetype = "dashed", color = "red")
  }
  return(p)
}

ui <- fluidPage(
  titlePanel("USGS Tuolumne River Stream Gage Summary Plots"),
  sidebarLayout(
    sidebarPanel(
      dateRangeInput("dates", "Select Date Range:", start = Sys.Date() - 3, end = Sys.Date()),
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
    BLWEItemp  = list(siteNo = "11276900", pCode = "00010"),
    CBLWVD     = list(siteNo = "11277300", pCode = "00060"),
    ELEANORCK  = list(siteNo = "11278000", pCode = "00060"),
    CCNREI     = list(siteNo = "11278300", pCode = "00060"),
    CCBLWHPH   = list(siteNo = "11278400", pCode = "00060"),
    CCBLWHPHtemp = list(siteNo = "11278400", pCode = "00010"),
    LG         = list(siteNo = "11289650", pCode = "00060"),
    LGtemp     = list(siteNo = "11289650", pCode = "00010"),
    MOD        = list(siteNo = "11290000", pCode = "00060"),
    MODtemp    = list(siteNo = "11290000", pCode = "00010"),
    ELRES      = list(siteNo = "11277500", pCode = "00054", rename_col = "ResElev"),
    CHERRYRES  = list(siteNo = "11277200", pCode = "00054", rename_col = "ResElev"),
    DONPEDRO   = list(siteNo = "11287500", pCode = "62614", rename_col = "ResElev")
  )
  
  all_data <- reactiveVal(NULL)
  plot_list <- reactiveVal(NULL)
  
  generate_plots <- function(start_date, end_date) {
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
    
    FlowWeightedTemp <- flow_temp_weighted(
      site_data$BLWEI, site_data$BLWEItemp,
      site_data$CCBLWHPH, site_data$CCBLWHPHtemp
    )
    
    plot_config <- list(
      ABVHH      = list(site_data$ABVHH,      "dateTime", "Flow_Inst",   "Flow Above Hetch Hetchy",            "cfs"),
      HHRES      = list(site_data$HHRES,      "dateTime", "ResElev",     "Hetch Hetchy Reservoir Storage",        "StorageAF", "gray", 360000),
      BLWHH      = list(site_data$BLWHH,      "dateTime", "Flow_Inst",   "Flow Below Hetch Hetchy",             "cfs"),
      EI         = list(EIaccretion,          "dateTime", "diff_flow",   "Computed Accretion OSH to EI",            "cfs", "orange"),
      ABVEI      = list(site_data$ABVEI,      "dateTime", "Flow_Inst",   "Flow Above Early Intake",             "cfs"),
      ABVEItemp  = list(site_data$ABVEItemp,  "dateTime", "Wtemp_Inst",  "Temp Above Early Intake",        "°C", "red"),
      KPH        = list(KPHspill,             "dateTime", "diff_flow",   "Computed KPH Spill",                      "cfs", "orange"),
      BLWEI      = list(site_data$BLWEI,      "dateTime", "Flow_Inst",   "Flow Below Early Intake",             "cfs"),
      CHERRYRES  = list(site_data$CHERRYRES,  "dateTime", "ResElev",     "Cherry Lake Storage",            "StorageAF", "gray"),
      CBLWVD     = list(site_data$CBLWVD,     "dateTime", "Flow_Inst",   "Flow Cherry Creek below Dam",  "cfs"),
      ELRES      = list(site_data$ELRES,      "dateTime", "ResElev",     "Lake Eleanor Storage",           "StorageAF", "gray"),
      ELEANORCK  = list(site_data$ELEANORCK,  "dateTime", "Flow_Inst",   "Eleanor Creek Flow",                  "cfs"),
      CCNREI     = list(site_data$CCNREI,     "dateTime", "Flow_Inst",   "Cherry Cr Flow above HPH",            "cfs"),
      HPH        = list(HPHspill,             "dateTime", "diff_flow",   "Computed HPH Spill",                      "cfs", "orange"),
      CCBLWHPH   = list(site_data$CCBLWHPH,   "dateTime", "Flow_Inst",   "Cherry Cr Flow below HPH",            "cfs"),
      BLWCHERRY  = list(BlwCherry,            "dateTime", "diff_flow",   "Computed Flow Below Cherry Confluence",        "cfs", "orange"),
      FLOWTEMP   = list(FlowWeightedTemp,     "dateTime", "flow_weighted_temp", "Computed Flow-Weighted Temp below Cherry Confluence", "°C", "red"),
      LG         = list(site_data$LG,         "dateTime", "Flow_Inst",   "Flow below La Grange Dam",                      "cfs"),
      LGtemp     = list(site_data$LGtemp,     "dateTime", "Wtemp_Inst",  "Temp at La Grange",                 "°C", "red"),
      MOD        = list(site_data$MOD,        "dateTime", "Flow_Inst",   "Modesto Flow",                        "cfs"),
      MODtemp    = list(site_data$MODtemp,    "dateTime", "Wtemp_Inst",  "Temp at Modesto",                   "°C", "red"),
      LTR        = list(LTRaccretion,         "dateTime", "diff_flow",   "Computed Accretion La Grange to Modesto", "cfs", "orange"),
      DONPEDRO   = list(site_data$DONPEDRO,   "dateTime", "ResElev",     "Don Pedro Reservoir Storage",            "Reservoir Elevation", "gray", 830)
    )
    
    plot_objs <- purrr::map(plot_config, ~ do.call(plot_line, .x))
    plot_list(Filter(Negate(is.null), plot_objs))
  }
  
  observeEvent(TRUE, {
    generate_plots(Sys.Date() - 3, Sys.Date())
  }, once = TRUE)
  
  observeEvent(input$run, {
    generate_plots(input$dates[1], input$dates[2])
  })
  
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
}

shinyApp(ui, server)
