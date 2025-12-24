library(shiny)
library(markdown)
library(tidyverse)

youtube_yaml <- function(path) {
    youtube <- yaml::read_yaml(path) %>% bind_rows()
    
    youtube.cl <- youtube %>% 
        mutate(
            Start_UTC = ymd_hms(Start_UTC),
            Length = hms::as_hms(Length) %>% seconds_to_period(),
            ID = paste0("S0", Dive, "P", part)
        ) %>% 
        mutate(
            End_UTC = Start_UTC + Length
        )
    
    return(youtube.cl)
}

timecode2link <- function(UTC, youtube.cl) {
    if (!is.POSIXct(UTC)) {
        UTC <- as.POSIXct(UTC, format = "%Y-%m-%d %H:%M", tz = "UTC")
    } 
    if (is.na(UTC)) {
        stop("Timecode in unknown format. Only '%Y-%m-%d %H:%M' accepted. E.g.: `2025-03-04 18:30`")
    }

    bef <- UTC > youtube.cl$Start_UTC
    aft <- UTC < youtube.cl$End_UTC
    ID <- youtube.cl$ID[as.logical(bef*aft)]
    ID <- ifelse(is.null(ID), "NA", ID)
    sec <- ifelse(ID == "NA", "NA", period_to_seconds(as.period(UTC - youtube.cl[youtube.cl$ID == ID,]$Start_UTC)))
    data.frame(ID, sec)
    url <- ifelse(ID == "NA", "NA", paste0(youtube.cl[youtube.cl$ID == ID,]$url, "?t=", sec))
    res <- data.frame(ID, sec, url)
    if (is.na(res$url)) {
        res$url <- "*Timecode is not within the livestream range. URL not available.*"
    }
    return(res)
}

OCSS2link <- function(OCSS_ID) {

    OCSS_ID <- as.character(OCSS_ID)

    require(tidyverse)
    require(readxl)

    ## Retrieve OCSS Time

    eventlog <- readRDS("cache/metadata_event.rds")
    specimenlog <- readRDS("cache/metadata_specimen.rds")

    # Some event was registered multiple times, they were simply different animal taken at the same event. Reduce such to one so that event id becomes a unique identifier
    eventlog <- eventlog %>%
        group_by(`Dive-Event`) %>%
        slice(1) %>%
        ungroup()

    specimen.entry <- specimenlog %>% dplyr::filter(as.character(`OCSS unique no.`) %in% OCSS_ID) 

    noEvent <- is.na(specimen.entry$Event_no)
    if (any(noEvent)) {
        stop(paste0("OCSSI ", OCSS_ID[noEvent], " does not have an event ID recorded in the field log. Retireve of youtube url is not possible."))
    }

    event <- specimen.entry$DIveEvent %>% gsub("O", "0", .)
    
    event.entry <- data.frame(event) %>% `colnames<-`("Dive-Event") %>% left_join(eventlog)

    ## Build youtube range reference

    youtube.cl <- youtube_yaml("replay-meta.yml")
    
    youtubeIDs <- map_dfr(1:nrow(event.entry), \(i) {
        youtubeID <- timecode2link(event.entry[i,]$UTC, youtube.cl)
        return(youtubeID)
    })
    
    info <- bind_cols(
        specimen.entry %>%
            dplyr::select(c("OCSS unique no.", "Dive_no", "Site", "Parent_ID", "Event_no", "Depth", "Lat", "Long", "Temperature_C")),
        event.entry["UTC"],
        youtubeIDs, 
    ) %>%
        rename(
            "OCSSI" = "OCSS unique no.",
            "Dive" = "Dive_no"
        )
    
    res <- paste0(
"**OCSS: ", info$OCSSI, "**<br>",
"Event: ", paste0(info$Dive, "E", info$Event_no), "<br>",
"Depth: ", info$Depth, "<br>",
"Temperature (bottom): ", round(info$Temperature_C, 2), "<br>",
"Coordinates (Long, Lat): ", paste(round(info$Long,5), round(info$Lat,5), sep = ", " ), "<br>", 
"Parent ID: ", info$Parent_ID, "<br>",
"Date time: ", info$UTC, "<br>",
ifelse(str_detect(info$url, "https"), paste0('Url: <a href="', info$url, '" target="_blank" rel="noopener noreferrer">', info$url, '</a>'), info$url)
    ) %>% paste(collapse = "<br><br>")

    return(res)
}


# Define UI for app that draws a histogram ----
ui <- fluidPage(

  # App title ----
  titlePanel("Fantastic Divestream and Where to Find Them"),

  # Sidebar layout with input and output definitions ----
#   sidebarLayout(

    # Sidebar panel for inputs ----
    # sidebarPanel(


    # ),

    # Main panel for displaying outputs ----
    mainPanel(
        textInput("request", "OCSSI No. or a time code in the format `YYYY-MM-DD HH:MM`", placeholder = "An OCSSI No. or a timecode", width = "600px"),

        selectInput("type", "Input type", c("OCSSI No.", "Timecode"), selected = "OCSSI No."),

        # Output: Histogram ----
        htmlOutput(outputId = "res"),

        htmlOutput("info")

    )
#   )
)

# Define server logic required to draw a histogram ----
server <- function(input, output) {
    
    output$res <- renderUI({
        if (input$type == "OCSSI No.") {
            if (input$request == "") {
                return("Try type one or more OCSSI numbers in. Use `,` to separate multiple OCSSI No. Multiple timecode is not supported.")
            } else {request <- input$request}
            OCSSI.request <- str_split(request, ",") %>% unlist() %>% as.numeric()
            
            res <- OCSS2link(OCSSI.request)
        }
        if (input$type == "Timecode") {
            res <- timecode2link(input$request, youtube_yaml("replay-meta.yml"))$url
            res <- ifelse(str_detect(res, "https"), paste0('Url: <a href="', res, '" target="_blank" rel="noopener noreferrer">', res, '</a>'), res)
        }
        HTML(markdownToHTML(text = res, fragment.only = TRUE))
    })

    output$info <- renderUI({
        info <- 
"<br><br>
- Metadata of the livestream archives were registered manually, if there's any issue, please report [here](mailto:hu_zhehao@hotmail.com).
- Long dives were split into several youtube archives. In edge cases, the real (streamed) timecode is not consistently synchronized with video timecode. Error up to 5 minutes can occur. If you can't find a timecode url which you are certain it was streamed, try +/- 5 minutes. 
- Url search using OCSS number is done by inquiring the metadata of the sampling event, the time recorded on the event log will be used (which was usually after the actual sampling was done). Mistakes and error in specimen and event log will also result in a wrong url. 
"            
           
        HTML(markdownToHTML(text = info, fragment.only = TRUE))
    })

}

# Create Shiny app ----
shinyApp(ui = ui, server = server)
