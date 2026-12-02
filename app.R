#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

# app.R
# COPSS Awards + JSM Events Dashboard (ASA-themed)
# -------------------------------------------------
# What you get:
#  - Overview tab: onboarding guidance with quick links to key tabs
#  - Data tab: load diagnostics + COPSS/JSM data previews
#  - COPSS Winners tab: filters + institutional plots + Sankey flow + clickable winners table
#  - Awardee Spotlight tab: selected winner's video, citation, and OpenAlex summaries
#  - Relive JSM Events tab: filters + city chart + map + events table
#  - About tab: award descriptions (from COPSS Sheet3), author info, and repository link

#
# Requirements (Google Sheets schemas; case/space tolerant):
#  - COPSS Sheet1/Sheet2: AwardName, Year, Awardee, AwardeeAffiliation, Citation,
#    AwardeeCeremony, AwardPresentationStart, AwardPresentationEnd,
#    AwardeeGoogleScholar, AwardeeHighestDegreeInstitution
#  - COPSS Sheet3 (About): AwardName, AboutAward, LearnMoreLink
#  - JSM Sheet1: Year, HostCity, HostState, HostCountry, Theme, EventWebsite,
#    PlenarySessionsWebcast, EventLogo

#
# Run:
#  1) install.packages(c(
#       "shiny","bslib","dplyr","stringr","lubridate","ggplot2","DT",
#       "googlesheets4","tidyr","httr2","purrr","readr","leaflet","sf",
#       "tigris","rnaturalearth","rnaturalearthdata","networkD3"
#     ))
#  2) shiny::runApp()

library(shiny)
library(bslib)
library(dplyr)
library(stringr)
library(lubridate)
library(ggplot2)
library(DT)
library(googlesheets4)
library(tidyr)
library(httr2)
library(purrr)
library(readr)
library(leaflet)
library(sf)
library(tigris)   
library(rnaturalearth)  
library(rnaturalearthdata)
library(networkD3)

# -----------------------------
# CONFIG: Google Sheet URLs
# -----------------------------
SHEET_COPSS <- "https://docs.google.com/spreadsheets/d/1-NNKbCd-ibEYPkzwjT4ZGK19qGap4fU8nnGeuvG_SHc/edit?usp=drive_link"
SHEET_JSM   <- "https://docs.google.com/spreadsheets/d/1-HGUmfa8QGTMfrrn-GJQaHq9Eo2Fp_8m48lr8-HjNzQ/edit?usp=drivesdk"

# Default: public/link access
gs4_deauth()

# -----------------------------
# ASA THEME (from your screenshot palette)
# -----------------------------
asa_theme <- bs_theme(
  version = 5,
  bg = "#F8F9FA",         # off-white
  fg = "#2E3136",         # dark gray text
  primary = "#26364F",    # ASA navy
  secondary = "#31425A",  # deep navy
  info = "#60B0E0",       # ASA light blue accent
  base_font = font_google("Source Sans 3"),
  heading_font = font_google("Source Sans 3")
)

asa_css <- "
/* --- ASA look & feel --- */
.navbar, .navbar-dark, .navbar-light { background-color: #26364F !important; }
.navbar .navbar-brand, .navbar .nav-link { color: #F8F9FA !important; font-weight: 600; }
.navbar .nav-link.active { border-bottom: 3px solid #60B0E0; }

.btn-primary { background-color: #26364F !important; border-color: #26364F !important; }
.btn-primary:hover { background-color: #31425A !important; border-color: #31425A !important; }

a, a:hover, a:focus { color: #3070A4; }

.card { border-radius: 14px; border: 1px solid rgba(49,66,90,0.15); }
.card-header { background-color: #F8F9FA; border-bottom: 1px solid rgba(49,66,90,0.15);
               font-weight: 700; color: #2E3136; }

table.dataTable thead th { background-color: #26364F !important; color: #F8F9FA !important; }
table.dataTable tr.selected td { background-color: rgba(96,176,224,0.22) !important; }

.bslib-sidebar-layout .sidebar {
  background-color: #F8F9FA;
  border-right: 1px solid rgba(49,66,90,0.15);
}
"

asa_gg <- function() {
  theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", color = "#2E3136"),
      axis.title = element_text(face = "bold", color = "#2E3136"),
      axis.text = element_text(color = "#2E3136"),
      panel.grid.minor = element_blank()
    )
}

# -----------------------------
# Utility helpers
# -----------------------------
`%||%` <- function(x, y) if (is.null(x) || length(x) == 0 || all(is.na(x))) y else x

safe_read_sheet <- function(url, sheet) {
  tryCatch(read_sheet(url, sheet = sheet),
           error = function(e) tibble(.error = conditionMessage(e)))
}

standardize_award_descriptions <- function(data) {
  if (".error" %in% names(data)) return(data)
  required <- c("AwardName", "AboutAward", "LearnMoreLink")
  if (!all(required %in% names(data))) {
    return(tibble(.error = "COPSS award description columns are missing."))
  }
  select(data, all_of(required))
}

load_dashboard_source <- function(url, sheet, snapshot, standardize, previous) {
  live <- standardize(safe_read_sheet(url, sheet))
  if (!".error" %in% names(live)) return(list(data = live, status = "Loaded"))
  if (!is.null(previous)) {
    return(list(data = previous, status = "Showing previously loaded data"))
  }

  backup <- tryCatch(
    standardize(read_csv(snapshot, col_types = cols(.default = col_character()),
                         name_repair = "minimal")),
    error = function(e) tibble(.error = conditionMessage(e))
  )
  if (!".error" %in% names(backup)) {
    return(list(data = backup, status = "Showing bundled snapshot"))
  }
  list(data = live, status = "Unavailable")
}

canon_names <- function(x) {
  x |>
    str_trim() |>
    str_replace_all("\\s+", "") |>
    str_to_lower()
}

# -----------------------------
# Standardizers (schema enforcement)
# -----------------------------
standardize_copss <- function(df) {
  if (".error" %in% names(df)) return(df)
  
  nm_can <- canon_names(names(df))
  
  map <- c(
    awardname                        = "AwardName",
    year                             = "Year",
    awardee                          = "Awardee",
    awardeeaffiliation               = "AwardeeAffiliation",
    citation                         = "Citation",
    awardeeceremony                  = "AwardeeCeremony",
    awardpresentationstart           = "AwardPresentationStart",
    awardpresentationend             = "AwardPresentationEnd",
    awardeegooglescholar             = "AwardeeGoogleScholar",
    awardeehighestdegreeinstitution  = "AwardeeHighestDegreeInstitution"
  )
  
  for (k in names(map)) {
    hit <- which(nm_can == k)
    if (length(hit) == 1) names(df)[hit] <- map[[k]]
  }
  
  required <- unname(map)
  missing <- setdiff(required, names(df))
  if (length(missing) > 0) {
    return(tibble(.error = paste("COPSS sheet missing columns:", paste(missing, collapse = ", "))))
  }
  
  id_column <- which(nm_can == "awardeeopenalexid")
  # Shared awards require one ID per listed awardee to avoid misattribution.
  ids <- if (length(id_column) == 1) as.character(df[[id_column]]) else NA_character_
  ids <- ifelse(str_count(df$Awardee, fixed("; ")) == str_count(ids, fixed("; ")),
                ids, NA_character_)

  df %>%
    transmute(
      AwardeeOpenAlexID = ids,
      AwardName = as.character(AwardName),
      Year = suppressWarnings(as.integer(Year)),
      Awardee = as.character(Awardee),
      AwardeeAffiliation = as.character(AwardeeAffiliation),
      Citation = as.character(Citation),
      AwardeeCeremony = as.character(AwardeeCeremony),
      AwardPresentationStart = as.character(AwardPresentationStart),
      AwardPresentationEnd = as.character(AwardPresentationEnd),
      AwardeeGoogleScholar = as.character(AwardeeGoogleScholar),
      AwardeeHighestDegreeInstitution = as.character(AwardeeHighestDegreeInstitution)
    ) %>%
    mutate(across(where(is.character), str_squish))
}

standardize_jsm <- function(df) {
  if (".error" %in% names(df)) return(df)
  
  nm_can <- canon_names(names(df))
  
  map <- c(
    year = "Year",
    hostcity = "HostCity",
    hoststate = "HostState",
    hostcountry = "HostCountry",
    theme = "Theme",
    eventwebsite = "EventWebsite",
    plenarysessionswebcast = "PlenarySessionsWebcast",
    eventlogo = "EventLogo"
  )
  
  for (k in names(map)) {
    hit <- which(nm_can == k)
    if (length(hit) == 1) names(df)[hit] <- map[[k]]
  }
  
  required <- unname(map)
  missing <- setdiff(required, names(df))
  if (length(missing) > 0) {
    return(tibble(.error = paste("JSM sheet missing columns:", paste(missing, collapse = ", "))))
  }
  
  df %>%
    transmute(
      Year = suppressWarnings(as.integer(Year)),
      HostCity = as.character(HostCity),
      HostState = as.character(HostState),
      HostCountry = as.character(HostCountry),
      Theme = as.character(Theme),
      EventWebsite = as.character(EventWebsite),
      PlenarySessionsWebcast = as.character(PlenarySessionsWebcast),
      EventLogo = as.character(EventLogo)
    ) %>%
    mutate(
      across(where(is.character), str_squish),
      # ASA identifies the 2018 host as Vancouver, British Columbia, Canada.
      HostCountry = if_else(Year == 2018L & HostCity == "Vancouver" &
                              HostState == "British Columbia" & HostCountry == "USA",
                            "Canada", HostCountry, missing = HostCountry)
    )
}

# -----------------------------
# YouTube embed helpers
# -----------------------------
extract_youtube_id <- function(url) {
  if (is.na(url) || !nzchar(url)) return(NA_character_)
  id <- str_match(url, "youtu\\.be/([^?&]+)")[, 2]
  if (is.na(id)) id <- str_match(url, "v=([^?&]+)")[, 2]
  id
}

extract_time_param <- function(url, param = c("t", "start", "end")) {
  param <- match.arg(param)
  if (is.na(url) || !nzchar(url)) return(NA_integer_)
  m <- str_match(url, paste0("[?&]", param, "=([0-9]+)"))[, 2]
  suppressWarnings(as.integer(m))
}

build_youtube_embed <- function(start_url, end_url = NA_character_) {
  id <- extract_youtube_id(start_url)
  if (is.na(id)) return(NULL)
  
  start <- extract_time_param(start_url, "t")
  if (is.na(start)) start <- extract_time_param(start_url, "start")
  end <- extract_time_param(end_url, "t")
  
  q <- c()
  if (!is.na(start)) q <- c(q, paste0("start=", start))
  if (!is.na(end))   q <- c(q, paste0("end=", end))
  qs <- if (length(q)) paste0("?", paste(q, collapse = "&")) else ""
  
  paste0("https://www.youtube.com/embed/", id, qs)
}

# -----------------------------
# OpenAlex helpers
# -----------------------------
oa_get_works <- function(author_id, years_back = 10) {
  year_min <- as.integer(format(Sys.Date(), "%Y")) - years_back
  req <- request("https://api.openalex.org/works") %>%
    req_url_query(
      filter = paste0("authorships.author.id:", author_id,
                      ",from_publication_date:", year_min, "-01-01"),
      per_page = 100
    ) %>%
    req_timeout(10) %>%
    req_retry(max_tries = 2, max_seconds = 15)
  api_key <- Sys.getenv("OPENALEX_API_KEY")
  use_cursor <- nzchar(api_key)
  if (use_cursor) req <- req_auth_bearer_token(req, api_key)

  pages <- list()
  cursor <- "*"
  partial <- FALSE
  repeat {
    page_request <- if (use_cursor) req_url_query(req, cursor = cursor) else
      req_url_query(req, page = length(pages) + 1L)
    response <- req_perform(page_request)
    page <- resp_body_json(response)
    pages <- c(pages, list(page$results))
    if (!length(page$results) || length(pages) * 100L >= page$meta$count) break
    if (use_cursor) {
      next_cursor <- page$meta$next_cursor
      if (is.null(next_cursor) || identical(cursor, next_cursor)) {
        stop("OpenAlex did not return a new cursor.")
      }
      cursor <- next_cursor
    } else if (length(pages) == 100L) {
      partial <- TRUE
      break
    }
  }

  works <- map_dfr(unlist(pages, recursive = FALSE), function(work) {
    authors <- work$authorships %||% list()

    tibble(
      title = work$display_name %||% NA_character_,
      publication_date = work$publication_date %||% NA_character_,
      year = suppressWarnings(as.integer(substr(publication_date, 1, 4))),
      citations = work$cited_by_count %||% 0L,
      doi = work$doi %||% NA_character_,
      openalex_work_url = work$id %||% NA_character_,
      authors = list(tibble(
        author_id = map_chr(authors, ~ .x$author$id %||% NA_character_),
        collaborator = map_chr(authors, ~ .x$author$display_name %||% NA_character_)
      ))
    )
  })
  attr(works, "partial") <- partial
  works
}

oa_top_collaborators <- function(works, focal_id, top_n = 10) {
  if (nrow(works) == 0) return(tibble())
  works %>%
    select(openalex_work_url, authors) %>%
    unnest(authors) %>%
    filter(!is.na(author_id), nzchar(collaborator),
           author_id != paste0("https://openalex.org/", focal_id)) %>%
    distinct(openalex_work_url, author_id, .keep_all = TRUE) %>%
    group_by(author_id) %>%
    summarize(collaborator = first(collaborator), n_joint = n(), .groups = "drop") %>%
    arrange(desc(n_joint), collaborator) %>%
    slice_head(n = top_n)
}

# -----------------------------
# Map helpers
# -----------------------------
geo_cache_path <- "jsm_city_geocodes.csv"

make_place_key <- function(city, state, country) {
  paste(
    str_squish(city),
    str_squish(state),
    str_squish(country),
    sep = ", "
  )
}


read_city_geocodes <- function() {
  read_csv(geo_cache_path, col_types = cols(
    place = col_character(), lat = col_double(), lon = col_double()
  )) %>%
    filter(is.finite(lat), is.finite(lon)) %>%
    distinct(place, .keep_all = TRUE)
}

prep_city_tooltips <- function(jsm_events, city_geo) {
  
  years_by_city <- jsm_events %>%
    filter(!is.na(HostCity), HostCity != "",
           !is.na(HostCountry), HostCountry != "") %>%
    mutate(
      HostState = ifelse(is.na(HostState), "", HostState),
      place = make_place_key(HostCity, HostState, HostCountry)
    ) %>%
    group_by(place, HostCity, HostState, HostCountry) %>%
    summarize(
      years = paste(sort(unique(Year)), collapse = ", "),
      n_events = n(),
      .groups = "drop"
    )
  
  left_join(years_by_city, city_geo, by = "place")
}


# -----------------------------
# UI
# -----------------------------
ui <- page_navbar(
  title = "COPSS Awards + JSM Events",
  theme = asa_theme,
  header = tags$head(tags$style(HTML(asa_css))),
  fillable = c("Data"),
  
  nav_panel(
    "Overview",
    card(
      card_header("Welcome"),
      tags$p(
        "Use this dashboard to explore COPSS awardees alongside JSM event history. ",
        "Start with the ",
        tags$a(
          href = "#",
          onclick = "document.querySelector('.navbar-nav a[data-value=\"Data\"]').click(); return false;",
          "Data"
        ),
        " tab to load and verify source data."
      ),
      tags$ul(
        tags$li(
          tags$a(
            href = "#",
            onclick = "document.querySelector('.navbar-nav a[data-value=\"Data\"]').click(); return false;",
            "Data"
          ),
          ": preview COPSS and JSM records and confirm load status."
        ),
        tags$li(
          tags$a(
            href = "#",
            onclick = "document.querySelector('.navbar-nav a[data-value=\"COPSS Winners\"]').click(); return false;",
            "COPSS Winners"
          ),
          ": filter winners and review affiliation and degree-institution summaries. ",
          "Click a row in the winners table to populate the ",
          tags$a(
            href = "#",
            onclick = "document.querySelector('.navbar-nav a[data-value=\"Awardee Spotlight\"]').click(); return false;",
            "Awardee Spotlight"
          ),
          " tab."
        ),
        tags$li(
          tags$a(
            href = "#",
            onclick = "document.querySelector('.navbar-nav a[data-value=\"Awardee Spotlight\"]').click(); return false;",
            "Awardee Spotlight"
          ),
          ": view selected COPSS awardee's presentation media, citation, and publication highlights."
        ),
        tags$li(
          tags$a(
            href = "#",
            onclick = "document.querySelector('.navbar-nav a[data-value=\"Relive JSM Events\"]').click(); return false;",
            "Relive JSM Events"
          ),
          ": browse host cities, themes, an interactive map of meeting locations, and links to plenary sessions."
        ),
        tags$li(
          tags$a(
            href = "#",
            onclick = "document.querySelector('.navbar-nav a[data-value=\"About\"]').click(); return false;",
            "About"
          ),
          ": view COPSS award descriptions and author/repository links."
        )
      )
    )
  ),
  
  nav_panel(
    "Data",
    layout_sidebar(
      sidebar = sidebar(
        actionButton("reload", "Reload Data", class = "btn-primary"),
        br(), br(),
        verbatimTextOutput("load_status"),
        width = 180
      ),
      layout_columns(
        card(card_header("COPSS Preview"), DTOutput("copss_preview")),
        card(card_header("JSM Preview"), DTOutput("jsm_preview")),
        col_widths = c(6, 6)
      )
    )
  ),
  
  nav_panel(
    "COPSS Winners",
    layout_sidebar(
      sidebar = sidebar(
        selectInput("award_filter", "Award", choices = c("All")),
        sliderInput("copss_year_rng", "Year range", min = 1964, max = year(Sys.Date()), value = c(2000, year(Sys.Date())), sep = ""),
        textInput("copss_q", "Search (awardee/affiliation/award citation)", ""),
        width = 360
      ),
      layout_columns(
        card(card_header("Awardee Highest Degree Institution"), plotOutput("copss_phd_school_plot")),
        card(card_header("Awardee Affiliation"), plotOutput("copss_affil_plot")),
        col_widths = c(6, 6)
      ),
      card(
        card_header("Highest Degree Institution -> Affiliation Flow"),
        sankeyNetworkOutput("copss_sankey", height = 430)
      ),
      card(min_height = 400,
        card_header("COPSS Winners Table (Click a row for spotlight in the next tab)"),
        DTOutput("copss_tbl")
      )
    )
  ),

  nav_panel(
    "Awardee Spotlight",
    layout_sidebar(
      sidebar = sidebar(
        uiOutput("spotlight_header"),
        hr(),
        uiOutput("spotlight_links"),
        hr(),
        sliderInput("oa_years_back", "OpenAlex Lookback (years)", min = 3, max = 25, value = 10),
        actionButton("refresh_openalex", "Refresh Publications", class = "btn-primary"),
        p("Publication data comes from verified OpenAlex profiles."),
        uiOutput("openalex_coverage"),
        width = 360
      ),
      layout_columns(
        card(card_header("Award Video"), uiOutput("spotlight_video")),
        card(card_header("Award Citation"), uiOutput("spotlight_citation")),
        col_widths = c(6, 6)
      ),
      layout_columns(
        card(card_header("Top Collaborators (OpenAlex)"), plotOutput("spotlight_collab_plot")),
        card(card_header("Top 3 Most-cited + Most recent (OpenAlex)"), DTOutput("spotlight_pubs_tbl")),
        col_widths = c(6, 6)
      ),
      card(card_header("Profile Draft"), uiOutput("spotlight_profile"))
    )
  ),
  
  nav_panel(
    "Relive JSM Events",
    layout_sidebar(
      sidebar = sidebar(
        selectInput("country_filter", "Host country", choices = c("All")),
        sliderInput("jsm_year_rng", "Year range", min = 1978, max = year(Sys.Date())+4, value = c(2000, year(Sys.Date())), sep = ""),
        textInput("jsm_q", "Search (city/theme)", ""),
        width = 360
      ),
      layout_columns(
        card(card_header("Host Cities (top 15)"), plotOutput("jsm_city_plot")),
        card(card_header("JSM Host Map"), leafletOutput("jsm_map", height = 320)),
        col_widths = c(6, 6)
      ),
      card(card_header("JSM Events Table"), DTOutput("jsm_tbl"))
    )
  ),
  
  nav_spacer(),
  
  nav_panel(
    "About",
    card(
      card_header("COPSS Awards and Dashboard Info"),
      uiOutput("about_awards"),
      tags$hr(),
      tags$p(
        tags$strong("Author: "),
        "Emmanuel Nartey",
        " (",
        tags$a(href = "https://www.linkedin.com/in/emmarteyn/", target = "_blank", rel = "noopener noreferrer", "LinkedIn"),
        ")"
      ),
      tags$p(
        tags$strong("Repository: "),
        tags$a(
          href = "https://github.com/emmartey/ASA-JSM-COPSS-shiny-app",
          target = "_blank",
          rel = "noopener noreferrer",
          "ASA-JSM-COPSS-shiny-app on GitHub"
        )
      )
    )
  )  
)

# -----------------------------
# Server
# -----------------------------
server <- function(input, output, session) {
  last_good <- reactiveVal(list())
  raw_data <- eventReactive(input$reload, {
    previous <- last_good()
    load <- function(label, url, sheet, filename, standardize) {
      load_dashboard_source(url, sheet, file.path("data", filename), standardize, previous[[label]])
    }
    sources <- list(
      "COPSS Sheet1" = load("COPSS Sheet1", SHEET_COPSS, "Sheet1",
                            "copss-winners-1.csv", standardize_copss),
      "COPSS Sheet2" = load("COPSS Sheet2", SHEET_COPSS, "Sheet2",
                            "copss-winners-2.csv", standardize_copss),
      "COPSS Sheet3" = load("COPSS Sheet3", SHEET_COPSS, "Sheet3",
                            "copss-about.csv", standardize_award_descriptions),
      "JSM Sheet1" = load("JSM Sheet1", SHEET_JSM, "Sheet1",
                          "jsm-events.csv", standardize_jsm)
    )
    status <- map_chr(sources, "status")
    sources <- map(sources, "data")
    loaded <- names(status)[status == "Loaded"]
    previous[loaded] <- sources[loaded]
    last_good(previous)
    list(sources = sources, status = status)
  }, ignoreNULL = FALSE)

  copss <- reactive({
    sheets <- raw_data()$sources[c("COPSS Sheet1", "COPSS Sheet2")]
    available <- discard(sheets, ~ ".error" %in% names(.x))
    validate(need(length(available) > 0, "COPSS winner data is unavailable. Try Reload Data."))
    profiles <- read_csv("data/openalex-awardees.csv", col_types = cols(.default = col_character()))
    bind_rows(available) %>%
      separate_rows(Awardee, AwardeeAffiliation, AwardeeGoogleScholar,
                    AwardeeHighestDegreeInstitution, AwardeeOpenAlexID, sep = "; ") %>%
      mutate(across(c(Awardee, AwardeeAffiliation, AwardeeOpenAlexID), str_trim)) %>%
      left_join(profiles, by = c("Awardee", "AwardeeAffiliation")) %>%
      mutate(AwardeeOpenAlexID = coalesce(na_if(AwardeeOpenAlexID, ""), OpenAlexID)) %>%
      select(-OpenAlexID)
  })
  copss_about <- reactive(raw_data()$sources[["COPSS Sheet3"]])
  jsm <- reactive({
    data <- raw_data()$sources[["JSM Sheet1"]]
    validate(need(!".error" %in% names(data), "JSM event data is unavailable. Try Reload Data."))
    data
  })

  output$load_status <- renderPrint({
    status <- raw_data()$status
    cat(paste(names(status), status, sep = ": "), sep = "\n")
  })

  output$copss_preview <- renderDT({
    datatable(copss() %>% 
                select(Year, AwardName, Awardee, AwardeeAffiliation) %>% 
                arrange(desc(Year), AwardName) %>% 
                rename(`Award Name`=AwardName, Affiliation=AwardeeAffiliation),
              options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  output$jsm_preview <- renderDT({
    datatable(jsm() %>% 
                select(Year, HostCity, Theme) %>% 
                arrange(desc(Year)) %>% 
                rename(`Host City`=HostCity), 
              options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  output$about_awards <- renderUI({
    dat <- copss_about()
    validate(need(!".error" %in% names(dat), "Could not load COPSS award descriptions."))
    
    tagList(lapply(seq_len(nrow(dat)), function(i) {
      row <- dat[i, ]
      tags$p(
        tags$strong(row$AwardName %||% ""),
        ": ",
        row$AboutAward %||% "",
        " ",
        tags$a(
          href = row$LearnMoreLink %||% "#",
          target = "_blank",
          rel = "noopener noreferrer",
          "Learn more"
        )
      )
    }))
  })
  
  
  observe({
    a <- copss()
    req(!".error" %in% names(a))
    updateSelectInput(session, "award_filter",
                      choices = c("All", sort(unique(na.omit(a$AwardName)))))
    yrs <- a$Year[is.finite(a$Year)]
    if (length(yrs)) {
      updateSliderInput(session, "copss_year_rng",
                        min = min(yrs), max = max(yrs), value = c(min(yrs), max(yrs)))
    }
  })
  
  observe({
    e <- jsm()
    req(!".error" %in% names(e))
    updateSelectInput(session, "country_filter",
                      choices = c("All", sort(unique(na.omit(e$HostCountry)))))
    yrs <- e$Year[is.finite(e$Year)]
    if (length(yrs)) {
      updateSliderInput(session, "jsm_year_rng",
                        min = min(yrs), max = max(yrs), value = c(min(yrs), max(yrs)))
    }
    
    yrs_all <- c(yrs, copss()$Year)
    yrs_all <- yrs_all[is.finite(yrs_all)]
    if (length(yrs_all)) {
      updateSliderInput(session, "join_year_rng",
                        min = min(yrs_all), max = max(yrs_all), value = c(min(yrs_all), max(yrs_all)))
    }
  })
  
  copss_f <- reactive({
    a <- copss()
    req(!".error" %in% names(a))
    
    out <- a %>%
      filter(is.na(Year) | (Year >= input$copss_year_rng[1] & Year <= input$copss_year_rng[2]))
    
    if (!is.null(input$award_filter) && input$award_filter != "All")
      out <- out %>% filter(AwardName == input$award_filter)
    
    if (nzchar(input$copss_q)) {
      pat <- str_to_lower(str_squish(input$copss_q))
      out <- out %>%
        filter(
          str_detect(str_to_lower(coalesce(Awardee, "")), fixed(pat)) |
            str_detect(str_to_lower(coalesce(AwardeeAffiliation, "")), fixed(pat)) |
            str_detect(str_to_lower(coalesce(Citation, "")), fixed(pat))
        )
    }
    out
  })
  
  jsm_f <- reactive({
    e <- jsm()
    req(!".error" %in% names(e))
    
    out <- e %>%
      filter(is.na(Year) | (Year >= input$jsm_year_rng[1] & Year <= input$jsm_year_rng[2]))
    
    if (!is.null(input$country_filter) && input$country_filter != "All")
      out <- out %>% filter(HostCountry == input$country_filter)
    
    if (nzchar(input$jsm_q)) {
      pat <- str_to_lower(str_squish(input$jsm_q))
      out <- out %>%
        filter(
          str_detect(str_to_lower(coalesce(HostCity, "")), fixed(pat)) |
            str_detect(str_to_lower(coalesce(HostState, "")), fixed(pat)) |
            str_detect(str_to_lower(coalesce(Theme, "")), fixed(pat))
        )
    }
    out
  })
  
  output$copss_sankey <- renderSankeyNetwork({
    top_n <- 15
    df <- copss_f() %>%
      filter(
        !is.na(AwardeeAffiliation), AwardeeAffiliation != "",
        !is.na(AwardeeHighestDegreeInstitution), AwardeeHighestDegreeInstitution != ""
      )
    
    validate(need(nrow(df) > 0, "No institution pairs available after filtering."))
    
    top_affil <- df %>%
      count(AwardeeAffiliation, sort = TRUE) %>%
      slice_head(n = top_n) %>%
      pull(AwardeeAffiliation)
    
    top_deg <- df %>%
      count(AwardeeHighestDegreeInstitution, sort = TRUE) %>%
      slice_head(n = top_n) %>%
      pull(AwardeeHighestDegreeInstitution)
    
    copss_sankey <- df %>%
      mutate(
        affil_grp = ifelse(AwardeeAffiliation %in% top_affil, AwardeeAffiliation, "Other affiliations"),
        deg_grp = ifelse(AwardeeHighestDegreeInstitution %in% top_deg, AwardeeHighestDegreeInstitution, "Other degree institutions")
      )
    
    links_named <- copss_sankey %>%
      count(deg_grp, affil_grp, name = "value") %>%
      rename(source_name = deg_grp, target_name = affil_grp)
    
    nodes <- tibble(name = unique(c(links_named$source_name, links_named$target_name))) %>%
      mutate(group = name)
    
    links <- links_named %>%
      mutate(
        source = match(source_name, nodes$name) - 1L,
        target = match(target_name, nodes$name) - 1L,
        group = source_name
      )
    
    palette <- grDevices::hcl.colors(nrow(nodes), palette = "Dark 3")
    colour_scale <- paste0(
      "d3.scaleOrdinal()",
      ".domain(", jsonlite::toJSON(nodes$group, auto_unbox = TRUE), ")",
      ".range(", jsonlite::toJSON(unname(palette), auto_unbox = TRUE), ")"
    )
    
    sankeyNetwork(
      Links = as.data.frame(links),
      Nodes = as.data.frame(nodes),
      Source = "source",
      Target = "target",
      Value = "value",
      NodeID = "name",
      NodeGroup = "group",
      LinkGroup = "group",
      colourScale = htmlwidgets::JS(colour_scale),
      fontSize = 12,
      nodeWidth = 30,
      sinksRight = TRUE
    )
  })

  
  output$copss_tbl <- renderDT({
    datatable(
      copss_f() %>% 
        select(Year, AwardName, Awardee, AwardeeHighestDegreeInstitution,  
               AwardeeAffiliation, Citation) %>% 
        rename(Award=AwardName, Affiliation=AwardeeAffiliation,
               `Highest Degree Institution`=AwardeeHighestDegreeInstitution),
      options = list(pageLength = 20, scrollX = TRUE),
      rownames = FALSE,
      selection = "single"
    )
  })
  
  output$copss_affil_plot <- renderPlot({
    df <- copss_f() %>% filter(!is.na(AwardeeAffiliation) & AwardeeAffiliation != "")
    validate(need(nrow(df) > 0, "No institution data after filtering."))
    
    top <- df %>%
      count(AwardeeAffiliation, sort = TRUE) %>%
      filter(!is.na(AwardeeAffiliation)) %>% 
      slice_head(n = 15)
    
    ggplot(top, aes(x = reorder(AwardeeAffiliation, n), y = n)) +
      geom_col() +
      coord_flip() +
      labs(x = "Affiliation (top 15)", y = "Count") +
      asa_gg()
  })
  
  output$copss_phd_school_plot <- renderPlot({
    df <- copss_f() %>% filter(!is.na(AwardeeHighestDegreeInstitution) & AwardeeHighestDegreeInstitution != "")
    validate(need(nrow(df) > 0, "No institution data after filtering."))
    
    top <- df %>%
      count(AwardeeHighestDegreeInstitution, sort = TRUE) %>%
      filter(!is.na(AwardeeHighestDegreeInstitution)) %>% 
      slice_head(n = 15)
    
    ggplot(top, aes(x = reorder(AwardeeHighestDegreeInstitution, n), y = n)) +
      geom_col() +
      coord_flip() +
      labs(x = "Highest Degree Inst. (top 15)", y = "Count") +
      asa_gg()
  })
  
  output$jsm_tbl <- renderDT({
    datatable(jsm_f() %>% 
                select(Year, HostCity, Theme, EventWebsite, PlenarySessionsWebcast) %>% 
                mutate(EventWebsite = ifelse(!is.na(EventWebsite) & EventWebsite != "",
                                             paste0('<a href="', EventWebsite,
                                                    '" target="_blank" rel="noopener noreferrer">Visit Site</a>'),""),
                  PlenarySessionsWebcast = ifelse(!is.na(PlenarySessionsWebcast) & PlenarySessionsWebcast != "",
                                                  paste0('<a href="', PlenarySessionsWebcast,
                                                         '" target="_blank" rel="noopener noreferrer">Watch Plenary</a>'),"")
                  ) %>% 
                rename(`Host City`=HostCity,`Event Website`=EventWebsite, 
                       `Plenary Sessions`=PlenarySessionsWebcast),
              escape=FALSE,
              options = list(pageLength = 20, scrollX = TRUE), rownames = FALSE)
  })
  
  output$jsm_year_plot <- renderPlot({
    df <- jsm_f() %>% filter(!is.na(Year))
    validate(need(nrow(df) > 0, "No JSM rows after filtering."))
    
    df %>%
      count(Year) %>%
      ggplot(aes(x = Year, y = n)) +
      geom_line() +
      labs(x = "Year", y = "Number of events") +
      asa_gg()
  })
  
  output$jsm_city_plot <- renderPlot({
    df <- jsm_f() %>% filter(!is.na(HostCity) & HostCity != "")
    validate(need(nrow(df) > 0, "No city data after filtering."))
    
    top <- df %>%
      count(HostCity, sort = TRUE) %>%
      slice_head(n = 15)
    
    ggplot(top, aes(x = reorder(HostCity, n), y = n)) +
      geom_col() +
      coord_flip() +
      labs(x = "Host city (top 15)", y = "Count") +
      asa_gg()
  })
  
  
  output$jsm_map <- renderLeaflet({
    df <- jsm_f() %>%
      filter(HostCountry %in% c("USA", "Canada"),
             !is.na(HostCity), HostCity != "")
    
    validate(need(nrow(df) > 0, "No JSM events available after filtering."))
    
    city_geo <- read_city_geocodes()
    
    # Tooltip table
    city_pts <- prep_city_tooltips(df, city_geo) %>%
      filter(!is.na(lat), !is.na(lon))
    
    validate(need(nrow(city_pts) > 0, "Coordinates are unavailable for the selected host cities."))
    
    # Base polygons: US states + Canada
    us_states <- tigris::states(cb = TRUE, year = 2022) %>%
      st_transform(4326)
    
    canada <- rnaturalearth::ne_countries(scale = "medium",
                                          country = "Canada",
                                          returnclass = "sf") %>%
      st_transform(4326)
    
    leaflet(options = leafletOptions(zoomControl = TRUE)) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addPolygons(data = us_states, weight = 1, fillOpacity = 0.05, color = "#555555") %>%
      addPolygons(data = canada, weight = 1, fillOpacity = 0.05, color = "#555555") %>%
      fitBounds(lng1 = -140, lat1 = 25, lng2 = -50, lat2 = 60) %>%
      addCircleMarkers(
        data = city_pts,
        lng = ~lon, lat = ~lat,
        radius = ~pmin(10, 4 * log1p(n_events)),  
        stroke = TRUE, weight = 1,
        fillOpacity = 0.8,
        popup = ~paste0(
          "<b>", HostCity,
          ifelse(HostState != "", paste0(", ", HostState), ""),
          "</b><br/>",
          HostCountry, "<br/>",
          "<b>Years:</b> ", years
        ),
        label = ~paste0(
          HostCity,
          ifelse(HostState != "", paste0(", ", HostState), ""),
          " (", HostCountry, ")"
        ),
        labelOptions = labelOptions(direction = "auto", opacity = 0.9)
      )
  })
  
  # -----------------------------
  # Awardee Spotlight
  # -----------------------------
  spotlight <- reactive({
    idx <- input$copss_tbl_rows_selected
    validate(need(length(idx) == 1, "Click a row in the COPSS Winners table to populate the Awardee Spotlight."))
    winners <- copss_f()
    req(idx <= nrow(winners))
    winners[idx, , drop = FALSE]
  })
  
  output$spotlight_header <- renderUI({
    sr <- spotlight()
    tags$div(
      tags$h4(sr$Awardee),
      tags$div(tags$strong("Award: "), sr$AwardName),
      tags$div(tags$strong("Year: "), sr$Year),
      tags$div(tags$strong("Institution: "), sr$AwardeeAffiliation)
    )
  })
  
  output$spotlight_links <- renderUI({
    sr <- spotlight()
    tags$div(
      tags$p(tags$a(href = sr$AwardeeGoogleScholar, target = "_blank", "Open Google Scholar profile")),
      tags$p(tags$a(href = sr$AwardPresentationStart, target = "_blank", "Open award video link"))
    )
  })
  
  output$spotlight_video <- renderUI({
    sr <- spotlight()
    embed <- build_youtube_embed(sr$AwardPresentationStart, sr$AwardPresentationEnd)
    validate(need(!is.null(embed), "No embeddable YouTube link found for this awardee."))
    
    tags$iframe(
      src = embed,
      width = "100%",
      height = "360",
      frameborder = "0",
      allow = "accelerometer; autoplay; clipboard-write; encrypted-media; gyroscope; picture-in-picture; web-share",
      allowfullscreen = NA
    )
  })
  
  output$spotlight_citation <- renderUI({
    sr <- spotlight()
    tags$div(style = "white-space: pre-wrap; line-height: 1.4;", sr$Citation %||% "")
  })
  
  oa_data <- reactive({
    sr <- spotlight()
    input$refresh_openalex
    author_id <- str_remove(sr$AwardeeOpenAlexID, "^https://openalex[.]org/")
    validate(need(!is.na(author_id) && str_detect(author_id, "^A[0-9]+$"),
                  "A verified OpenAlex profile is unavailable for this awardee."))
    works <- tryCatch(oa_get_works(author_id, years_back = input$oa_years_back),
                      error = function(e) NULL)
    validate(need(!is.null(works), "OpenAlex could not be reached. Try Refresh Publications."))
    list(works = works, collab = oa_top_collaborators(works, focal_id = author_id))
  })

  output$openalex_coverage <- renderUI({
    data <- tryCatch(oa_data(), shiny.silent.error = function(e) NULL)
    if (isTRUE(attr(data$works, "partial"))) {
      tags$p("Summaries use the first 10,000 works returned by OpenAlex.")
    }
  })

  output$spotlight_collab_plot <- renderPlot({
    d <- oa_data()$collab
    validate(need(nrow(d) > 0, "No collaborators were found for the selected period."))
    
    ggplot(d, aes(x = reorder(collaborator, n_joint), y = n_joint)) +
      geom_col() +
      coord_flip() +
      labs(x = "Collaborator", y = "Joint works (OpenAlex)") +
      asa_gg()
  })
  
  output$spotlight_pubs_tbl <- renderDT({
    works <- oa_data()$works
    validate(need(nrow(works) > 0, "No publications were found for the selected period."))
    
    top3 <- works %>% arrange(desc(citations)) %>% slice_head(n = 3) %>% mutate(tag = "Top cited")
    recent <- works %>% arrange(desc(publication_date)) %>% slice_head(n = 1) %>% mutate(tag = "Most recent")
    
    out <- bind_rows(top3, recent) %>%
      distinct(openalex_work_url, .keep_all = TRUE) %>%
      mutate(link = ifelse(!is.na(doi), doi, openalex_work_url)) %>%
      select(Tag=tag, Year=year, Citations=citations, Title=title, Link=link)
    
    
    datatable(out %>% 
                mutate(Link = ifelse(!is.na(Link) & Link!="",
                                     paste0('<a href="', Link,   
                                            '" target="_blank" rel="noopener noreferrer">',Link,'</a>'),"")
                ), 
              escape = c("Tag", "Year", "Citations", "Title"),
              options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  output$spotlight_profile <- renderUI({
    sr <- spotlight()
    works <- oa_data()$works
    
    most_recent <- works %>% arrange(desc(year)) %>% slice_head(n = 1)
    top_cited <- works %>% arrange(desc(citations)) %>% slice_head(n = 3)
    
    tags$div(
      tags$h5("Profile draft"),
      tags$p(tags$strong(sr$Awardee), " is the ", sr$Year, " recipient of ", sr$AwardName, "."),
      tags$p("Affiliation: ", sr$AwardeeAffiliation),
      tags$p("Google Scholar: ", tags$a(href = sr$AwardeeGoogleScholar, target = "_blank", "link")),
      tags$h6("Selected works (top cited, OpenAlex)"),
      tags$ul(lapply(top_cited$title, function(t) tags$li(t))),
      tags$h6("Most recent work (OpenAlex)"),
      tags$p(most_recent$title %||% "Not available")
    )
  })
}

shinyApp(ui, server)

