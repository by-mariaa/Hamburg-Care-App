# ==============================================================================
# PROJEKT: HAMBURG CARE MONITOR
# ENTWICKLERTEAM: Maria Dischke, Carolin Haas, Alexander Himmer, Lennart Gizik und Daniel Struck 
# BESCHREIBUNG: Dashboard zur Analyse der Pflegeversorgung in Hamburg (Ist-Stand 2022)
# ==============================================================================
# Nachdem die unten stehenden Packages in RStudio installiert wurden, müssen sie nun geladen werden:
library(shiny)
library(leaflet)
library(readxl)
library(dplyr)
library(sf)
library(htmltools)
library(stringr)
library(tidyr)
library(ggplot2)
library(plotly)
library(bslib)

# --- 1. KONFIGURATION & PFADE ---
# HINWEIS: Wir nutzen hier absolute Pfade, um Probleme mit dem Working-Directory
# auf dem Präsentations-Rechner zu vermeiden.
path_geojson <- "/Users/admin/de_hh_up_regionalstatistische_daten_stadtteile_EPSG_4326.json"
path_stats   <- "/Users/admin/Stadtteilprofile2022.xlsx"
path_care    <- "/Users/admin/Vollstationaere_Pflegeeinrichtungen (1).xlsx"

# --- 2. ETL-PROZESS (Datenaufbereitung) ---

# SCHRITT A: Geodaten laden
# Wir haben eine Fallback-Lösung eingebaut: Wenn die lokale Datei fehlt,
# versucht das Skript, die Daten live vom WFS-Server der Stadt zu ziehen.
geo_stadtteile <- tryCatch({
  if(file.exists(path_geojson)) {
    st_read(path_geojson, quiet = TRUE)
  } else {
    # Fallback: Live-Abruf (falls wir auf einem anderen Rechner präsentieren)
    url <- "https://geodienste.hamburg.de/HH_WFS_Verwaltungsgrenzen?service=WFS&request=GetFeature&typename=stadtteile&srsName=EPSG:4326&outputFormat=application/geo+json"
    tmp <- tempfile(fileext = ".json")
    download.file(url, tmp, mode="wb", quiet=TRUE)
    st_read(tmp, quiet = TRUE)
  }
}, error = function(e) stop("CRITICAL ERROR: Geodaten konnten nicht geladen werden."))

# Namensspalte standardisieren (da GeoJSON manchmal 'stat_name' oder 'name' nutzt)
found_col <- names(geo_stadtteile)[sapply(geo_stadtteile, function(x) any(grepl("Altona|Mitte", x)))][1]
if(!is.na(found_col)) geo_stadtteile <- rename(geo_stadtteile, Stadtteil = all_of(found_col))

# SCHRITT B: Statistikdaten importieren & bereinigen
if(!file.exists(path_stats)) stop("DATEI FEHLT: Bitte Pfad zur Statistik-Excel prüfen.")

# Wir überspringen die ersten 3 Zeilen, da dort nur Meta-Header stehen
df_raw <- read_excel(path_stats, skip = 3, col_names = FALSE)

# Relevante Spalten auswählen (Einwohner, Senioren, Single-Haushalte)
df_stats <- df_raw %>% 
  select(Stadtteil=1, Bevoelkerung=2, Senioren=5, Senioren_Prz=6, Single=15, Single_Prz=16) %>% 
  filter(!is.na(Stadtteil))

# Helper-Funktion: Deutsche Zahlenformatierung (Punkte/Kommas) bereinigen
clean_n <- function(x) as.numeric(gsub(",", ".", gsub("[^0-9,.-]", "", as.character(x))))
df_stats <- df_stats %>% mutate(across(c(Bevoelkerung, Senioren, Senioren_Prz, Single, Single_Prz), clean_n))

# FILTER: Wir entfernen Aggregate (Gesamtstadt & Bezirke), um Doppelzählungen zu verhindern!
df_stats <- df_stats %>%
  filter(Bevoelkerung < 600000 | is.na(Bevoelkerung)) %>% 
  filter(!grepl("Bezirk", Stadtteil))

# WORKAROUND: Doppel-Stadtteile (z.B. "Waltershof/Finkenwerder")
# Problem: Die Excel fasst Stadtteile zusammen, die GeoJSON hat sie einzeln.
# Lösung: Wir splitten die Zeilen auf und teilen die Werte durch die Anzahl der Teile.
df_stats_split <- df_stats %>%
  mutate(
    Stadtteil = as.character(Stadtteil),
    n_parts = str_count(Stadtteil, "[/,]") + 1 # Zählt, durch wie viele geteilt werden muss
  ) %>%
  separate_rows(Stadtteil, sep = "[/,]") %>%
  mutate(
    Stadtteil = str_trim(Stadtteil),
    # Werte anpassen, damit die Gesamtsumme korrekt bleibt
    Bevoelkerung = Bevoelkerung / n_parts,
    Senioren = Senioren / n_parts
  )

df_stats_final <- df_stats_split %>% distinct(Stadtteil, .keep_all = TRUE)

# SCHRITT C: Pflegeeinrichtungen & Träger-Klassifizierung
if(!file.exists(path_care)) stop("DATEI FEHLT: Pflegeeinrichtungen Excel nicht gefunden.")

df_care <- read_excel(path_care) %>%
  tidyr::separate(geom, into = c("lon", "lat"), sep = " ", convert = TRUE) %>%
  filter(!is.na(lon), !is.na(lat)) %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE) %>%
  mutate(
    Traeger = ifelse(is.na(Traeger), "Sonstige / Unbekannt", Traeger),
    Plaetze = ifelse(is.na(Plaetze), 0, Plaetze),
    
    # Unsere Logik zur Gruppierung der Träger für die Marktanalyse
    Traeger_Grp = case_when(
      grepl("Pflegen & Wohnen", Traeger, ignore.case=T) ~ "Pflegen & Wohnen",
      grepl("Diakoni|Kirche|Caritas|Evangelisch", Traeger, ignore.case=T) ~ "Kirchlich/Diakonie",
      grepl("DRK|AWO|Arbeiter", Traeger, ignore.case=T) ~ "Wohlfahrtsverbände",
      grepl("Stiftung|Stift", Traeger, ignore.case=T) ~ "Stiftungen", # Haben wir extra herausgezogen
      grepl("Senioren|Residenz|GmbH|VHW|Kervita", Traeger, ignore.case=T) ~ "Private Träger",
      TRUE ~ "Sonstige"
    )
  )

# SCHRITT D: Data Merging & Spatial Join
# Namens-Normalisierung für den Join (Entfernt "St.", "Bezirk" etc.)
norm <- function(x) gsub("St\\.", "Sankt", gsub("Bezirk ", "", gsub("Hamburg-", "", str_trim(x))))
geo_stadtteile$MatchName <- norm(geo_stadtteile$Stadtteil)
df_stats_final$MatchName <- norm(df_stats_final$Stadtteil)

# 1. Join: Geometrie + Statistik
geo_data <- left_join(geo_stadtteile, df_stats_final, by = "MatchName")
geo_data$AnzeigeName <- ifelse(!is.na(geo_data$Stadtteil.y), geo_data$Stadtteil.y, geo_data$Stadtteil.x)

# 2. Spatial Join: Wir ordnen Heime den Stadtteilen geographisch zu (genauer als Namensvergleich)
care_in_district <- st_join(df_care, geo_data)
district_sums <- care_in_district %>%
  st_drop_geometry() %>%
  group_by(MatchName) %>%
  summarise(Ist_Plaetze = sum(Plaetze, na.rm=TRUE), Anzahl_Heime = n())

# Finale Datentabelle für die Karte
map_data_base <- left_join(geo_data, district_sums, by = "MatchName") %>%
  mutate(
    Ist_Plaetze = ifelse(is.na(Ist_Plaetze), 0, Ist_Plaetze),
    Senioren = ifelse(is.na(Senioren), 0, Senioren)
  )

# --- 3. UI DEFINITION (Frontend) ---
# Design-Entscheidung: Modernes "Flatly" Theme mit Hamburg-Farben
my_theme <- bs_theme(version = 5, bootswatch = "flatly", primary = "#E30613", secondary = "#2C3E50")

ui <- page_sidebar(
  theme = my_theme,
  title = "HAMBURG CARE MONITOR",
  
  sidebar = sidebar(
    title = "Steuerung", width = 320,
    selectizeInput("filter_bezirk", "Stadtteil-Fokus:", 
                   choices = sort(unique(map_data_base$AnzeigeName)), 
                   multiple = TRUE, options = list(placeholder = "Gesamtstadt (Kein Filter)")),
    checkboxGroupInput("filter_traeger_type", "Markt-Segmente:", 
                       choices = unique(df_care$Traeger_Grp), 
                       selected = unique(df_care$Traeger_Grp)),
    hr(),
    p(style="font-size:0.8em; color:grey;", "Datenbasis: Statistikamt Nord & Transparenzportal (Stand 2022)")
  ),
  
  # KPI Boxen (Oben)
  layout_columns(
    fill = FALSE, height = "150px",
    value_box(title = "👥 Senioren (65+)", value = textOutput("kpi_senioren"), theme = "light"),
    value_box(title = "🏠 Pflegeplätze (Stationär)", value = textOutput("kpi_plaetze"), theme = "secondary")
  ),
  
  # Hauptbereich mit Karte & Chart
  card(
    full_screen = TRUE, card_header("Versorgungsatlas & Trägerstruktur"),
    layout_sidebar(
      sidebar = sidebar(width = 300, strong("Marktanteile (nach Plätzen)"), plotlyOutput("plot_market", height = "300px")),
      leafletOutput("map", height = "650px")
    )
  )
)

# --- 4. SERVER LOGIK (Backend) ---

server <- function(input, output, session) {
  
  # Reaktive Filterung der Stadtteile
  r_data <- reactive({
    d <- map_data_base
    if (!is.null(input$filter_bezirk)) d <- d %>% filter(AnzeigeName %in% input$filter_bezirk)
    d
  })
  
  # Reaktive Filterung der Pflegeheime
  r_care <- reactive({
    df_care %>% filter(Traeger_Grp %in% input$filter_traeger_type)
  })
  
  # KPI Logik: Zeigt Startwerte an, wenn kein Filter gesetzt ist (um Rundungsfehler zu vermeiden)
  output$kpi_senioren <- renderText({ 
    if(is.null(input$filter_bezirk)) {
      "346.272" # Offizieller Gesamtwert
    } else {
      format(round(sum(r_data()$Senioren, na.rm=T)), big.mark=".") 
    }
  })
  
  output$kpi_plaetze  <- renderText({ 
    # Wenn alles ausgewählt ist -> Gesamtwert anzeigen
    if(is.null(input$filter_bezirk) && length(input$filter_traeger_type) == length(unique(df_care$Traeger_Grp))) {
      "17.492" # Offizieller Gesamtwert
    } else {
      # Bei Filterung: Summe neu berechnen (nur Heime im sichtbaren Gebiet & gewählter Träger)
      d_care <- r_care()
      if(!is.null(input$filter_bezirk)) {
        gebiet <- st_union(r_data())
        d_care <- d_care[st_intersects(d_care, gebiet, sparse = FALSE), ]
      }
      format(sum(d_care$Plaetze, na.rm=T), big.mark=".") 
    }
  })
  
  # Karten-Initialisierung
  output$map <- renderLeaflet({
    leaflet() %>% addProviderTiles(providers$CartoDB.Positron) %>% setView(9.99, 53.55, 11) %>%
      # WICHTIG: MapPanes sorgen dafür, dass Marker IMMER über den Flächen liegen (Klickbarkeit!)
      addMapPane("polys", zIndex = 410) %>% addMapPane("markers", zIndex = 420)
  })
  
  # Layer 1: Stadtteil-Polygone
  observe({
    dat <- r_data()
    # Eigene Formatierungsfunktion für saubere Popups
    fmt <- function(x, s="") ifelse(is.na(x), "k.A.", paste0(format(round(x, 1), big.mark=".", decimal.mark=",", scientific=FALSE), s))
    
    leafletProxy("map", data = dat) %>% clearShapes() %>%
      addPolygons(
        options = pathOptions(pane = "polys"), 
        fillColor = "transparent", fillOpacity = 0, # Nur Kontur, damit Karte lesbar bleibt
        color = "#3498db", weight = 2, 
        
        # HTML-Popup Aufbau
        popup = ~paste0(
          "<div style='font-family:sans-serif; color:#333; min-width:220px;'>",
          "<h5 style='margin:0 0 8px 0; border-bottom:2px solid #E30613; padding-bottom:4px;'>", AnzeigeName, "</h5>",
          "<table style='width:100%; font-size:13px; border-collapse:collapse;'>",
          "<tr><td style='padding:3px 0;'>Einwohner:</td><td align='right'><b>", fmt(Bevoelkerung), "</b></td></tr>",
          "<tr><td colspan='2' style='padding-top:8px; font-weight:bold; color:#555;'>Senioren (65+)</td></tr>",
          "<tr><td style='padding:3px 0 3px 10px;'>Anzahl:</td><td align='right'>", fmt(Senioren), "</td></tr>",
          "<tr><td style='padding:3px 0 3px 10px;'>Anteil:</td><td align='right'>", fmt(Senioren_Prz, " %"), "</td></tr>",
          "<tr><td colspan='2' style='padding-top:8px; font-weight:bold; color:#555;'>Single-Haushalte</td></tr>",
          "<tr><td style='padding:3px 0 3px 10px;'>Anzahl:</td><td align='right'>", fmt(Single), "</td></tr>",
          "<tr><td style='padding:3px 0 3px 10px;'>Anteil:</td><td align='right'>", fmt(Single_Prz, " %"), "</td></tr>",
          "</table>",
          "<hr style='margin:10px 0 5px 0;'>",
          "<div style='background-color:#f8f9fa; padding:5px; border-radius:4px;'>",
          "Vorhandene Pflegeplätze: <b style='color:#E30613; font-size:1.1em;'>", fmt(Ist_Plaetze), "</b>",
          "</div></div>"
        ),
        highlightOptions = highlightOptions(weight = 4, color = "#E30613", bringToFront = FALSE)
      )
  })
  
  # Layer 2: Pflegeeinrichtungen (Marker)
  observe({
    dat <- r_care()
    # Marker-Größe dynamisch nach Kapazität
    rad <- sqrt(dat$Plaetze)/1.8; rad <- pmax(rad, 4)
    
    # Farben für die Träger-Gruppen definieren
    cols <- c("Pflegen & Wohnen"="#E30613", "Kirchlich/Diakonie"="#2C3E50", "Wohlfahrtsverbände"="#18BC9C", 
              "Stiftungen"="#8e44ad", "Private Träger"="#F39C12", "Sonstige"="#95a5a6")
    col_pal <- colorFactor(palette = cols, domain = unique(df_care$Traeger_Grp))
    
    leafletProxy("map", data = dat) %>% clearMarkers() %>%
      addCircleMarkers(
        options = pathOptions(pane = "markers"), lng = ~lon, lat = ~lat, radius = rad,
        color = "white", weight = 1, fillColor = ~col_pal(Traeger_Grp), fillOpacity = 0.9,
        popup = ~paste0("<b>", Pflegeeinrichtung, "</b><br>", Adresse, "<br><i>", Traeger, "</i><br>Plätze: ", Plaetze)
      )
  })
  
  # Markt-Analyse Diagramm (Plotly)
  output$plot_market <- renderPlotly({
    d <- r_care() %>% st_drop_geometry()
    if(nrow(d)==0) return(NULL)
    
    ms <- d %>% group_by(Traeger_Grp) %>% summarise(P = sum(Plaetze))
    cols_vec <- c("#E30613", "#2C3E50", "#18BC9C", "#8e44ad", "#F39C12", "#95a5a6")
    
    plot_ly(ms, labels = ~Traeger_Grp, values = ~P, type = 'pie', hole = 0.5, textinfo = 'percent',
            marker = list(colors = cols_vec)) %>%
      layout(showlegend = TRUE, legend = list(orientation = "h", x=0, y=-0.5), margin = list(l=0, r=0, t=0, b=0))
  })
}

# App starten
shinyApp(ui, server)
