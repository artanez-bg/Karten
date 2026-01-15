#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

.libPaths("M:/R/library")
#install.packages("mapview", lib = "M:/R/library")

library(sf)
library(dplyr)
library(leaflet)
library(htmlwidgets)
library(leaflet.extras)
library(shiny)


#####################################

## Read shapefiles
vsg <- read_sf("N:\\4all.n3\\GIS\\vsg.shp")
zentroide <- read_sf("N:\\4all.n3\\SPA_Monitoring\\04_GIS\\Audiorecorder\\zentroide_ornitho_raster_epsg25832_.shp")
ornitho_raster <- read_sf("N:/4all.n3/GIS/Ornitho/ornitho_raster_hessen_epsg25832.shp")
#grenze_hessen <- read_sf("N:\\4all.n3\\GIS\\Hessen_Grenze_fein.shp")
staatswald <- read_sf("N:\\4all.n3\\GIS\\Wald\\Staatswald_epsg25832.shp")
forstamt <- read_sf("N:\\4all.n3\\GIS\\Wald\\Forstämter.shp")

## Transform to leaflet projection if needed
vsg <- st_transform(vsg, crs = '+proj=longlat +datum=WGS84')
zentroide <- st_transform(zentroide, crs = '+proj=longlat +datum=WGS84')
ornitho_raster <- st_transform(ornitho_raster, crs = '+proj=longlat +datum=WGS84')
#grenze_hessen <- st_transform(grenze_hessen, crs = '+proj=longlat +datum=WGS84')
staatswald <- st_transform(staatswald, crs = '+proj=longlat +datum=WGS84')
forstamt <- st_transform(forstamt, crs = '+proj=longlat +datum=WGS84')

## remove "nein" from zentroid
zentroide <- filter(zentroide, Auswahl_60 != 'nein')

# create the string for responsiveness that will be injected in the <head> section of the leaflet output html file. Note that the quotes were escaped using the backslash character : `\`.  
responsiveness = "\'<meta name=\"viewport\" content=\"width=device-width, initial-scale=1.0\">\'"

## create palette 
pal <- colorFactor(palette = c("#0000ff", "#fa19ec"#, "#f4fb21"
), domain = zentroide$Auswahl_60)
legend_colors <- pal(unique(zentroide$Auswahl_60))
legend_labels <- unique(zentroide$Auswahl_60)  # you can also set labels using a list with c()


# Define UI for application that draws a histogram
ui <- fluidPage(
  
  # Application title
  titlePanel("Karte Audiorecorder trackIT"),
  
  # Show map
  leafletOutput("karte",  height=900)
)

# Define server logic required to draw a histogram
server <- function(input, output) {
  
  output$karte <- renderLeaflet({
    leaflet() |> 
      
      # add different base maps, named provider tiles 
      addProviderTiles("Esri.WorldImagery", group = "Satellite") |> 
      addProviderTiles("OpenTopoMap", options = providerTileOptions(opacity = 0.5),
                       group = "OpenTopoMap") |> 
      # add base maps and your layers as a menu on the top left corner of your map 
      addLayersControl(
        baseGroups = c("Satellite", "Open Topo Map"),
        overlayGroups = c("Forstamt","Vogelschutzgebiet", "Staatswald", "Ornithoraster","Audiorecorder"),
        options = layersControlOptions(collapsed = FALSE),
        position = "topleft") |> 
      
      # set the view to center the world map on Hessen
      setView(lng = 9, lat = 50.5, zoom = 8.35) |> 
      
      # add the point shapefile 
      addCircleMarkers(data = zentroide, 
                       lat = st_coordinates(zentroide)[,2], 
                       lng = st_coordinates(zentroide)[,1], 
                       group = "Audiorecorder",
                       fillOpacity = 1,
                       radius = 5, 
                       color = ~pal(Auswahl_60),  
                       fillColor = ~pal(Auswahl_60), 
                       label=paste0(zentroide$Auswahl_60, " / Nr. ", zentroide$ID_PLACE)) |> 
      
      
      # add the polygon shapefiles 
      addPolygons(data = ornitho_raster, color = "black", weight = 0.3, fillOpacity = 0.01, group = "Ornithoraster")  |>
      addPolygons(data = forstamt, color = "#0f6c26", weight = 0.6, opacity = 1, group = "Forstamt", fillOpacity = 0.01, label = paste0("FA-",forstamt$FO_HR_NAME),
                  highlightOptions = highlightOptions(color = "#0f6c26", weight = 2, bringToFront = T))  |> 
      addPolygons(data = staatswald, color = "#07899c", weight = 0.55, opacity = 0.99, group = "Staatswald") |> 
      addPolygons(data = vsg, color = "orange", weight = 0.6, opacity = 1, fillOpacity = 0.3, label = paste0("VSG-",vsg$NAME), 
                  group = "Vogelschutzgebiet", highlightOptions = highlightOptions(color = "white", weight = 2, bringToFront = T)) |> 
      
      addScaleBar(position = "bottomleft") |>  
      
      # add a legend to the map
      addLegend(position = "topleft",
                colors = c("#0f6c26","#07899c","orange"),#, "#0000ff", "#fa19ec"),
                labels = c("Forstamt","Staatswald","Vogelschutzgebiet"), # "Standort Audiorecorder - alternativ","Standort Audiorecorder"),
                title = "Legende") |> 
      addLegend(position = "bottomright",
                colors = legend_colors,
                labels = c("Audiorecorder trackIT (65 Stk.)","Alternativstandort trackIT"),
                group = "Punkte",
                title = "Punkte: Audiorecorder Standorte") 
    
  })
}

# Run the application 
shinyApp(ui = ui, server = server)
