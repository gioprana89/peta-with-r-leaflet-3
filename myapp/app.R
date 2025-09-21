

#library(webr)


#library(plyr)
library(readxl)
#library(openxlsx)
#library(data.table)
library(shiny)
#library(shinyAce)
#source("chooser.R")

#library(lavaan)

#library(mnormt)
#library(curl)
#library(plspm)
library(shinycssloaders)
library(shiny)
library(scales)

library(DT)
library(data.table)

library(leaflet)
library(sf)


library(ggplot2)

library(dplyr)
library(tibble)



########################################
########UI (User Interface)#############
########################################

modul_peta_ui <- function(id) {
  
  
  
  ns <- NS(id)
  
  fluidPage(
  
    
    includeHTML("home.html"),
    
  #  br(),
   # br(),
    
    
  
  fluidRow(
    column(4,
           
           
           
           
           sliderInput(ns("kirim_weight_highlight"),      h4("Weight (highlight):",style="color:orange;text-shadow: -1px 0 black,
                                                                   0 1px black, 1px 0 black, 0 -1px black; text-align:left"), 0,10,2, step = 0.1 ),
           
           
           sliderInput(ns("kirim_fillOpacity_highlight"),      h4("FillOpacity (highlight):",style="color:orange;text-shadow: -1px 0 black,
                                                                   0 1px black, 1px 0 black, 0 -1px black; text-align:left"), 0,10,2, step = 0.1 ),
           
           
           
           br()
           
    ),
    
    
    
    column(4,
           
           
           
           sliderInput(ns("kirim_weight_polygon"),      h4("Weight (Polygon):",style="color:orange;text-shadow: -1px 0 black,
                                                                   0 1px black, 1px 0 black, 0 -1px black; text-align:left"), 0,10,2, step = 0.1 ),
           
           
           sliderInput(ns("kirim_fillOpacity_polygon"),      h4("FillOpacity (Polygon):",style="color:orange;text-shadow: -1px 0 black,
                                                                   0 1px black, 1px 0 black, 0 -1px black; text-align:left"), 0,10,2, step = 0.1 ),
           
           
           sliderInput(ns("kirim_opacity_polygon"),      h4("Opacity (Polygon):",style="color:orange;text-shadow: -1px 0 black,
                                                                   0 1px black, 1px 0 black, 0 -1px black; text-align:left"), 0,10,2, step = 0.1 ),
           
           
           
           br()
           
           
    ),
    
    
    
    column(4,
           
           sliderInput(ns("ukuran_marker"),      h4("Size of Marker:",style="color:orange;text-shadow: -1px 0 black,
                                                                   0 1px black, 1px 0 black, 0 -1px black; text-align:left"), 0,50,10, step = 0.1 ),
           
           
           
           
           radioButtons(ns("display_marker_popup"), h4("Display Marker & Popup:",style="color:orange;text-shadow: -1px 0 black,
                                                                                                              0 1px black, 1px 0 black, 0 -1px black; text-align:left"), c('No'='1','12px'='2','20px'='3','30px'='4'), inline=TRUE, selected = "2"   ),
           
           
           
           
           
           
           
           
           radioButtons(ns("select_klaster_variable"), h4("Cluster Variable:",style="color:orange;text-shadow: -1px 0 black,
                                                                                                              0 1px black, 1px 0 black, 0 -1px black; text-align:left"), c('Komoditas A'='1','Komoditas B'='2'), inline=TRUE, selected = "2"   ),
           
           
           
           
           
    )
    
    
  ),
  
  
  
  
  
  
  br(),
  
  
  shinycssloaders::withSpinner(leafletOutput(ns("mymap"), width = "100%", height = "900px"  )),
  
  
  
  
    
    
    
    br()
    
  ) #Akhir Fluidpage
  
  
} #Akhir dari modul_peta_ui

#Akhir dari modul_peta_ui
#Akhir dari modul_peta_ui
#Akhir dari modul_peta_ui
#Akhir dari modul_peta_ui











































































########################################
################Server##################
########################################



modul_peta_server <- function(input, output, session) {
  
  
  
  
  
  output$mymap <- renderLeaflet({
    
    
    
    
    kirim_weight_highlight = input$kirim_weight_highlight
    
    kirim_fillOpacity_highlight = input$kirim_fillOpacity_highlight
    
    
    
    
    kirim_weight_polygon = input$kirim_weight_polygon
    
    kirim_fillOpacity_polygon = input$kirim_fillOpacity_polygon
    
    kirim_opacity_polygon = input$kirim_opacity_polygon
    
    ukuran_marker = input$ukuran_marker
    
    display_marker_popup = input$display_marker_popup
    
    
    select_klaster_variable = input$select_klaster_variable
    
    
    shp_peta_indonesia <- st_read("shp indonesia dalam provinsi/prov.shp") 
    
    ambil_data <- read.table("data.txt", header = T, sep = "\t")
    
    
    
    warna_klaster = vector(mode = "character")
    
    komoditas = vector(mode = "numeric")
    
    
    warna_kategori = vector(mode = "character")
    keterangan = vector(mode = "character")
    judul = vector(mode = "character")
    
    
    if(select_klaster_variable == "1")
    {
      warna_klaster = ambil_data[,5]
      komoditas = ambil_data[,4]
      
      warna_kategori = c("yellow", "orange", "red")
      keterangan = c("Rendah","Sedang","Tinggi")
      judul = c("Komoditas A")
      
      
    }
    
    
    if(select_klaster_variable == "2")
    {
      warna_klaster = ambil_data[,7]
      komoditas = ambil_data[,6]
      
      warna_kategori = c("pink", "yellow", "green", "purple")
      keterangan = c("Rendah","Sedang","Tinggi", "Sangat Tinggi")
      judul = c("Komoditas B")
      
      
    }
    #warna = topo.colors(34)
    
    
    
    sf_cent <- st_centroid(shp_peta_indonesia)
    
    class(sf_cent)
    
    A = sf_cent[2]
    
    
    datakoordinat = st_coordinates(A)
    
    
    
    xlong = datakoordinat[,1]
    ylat = datakoordinat[,2]
    
    xlong = round(xlong, digits = 5)
    ylat = round(ylat, digits = 5)
    
    nama_wilayah = shp_peta_indonesia$NAME_1
    
    dframe = data.frame(xlong, ylat, nama_wilayah)
    
    
    
    
    
    
    
    tambah_marker <- makeIcon(
      iconUrl = c("www/marker2.gif"),
      iconWidth = ukuran_marker, iconHeight = ukuran_marker,
      # iconUrl = "www/9.png",
      #iconWidth = 32, iconHeight = 32
      
      #,
      #iconAnchorX = 22, iconAnchorY = 94,
      #shadowUrl = "www/6.png",
      #shadowWidth = 12, shadowHeight = 64,
      #shadowAnchorX = 4, shadowAnchorY = 62
    )
    
    
    
    
    
    
    
    P = leaflet(shp_peta_indonesia) %>%
      addTiles() %>%  
      setView(lng = 113.921327, lat = -0.789275, zoom = 06)%>%
      addPolygons(
        color = warna_klaster,
        weight = kirim_weight_polygon,
        opacity = kirim_opacity_polygon,
        dashArray = 0.5,
        fillOpacity = kirim_fillOpacity_polygon,
        
        
        
        
        
        highlight = highlightOptions(
          weight = kirim_weight_highlight,
          color = "red",
          dashArray = 0.5,
          fillOpacity = kirim_fillOpacity_highlight,
          bringToFront = TRUE),
        
        
        
        labelOptions = labelOptions(
          style = list("font-weight" = "normal", 
                       "padding" = "0px 0px",
                       "background-color" = "rgba(255, 0, 0, 0)",
                       "border-color" = "rgba(255, 0, 0, 0)",
                       "box-shadow" = "0px 0px rgba(0,0,0,0.25)"  ),
          "textsize" = "14px",
          "direction" = "auto"),
        
        
        
        label = paste0(nama_wilayah),
        
        
      )%>% addLegend("bottomright", 
                     colors = warna_kategori,
                     labels = keterangan,
                     title= paste0(judul),
                     opacity = 1)
    
    
    
    
    
    
    popup <- paste0("<center>",nama_wilayah,"<br>",komoditas,"</center>")
    
    
    
    
    
    if(display_marker_popup == '2')
    {
      
      qpal <- colorQuantile("RdYlBu", komoditas, n = 4)
      
      
      
      
      P = P %>%      addMarkers(
        lng = xlong, lat = ylat, 
        label = paste0(nama_wilayah," ",komoditas), 
        icon = tambah_marker,
        labelOptions = labelOptions(noHide = T, direction = "bottom",
                                    style = list(
                                      "color" = "blue",
                                      "font-family" = "serif",
                                      "font-style" = "italic",
                                      "box-shadow" = "0px 0px rgba(0,0,0,0.25)",
                                      "font-size" = "12px",
                                      "background-color" = "rgba(255, 0, 0, 0)",
                                      "border-color" = "rgba(255, 0, 0, 0)"
                                    ))) %>% addPopups(lng = xlong, lat = ylat,  popup =  popup,
                                                      popupOptions(closeButton = FALSE,
                                                                   
                                                                   style = popup
                                                      )
                                                      
                                                      
                                    )
      
      
      
      
      
      
    }
    
    
    
    
    
    
    if(display_marker_popup == '3')
    {
      
      P = P %>%      addMarkers(
        lng = xlong, lat = ylat, label = paste0(nama_wilayah,"\n",komoditas), icon = tambah_marker,
        labelOptions = labelOptions(noHide = T, direction = "bottom",
                                    style = list(
                                      "color" = "blue",
                                      "font-family" = "serif",
                                      "font-style" = "italic",
                                      "box-shadow" = "0px 0px rgba(0,0,0,0.25)",
                                      "font-size" = "20px",
                                      "background-color" = "rgba(255, 0, 0, 0)",
                                      "border-color" = "rgba(255, 0, 0, 0)"
                                    )))
      
      
      
      
      
      
    }
    
    
    
    if(display_marker_popup == '4')
    {
      
      P = P %>%      addMarkers(
        lng = xlong, lat = ylat, label = paste0(nama_wilayah,"\n",komoditas), icon = tambah_marker,
        labelOptions = labelOptions(noHide = T, direction = "bottom",
                                    style = list(
                                      "color" = "blue",
                                      "font-family" = "serif",
                                      "font-style" = "italic",
                                      "box-shadow" = "0px 0px rgba(0,0,0,0.25)",
                                      "font-size" = "30px",
                                      "background-color" = "rgba(255, 0, 0, 0)",
                                      "border-color" = "rgba(255, 0, 0, 0)"
                                    )))
      
      
      
      
      
      
    }
    
    
    
    
    
    
    
    print(P)
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
  })
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
} #akhir dari modul_peta_server

#akhir dari modul_peta_server
#akhir dari modul_peta_server
#akhir dari modul_peta_server

















































































ui <- fluidPage(
  
  
  #includeHTML("intro_home.html"),
  
  
  uiOutput("modul_peta"),
  
  
  br()
  
) #Akhir dari UI











server <- function(input, output) {
  
  
  
  
  
  output$modul_peta <- renderUI({
    
    
    
    #source("module//modul_peta.R")
    callModule(module = modul_peta_server, id = "modul_peta")
    modul_peta_ui(id = "modul_peta")
    
    
    
  })
  
  
  
  
  
  
  
  
  
  
  
} #Akhir dari server










shinyApp(ui, server)














