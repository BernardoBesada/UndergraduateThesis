library(ggplot2)
library(leaflet)
library(htmltools)
library(sf)

#reading shapefile
create_map_research <- function(data_research, data_scores){

    sp <- read_sf("www/RN_Municipios_2021.shp") %>% st_transform('+proj=longlat +datum=WGS84')

    bounding_box <- st_bbox(sp)

    #making sure both are in the same order
    nm_mun <- iconv(sp$NM_MUN, from = "UTF-8", to = "ASCII//TRANSLIT")
    cd_muns_or <- data_research[, "Alternative"]
    value_order <- match(nm_mun, cd_muns_or)

    #setting pallete
    mypalette <- colorNumeric(
        palette = "RdBu", domain = data_scores,
        na.color = "transparent"
    )

    sp <- sp %>% mutate(scores = data_scores[value_order])

    xmid <- (bounding_box[["xmax"]] + bounding_box[["xmin"]]) / 2
    ymid <- (bounding_box[["ymax"]] + bounding_box[["ymin"]]) / 2
    #plotting map
    m <- leaflet() %>%
        addTiles() %>%
        addPolygons(data = sp, fillColor = ~ mypalette(scores), stroke = TRUE, weight = 0.5, fillOpacity = 0.8,
                    label = paste(
                        "Alternative: ", sp$NM_MUN, "<br/>",
                        "Score: ", sprintf("%.3f", sp$scores), "<br/>",
                        sep = ""
                    ) %>% lapply(htmltools::HTML),
                    highlightOptions = highlightOptions(
                        weight = 5,
                        color = "#666",
                        fillOpacity = 1,
                        bringToFront = TRUE),
                    labelOptions = labelOptions(
                        style = list("font-weight" = "normal", padding = "3px 8px"),
                        textsize= "15px",
                        direction = "auto"
                    ))%>%
        fitBounds(lng1 = bounding_box[["xmax"]],
                    lat1 = bounding_box[["ymax"]],
                    lng2 = bounding_box[["xmin"]],
                    lat2 = bounding_box[["ymin"]])%>%
        setMaxBounds(lng1 = bounding_box[["xmax"]],
                    lat1 = bounding_box[["ymax"]],
                    lng2 = bounding_box[["xmin"]],
                    lat2 = bounding_box[["ymin"]])

    return(m)
}

create_map <- function(input_data, scores, sf_shapefile, id_name, name_name){
    bounding_box <- st_bbox(sf_shapefile)
    #making sure both are in the same order
    cd <- as.integer(as.data.frame(sf_shapefile)[, id_name])
    cd_or <- input_data[, id_name]
    value_order <- c()
    for(val in 1:length(cd)){
        value_order <- c(value_order, which(cd[val] == cd_or)[[1]])
    }

    #setting pallete
    mypalette <- colorNumeric(
        palette = "RdBu", domain = scores,
        na.color = "transparent"
    )

    label_txt <- paste(
        "Alternative: ", input_data[, name_name][value_order], "<br/>",
        "Score: ", sprintf("%.3f", scores[value_order]), "<br/>",
        sep = ""
    ) %>% lapply(htmltools::HTML)

    xmid <- (bounding_box[["xmax"]]-abs(bounding_box[["xmin"]]))/2
    ymid <- ( bounding_box[["ymax"]]-abs(bounding_box[["ymin"]]))/2
    #plotting map
    m <- leaflet(sf_shapefile) %>%
        addTiles() %>%
        addPolygons(fillColor = ~ mypalette(scores[value_order]), stroke = TRUE, weight = 0.5, fillOpacity = 0.8,
                    label = label_txt,
                    highlightOptions = highlightOptions(
                        weight = 5,
                        color = "#666",
                        fillOpacity = 1,
                        bringToFront = TRUE),
                    labelOptions = labelOptions(
                        style = list("font-weight" = "normal", padding = "3px 8px"),
                        textsize= "15px",
                        direction = "auto"
                    ))%>%
        fitBounds(lng1 = bounding_box[["xmax"]],
                    lat1 = bounding_box[["ymax"]],
                    lng2 = bounding_box[["xmin"]],
                    lat2 = bounding_box[["ymin"]])%>%
        setMaxBounds(lng1 = bounding_box[["xmax"]],
                    lat1 = bounding_box[["ymax"]],
                    lng2 = bounding_box[["xmin"]],
                    lat2 = bounding_box[["ymin"]])

    return(m)
}

