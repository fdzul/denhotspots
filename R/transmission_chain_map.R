#' Map of the transmission chains
#'
#' Applies the Knox test to the geocoded cases of a state or locality and maps
#' the space-time links (transmission chains) coloured by epidemiological week,
#' with the accumulated probable and confirmed cases and the cases of the last
#' four epidemiological weeks.
#'
#' @param geocoded_dataset is the dengue geocoded dataset.
#' @param cve_edo is the id of state.
#' @param locality is the target locality
#' @param case_status case status (column `ESTATUS_CASO` of SINAVE) of the
#'   cases used to build the transmission chains (Knox test and space-time
#'   links), as names or codes in any combination: "Probable" (1),
#'   "Confirmado" (2) and "Descartado" (3). Default
#'   `c("Probable", "Confirmado")`. It does not change the layers of the
#'   accumulated probable and confirmed cases, which are always mapped.
#' @param spatial_scale spatial scale of the Knox test and of the space-time
#'   links, in metres: two cases are linked when they are at most
#'   `spatial_scale` apart. Default 400 m (flight range of *Aedes aegypti*).
#'   Its abbreviation `ds` is also accepted.
#' @param temporal_scale temporal scale of the Knox test and of the
#'   space-time links, in days: two cases are linked when their dates of
#'   onset are at most `temporal_scale` apart. Default 21 days (intrinsic +
#'   extrinsic incubation periods), as in `densnv::mp_active_foci()`. Its
#'   abbreviation `dt` is also accepted.
#' @param n_sim number of Monte Carlo permutations of the Knox test. Default
#'   999, as in `densnv::mp_active_foci()`.
#' @param ref_date reference date (`Date` or `"YYYY-MM-DD"`) of the layer of
#'   active transmission. Default `NULL`, the latest date of onset of
#'   symptoms of the cases of the state or locality (the last date of the
#'   report).
#' @param active_transmission_days length, in days, of the window of active
#'   transmission: probable and confirmed cases with onset in the
#'   `active_transmission_days` days up to
#'   `ref_date` (both included). Default 28 days: the 21 days of the
#'   intrinsic and extrinsic incubation periods plus one week, so that the
#'   window covers the whole last epidemiological week of the report.
#' @param map_engine package used to draw the map: `"mapview"` (default),
#'   `"leaflet"` or `"mapgl"` (MapLibre). The three maps have the style of
#'   `densnv::mp_active_foci()`: five basemaps that can be turned on and off
#'   (Esri Dark Gray, Esri Light Gray, OpenStreetMap, World Imagery,
#'   OpenTopoMap), the layers in a collapsible control, one legend per layer
#'   (shown and hidden with its layer), popups and a button to return to the
#'   state or locality. The mapgl map opens with the Positron style of
#'   OpenFreeMap and the leaflet and mapview maps with Esri Light Gray; none
#'   of them needs an API key.
#' @param ... abbreviations and deprecated argument names, still accepted:
#'   `ds` (`spatial_scale`) and `dt` (`temporal_scale`); deprecated, with a
#'   warning: `dengue_cases` (now `case_status`), `sym` (now `n_sim`) and
#'   `active_days` (now `active_transmission_days`).
#' @author Felipe Antonio Dzul Manzanilla \email{felipe.dzul.m@gmail.com}
#' @return the map: a mapview, leaflet or mapgl object, by `map_engine`.
#' @export
#'
#' @examples 1+1
transmission_chains_map <-function(geocoded_dataset,
                                   cve_edo,
                                   locality,
                                   case_status = c("Probable", "Confirmado"),
                                   spatial_scale = 400,
                                   temporal_scale = 21,
                                   n_sim = 999,
                                   ref_date = NULL,
                                   active_transmission_days = 28,
                                   map_engine = c("mapview", "leaflet", "mapgl"),
                                   ...){
    # Step 0. abbreviations and deprecated argument names (homogenised names,
    # 22 Dec 2026) ####
    dots <- list(...)
    if("ds" %in% names(dots)) spatial_scale  <- dots$ds
    if("dt" %in% names(dots)) temporal_scale <- dots$dt
    old <- c(dengue_cases = "case_status", sym = "n_sim",
             active_days = "active_transmission_days")
    for(o in intersect(names(old), names(dots))){
        warning("'", o, "' is deprecated; use '", old[[o]], "'.", call. = FALSE)
        assign(old[[o]], dots[[o]])
    }
    dots <- dots[setdiff(names(dots), c("ds", "dt", names(old)))]
    if(length(dots) > 0){
        stop("unused argument(s): ", paste(names(dots), collapse = ", "))
    }
    map_engine <- match.arg(map_engine)
    rlang::check_installed(if(map_engine == "mapview") c("mapview", "leaflet") else map_engine,
                           reason = paste0("to draw the map with map_engine = \"", map_engine, "\"."))


    # Step 1. create the column onset and conver to sf object ####
    geocoded_dataset <- geocoded_dataset |>
        dplyr::mutate(onset = FEC_INI_SIGNOS_SINT) |>
        dplyr::mutate(x = long,
                      y = lat) |>
        sf::st_as_sf(coords = c("long", "lat"),
                     crs = 4326) |>
        dplyr::select(DES_MPO_RES,VEC_ID, onset, SEM, ESTATUS_CASO, x, y,
                      DENGUE_SER_TRIPLEX, DES_DIAG_FINAL, IDE_EDA_ANO) |>
        dplyr::mutate(ESTATUS_CASO = dplyr::case_when(ESTATUS_CASO == 1 ~ "Probable",
                                                      ESTATUS_CASO == 2 ~ "Confirmado",
                                                      ESTATUS_CASO == 3 ~ "Descartado",
                                                      TRUE ~ NA_character_))
    geocoded_dataset <- geocoded_dataset[rgeomex::AGEE_inegi19_mx |>
                                             dplyr::filter(CVE_ENT %in% c(cve_edo)), ]


    # Step 2. locality and cases of the transmission chains #####
    if(!is.null(locality)){
        extract_locality <- function(cve_edo, locality){
            rgeomex::loc_inegi19_mx |>
                dplyr::filter(CVE_ENT %in% c(cve_edo)) |>
                dplyr::filter(NOMGEO %in% c(rgeomex::find_most_similar_string(locality, unique(NOMGEO)))) |>
                sf::st_make_valid()
        }
        loc <- extract_locality(cve_edo = cve_edo,
                                locality = locality)
        geocoded_dataset <- geocoded_dataset[loc, ]
    }

    # case status used for the chains: names or codes, any combination
    codes <- c("1" = "Probable", "2" = "Confirmado", "3" = "Descartado")
    status <- tolower(as.character(case_status))
    status <- ifelse(status %in% names(codes), codes[status],
                     c(probable = "Probable", confirmado = "Confirmado",
                       descartado = "Descartado")[status])
    if(!all(status %in% codes)){
        stop("case_status must be Probable (1), Confirmado (2) or Descartado (3)",
             call. = FALSE)
    }
    x <- geocoded_dataset |>
        dplyr::filter(ESTATUS_CASO %in% status) |>
        dplyr::select(onset, VEC_ID, x, y, IDE_EDA_ANO, ESTATUS_CASO) |>
        sf::st_drop_geometry()

    # Step 3. apply the knox test
    knox_res <- knox_test(x = x,
                                  crs = 6372,
                                  spatial_scale = spatial_scale,    # metres
                                  temporal_scale = temporal_scale,  # days
                                  n_sim = n_sim,
                                  sp_link = FALSE, # for sf
                                  planar_coord = FALSE)
    # Step 4. calculate the week factor ####
    z <- knox_res$x |>
        dplyr::mutate(week = lubridate::epiweek(onset)) |>
        dplyr::mutate(week_factor = ifelse(week <= 10, "1-10",
                                           ifelse(week > 10 & week <= 20, "11-20",
                                                  ifelse(week > 20 & week <= 25, "21-25",
                                                         ifelse(week > 25 & week <= 30, "26-30",
                                                                ifelse(week > 30 & week <= 35, "31-35",
                                                                       ifelse(week > 35 & week <= 40, "36-40",
                                                                              ifelse(week > 40 & week <= 45, "41-45",
                                                                                     ifelse(week > 45 & week <= 53, "46-53",
                                                                                            NA))))))))) |>
        sf::st_as_sf(coords = c("x", "y"),
                     crs = 6372) |>
        sf::st_transform(crs = 4326)

    # Step 5. load the Space-Time link ####
    st_link <- knox_res$space_time_link |>
        sf::st_set_crs(value = 4326)

    # Step 6. extract the dengue cases of space links ####
    w <- z[st_link,] |>
        dplyr::mutate(week = lubridate::epiweek(onset)) |>
        dplyr::mutate(week_factor = ifelse(week <= 10, "1-10",
                                           ifelse(week > 10 & week <= 20, "11-20",
                                                  ifelse(week > 20 & week <= 25, "21-25",
                                                         ifelse(week > 25 & week <= 30, "26-30",
                                                                ifelse(week > 30 & week <= 35, "31-35",
                                                                       ifelse(week > 35 & week <= 40, "36-40",
                                                                              ifelse(week > 40 & week <= 45, "41-45",
                                                                                     ifelse(week > 45 & week <= 53, "46-53",
                                                                                            NA))))))))) %>%
        dplyr::mutate(x = sf::st_coordinates(geometry)[,1],
                      y = sf::st_coordinates(geometry)[,2])

    # Step 7. add the week  to space-time link  ####
    st_link_week <- sf::st_join(x = st_link,
                                y = w[, c("week_factor")])

    # Step 8. layers of the map ####
    # window of active transmission: active_transmission_days days up to ref_date
    ref_date <- if(is.null(ref_date)) max(as.Date(geocoded_dataset$onset), na.rm = TRUE) else as.Date(ref_date)
    lay <- c("Probables Acumulados",
             "Confirmados Acumulados",
             paste0("Transmisi\u00F3n Activa (Probables & Confirmados, ",
                    active_transmission_days, " d\u00EDas al ", format(ref_date, "%d/%m/%Y"), ")"),
             "Cadenas de Transmisi\u00F3n (Casos)",
             "Cadenas de Transmisi\u00F3n (Links)")
    col_lay <- c("#36C5F0", "#ECB22E", "#E01E5A")
    popup_case <- function(d){
        paste0("<b>", d$ESTATUS_CASO, "</b>",
               "<br>Inicio de s\u00EDntomas: ", d$onset,
               "<br>Semana epidemiol\u00F3gica: ", d$SEM)
    }
    pts <- list(
        geocoded_dataset |>
            dplyr::filter(ESTATUS_CASO == "Probable"),
        geocoded_dataset |>
            dplyr::filter(ESTATUS_CASO == "Confirmado") |>
            dplyr::filter(DES_DIAG_FINAL %in% c("DENGUE CON SIGNOS DE ALARMA",
                                                "DENGUE GRAVE",
                                                "DENGUE NO GRAVE")),
        geocoded_dataset |>
            dplyr::filter(ESTATUS_CASO %in% c("Probable", "Confirmado")) |>
            dplyr::filter(as.Date(onset) > ref_date - active_transmission_days,
                          as.Date(onset) <= ref_date))
    pts <- lapply(pts, function(d) dplyr::mutate(d, popup = popup_case(d)))
    names(pts) <- lay[1:3]

    # colours of the epidemiological weeks (fishualize, as before)
    weeks <- c("1-10", "11-20", "21-25", "26-30", "31-35", "36-40", "41-45", "46-53")
    wk <- weeks[weeks %in% unique(c(w$week_factor, st_link_week$week_factor))]
    pal_wk <- stats::setNames(fishualize::fish(n = length(wk),
                                               option = "Scarus_hoefleri",
                                               direction = -1), wk)
    w <- w |>
        dplyr::mutate(week_factor = factor(week_factor, levels = wk),
                      popup = paste0("<b>Caso en cadena de transmisi\u00F3n</b>",
                                     "<br>Inicio de s\u00EDntomas: ", onset,
                                     "<br>Semanas: ", week_factor))
    st_link_week <- st_link_week |>
        dplyr::filter(!is.na(week_factor)) |>
        dplyr::mutate(week_factor = factor(week_factor, levels = wk))

    # one legend per layer, so that each legend is shown or hidden with its
    # layer in the layers control
    lay_leg3 <- paste0("Transmisi\u00F3n Activa<br>(Probables & Confirmados, ",
                       active_transmission_days, " d\u00EDas al ",
                       format(ref_date, "%d/%m/%Y"), ")")
    legs <- list(
        list(title = lay[1], values = lay[1], colors = col_lay[1]),
        list(title = lay[2], values = lay[2], colors = col_lay[2]),
        # active transmission and chains: legend text in two lines, so that
        # the legend does not cover the map
        list(title = lay_leg3, values = lay_leg3, colors = col_lay[3]),
        list(title = "Cadenas de transmisi\u00F3n<br>(semana epidemiol\u00F3gica)",
             values = paste("Semanas", wk), colors = unname(pal_wk)))

    basemaps <- list(
        "Esri Dark Gray"  = list(tiles = "https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/World_Dark_Gray_Base/MapServer/tile/{z}/{y}/{x}",
                                 attribution = "Tiles &copy; Esri"),
        "Esri Light Gray" = list(tiles = "https://server.arcgisonline.com/ArcGIS/rest/services/Canvas/World_Light_Gray_Base/MapServer/tile/{z}/{y}/{x}",
                                 attribution = "Tiles &copy; Esri"),
        "OpenStreetMap"   = list(tiles = "https://tile.openstreetmap.org/{z}/{x}/{y}.png",
                                 attribution = "&copy; OpenStreetMap contributors"),
        "World Imagery"   = list(tiles = "https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}",
                                 attribution = "Tiles &copy; Esri"),
        "OpenTopoMap"     = list(tiles = "https://a.tile.opentopomap.org/{z}/{x}/{y}.png",
                                 attribution = "&copy; OpenStreetMap contributors, SRTM | &copy; OpenTopoMap (CC-BY-SA)"))
    bb <- as.numeric(sf::st_bbox(geocoded_dataset))
    # bounds for the home button, written with "." as the decimal mark
    # whatever the locale ([[lat_min, lon_min], [lat_max, lon_max]])
    bb_js <- paste0("[", as.character(bb[2]), ", ", as.character(bb[1]), "], [",
                    as.character(bb[4]), ", ", as.character(bb[3]), "]")
    has <- c(vapply(pts, nrow, integer(1)) > 0, nrow(w) > 0, nrow(st_link_week) > 0)
    names(has) <- lay

    # Step 9. leaflet and mapview ####
    add_style <- function(lf){
        for(nm in names(basemaps)){
            lf <- leaflet::addTiles(lf, urlTemplate = basemaps[[nm]]$tiles,
                                    attribution = basemaps[[nm]]$attribution,
                                    group = nm)
        }
        # home: back to the extent of the state or locality (below the zoom,
        # above the legends)
        lf <- leaflet::addEasyButton(lf, leaflet::easyButton(
            icon = "fa-home", title = "Extensi\u00F3n del \u00E1rea",
            position = "topleft",
            onClick = htmlwidgets::JS(paste0(
                "function(btn, map){ map.fitBounds([", bb_js, "]); }"))))
        for(i in seq_along(legs)){
            if(has[i]) lf <- leaflet::addLegend(lf, position = "topleft",
                                                colors = legs[[i]]$colors,
                                                labels = legs[[i]]$values,
                                                title = if(i == 4) legs[[i]]$title else NULL,
                                                opacity = 1, group = lay[i])
        }
        lf <- lf |>
            leaflet::hideGroup(setdiff(names(basemaps), "Esri Light Gray")) |>
            leaflet::addScaleBar(position = "bottomleft") |>
            leaflet::addLayersControl(baseGroups = names(basemaps),
                                      overlayGroups = lay[has],
                                      position = "topright",
                                      options = leaflet::layersControlOptions(collapsed = TRUE))
        if(requireNamespace("leaflet.extras", quietly = TRUE)){
            lf <- leaflet.extras::addFullscreenControl(lf, position = "topleft")
        }
        lf
    }

    if(map_engine == "leaflet"){
        m <- leaflet::leaflet()
        for(i in 1:3){
            if(has[i]) m <- m |>
                leaflet::addCircleMarkers(data = pts[[i]], radius = 4,
                                          fillColor = col_lay[i], fillOpacity = 0.5,
                                          color = "white", weight = 0.8,
                                          popup = ~popup, group = lay[i])
        }
        if(has[5]) m <- m |>
            leaflet::addPolylines(data = st_link_week, weight = 1.5, opacity = 0.9,
                                  color = unname(pal_wk[as.character(st_link_week$week_factor)]),
                                  group = lay[5])
        if(has[4]) m <- m |>
            leaflet::addCircleMarkers(data = w, radius = 5, fillOpacity = 1,
                                      fillColor = unname(pal_wk[as.character(w$week_factor)]),
                                      color = "white", weight = 0.8,
                                      popup = ~popup, group = lay[4])
        m <- m |>
            add_style() |>
            leaflet::fitBounds(bb[1], bb[2], bb[3], bb[4])
    }

    if(map_engine == "mapview"){
        mv <- list()
        for(i in 1:3){
            if(has[i]) mv[[length(mv) + 1]] <- mapview::mapview(
                pts[[i]], col.regions = col_lay[i], alpha.regions = 0.5,
                color = "white", layer.name = lay[i], legend = FALSE,
                popup = pts[[i]]$popup, label = FALSE, homebutton = FALSE,
                map.types = "Esri.WorldGrayCanvas")
        }
        m <- if(length(mv) > 0) Reduce(`+`, mv) else
            mapview::mapview(map.types = "Esri.WorldGrayCanvas")
        # the chains (coloured by week) are added with leaflet, with the colour
        # of each link and case given directly: mapview's zcol does not keep
        # the colour of each class when some classes are absent
        if(has[5]) m@map <- m@map |>
            leaflet::addPolylines(data = st_link_week, weight = 1.5, opacity = 0.9,
                                  color = unname(pal_wk[as.character(st_link_week$week_factor)]),
                                  group = lay[5])
        if(has[4]) m@map <- m@map |>
            leaflet::addCircleMarkers(data = w, radius = 5, fillOpacity = 1,
                                      fillColor = unname(pal_wk[as.character(w$week_factor)]),
                                      color = "white", weight = 0.8,
                                      popup = ~popup, group = lay[4])
        # remove the layers control, scale bar and home button of mapview,
        # so that the map has only the controls of the common style
        m@map$x$calls <- Filter(function(cl) !cl$method %in% c("addLayersControl",
                                                               "addScaleBar",
                                                               "addHomeButton"),
                                m@map$x$calls)
        m@map <- add_style(m@map)
    }

    # Step 10. mapgl (MapLibre) ####
    if(map_engine == "mapgl"){
        m <- mapgl::maplibre(style = "https://tiles.openfreemap.org/styles/positron",
                             bounds = bb, projection = "mercator")
        for(nm in names(basemaps)){
            m <- m |>
                mapgl::add_raster_source(id = paste0("src_", nm),
                                         tiles = basemaps[[nm]]$tiles, tileSize = 256,
                                         attribution = basemaps[[nm]]$attribution) |>
                mapgl::add_raster_layer(id = nm, source = paste0("src_", nm),
                                        visibility = "none")
        }
        ids <- c("probables", "confirmados", "activa", "cadenas-casos", "cadenas-links")
        for(i in 1:3){
            if(has[i]) m <- m |>
                mapgl::add_source(id = ids[i], data = pts[[i]] |> dplyr::select(popup)) |>
                mapgl::add_circle_layer(id = ids[i], source = ids[i],
                                        circle_radius = 4, circle_color = col_lay[i],
                                        circle_opacity = 0.5,
                                        circle_stroke_color = "white",
                                        circle_stroke_width = 0.8, popup = "popup")
        }
        if(has[5]) m <- m |>
            mapgl::add_source(id = ids[5], data = st_link_week |>
                                  dplyr::mutate(week_factor = as.character(week_factor)) |>
                                  dplyr::select(week_factor)) |>
            mapgl::add_line_layer(id = ids[5], source = ids[5], line_width = 1.5,
                                  line_color = mapgl::match_expr(column = "week_factor",
                                                                 values = wk,
                                                                 stops = unname(pal_wk),
                                                                 default = "gray"))
        if(has[4]) m <- m |>
            mapgl::add_source(id = ids[4], data = w |>
                                  dplyr::mutate(week_factor = as.character(week_factor)) |>
                                  dplyr::select(week_factor, popup)) |>
            mapgl::add_circle_layer(id = ids[4], source = ids[4], circle_radius = 5,
                                    circle_color = mapgl::match_expr(column = "week_factor",
                                                                     values = wk,
                                                                     stops = unname(pal_wk),
                                                                     default = "gray"),
                                    circle_stroke_color = "white",
                                    circle_stroke_width = 0.8, popup = "popup")
        lay_ctrl <- stats::setNames(as.list(ids[has]), lay[has])
        # one layer id per legend (the layers control looks for one id): the
        # legend of the chains goes with the layer of their cases, or with the
        # links if there are no cases
        leg_ids <- list(ids[1], ids[2], ids[3], if(has[4]) ids[4] else ids[5])
        first <- TRUE
        for(i in seq_along(legs)){
            if(has[i]){
                m <- mapgl::add_categorical_legend(m,
                                                   legend_title = legs[[i]]$title,
                                                   values = legs[[i]]$values,
                                                   colors = legs[[i]]$colors,
                                                   patch_shape = "circle",
                                                   position = "top-left",
                                                   layer_id = leg_ids[[i]],
                                                   draggable = TRUE,
                                                   add = !first)
                first <- FALSE
            }
        }
        m <- m |>
            # zoom, fullscreen and home buttons at the top left, left of the
            # legends
            mapgl::add_navigation_control(position = "top-left") |>
            mapgl::add_fullscreen_control(position = "top-left") |>
            mapgl::add_reset_control(position = "top-left") |>
            mapgl::add_globe_control() |>
            mapgl::add_scale_control(position = "bottom-left") |>
            mapgl::add_layers_control(
                position = "top-right", collapsible = TRUE,
                layers = c(as.list(stats::setNames(names(basemaps), names(basemaps))),
                           lay_ctrl))
        # layers control: wider only when it is open (closed, only its icon),
        # with a scroll bar when the list is longer than the map (the
        # !important outranks mapgl's own 500 px rule). Legends of the top
        # left: 40 px from the edge (right of the buttons), also when the
        # first one is hidden (the :is() selector outranks mapgl's own rule;
        # a dragged legend keeps the position given by the drag)
        m <- htmlwidgets::prependContent(m, htmltools::tags$style(htmltools::HTML(
            ".layers-control.open {width: 220px !important;}
             .layers-control.collapsible.open .layers-list {
                 max-height: calc(100vh - 140px) !important; overflow-y: auto;}
             .mapboxgl-legend.top-left:is(.top-left, #mapgl-no-id) {left: 40px;}")))
    }

    m
}
