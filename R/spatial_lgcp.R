#' Spatial log-Gaussian Cox process model with INLA
#'
#' The spatial_lgcp has the objective of performing the spatial analysis with the log gaussian cox process model in order to predict the intensity of cases in urban and metropolitan endemic dengue locations in Mexico.
#'
#' @param dataset is the dengue geocoded dataset. It must contain the two coordinate columns named in `longitude` and `latitude` (decimal degrees, EPSG:4326) and the column of the date of onset of symptoms named in `onset` (class Date).
#' @param locality is the locality target.
#' @param cve_edo is the text id of the state..
#' @param longitude is the name of the column of the longitude in the geocoded dataset.
#' @param latitude is the name of the column of the latitude in the geocoded dataset.
#' @param onset is the name of the column of the date of onset of symptoms (class Date) in the geocoded dataset, default `"onset"`. It gives the column `year` of the outputs.
#' @param boundary_smooth distance in metres used to smooth the outline of the locality before the mesh is built (the outline is enlarged and reduced by this distance and simplified with this tolerance), default 100. INEGI outlines have vertices a few metres apart; without smoothing, a `cutoff` larger than that spacing deforms the outline and the interior of the locality is not refined. Use 0 to keep the outline as it is. Larger or more irregular localities may need a larger value.
#' @param outer_m width in metres of the outer extension of the mesh around the locality (non-convex hull of the smoothed outline), default 3000. It moves the edge of the mesh away from the locality to avoid the boundary effect; there the triangles are up to `2 * 111320 / k` m.
#' @param k controls the size of the triangles of the mesh with one number, as in `deneggs::mesh()`, but in metres: `max.edge = c(0.3, 2) * 111320 / k` and `cutoff = 0.1 * 111320 / k` (the degrees of `deneggs::mesh()` converted to metres, 1 degree = 111,320 m). The first value of `max.edge` is the largest side of the triangles inside the locality and the second in the outer extension. The larger `k`, the smaller the triangles; for example `k = 150` gives triangles up to 223 m inside the locality and 1,484 m outside, and a cutoff of 74 m.
#' @param plot logical; if `TRUE` the mesh (`gg_mesh`) is printed.
#' @param resolution is the side of the square cells in metres (for example 500 for cells of 500 x 500 m). The cells are built in EPSG:6372 (Mexico ITRF2008 / LCC). The three approaches use the same grid: a raster of `resolution` m over the locality (terra, EPSG:6372); "lattice" counts the cases in its cells, and "inlabru" and "simpson" predict on the centroids of the cells that touch the locality. In the three approaches the predicted intensity is given as cases expected per cell of `resolution` x `resolution` m and is also returned as that raster (`pred_raster`). Before version 0.2.0 it was given in decimal degrees: values below 1 stop the function with a message.
#' @param aproximation aproximation is the aproximation of the joint posterior of the marginals and hyperparameter. The options are "adaptative", "gaussian", "simplified.laplace" & "laplace".
#' @param integration integration is the integration strategy. The options are "auto","grid", "eb" & "ccd".
#' @param approach is algorithm for spatial Log Gaussian Cox Process. The option are "lattice", "inlabru" & "simpson" according to Illian 2012, Bachl et al 2018 & Simpson et al 2016,respectively.
#' @param cell_size deprecated and ignored. The approach "simpson" now predicts on the centroids of the cells of `resolution` m, as "lattice" and "inlabru".
#' @param name is the name of the palette.
#'
#' @details The locality, the cases and the mesh are projected to EPSG:6372
#'   (Mexico ITRF2008 / LCC, metres), so the triangles of the mesh, the cells
#'   and the areas of integration are in metres. The outputs with coordinates
#'   (`pred`, `lambda_sf`, `pred_sf`, `loc`) are returned in EPSG:4326. The
#'   size of the mesh (nodes and sides of the triangles in metres) is printed
#'   and returned in `mesh_info`.
#'
#' @return a list with several object.
#' @export
#'
spatial_lgcp <- function(dataset, locality, cve_edo,
                         longitude, latitude, onset = "onset",
                         k = NULL,
                         boundary_smooth = 100, outer_m = 3000,
                         plot = FALSE, resolution,
                         aproximation, integration, approach,
                         cell_size = NULL, name){

    rlang::check_installed(c("INLA", "fmesher", "terra", "sp"),
                           reason = "to use `spatial_lgcp()`.")
    approach <- match.arg(approach, c("lattice", "inlabru", "simpson"))
    if (!is.numeric(resolution) || length(resolution) != 1 || resolution < 1) {
        stop("`resolution` is now the side of the cell in metres (e.g. 500 for 500 x 500 m); ",
             "values below 1 look like decimal degrees, the unit used before.",
             call. = FALSE)
    }
    # mesh in metres: the formula of deneggs::mesh() with the degrees converted to metres
    if (is.null(k) || !is.numeric(k) || length(k) != 1 || k <= 0) {
        stop("give `k`, one positive value (e.g. k = 150).", call. = FALSE)
    }
    max_edge <- c(0.3, 2) * 111320 / k
    cutoff <- 0.1 * 111320 / k
    if (!is.numeric(boundary_smooth) || length(boundary_smooth) != 1 || boundary_smooth < 0) {
        stop("`boundary_smooth` must be one value >= 0 in metres.", call. = FALSE)
    }
    if (!is.numeric(outer_m) || length(outer_m) != 1 || outer_m <= 0) {
        stop("`outer_m` must be one positive value in metres.", call. = FALSE)
    }
    if(approach == "inlabru"){
        rlang::check_installed("inlabru",
                               reason = "to use `approach = \"inlabru\"`.")
    }
    if(approach == "simpson"){
        rlang::check_installed("Matrix",
                               reason = "to use `approach = \"simpson\"`.")
    }

    # Step 1.1 Generate Boundary ####
    extract_locality <- function(cve_edo, locality){
        rgeomex::loc_inegi19_mx |>
            dplyr::filter(CVE_ENT %in% c(cve_edo)) |>
            dplyr::filter(NOMGEO %in% c(rgeomex::find_most_similar_string(locality, unique(NOMGEO)))) |>
            sf::st_make_valid()
    }
    locality <- extract_locality(cve_edo = cve_edo ,
                            locality = locality)
    
 

    if(nrow(locality) > 1){
        # the geometry column must be named "geometry": inlabru matches it with
        # the domain of the mesh (st_as_sf() names it "x")
        loc <- sf::st_sf(geometry = sf::st_union(locality))

    } else {
        loc <-  locality
    }

    # Step 1.2 common grid of the three approaches: raster of resolution m (EPSG:6372) ####
    r_loc <- terra::rast(terra::vect(sf::st_transform(loc, 6372)),
                         resolution = resolution)
    # cells that touch the locality and their centroids (prediction points)
    r_in <- terra::rasterize(terra::vect(sf::st_transform(loc, 6372)), r_loc,
                             touches = TRUE)
    cells_in <- terra::cells(r_in)
    xy_in <- terra::xyFromCell(r_loc, cells_in)
    centroids_m <- data.frame(cell = cells_in, x = xy_in[, 1], y = xy_in[, 2]) |>
        sf::st_as_sf(coords = c("x", "y"), crs = 6372, remove = FALSE)
    # values on the common grid as a raster (NA outside the locality)
    to_raster <- function(cell, value, name) {
        r <- terra::rast(r_loc)
        r[] <- NA
        r[cell] <- value
        names(r) <- name
        r
    }
    if (!is.null(cell_size)) {
        message("`cell_size` is no longer used: the predictions are made on the ",
                "centroids of the cells of ", resolution, " m.")
    }



    # Step 2. spatial point pattern dataset ####
    # the coordinate columns are the ones named in `longitude` and `latitude`
    y <- dataset |>
        sf::st_as_sf(coords = c(longitude, latitude),
                     crs = 4326,
                     remove = FALSE)
    y <- y[loc,]
    if (nrow(y) == 0) {
        stop("There are no geocoded cases in the locality.", call. = FALSE)
    }

    x <- sf::as_Spatial(from = y, cast = TRUE)

    # Step 2.1 year of the cases, from the column named in onset ####
    if (!onset %in% names(dataset)) {
        stop("`dataset` has no column \"", onset, "\"; give in `onset` the name of ",
             "the column of the date of onset of symptoms.", call. = FALSE)
    }
    yrs <- sort(unique(lubridate::year(y[[onset]])))
    if (length(yrs) == 1) {
        year_cases <- yrs
    } else {
        warning("the cases of the locality span the years ",
                paste(yrs, collapse = ", "), "; the column `year` is set to NA.",
                call. = FALSE)
        year_cases <- NA_real_
    }

    # Step 3. locality and cases in metres (EPSG:6372) ####
    loc_m <- sf::st_transform(loc, 6372)
    y_m <- sf::st_transform(y, 6372)

    # Step 4. make the mesh in metres ####
    # Step 4.1 inner boundary: outline of the locality smoothed by boundary_smooth m
    inner <- sf::st_union(sf::st_geometry(loc_m))
    if (boundary_smooth > 0) {
        inner <- inner |>
            sf::st_buffer(boundary_smooth) |>
            sf::st_buffer(-boundary_smooth) |>
            sf::st_simplify(dTolerance = boundary_smooth) |>
            sf::st_make_valid()
        if (inherits(inner, "sfc_GEOMETRYCOLLECTION")) {
            inner <- sf::st_collection_extract(inner, "POLYGON")
        }
        inner <- sf::st_union(inner)
    }
    # Step 4.2 outer boundary: non-convex hull outer_m m around the inner boundary
    outer <- fmesher::fm_nonconvex_hull(sf::st_coordinates(inner)[, 1:2],
                                        convex = outer_m)
    # Step 4.3 the mesh ####
    mesh <- fmesher::fm_mesh_2d_inla(loc = sf::st_coordinates(y_m)[, 1:2],
                                     boundary = list(fmesher::fm_as_segm(inner), outer),
                                     max.edge = max_edge,
                                     cutoff = cutoff,
                                     crs = fmesher::fm_crs(loc_m))
    # Step 4.4 sides of the triangles inside and outside the locality (metres) ####
    tv <- mesh$graph$tv
    L <- mesh$loc
    tri_cen <- sf::st_as_sf(data.frame(x = rowMeans(cbind(L[tv[, 1], 1], L[tv[, 2], 1], L[tv[, 3], 1])),
                                       y = rowMeans(cbind(L[tv[, 1], 2], L[tv[, 2], 2], L[tv[, 3], 2]))),
                            coords = c("x", "y"), crs = 6372)
    tri_in <- lengths(sf::st_intersects(tri_cen, loc_m)) > 0
    tri_edge <- sqrt(rowSums((L[tv[, 1], 1:2] - L[tv[, 2], 1:2])^2))
    mesh_info <- data.frame(k = k,
                            nodes = mesh$n,
                            max_edge_inner_m = max_edge[1],
                            max_edge_outer_m = max_edge[2],
                            cutoff_m = cutoff,
                            boundary_smooth_m = boundary_smooth,
                            outer_m = outer_m,
                            vertices_outline = nrow(sf::st_coordinates(loc_m)),
                            vertices_smoothed = nrow(sf::st_coordinates(inner)),
                            edge_inner_median_m = round(stats::median(tri_edge[tri_in])),
                            edge_inner_max_m = round(max(tri_edge[tri_in])),
                            edge_outer_median_m = round(stats::median(tri_edge[!tri_in])),
                            edge_outer_max_m = round(max(tri_edge[!tri_in])))
    message("Mesh in metres (EPSG:6372): ", mesh$n, " nodes; triangles up to ",
            round(max_edge[1]), " m inside the locality and ",
            round(max_edge[2]), " m outside; nodes closer than ",
            round(cutoff), " m are joined; outline smoothed by ", boundary_smooth,
            " m and outer extension of ", outer_m, " m.")

    gg_mesh <- ggplot2::ggplot() +
        inlabru::gg(data = mesh) +
        ggplot2::geom_sf(data = y_m,
                         shape = 21,
                         fill = "tomato",
                         alpha = 0.7,
                         color= "white",
                         stroke = 1,
                         lwd = 3) +
        ggplot2::geom_sf(data = loc_m,
                         fill = NA,
                         colour = "blue",
                         linewidth = 0.8) +
        ggplot2::theme_void()
    if (isTRUE(plot)) print(gg_mesh)
    

    if(approach == "lattice"){
        # Steps 3-8. count the cases by cell and keep the cells of the locality ####
        lattice <- lgcp_lattice_grid(loc = loc,
                                     pts = y,
                                     resolution = resolution)
        grid <- lattice$grid
        nrow <- lattice$nrow
        ncol <- lattice$ncol

        # Step 9. define the formula ####
        grid$id2 <- grid$id
        formula <- Y ~ 1 +
            f(id, model="rw2d", nrow = nrow, ncol = ncol) +
            f(id2, model="iid")

        # Step 10. Run INLA ####
        res <- INLA::inla(formula,
                          family = "poisson",
                          data = sf::st_drop_geometry(grid),
                          E = cellarea,
                          control.predictor = list(compute = TRUE))

        # Step 11. Extract the spatially structured effect ####
        grid$respa <- res$summary.random$id[grid$id, "mean"]


        # Step 12. Extract the posterior mean of the unstructured random effect ####
        grid$reiid <- res$summary.random$id2[, "mean"]


        # Step 13. The mean and quantiles of the predicted intensity ####
        cellarea <- (resolution / 1000)^2   # area of the cell in km2
        grid$intensity <- round(res$summary.fitted.values[, "mean"] * cellarea, digits = 1)
        grid$LL <- round(res$summary.fitted.values[, "0.025quant"] * cellarea, digits = 1)
        grid$UL <- round(res$summary.fitted.values[, "0.975quant"] * cellarea, digits = 1)
        grid$year <- year_cases
        pred_raster <- to_raster(grid$cell, grid$intensity, "intensity")
        grid <- suppressWarnings(sf::st_intersection(grid,
                                                     sf::st_geometry(loc)))
        ###
        y <- grid
        map <- ggplot2::ggplot() +
            ggplot2::geom_sf(data = y,
                             ggplot2::aes(fill = intensity),
                             colour = "white",
                             lwd = 0.01) +
            ggplot2::geom_tile() +
            ggplot2::geom_sf(data = loc,
                             fill = NA,
                             col = "black",
                             lwd = .3) +
            ggplot2::scale_fill_distiller("Casos",
                                          palette = name,
                                          direction = 1) +
            cowplot::theme_map()

        ## Step 9. return the map and the prediction values ####
        multi_return <- function() {
            my_list <- list("data" = x,
                            "pred" = grid,
                            "loc" = loc,
                            "gg_mesh" = gg_mesh,
                            "mesh_info" = mesh_info,
                            "pred_raster" = pred_raster,
                            "map" = map)
            return(my_list)
        }
        multi_return()

    } else if(approach == "inlabru"){

        # Step 4. Define SPDE prior (range in metres) ####
        # P(range < 1113 m) = 0.01; 1113 m is the 0.01 degrees of the former prior
        matern <- INLA::inla.spde2.pcmatern(mesh,
                                            prior.sigma = c(0.1, 0.01),
                                            prior.range = c(0.01 * 111320, 0.01))
        # Step 5. define the formula (sf input; inlabru >= 2.12 no longer takes sp) ####
        cmp <- geometry ~ mySmooth(geometry,
                                   model = matern) + Intercept(1)

        # Step 6. fit the model ####
        mod <- inlabru::lgcp(components = cmp,
                             data = y_m,
                             samplers = loc_m,
                             domain = list(geometry = mesh),
                             options = list(control.inla = list(strategy = aproximation,
                                                                int.strategy = integration),
                                            control.compute = list(dic = TRUE,
                                                                   waic = TRUE)))
        # Step 7. predict the intensity on the centroids of the common grid ####
        lambda_m <- predict(mod, centroids_m, ~ exp(mySmooth + Intercept))

        # Step 7.1 intensity per m2 to cases expected per cell ####
        cell_m2 <- resolution^2
        lambda_m$intensity <- round(lambda_m$mean * cell_m2, digits = 1)
        lambda_m$LL <- round(lambda_m$q0.025 * cell_m2, digits = 1)
        lambda_m$UL <- round(lambda_m$q0.975 * cell_m2, digits = 1)
        lambda_m$year <- year_cases
        pred_raster <- to_raster(lambda_m$cell, lambda_m$intensity, "intensity")
        lambda_sf <- sf::st_transform(lambda_m, 4326)
        lambda_sf <- lambda_sf[locality, ]
        lambda <- sf::as_Spatial(lambda_sf)

        # Step 8. map of the predicted intensity (in metres) ####
        lambda_xy <- lambda_m |>
            sf::st_drop_geometry()
        map <- ggplot2::ggplot() +
            ggplot2::geom_tile(data = lambda_xy,
                               ggplot2::aes(x = x,
                                            y = y,
                                            fill = intensity),
                               width = resolution,
                               height = resolution) +
            ggplot2::geom_sf(data = loc_m,
                             fill = NA,
                             colour = "grey30") +
            ggplot2::scale_fill_distiller("Casos",
                                          palette = name,
                                          direction = 1) +
            cowplot::theme_map()

        # Step 9. return the map and the prediction values ####
        multi_return <- function() {
            my_list <- list("data" = y,
                            "gg_mesh" = gg_mesh,
                            "spp" = x,
                            "lambda_sp" = lambda,
                            "lambda_sf" = lambda_sf,
                            "locality" = locality,
                            "loc" = loc,
                            "mod" = mod,
                            "mesh" = mesh,
                            "mesh_info" = mesh_info,
                            "pred_raster" = pred_raster,
                            "map" = map,
                            "dics" = mod$dic$dic)
            return(my_list)
        }
        multi_return()


    } else if(approach == "simpson"){
        # Step 1. define the mesh ####

        # Step 2. dataset of location of points ####
        pts <- as.matrix(sf::st_coordinates(y_m)[, 1:2])

        # Step 3. dataset of the integration points in the mesh ####

        mesh.pts <- as.matrix(mesh$loc[, 1:2])

        # Step 4. expanded dataset

        allpts <- rbind(pts, mesh.pts)

        # Step 5. create the vertices and n points ####
        # Number of vertices in the mesh
        nv <- mesh$n
        # Number of points in the data
        n <- nrow(pts)


        # Step 6. Create SPDE ####
        spde <- INLA::inla.spde2.pcmatern(mesh = mesh,
                                          alpha = 2,
                                          prior.range = c(50, 0.9), # P(range < 50) = 0.9
                                          prior.sigma = c(1, 0.01)) # P(sigma > 10) = 0.01
        spde <- INLA::inla.spde2.matern(mesh = mesh,
                                        alpha = 2,
                                        constr = TRUE)

        # Step 7. calculate the weights associated with the mesh points ####

        # Step 7.1 Voronoi tiles of the mesh nodes clipped to the locality (m2) ####
        w <- lgcp_voronoi_weights(mesh_loc = mesh$loc,
                                  loc = loc_m)

        #Prepare data
        y.pp = rep(0:1, c(nv, n))
        e.pp = c(w, rep(0, n))

        lmat <- INLA::inla.spde.make.A(mesh, pts)
        imat <- Matrix::Diagonal(nv, rep(1, nv))


        # projector matrix we use for modeling ####
        A_mod <- rbind(imat, lmat)

        ## Step 4. Define the Spatial Field (w) ####
        w.index <- INLA::inla.spde.make.index(name = "w",
                                              n.spde = spde$n.spde)

        ## Step 5. Define the stack ####

        ## Step 5.1 Define the stack for the modelling ####
        stack_mod <- INLA::inla.stack(data = list(y = y.pp,
                                                  e = e.pp),
                                      A = list(A_mod, 1),
                                      effects = list(w = w.index,
                                                     Intercept = rep(1, nv + n)),
                                      tag = "fit")
        # Step 5.2 Define the stack for the prediction ####
        # 3.2.2 extract the coordinates of grid point prediction #####

        # centroids of the cells of the common grid
        p <- centroids_m

        # 3.2.3 make the projector matrix for use prediction ####
        A_pred <- INLA::inla.spde.make.A(mesh = mesh,
                                         loc =  sf::st_coordinates(p))

        ## Step 5.2 Define the stack for the prediction ####
        stack_pred <- INLA::inla.stack(tag  = "pred",
                                       data   = list(y = NA),
                                       A      = list(A_pred, 1),
                                       effect = list(w         = w.index,
                                                     Intercept = rep(1, nrow(sf::st_coordinates(p)))))

        ## Step 5.3 bind the each stack ####
        stack_full <- INLA::inla.stack(stack_mod, stack_pred)

        # Step  define the formula
        formula <-  y ~ 0 + Intercept +  f(w,
                                           #hyper = hyper1,
                                           model = spde)
        # Step . run the models ####

        mod <- INLA::inla(formula,
                          family = "poisson",
                          data = INLA::inla.stack.data(stack_full),
                          control.predictor = list(A = INLA::inla.stack.A(stack_full),
                                                   compute = TRUE,
                                                   link = 1),
                          control.compute = list(dic = TRUE,
                                                 waic = TRUE),
                          control.inla = list(strategy = aproximation,
                                              int.strategy = integration),
                          E = INLA::inla.stack.data(stack_full)$e)

        ##############

        ## Step 8.1 extract the index of predictions ####
        index <- INLA::inla.stack.index(stack = stack_full, tag = "pred")$data

        ## Step 8.2. extract the predictions ####
        p <- sf::st_drop_geometry(p)

        # intensity per m2 to cases expected per cell of resolution x resolution m
        cell_m2 <- resolution^2
        p$pred_mean <- mod$summary.fitted.values[index, "mean"] * cell_m2
        p$pred_sd <- mod$summary.fitted.values[index, "sd"] * cell_m2
        p$pred_ll <- mod$summary.fitted.values[index, "0.025quant"] * cell_m2
        p$pred_ul <- mod$summary.fitted.values[index, "0.975quant"] * cell_m2
        p$year <- year_cases
        pred_raster <- to_raster(p$cell, p$pred_mean, "pred_mean")

        # points in metres for the map; pred_sf and pred_df in EPSG:4326
        p_m <- p |>
            dplyr::mutate(X = x,
                          Y = y) |>
            sf::st_as_sf(coords = c("X", "Y"),
                         crs = 6372)
        p_xy <- p_m |>
            sf::st_drop_geometry()
        p_sf <- sf::st_transform(p_m, 4326)
        p_sf <- p_sf[locality,]
        p <- p_sf |>
            dplyr::mutate(x = sf::st_coordinates(p_sf)[, 1],
                          y = sf::st_coordinates(p_sf)[, 2]) |>
            sf::st_drop_geometry()

        map <- ggplot2::ggplot() +
            ggplot2::geom_tile(data = p_xy,
                               ggplot2::aes(fill = pred_mean,
                                            x = x,
                                            y = y),
                               width = resolution,
                               height = resolution) +
            ggplot2::geom_sf(data = loc_m,
                             fill = NA,
                             colour = "grey30") +
            ggplot2::scale_fill_distiller("Casos",
                                          palette = name,
                                          direction = 1) +
            cowplot::theme_map()

        # Step 8. return the map and the prediction values ####
        multi_return <- function() {
            my_list <- list("data" = y,
                            "pred_df" = p,
                            "pred_sf" = p_sf,
                            "gg_mesh" = gg_mesh,
                            "map" = map,
                            "spp" = x,
                            "locality" = locality,
                            "loc" = loc,
                            "loc_raster" = r_loc,
                            "mod" = mod,
                            "mesh" = mesh,
                            "mesh_info" = mesh_info,
                            "pred_raster" = pred_raster)
            return(my_list)
        }
        multi_return()

    } else {

    }
}
