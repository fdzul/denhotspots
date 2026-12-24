#' Knox test of space-time interaction
#'
#' @description Tests whether the cases are closer in space and time than
#'   expected if space and time were independent (Knox 1964), and returns the
#'   pairs of cases close in both (the space-time links that form the
#'   transmission chains).
#'
#' @param x a data frame with the coordinates of the cases (`x`, `y`) and the
#'   date of onset of symptoms (`onset`, a `Date` or a number).
#' @param crs the projected coordinate reference system, in metres, used to
#'   measure the distances. Default 6372 (EPSG:6372, Mexico ITRF2008 / LCC),
#'   whose distance error is below 1 % in all of Mexico (see Details). Use
#'   `NULL` with `planar_coord = TRUE` when the coordinates are already planar
#'   and no map of the links is needed.
#' @param temporal_scale the temporal scale: two cases are close in time when
#'   their onsets are at most `temporal_scale` apart (days if `onset` is a
#'   `Date`). Its abbreviation `dt` is also accepted.
#' @param spatial_scale the spatial scale: two cases are close in space when
#'   they are at most `spatial_scale` apart (units of `crs`, or of the
#'   coordinates if `planar_coord = TRUE`). Its abbreviation `ds` is also
#'   accepted.
#' @param n_sim the number of Monte Carlo permutations (before `sym`).
#' @param sp_link logical. If `TRUE` the space-time links are built with sp,
#'   else with sf.
#' @param planar_coord logical. If `FALSE`, `x` and `y` are longitude and
#'   latitude (EPSG:4326) and are projected to `crs`; if `TRUE`, they are
#'   already planar coordinates.
#' @return A list with four elements:
#'   - `knox`, a list with the test:
#'     \describe{
#'       \item{knox}{Knox statistic: number of pairs of cases close in space and time.}
#'       \item{p_value}{Monte Carlo p-value, \eqn{(m + 1)/(n_sim + 1)}, where \eqn{m} is
#'         the number of permutations of the onsets with at least `knox` pairs.}
#'       \item{RR}{observed pairs divided by the mean of the permutations.}
#'       \item{expected}{expected pairs, `pairs_space * pairs_time / pairs` (Knox 1964; Tango 2010).}
#'       \item{RR_expected}{observed pairs divided by `expected`.}
#'       \item{p_poisson}{Poisson mid-p-value of `knox` with mean `expected`, as in Tango (2010).}
#'       \item{pairs}{total number of pairs of cases, \eqn{n(n - 1)/2}.}
#'       \item{pairs_space}{pairs of cases close in space.}
#'       \item{pairs_time}{pairs of cases close in time.}
#'     }
#'   - `st_link`, a data frame with one row per space-time link and the
#'     coordinates of its two cases (`Xo`, `Yo`, `Xd`, `Yd`) and their rows in
#'     `x` (`case_o`, `case_d`).
#'   - `x`, the cases with the planar coordinates.
#'   - `space_time_link`, an sf object (LINESTRING, EPSG:4326) with the
#'     space-time links.
#'   - `crs`, the projection used for the distances.
#' @export
#' @author Felipe Antonio Dzul Manzanilla \email{felipe.dzul.m@gmail.com}
#' @seealso [kaposi_uganda] for the example of Tango (2010), and
#'   [transmission_chains_map()].
#' @references Knox EG (1964). The detection of space-time interactions.
#'   *Journal of the Royal Statistical Society, Series C*, 13(1), 25-30.
#'
#'   Tango T (2010). *Statistical Methods for Disease Clustering*. Springer.
#' @details Two cases are close in space when their distance is at most
#'   `spatial_scale` (`ds`), and close in time when their onsets are at most
#'   `temporal_scale` (`dt`) apart, as in the
#'   tables of Tango (2010). The test gives two p-values: the Monte Carlo
#'   p-value (the onsets are permuted among the cases `n_sim` times), and the
#'   Poisson mid-p-value used by Knox (1964) and Tango (2010), which is an
#'   approximation that can be misleading when the expected number of pairs is
#'   not small (Barton and David 1966).
#'
#'   The default projection, EPSG:6372, keeps the distances within 1 % of the
#'   distances on the ground in the dengue areas of Mexico (Tapachula +0.57 %,
#'   Oaxaca +0.07 %, Guadalajara -0.43 %, Merida -0.45 %, Monterrey -0.48 %,
#'   Hermosillo -0.07 %, Tijuana +0.71 %), whereas Web Mercator (EPSG:3857)
#'   lengthens them by 3.5 % to 18.6 % and `"+proj=eqc"` by up to 7 % at the
#'   latitude of Guadalajara.
#' @examples
#' # Kaposi's sarcoma in Uganda (Tango 2010, Table 7.7): 5 km and same year
#' k <- knox_test(x = kaposi_uganda, crs = NULL, spatial_scale = 5, temporal_scale = 0, n_sim = 999,
#'                sp_link = FALSE, planar_coord = TRUE)
#' k$knox
knox_test <- function(x, crs = 6372, temporal_scale, spatial_scale, n_sim, sp_link,
                      planar_coord, ...){
    # step 0. abbreviations and deprecated argument name (homogenised names,
    # 22 Dec 2026) ####
    dots <- list(...)
    if("ds" %in% names(dots)) spatial_scale  <- dots$ds
    if("dt" %in% names(dots)) temporal_scale <- dots$dt
    dots$ds <- NULL
    dots$dt <- NULL
    if("sym" %in% names(dots)){
        warning("'sym' is deprecated; use 'n_sim'.", call. = FALSE)
        n_sim <- dots$sym
        dots$sym <- NULL
    }
    if(length(dots) > 0){
        stop("unused argument(s): ", paste(names(dots), collapse = ", "))
    }

    # step 1. project the coordinates ####
    if(planar_coord == FALSE){
        x <- x |>
            sf::st_as_sf(coords = c("x", "y"),
                         crs = 4326) |>
            sf::st_transform(crs = crs) |>
            dplyr::mutate(x = sf::st_coordinates(geometry)[,1],
                          y = sf::st_coordinates(geometry)[,2]) |>
            sf::st_drop_geometry()
    }

    # step 2. Knox test (Monte Carlo and Poisson) ####
    set.seed(123456)
    res <- .knox_core(x = x$x, y = x$y, time = x$onset,
                      ds = spatial_scale, dt = temporal_scale, n_sim = n_sim)
    knox <- res$stat

    # step 3. the origin-destination dataset of the space-time links ####
    st_link <- data.frame(Xo = x$x[res$i], Yo = x$y[res$i],
                          Xd = x$x[res$j], Yd = x$y[res$j],
                          case_o = res$i, case_d = res$j)

    # step 4. built the space-time link ####
    if(is.null(crs)){
        space_time_link <- NULL
    } else if(sp_link == TRUE){
        rlang::check_installed("sp", reason = "to use `sp_link = TRUE`.")
        l <- list()
        for (i in seq_len(nrow(st_link))) {
            l[[i]] <- with(st_link[i,],sp::Lines(sp::Line(cbind(c(Xo,Xd),
                                                                c(Yo,Yd))),
                                                 ID = i))
        }
        id <- data.frame(id = seq_len(nrow(st_link)))
        shape <- sp::SpatialLines(l)
        shape.line.df <- sp::SpatialLinesDataFrame(shape,id,match.ID = TRUE)
        space_time_link <- sf::st_as_sf(shape.line.df) |>
            sf::st_set_crs(crs) |>
            sf::st_transform(crs = 4326)
    } else{
        lines <- lapply(seq_len(nrow(st_link)), function(k) {
            sf::st_linestring(matrix(c(st_link$Xo[k], st_link$Xd[k],
                                       st_link$Yo[k], st_link$Yd[k]), ncol = 2))
        })
        space_time_link <- sf::st_sf(id = seq_len(nrow(st_link)),
                                     x = sf::st_sfc(lines, crs = crs)) |>
            sf::st_transform(4326)
    }

    # step 5. return the knox test, o-d dataset and space-time link ####
    list("knox" = knox,
         "st_link" = st_link,
         "x" = x,
         "space_time_link" = space_time_link,
         "crs" = crs)
}

# Knox statistic, Monte Carlo and Poisson p-values, and the pairs of cases
# close in space and time. Only the pairs close in space are kept (a spatial
# index finds them), so the permutations do not need the n x n matrices.
.knox_core <- function(x, y, time, ds, dt, n_sim) {
    time <- as.numeric(time)
    n <- length(time)
    pts <- sf::st_as_sf(data.frame(x = x, y = y), coords = c("x", "y"))
    nb <- sf::st_is_within_distance(pts, pts, dist = ds)
    i <- rep(seq_len(n), lengths(nb))
    j <- unlist(nb, use.names = FALSE)
    keep <- i < j
    i <- i[keep]
    j <- j[keep]

    pairs <- n * (n - 1) / 2
    pairs_space <- length(i)
    ts <- sort(time)
    pairs_time <- (sum(findInterval(ts + dt, ts) -
                           findInterval(ts - dt, ts, left.open = TRUE)) - n) / 2

    close <- abs(time[i] - time[j]) <= dt
    obs <- sum(close)
    sims <- vapply(seq_len(n_sim), function(k) {
        tp <- sample(time)
        sum(abs(tp[i] - tp[j]) <= dt)
    }, numeric(1))
    expected <- pairs_space * pairs_time / pairs

    list(stat = list(knox = obs,
                     p_value = (sum(sims >= obs) + 1) / (n_sim + 1),
                     RR = obs / mean(sims),
                     expected = expected,
                     RR_expected = obs / expected,
                     p_poisson = stats::ppois(obs, expected, lower.tail = FALSE) +
                         0.5 * stats::dpois(obs, expected),
                     pairs = pairs,
                     pairs_space = pairs_space,
                     pairs_time = pairs_time),
         i = i[close], j = j[close])
}


#' @rdname knox_test
#' @param ... in `knox_test()`, the abbreviations `ds` (`spatial_scale`) and
#'   `dt` (`temporal_scale`), accepted as they are, and the deprecated name
#'   `sym` (now `n_sim`), accepted with a warning; in `knox()`, the arguments
#'   passed to `knox_test()`.
#' @details `knox()` is the former name of `knox_test()`; it still works but it
#'   is deprecated, because it has the same name as the function of the knox
#'   package.
#' @export
knox <- function(...) {
    .Deprecated("knox_test", package = "denhotspots")
    knox_test(...)
}
