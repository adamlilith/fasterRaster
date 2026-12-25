#' Create longitude/latitude rasters
#' 
#' @description `longlat()` creates two rasters, one with cell values equal to the longitude of the cell centers, and one with cell values equal to the latitude of the cell centers.
#' 
#' @param x A `GRaster`.
#'
#' @param degrees Logical: If `TRUE` (default), coordinate values of cells will be in degrees. If `FALSE`, and `x` is in a projected coordinate reference system, values will represent coordinates in map units (usually meters). Values will always be in degrees when the coordinate reference system is unprojected (e.g., WGS84, NAD83, etc.).
#' 
#' @returns A `GRaster` stack.
#'
#' @seealso [init()]
#' 
#' @example man/examples/ex_longlat.r
#' 
#' @aliases longlat
#' @rdname longlat
#' @exportMethod longlat
methods::setMethod(
    f = "longlat",
    signature(x = "GRaster"),
    function(x, degrees = TRUE) {

    .locationRestore(x)
    .region(x)
    srcs <- .longlat(x, degrees = degrees)
   makeGRaster(srcs, c("longitude", "latitude"))

    } # EOF
)

# x         A `GRaster`. The region must already be set to match it.
# degrees   Logical
#' @noRd
.longlat <- function(x, degrees) {

    srcs <- .makeSourceName(c("longlat_long", "longlat_lat"), "raster")
    if (degrees && !is.lonlat(x)) {

        src <- sources(x)[1L]

        # Before GRASS 8.5, "r.latlong" reports the coordinates of the northwest corner of each cell, not the center.
        # It only uses the extent of the input raster, so give it a raster that is moved by half a cell.
        if (grassInfo("versionNumber") < 8.5) {

            src <- .makeSourceName("longlat_shifted", "raster")
            .r.mapcalc(paste0(src, " = 1"))
            on.exit(.rm(src, type = "raster", warn = FALSE), add = TRUE)

            extent <- as.vector(ext(x))
            shiftX <- xres(x) / 2
            shiftY <- yres(x) / 2

            rgrass::execGRASS(
                cmd = "r.region",
                map = src,
                n = as.character(extent[["ymax"]] - shiftY),
                s = as.character(extent[["ymin"]] - shiftY),
                e = as.character(extent[["xmax"]] + shiftX),
                w = as.character(extent[["xmin"]] + shiftX),
                flags = .quiet()
            )

        }

        rgrass::execGRASS(
            cmd = "r.latlong",
            input = src,
            output = srcs[1L],
            flags = c("l", .quiet(), "overwrite")
        )

        rgrass::execGRASS(
            cmd = "r.latlong",
            input = src,
            output = srcs[2L],
            flags = c(.quiet(), "overwrite")
        )

    } else {
    
        # longitude
        ex <- paste0(srcs[1L], " = x()")
        .r.mapcalc(ex = ex)
    
        # latitude
        ex <- paste0(srcs[2L], " = y()")
        .r.mapcalc(ex = ex)
    
    }
    srcs

}
