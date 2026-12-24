#' Call r.mapcalc
#'
#' Calls r.mapcalc
#'
#' @param ex Character: Expression to evaluate. Must follow all the rules for an expression provided to `r.mapcalc`.
#' @param ... Other arguments (must be named).
#'
#' @returns Logical (invisible). As a side effect, creates a **GRASS** raster.
#' 
#' @aliases .r.mapcalc
#' @rdname r.mapcalc
#' @keywords internal
.r.mapcalc <- function(ex, ...) {

    args <- list(
        cmd = "r.mapcalc",
        expression = ex,
        flags = c(.quiet(), "overwrite")
    )

    dots <- list(...)
    if (length(dots) > 0L) args <- c(args, dots)

    if (grassInfo("versionNumber") >= 8.5) args$nprocs <- faster("cores")
    do.call(rgrass::execGRASS, args = args)

    invisible(TRUE)
    
}
