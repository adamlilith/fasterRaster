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
        expression = .mapcalcNumbers(ex),
        flags = c(.quiet(), "overwrite")
    )

    dots <- list(...)
    if (length(dots) > 0L) args <- c(args, dots)

    if (grassInfo("versionNumber") >= 8.5) args$nprocs <- faster("cores")
    do.call(rgrass::execGRASS, args = args)

    invisible(TRUE)
    
}

#' Re-write numbers that r.mapcalc cannot read
#'
#' @description **R** writes some numbers in scientific notation without a decimal point (e.g., `100000` becomes `1e+05` and `0.00001` becomes `1e-05`), which `r.mapcalc` cannot read. It also reads whole numbers as 32-bit integers, so those that are too large become different numbers without an error. This function adds a decimal point to these numbers, so they are read as double-type values.
#'
#' @param ex Character: Expression for `r.mapcalc`.
#'
#' @returns Character.
#'
#' @aliases .mapcalcNumbers
#' @rdname mapcalcNumbers
#' @keywords internal
.mapcalcNumbers <- function(ex) {

    # numbers without a decimal point that are not part of the name of a raster
    pattern <- "(?<![\\w.])\\d+([eE][+-]?\\d+)?(?![\\w.])"
    matches <- gregexpr(pattern, ex, perl = TRUE)

    regmatches(ex, matches) <- lapply(regmatches(ex, matches), function(numbers) {

        isScientific <- grepl(numbers, pattern = "e", ignore.case = TRUE)
        isTooLarge <- !isScientific & as.numeric(numbers) > .Machine$integer.max

        numbers[isScientific] <- sub(numbers[isScientific], pattern = "e", replacement = ".0e", ignore.case = TRUE)
        numbers[isTooLarge] <- paste0(numbers[isTooLarge], ".0")
        numbers

    })
    ex

}
