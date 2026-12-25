#' Convert large-valued integer rasters to double
#'
#' @description The **GRASS** tool `r.univar` (also used by `v.rast.stats`) squares cells of integer rasters using 32-bit integers in at least **GRASS** 8.5.0. If a value is too large, its square overflows, and the variance, standard deviation, and coefficient of variation are wrong (often 0) without an error. Values of double-type rasters are squared correctly.
#'
#' @param src Character: The [sources()] name(s) of one or more rasters. The region must already be set.
#'
#' @returns Character: The [sources()] name(s) of rasters that are safe to use. These are the same as `src`, except for integer rasters with large values, which are replaced by the name of a double-type copy.
#'
#' @aliases .doubleIfLarge
#' @rdname doubleIfLarge
#' @keywords internal
.doubleIfLarge <- function(src) {

	# largest integer with a square that fits in a 32-bit signed integer
	maxSafe <- floor(sqrt(.Machine$integer.max))

	for (i in seq_along(src)) {

		info <- rgrass::execGRASS(
			cmd = "r.info",
			map = src[i],
			flags = c(.quiet(), "g", "r"),
			intern = TRUE,
			Sys_show.output.on.console = FALSE,
			echoCmd = FALSE
		)

		if (any(info == "datatype=CELL")) {

			minMax <- info[grepl(info, pattern = "^(min|max)=")]
			minMax <- sub(minMax, pattern = "^(min|max)=", replacement = "")
			minMax <- suppressWarnings(as.numeric(minMax)) # "NULL" if all cells are NA

			if (any(abs(minMax) > maxSafe, na.rm = TRUE)) {

				srcDouble <- .makeSourceName("doubleIfLarge", "raster")
				.r.mapcalc(ex = paste0(srcDouble, " = double(", src[i], ")"))
				src[i] <- srcDouble

			}

		}

	} # next raster
	src

}
