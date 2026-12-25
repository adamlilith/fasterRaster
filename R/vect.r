#' Convert a GVector to a SpatVector or sf vector
#'
#' @description The **fasterRaster** version of the `vect()` function converts a `GVector` to a `SpatVector` (from the **terra** package). The **fasterRaster** version of the `st_as_sf()` function converts a `GVector` to an `sf` object (**sf** package).
#'
#' @param x A `GVector`.
#' @param ... Additional arguments to send to [writeVector()].
#'
#' @returns `vect()` returns a `SpatVector` (**terra** package), and `st_as_sf()` returns an `sf` vector (**sf** package).
#' 
#' @seealso [terra::vect()], [sf::st_as_sf()]
#' 
#' @example man/examples/ex_GVector.r
#'
#' @aliases vect
#' @rdname vect
#' @exportMethod vect
setMethod(
	"vect",
	signature(x = "GVector"),
	function(x, ...) {

	.readGVector(x, reader = terra::vect, ...)
	
	} # EOF
)

#' @aliases st_as_sf
#' @rdname vect
#' @exportMethod st_as_sf
setMethod(
	"st_as_sf",
	signature(x = "GVector"),
	function(x) {

	# not using sf::read_sf() because it requires the tibble package
	.readGVector(x, reader = function(filename) sf::st_read(filename, quiet = TRUE), overwrite = TRUE)

	} # EOF
)

st_as_sf <- function(x) UseMethod("st_as_sf", x)

#' Convert a GVector to a SpatVector or sf vector by way of a temporary file
#'
#' @param x A `GVector`.
#' @param reader Function: Reads a vector file. It must take the file name as its first argument.
#' @param ... Additional arguments to send to [writeVector()].
#'
#' @returns The output of `reader`, with geometries in the same order as in `x`.
#'
#' @noRd
.readGVector <- function(x, reader, ...) {

	# Before GRASS 8.5, "v.out.ogr" does not save polygons in the order of their category numbers, so they need sorted
	sortCats <- grassInfo("versionNumber") < 8.5

	filename <- paste0(omnibus::forwardSlash(tempfile()), ".gpkg")
	writeVector(x, filename = filename, keepCats = sortCats, ...)
	out <- reader(filename)

	if (sortCats) {

		# category numbers are in "cat_" if .vAttachDatabase() made the table, in which case "cat" can be something else
		cats <- if (any(names(out) == "cat_")) out$cat_ else out$cat
		if (!is.null(cats)) out <- out[order(cats), ]
		out$cat_ <- NULL

	}
	out

}
