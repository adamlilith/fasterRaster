#' Setup fasterRaster for ABS
#'
#' This is a secret function to be used for faster development of **fasterRaster**. It calls [faster()] to set the install directory for **GRASS**, increases default memory, and number of cores. The function assumes development is on a Windows machine.
#'
#' @param start Logical: If `TRUE`, start the **GRASS** session by creating the `madElev` `GRaster`.
#' @param ver Numeric: **GRASS** version: 8.4, 8.5, 8.6, etc.
#'
#' @returns `TRUE` (invisibly) or an elevation `GRaster`.
#'
#' @keywords internal
.backdoor <- function(ver = 8.5, start = FALSE) {
	
	if (ver < 8.5) {

		faster(
			grassDir = paste0("C:/Program Files/GRASS GIS ", ver),
			addonsDir = "C:/Users/adame/AppData/Roaming/GRASS8/addons",
			memory = 1024 * 8,
			cores = 2,
			useDataTable = TRUE,
			verbose = TRUE
		)

	} else {

		ver <- ver * 10

		faster(
			grassDir = paste0("C:/OSGeo4W/apps/grass/grass", ver),
			addonsDir = "C:/Users/adame/AppData/Roaming/GRASS8/addons",
			memory = 1024 * 8,
			cores = 2,
			useDataTable = TRUE,
			verbose = TRUE
		)

	}

	if (start) {
		madElev <- fastData("madElev")
		elev <- fast(madElev)
		out <- elev
	} else {
		out <- TRUE
	}

	invisible(out)
}
