#' Setup fasterRaster for ABS
#'
#' This is a secret function to be used for faster development of **fasterRaster**. It calls [faster()] to set the install directory for **GRASS**, increases default memory, and number of cores. The function assumes development is on a Windows machine.
#'
#' @param ver Numeric: **GRASS** version 8.4, 8.5, etc.
#' @param start Logical: If `TRUE`, start the **GRASS** session by creating the `madElev` `GRaster`.
<<<<<<< Updated upstream
=======
#' @param ver Numeric: **GRASS** version: 8.4, 8.5, 8.6, etc.
>>>>>>> Stashed changes
#'
#' @returns `TRUE` (invisibly) or an elevation `GRaster`.
#'
#' @keywords internal
.backdoor <- function(ver = 8.5, start = FALSE) {
	
<<<<<<< Updated upstream
	if (ver <= 8.4) {
=======
	if (ver < 8.5) {
>>>>>>> Stashed changes

		faster(
			grassDir = paste0("C:/Program Files/GRASS GIS ", ver),
			addonsDir = "C:/Users/adame/AppData/Roaming/GRASS8/addons",
<<<<<<< Updated upstream
			memory = 1024 * 16,
			cores = 3,
=======
			memory = 1024 * 8,
			cores = 2,
>>>>>>> Stashed changes
			useDataTable = TRUE,
			verbose = TRUE
		)

	} else {

<<<<<<< Updated upstream
		faster(
			grassDir = paste0("C:/OSGeo4W/apps/grass/grass", 10 * ver),
			addonsDir = "C:/Users/adame/AppData/Roaming/GRASS8/addons",
			memory = 1024 * 16,
			cores = 3,
=======
		ver <- ver * 10

		faster(
			grassDir = paste0("C:/OSGeo4W/apps/grass/grass", ver),
			addonsDir = "C:/Users/adame/AppData/Roaming/GRASS8/addons",
			memory = 1024 * 8,
			cores = 2,
>>>>>>> Stashed changes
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
