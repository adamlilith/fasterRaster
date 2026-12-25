#' Test if addons directory exists and if an addon is installed
#'
#' @description These functions handle **GRASS** addons, which are optional tools that can be installed. Most functions in **fasterRaster** rely on "base" **GRASS** tools (not addons), but a few do.
#'
#' * `addons()`: Either lists all installed addons or verifies if one or more specific addons are installed. An addon is installed if its program is in the addons folder, even if **GRASS** does not list it.
#' * `installAddon()`: Installs a **GRASS** addon. An addon typically only needs installed once. You can install an addon, quit and restart **R**, attach **fasterRaster**, and any installed addons can be used without using this function again. On Windows, if the **GRASS** tool `g.extension` cannot install the addon, it is downloaded from the **GRASS** website (<https://grass.osgeo.org/addons/grass8/binaries/>).
#' * `removeAddon()`: Delete an installed addon from your system.
#'
#' **GRASS** must be running to use these functions, so use [fast()] at least once beforehand.
#'
#' @param x Either `NULL` or a character specifying the name of a **GRASS** addons tool. If `NULL`, a vector of installed addons is returned. If a character vector is provided, a logical vector is returned, one per value in `x` that indicates if the respective addon is installed.
#'
#' @param check Logical: If `TRUE`, check to see if the addon is available (`installAddon()`)or if it is installed (`removeAddon()`).
#'
#' @returns `addons()`: Logical. The other functions invisibly return a logical value indicating if the operation succeeded or not.
#'
#' @example man/examples/ex_addons.r
#'
#' @aliases addons
#' @rdname addons
#' @export
addons <- function(x = NULL) {

	.prepareAddonTools()
	out <- rgrass::execGRASS("g.extension", flags = "a", intern = TRUE)
	
	# The list kept by GRASS can include addons with files that were deleted and lack addons installed without "g.extension", so use the programs in the addons folder. Addons for the GRASS GUI ("wx.") have no program, so rely on the list for them.
	if (nzchar(Sys.getenv("GRASS_ADDON_BASE"))) out <- c(.addonsWithPrograms(), out[startsWith(out, "wx.")])

	if (is.null(x)) {
		out <- sort(out)
	} else if (!is.null(x)) {
		out <- x %in% out
		names(out) <- x
	}
	out
	
}

#' @aliases installAddon
#' @rdname addons
#' @export
installAddon <- function(x, check = TRUE) {

	.prepareAddonTools()

	if (check) {

		# is it available?
		avails <- rgrass::execGRASS("g.extension", flags = c("l", .quiet()), intern = TRUE)
		if (!(x %in% avails)) {

			warning("The addon is not available on the official GRASS addon repository.")
			return(invisible(FALSE))

		}
	}

	# remove addon before re-installing
	if (addons(x)) removeAddon(x, check = FALSE)

	messages <- .runAddonInstaller(x)
	success <- addons(x)

	# "g.extension" in GRASS 8.5.0 for Windows seeks addons on a server that does not have them for this version (https://github.com/OSGeo/grass/issues/7590)
	if (!success && .Platform$OS.type == "windows") {
		downloadError <- .downloadAddonWindows(x)
		success <- is.null(downloadError)
		messages <- c(messages, downloadError)
	}

	if (!success) warning("Addon could not be installed. Messages from the installation:\n", paste(messages, collapse = "\n"))
	invisible(success)

}

#' @aliases removeAddon
#' @rdname addons
#' @export
removeAddon <- function(x, check = TRUE) {

	if (check && !addons(x)) {
		warning("The addon is not installed.")
		return(invisible(FALSE))
	}

	# without the "f" flag, GRASS only lists the files it would remove
	rgrass::execGRASS("g.extension", operation = "remove", extension = x, flags = c(.quiet(), "f"))
	
	# "g.extension" only deletes files it recorded when installing the addon. If it has no record, it looks for file names without extensions, so it misses ".exe", ".bat", and ".py" files on Windows.
	unlink(.addonPrograms(x))
	success <- !addons(x)
	if (!success) warning("Addon could not be removed.")
	invisible(success)

}

#' Prepare to run "GRASS" tools for managing addons
#'
#' @description Fails if **GRASS** has not been started. Otherwise, makes **rgrass** list the tools that are batch files again (see `.resetBatchTools()`) so that recently installed addons are found.
#'
#' @returns `NULL` (invisibly).
#'
#' @noRd
.prepareAddonTools <- function() {

	if (!grassStarted()) stop("GRASS has not been started. Use faster() to set the folder in which GRASS is installed, then fast() at least once to start GRASS.")
	.resetBatchTools()

}

#' Install an addon with "g.extension" and capture its messages
#'
#' @description [rgrass::execGRASS()] does not return error messages on Windows, so it is only used here to compose the command.
#'
#' @param x Character: Name of one addon.
#'
#' @returns Character vector with the output and error messages of `g.extension`.
#'
#' @noRd
.runAddonInstaller <- function(x) {

	command <- rgrass::doGRASS("g.extension", operation = "add", extension = x, flags = .quiet())
	tool <- attr(command, "cmd")

	# a non-zero exit status causes a warning, but installAddon() checks if the addon was installed
	tryCatch(
		suppressWarnings(
			system2(tool, substring(command, nchar(tool) + 2L), stdout = TRUE, stderr = TRUE)
		),
		error = conditionMessage
	)

}

#' Install an addon for Windows from the "GRASS" website
#'
#' @description The compiled addon is downloaded from the folder that `g.extension` uses in newer versions of **GRASS**. There is a different folder for each version of **GRASS** and for the OSGeo4W and conda distributions. The stand-alone installer uses the OSGeo4W build.
#'
#' @param x Character: Name of one addon.
#' @param gisBase Character: Path to the **GRASS** installation.
#' @param addonsPath Character: Path to the **GRASS** addons folder.
#'
#' @returns `NULL` if the addon was installed. Otherwise, a character with the reason it was not.
#'
#' @noRd
.downloadAddonWindows <- function(
	x,
	gisBase = Sys.getenv("GISBASE"),
	addonsPath = Sys.getenv("GRASS_ADDON_BASE")
) {

	# the file has the version and the revision (e.g., "8.5.0 exported")
	version <- readLines(file.path(gisBase, "etc", "VERSIONNUMBER"), warn = FALSE)[1L]
	version <- sub("^([0-9A-Za-z.]+).*$", "\\1", version)

	# a conda environment has a folder named "conda-meta" above the GRASS folder
	folder <- normalizePath(gisBase, winslash = "/")
	isConda <- FALSE
	while (!isConda && dirname(folder) != folder) {
		folder <- dirname(folder)
		isConda <- dir.exists(file.path(folder, "conda-meta"))
	}
	platform <- if (isConda) "conda-win-64" else "osgeo4w-x86_64"

	url <- paste0("https://grass.osgeo.org/addons/grass", substr(version, 1L, 1L), "/binaries/", platform, "/", version, "/", x, ".zip")
	zipFile <- tempfile("fasterRaster-addon-", fileext = ".zip")
	on.exit(unlink(zipFile), add = TRUE)

	# download.file() and unzip() report the reason for a failure in a warning
	tryCatch(
		{
			utils::download.file(url, zipFile, mode = "wb", quiet = TRUE)
			dir.create(addonsPath, showWarnings = FALSE, recursive = TRUE)
			utils::unzip(zipFile, exdir = addonsPath)
			NULL
		},
		error = function(e) paste0("Could not install ", url, ": ", conditionMessage(e)),
		warning = function(w) paste0("Could not install ", url, ": ", conditionMessage(w))
	)

}

#' List the addons that have a program in the addons folder
#'
#' @returns Character vector.
#'
#' @noRd
.addonsWithPrograms <- function() {

	files <- list.files(file.path(Sys.getenv("GRASS_ADDON_BASE"), c("bin", "scripts")))

	# Names of GRASS tools start with these prefixes. Other files, like libraries, can be in the same folders.
	files <- files[grepl("^(d|db|g|i|m|p|ps|r|r3|s|t|v)\\.", files)]
	unique(sub("\\.(exe|bat|py)$", "", files))

}

#' Find the program files of an addon
#'
#' @param x Character: Name of one addon.
#'
#' @returns Character vector with the paths of existing files. This has length 0 if there are none or if the environment variable `GRASS_ADDON_BASE` is not defined.
#'
#' @noRd
.addonPrograms <- function(x) {

	addonsPath <- Sys.getenv("GRASS_ADDON_BASE")
	if (!nzchar(addonsPath)) return(character())

	# On Windows, compiled addons are "bin/<name>.exe", and Python addons are "bin/<name>.bat" plus "scripts/<name>.py". Elsewhere, names have no extension.
	files <- c(
		file.path(addonsPath, "bin", paste0(x, c("", ".exe", ".bat"))),
		file.path(addonsPath, "scripts", paste0(x, c("", ".py")))
	)
	files[file.exists(files)]

}

#' Test to see if a given addon is installed, and if not, installs it.
#'
#' @aliases .addons
#' @rdname addons
#' @keywords internal
.addons <- function(x) {

	installed <- addons(x)
	if (!installed) installed <- installAddon(x, check = FALSE)
	if (installed) .parseAddon(x)

}

#' Read the description of an addon without warnings from "GRASS"
#'
#' @description Before **rgrass** runs a tool for the first time in an **R** session, it asks the tool for a description in XML and stores it. The addons for **GRASS** 8.5.0 on Windows were compiled with a different label for the same version of **GRASS**, so they warn that they were "built against version 8d6ceba but trying to use version 8.5.0". On Windows, this warning can be mixed with the XML, and **rgrass** then fails with "not parsed". This function has **rgrass** store the description while warnings are turned off.
#'
#' @param x Character: Name of one installed addon.
#'
#' @returns The description (invisibly).
#'
#' @noRd
.parseAddon <- function(x) {

	verbosity <- Sys.getenv("GRASS_VERBOSE", unset = NA)
	on.exit(
		if (is.na(verbosity)) Sys.unsetenv("GRASS_VERBOSE") else Sys.setenv(GRASS_VERBOSE = verbosity),
		add = TRUE
	)

	# GRASS shows warnings unless this is negative
	Sys.setenv(GRASS_VERBOSE = "-1")
	invisible(rgrass::parseGRASS(x))

}



# # Tests if addons folder is installed
# addons <- function(xx = NULL, fail = TRUE, verbose = TRUE) {

# 	out <- TRUE

# 	ao <- faster("addonsDir")
# 	if (is.null(ao) || !file.exists(ao)) {
		
# 		msg <- paste0("The `addons` folder is incorrect. See `faster()` and `vignette(", dQuote("addons", q = FALSE), ", package = ", dQuote("fasterRaster", q = FALSE), ").")

# 		if (fail) {
# 			stop(msg)
# 		} else if (!fail & verbose) {
# 			warning(msg)
# 		}

# 		out <- FALSE

# 	}
	
# 	if (!is.null(x)) {

# 		extensions <- list.files(paste0(faster("addonsDir"), "/bin"))
# 		exts <- .fileExt(extensions)
# 		extensions <- substr(extensions, 1L, nchar(extensions) - nchar(exts) - 1L)

# 		if (!(x %in% extensions)) {

# 			msg <- paste0("The addon extension `", x, "` cannot be found. See `vignette(", dQuote("addons", q = FALSE), ", package = ", dQuote("fasterRaster", q = FALSE), ").")
# 			if (fail) {
# 				stop(msg)
# 			} else if (!fail & verbose) {
# 				warning(msg)
# 			}
		
# 			out <- FALSE

# 		}
# 	}
	
# 	if (verbose) {
# 		if (is.null(x)) {
# 			omnibus::say("Addons directory exists.")
# 		} else {
# 			if (out) {
# 				omnibus::say("Addon `", x, "` is installed.")
# 			} else {
# 				omnibus::say("Addon `", x, "` cannot be found.")
# 			}
# 		}
# 	}
# 	invisible(out)

# }
