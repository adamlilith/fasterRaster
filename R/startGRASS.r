# The functions in this file are adapted from `initGRASS()` and its helper functions in the rgrass package by Roger Bivand, Steven Pawley, and others (GPL >= 2; https://github.com/osgeo/rgrass). The copy was made from commit 5e04a74 of https://github.com/adamlilith/rgrass, which can start OSGeo4W and QGIS installations of GRASS on Windows from any R session. At the time of creation, the released version of **rgrass** cannot do this.

#' Start a GRASS session
#'
#' @description This is a version of [rgrass::initGRASS()] for use inside **fasterRaster**. It defines the environment variables used by **GRASS**, writes the "GISRC" file, and creates the **GRASS** "project"/"location" and "mapset" if they do not exist.
#'
#' On Windows, **GRASS** installed with OSGeo4W or with the QGIS stand-alone installer can be used from any **R** session. If `gisBase` is in such an installation (`<root>/apps/grass/grassXY`, with `<root>/bin/o4w_env.bat`) and the environment variable `OSGEO4W_ROOT` is not set, the function runs `o4w_env.bat` and the **GRASS** `etc/env.bat`, then copies the resulting environment variables into the **R** session. `PATH` is not replaced. Rather, the directories inside the installation are put in front of the existing entries. These variables include `PROJ_DATA`, which may affect other packages that use PROJ, such as **sf** and **terra**.
#'
#' **GRASS** tools are still called using [rgrass::execGRASS()], so this function also updates the session information that **rgrass** stores for itself (see `.rgrassCache()`).
#'
#' @param gisBase Character or `NULL`: Path to the folder in which **GRASS** is installed. If `NULL`, the environment variable `GRASS_INSTALLATION` is used, and if this is not defined, the output of `grass --config path`.
#' @param home Character or `NULL`: Folder in which to create the "GISRC" file. If `NULL`, this is `HOME` on Unix systems and `USERPROFILE` on Windows.
#' @param SG A `SpatRaster` or `NULL`: Used to define the default region and coordinate reference system of a new location.
#' @param gisDbase Character or `NULL`: **GRASS** database folder. If `NULL`, `tempdir` is used.
#' @param addon_base Character or `NULL`: Folder with **GRASS** addons. If `NULL`, the default folder is used (see `.defaultAddonsPath()`).
#' @param location,mapset Character or `NULL`: Names of the **GRASS** location and mapset. If `NULL`, random names are used.
#' @param override Logical: If `TRUE`, allow an existing "GISRC" file and **GRASS** session to be overwritten.
#' @param use_g.dirseps.exe Logical: If `TRUE` (default), normalize Windows paths.
#' @param pid Integer: Process ID used to define the `GIS_LOCK` environment variable. If missing, the ID of the current **R** process is used. **GRASS** refuses to open a mapset that was locked by a process that is still running, so a random value could match an unrelated program.
#' @param remove_GISRC Logical: If `TRUE`, [rgrass::remove_GISRC()] will delete the "GISRC" file when called.
#' @param ignore.stderr Logical: If `TRUE`, silence output to standard error. This does not apply on Windows.
#' @param tempdir Character: Folder for temporary files.
#'
#' @returns The output of [rgrass::gmeta()] for the new session.
#'
#' @noRd
.startGRASS <- function(
	gisBase = NULL,
	home = NULL,
	SG = NULL,
	gisDbase = NULL,
	addon_base = NULL,
	location = NULL,
	mapset = NULL,
	override = FALSE,
	use_g.dirseps.exe = TRUE,
	pid,
	remove_GISRC = FALSE,
	ignore.stderr = rgrass::get.ignore.stderrOption(),
	tempdir = base::tempdir()
) {

	Sys.setenv(RGRASS_TEMPDIR = tempdir)

	# check for existing GRASS session from file name specified in GISRC
	if (nchar(Sys.getenv("GISRC")) > 0L && !override) {
		.askOverride(
			paste0("A GRASS location (defined by ", Sys.getenv("GISRC"), ") is already in use"),
			missingOverride = missing(override),
			envir = environment()
		)
	}

	# check for lock file specified in the GIS_LOCK environment variable
	if (nchar(rgrass::get.GIS_LOCK()) > 0L) {
		if (!override) {
			.askOverride(
				"A GIS_LOCK environment variable is present",
				missingOverride = missing(override),
				envir = environment()
			)
		}
		# no error means the session can be overridden
		.unlockMapset()
		rgrass::unset.GIS_LOCK()
	}

	if (missing(pid)) pid <- Sys.getpid()
	pid <- as.integer(pid)

	stopifnot(
		"`pid` must be coercible to an integer" = !is.na(pid),
		"`override` must be a logical" = is.logical(override),
		"`override` must be of length 1" = length(override) == 1L,
		"`use_g.dirseps.exe` must be a logical" = is.logical(use_g.dirseps.exe),
		"`use_g.dirseps.exe` must be of length 1" = length(use_g.dirseps.exe) == 1L,
		"`remove_GISRC` must be a logical" = is.logical(remove_GISRC),
		"`remove_GISRC` must be of length 1" = length(remove_GISRC) == 1L
	)

	if (is.null(gisBase)) gisBase <- .searchGrass()
	.validateGisBase(gisBase)

	installedVersion <- .installedGrassVersion(gisBase)

	# .setHomePath() replaces HOME with `home`, which fasterRaster sets to its working folder, so the default addons folder must be found first
	if (is.null(addon_base)) addon_base <- .defaultAddonsPath(installedVersion)
	home <- .setHomePath(home)

	session <- .createSessionDirs(
		gisDbase = gisDbase,
		location = location,
		mapset = mapset,
		tempdir = tempdir
	)
	gisDbase <- session$gisDbase
	location <- session$location
	mapset <- session$mapset
	locationPath <- session$locationPath

	# Set GRASS startup environment variables. rgrass::execGRASS() reads the platform and the suffix of executables from the rgrass cache.
	rgrassCache <- .rgrassCache()
	platform <- get("SYS", envir = rgrassCache)
	missingOverride <- missing(override)

	if (platform == "WinNat") {

		osgeo4wRoot <- .setRuntimeEnvWindows(
			gisBase = gisBase,
			addon_base = addon_base
		)

		# rgrass sets this to "exe" (without the period) when it is loaded, so rgrass::execGRASS() does not work on Windows until this is corrected
		assign("addEXE", ".exe", envir = rgrassCache)
		.resetBatchTools()

		if (use_g.dirseps.exe) gisDbase <- normalizePath(gisDbase, winslash = "/", mustWork = TRUE)
		locationPath <- file.path(gisDbase, location)

	} else if (platform == "unix") {

		osgeo4wRoot <- ""

		.setRuntimeEnvUnix(
			gisBase = gisBase,
			addon_base = addon_base
		)

	} else {
		stop("Platform variant ", platform, " is not supported.")
	}

	.writeGisrc(
		gisDbase = gisDbase,
		location = location,
		mapset = mapset,
		home = home,
		installedVersion = installedVersion,
		platform = platform,
		override = override,
		missingOverride = missingOverride,
		use_g.dirseps.exe = use_g.dirseps.exe,
		tempdir = tempdir
	)

	# rgrass::remove_GISRC() does nothing unless these are set
	rgrass::set.GIS_LOCK(pid)
	assign("INIT_USED", TRUE, envir = rgrassCache)
	assign("GIS_LOCK", pid, envir = rgrassCache)
	if (remove_GISRC) assign("remove_GISRC", remove_GISRC, envir = rgrassCache)

	Sys.setenv(GISBASE = gisBase)
	Sys.setenv(GISDBASE = gisDbase)
	Sys.setenv(LOCATION_NAME = location)
	Sys.setenv(MAPSET = mapset)

	runningVersion <- system(
		paste0("g.version", get("addEXE", envir = rgrassCache)),
		intern = TRUE
	)

	if (!(runningVersion >= "GRASS 7.0" & runningVersion < "GRASS 9.0")) {
		stop("This version of GRASS is not supported: ", runningVersion)
	}

	.setGrassPython(osgeo4wRoot)
	.setGrassResourceDirs(gisBase)

	assign("GV", runningVersion, envir = rgrassCache)
	.writeWind(
		locationPath = locationPath,
		mapset = mapset,
		SG = SG,
		ignore.stderr = ignore.stderr
	)

	rgrass::gmeta(ignore.stderr = ignore.stderr)

}

#' Get the environment in which "rgrass" stores session information
#'
#' @description [rgrass::execGRASS()] and [rgrass::remove_GISRC()] depend on values that `rgrass::initGRASS()` stores in this environment. **rgrass** does not export it or have functions that set these values.
#'
#' @returns An environment.
#'
#' @noRd
.rgrassCache <- function() {
	utils::getFromNamespace(".GRASS_CACHE", ns = "rgrass")
}

#' Make "rgrass" list the "GRASS" tools that are batch files again
#'
#' @description On Windows, [rgrass::execGRASS()] calls tools written in Python, such as `g.extension`, using a ".bat" file and all others using an ".exe" file. It lists the ".bat" files only once per **R** session. If this happens before **GRASS** is started, the list is empty, and tools like `g.extension` fail with "'g.extension.exe' not found" until **R** is restarted. Addons installed after the list was made have the same problem. This function clears the list, so **rgrass** makes it again the next time it runs a tool it has not used before.
#'
#' @returns `NULL` (invisibly).
#'
#' @noRd
.resetBatchTools <- function() {

	# rgrass uses an empty string to indicate the list has not been made
	assign("WN_bat", "", envir = .rgrassCache())
	invisible(NULL)

}

#' Ask if an existing session should be overridden
#'
#' @param msg Character: Description of what will be overridden.
#' @param missingOverride Logical: `TRUE` if the user did not define `override`. The question is only asked in this case. Otherwise, the function fails.
#' @param envir Environment in which to set `override` to `TRUE` if the answer is "yes".
#'
#' @returns `NULL` (invisibly).
#'
#' @noRd
.askOverride <- function(msg, missingOverride, envir) {

	if (interactive() && missingOverride) {

		message(msg, ".")
		answer <- ""
		while (!grepl("^[Yy]([Ee][Ss])?$|^[Nn]([Oo])?$", answer)) {
			answer <- readline("Do you want to override ('no' will abort)? (y/n) ")
		}

		if (grepl("^[Yy]", answer)) {
			assign("override", TRUE, envir = envir)
			message("Overriding. Avoid this question by setting override = TRUE.")
		} else {
			stop("Aborting. To override, set override = TRUE.", call. = FALSE)
		}

	} else {
		stop(msg, "; to override, set override = TRUE.", call. = FALSE)
	}

	invisible(NULL)

}

#' Search for a "GRASS" installation
#'
#' @returns Character: Path to the folder in which **GRASS** is installed.
#'
#' @noRd
.searchGrass <- function() {

	message("No gisBase set. Trying to detect from the GRASS_INSTALLATION environment variable.")
	gisBase <- Sys.getenv("GRASS_INSTALLATION")

	if (nchar(gisBase) > 0L) {
		message("Taking gisBase value from GRASS_INSTALLATION: ", gisBase)
	} else {

		message("No GRASS_INSTALLATION environment variable was found.\nTrying to set gisBase by running command `grass --config path` (requires grass in the system PATH).")

		gisBase <- tryCatch(
			if (.Platform$OS.type == "windows") {
				shell("grass --config path", intern = TRUE)
			} else {
				system("grass --config path", intern = TRUE)
			},
			error = function(e) {
				stop("grass seems to be unavailable in the system PATH.\nEither provide the gisBase argument or set a GRASS_INSTALLATION environment variable to provide the gisBase path.", call. = FALSE)
			}
		)

		message("Taking gisBase value from `grass --config path` output: ", gisBase)
		stopifnot("`grass --config path` did not return one path" = length(gisBase) == 1L)

	}

	gisBase

}

#' Check that the "GRASS" installation folder is valid
#'
#' @param gisBase Character: Path to the **GRASS** installation.
#'
#' @returns `NULL` (invisibly). The function fails if the folder is not valid.
#'
#' @noRd
.validateGisBase <- function(gisBase) {

	stopifnot(
		"`gisBase` must be one path" = is.character(gisBase) && length(gisBase) == 1L && !is.na(gisBase),
		"`gisBase` not found" = file.exists(gisBase),
		"`gisBase` is not a directory" = dir.exists(gisBase),
		"`gisBase` does not contain bin, the directory with GRASS programs" = dir.exists(file.path(gisBase, "bin")),
		"`gisBase` does not contain scripts, the directory with GRASS scripts" = dir.exists(file.path(gisBase, "scripts"))
	)

	invisible(NULL)

}

#' Get the version of a "GRASS" installation from its files
#'
#' @description Unlike [grassInfo()], this function works before **GRASS** has been started.
#'
#' @param gisBase Character: Path to the **GRASS** installation.
#'
#' @returns A list with the major version (e.g., "8") and the major and minor version (e.g., "8.4"), both as characters.
#'
#' @noRd
.installedGrassVersion <- function(gisBase) {

	version <- readLines(file.path(gisBase, "etc", "VERSIONNUMBER"), warn = FALSE)

	list(
		major = substring(version, 1L, 1L),
		majorMinor = substring(version, 1L, 3L)
	)

}

#' Set the home path environment variable
#'
#' @param home Character or `NULL`: Path to the home folder.
#'
#' @returns The home path (invisibly).
#'
#' @noRd
.setHomePath <- function(home = NULL) {

	if (is.null(home)) {
		home <- if (.Platform$OS.type == "windows") {
			Sys.getenv("USERPROFILE")
		} else {
			Sys.getenv("HOME")
		}
	}

	Sys.setenv(HOME = home)
	invisible(home)

}

#' Put a path at the front of an environment variable
#'
#' @description The path is not added if it is already in the variable.
#'
#' @param variable Character: Name of the environment variable.
#' @param path Character: Path to add.
#'
#' @returns The value of the environment variable (invisibly).
#'
#' @noRd
.prependPath <- function(variable, path) {

	existing <- strsplit(Sys.getenv(variable), .Platform$path.sep, fixed = TRUE)[[1L]]

	if (!(path %in% existing)) {
		value <- list(paste(c(path, existing), collapse = .Platform$path.sep))
		names(value) <- variable
		do.call(Sys.setenv, value)
	}

	invisible(Sys.getenv(variable))

}

#' Get the default "GRASS" addons folder
#'
#' @description On macOS, **GRASS** 8.5 moved this folder from `~/Library/GRASS/8.4/Addons` (for version 8.4) to `~/Library/GRASS/GRASS8/Addons8.5` (for version 8.5).
#'
#' On Linux and macOS, the environment variable `GRASS_ADDON_BASE` is used if it is already defined, as **GRASS** does when it starts itself. This also keeps the folder the same each time `.startGRASS()` is called in an **R** session, because the first call changes `HOME`.
#'
#' @param installedVersion List returned by `.installedGrassVersion()`.
#'
#' @returns Character: The path to the folder, which may not exist.
#'
#' @noRd
.defaultAddonsPath <- function(installedVersion) {

	home <- Sys.getenv("HOME")

	if (.Platform$OS.type == "windows") {
		file.path(Sys.getenv("APPDATA"), paste0("GRASS", installedVersion$major), "addons")
	} else if (nzchar(Sys.getenv("GRASS_ADDON_BASE"))) {
		Sys.getenv("GRASS_ADDON_BASE")
	} else if (Sys.info()[["sysname"]] != "Darwin") {
		file.path(home, paste0(".grass", installedVersion$major), "addons")
	} else if (numeric_version(installedVersion$majorMinor) >= "8.5") {
		file.path(home, "Library", "GRASS", paste0("GRASS", installedVersion$major), paste0("Addons", installedVersion$majorMinor))
	} else {
		file.path(home, "Library", "GRASS", installedVersion$majorMinor, "Addons")
	}

}

#' Set the path to the "GRASS" addons folder
#'
#' @description The paths are set even if the folders do not exist, as **GRASS** does when it starts itself. The folders are created when the first addon is installed, and the addon can then be used without restarting **R**.
#'
#' @param addon_base Character: Path to the **GRASS** addons folder.
#'
#' @returns The addons path (invisibly).
#'
#' @noRd
.setAddonsPath <- function(addon_base) {

	Sys.setenv(GRASS_ADDON_BASE = addon_base)
	.prependPath("PATH", file.path(addon_base, "scripts"))
	.prependPath("PATH", file.path(addon_base, "bin"))

	invisible(addon_base)

}

#' Set environment variables for running "GRASS" on Unix systems
#'
#' @param gisBase Character: Path to the **GRASS** installation.
#' @param addon_base Character: Path to the **GRASS** addons folder.
#'
#' @returns `NULL` (invisibly).
#'
#' @noRd
.setRuntimeEnvUnix <- function(gisBase, addon_base) {

	Sys.setenv(GISBASE = gisBase)

	# Paths are prepended, so the last one added is searched first. Addons are added first so that tools installed with GRASS have precedence.
	.setAddonsPath(addon_base)
	.prependPath("PATH", file.path(gisBase, "scripts"))
	.prependPath("PATH", file.path(gisBase, "bin"))
	.prependPath("LD_LIBRARY_PATH", file.path(gisBase, "lib"))
	.prependPath("PYTHONPATH", file.path(gisBase, "etc", "python"))

	invisible(NULL)

}

#' Set environment variables for running "GRASS" on Windows
#'
#' @description If **R** was not started from an OSGeo4W shell but `gisBase` is inside an OSGeo4W or QGIS installation, the environment of that shell is set up first.
#'
#' @param gisBase Character: Path to the **GRASS** installation.
#' @param addon_base Character: Path to the **GRASS** addons folder.
#'
#' @returns The value of `OSGEO4W_ROOT` (invisibly). This is an empty string for stand-alone installations.
#'
#' @noRd
.setRuntimeEnvWindows <- function(gisBase, addon_base) {

	Sys.setenv(GISBASE = gisBase)

	osgeo4wRoot <- Sys.getenv("OSGEO4W_ROOT")
	if (!nzchar(osgeo4wRoot)) {
		foundRoot <- .findOsgeo4wRoot(gisBase)
		if (nzchar(foundRoot)) {
			osgeo4wRoot <- .applyOsgeo4wEnv(.readOsgeo4wEnv(foundRoot, gisBase))
		}
	}

	if (nzchar(osgeo4wRoot)) {
		Sys.setenv(GRASS_PROJSHARE = file.path(osgeo4wRoot, "share", "proj"))
	} else {

		installation <- gsub("\\\\", "/", toupper(gisBase))
		if (grepl("(OSGEO4W|QGIS).*/APPS/GRASS", installation)) {
			stop("The GRASS folder looks like an OSGeo4W or QGIS installation, but bin/o4w_env.bat was not found three levels above it.")
		}

		Sys.setenv(GRASS_PROJSHARE = file.path(gisBase, "share", "proj"))

	}

	# The GRASS "etc/env.bat" also sets this. Without it, addons that were compiled with a different label for the version of GRASS fail instead of giving a warning.
	if (!nzchar(Sys.getenv("GRASS_COMPATIBILITY_TEST"))) Sys.setenv(GRASS_COMPATIBILITY_TEST = "0")

	# Paths are prepended, so the last one added is searched first. Addons are added first so that tools installed with GRASS have precedence.
	.setAddonsPath(addon_base)
	.prependPath("PATH", file.path(gisBase, "lib"))
	.prependPath("PATH", file.path(gisBase, "bin"))
	.prependPath("PATH", file.path(gisBase, "extrabin"))
	.prependPath("PYTHONPATH", file.path(gisBase, "etc", "python"))

	if (nzchar(osgeo4wRoot)) {

		# The OSGeo4W shell normally defines PYTHONHOME. Keep that value so it matches the version of Python used by the installation. If it is absent, use the newest version of Python in the installation.
		if (!nzchar(Sys.getenv("PYTHONHOME"))) {

			pythonHomes <- list.dirs(file.path(osgeo4wRoot, "apps"), recursive = FALSE, full.names = TRUE)
			pythonHomes <- pythonHomes[grepl("^Python[0-9]+$", basename(pythonHomes))]

			if (length(pythonHomes) > 0L) {
				pythonVersions <- as.integer(sub("^Python", "", basename(pythonHomes)))
				Sys.setenv(PYTHONHOME = pythonHomes[which.max(pythonVersions)])
			}

		}

	} else {
		pythonDirs <- list.files(gisBase, pattern = "Python")
		if (length(pythonDirs) > 0L) Sys.setenv(PYTHONHOME = file.path(gisBase, pythonDirs[1L]))
	}

	invisible(osgeo4wRoot)

}

#' Find the OSGeo4W root folder of a "GRASS" installation
#'
#' @description OSGeo4W and the QGIS stand-alone installer place **GRASS** in `<root>/apps/grass/grassXY` and the shell setup script in `<root>/bin/o4w_env.bat`.
#'
#' @param gisBase Character: Path to the **GRASS** installation.
#'
#' @returns Character: The root folder, or an empty string if `gisBase` is not part of an OSGeo4W installation.
#'
#' @noRd
.findOsgeo4wRoot <- function(gisBase) {

	grassParent <- dirname(gisBase)
	appsDir <- dirname(grassParent)
	root <- dirname(appsDir)

	isOsgeo4w <- tolower(basename(grassParent)) == "grass" &&
		tolower(basename(appsDir)) == "apps" &&
		file.exists(file.path(root, "bin", "o4w_env.bat"))

	if (isOsgeo4w) root else ""

}

#' Read the environment set up by an OSGeo4W shell
#'
#' @description Runs the same scripts as the OSGeo4W shell and the **GRASS** start-up batch file (`o4w_env.bat`, then the **GRASS** `etc/env.bat`) in a child `cmd.exe`, and reports the environment variables that they added or changed.
#'
#' @param osgeo4wRoot Character: OSGeo4W root folder.
#' @param gisBase Character: Path to the **GRASS** installation.
#'
#' @returns A named character vector with values of environment variables.
#'
#' @noRd
.readOsgeo4wEnv <- function(osgeo4wRoot, gisBase) {

	scripts <- c(
		file.path(osgeo4wRoot, "bin", "o4w_env.bat"),
		file.path(gisBase, "etc", "env.bat")
	)
	scripts <- normalizePath(scripts[file.exists(scripts)], winslash = "\\")

	# A batch file avoids quoting a compound command line for cmd.exe. It uses Windows line endings, which cmd.exe expects.
	batchFile <- tempfile("fasterRaster-osgeo4w-", fileext = ".bat")
	on.exit(unlink(batchFile), add = TRUE)
	marker <- "FASTERRASTER_OSGEO4W_SCRIPTS_DONE"
	writeLines(
		c(
			"@echo off",
			"set",
			sprintf("call \"%s\" > NUL", scripts),
			paste("echo", marker),
			"set"
		),
		batchFile,
		sep = "\r\n"
	)

	output <- suppressWarnings(
		system2(
			Sys.getenv("COMSPEC", "cmd.exe"),
			c("/d", "/c", shQuote(batchFile, type = "cmd")),
			stdout = TRUE,
			stderr = FALSE
		)
	)

	# The exit status is that of the final `set`, so check for the marker instead to confirm that the scripts ran.
	splitAt <- match(marker, output)
	if (is.na(splitAt)) stop("Running the OSGeo4W environment scripts failed: ", osgeo4wRoot)

	# Compare the environment before and after the scripts using the same cmd.exe output, rather than Sys.getenv(), so that values that cmd.exe encodes differently from R are not mistaken for changes.
	.changedSetOutput(
		before = output[seq_len(splitAt - 1L)],
		after = output[-seq_len(splitAt)]
	)

}

#' Parse the output of the Windows `set` command
#'
#' @param lines Character vector of `NAME=value` lines.
#'
#' @returns A named character vector with values of environment variables.
#'
#' @noRd
.parseSetOutput <- function(lines) {

	# values may contain "=", so split only at the first one
	lines <- lines[grepl("^[^=]+=", lines)]
	values <- sub("^[^=]+=", "", lines)
	names(values) <- sub("=.*$", "", lines)
	values

}

#' Find environment variables changed between two outputs of `set`
#'
#' @param before,after Character vectors with lines of output from `set`.
#'
#' @returns A named character vector of the variables in `after` that are not in `before` or have a different value. As in Windows, names are compared without regard to case.
#'
#' @noRd
.changedSetOutput <- function(before, after) {

	before <- .parseSetOutput(before)
	after <- .parseSetOutput(after)
	names(before) <- toupper(names(before))
	previous <- before[toupper(names(after))]
	after[is.na(previous) | after != previous]

}

#' Apply an OSGeo4W environment to the "R" session
#'
#' @description Sets the environment variables that the OSGeo4W scripts added or changed. `PATH` is not replaced because `o4w_env.bat` resets it to a minimal value that would break **R**. Instead, the entries inside the OSGeo4W installation are put in front of the existing ones.
#'
#' @param osgeo4wEnv Named character vector returned by `.readOsgeo4wEnv()`.
#'
#' @returns The value of `OSGEO4W_ROOT` (invisibly).
#'
#' @noRd
.applyOsgeo4wEnv <- function(osgeo4wEnv) {

	# names of Windows variables are not case-sensitive, and `set path=...` in o4w_env.bat may change the case of the name
	varNames <- toupper(names(osgeo4wEnv))
	osgeo4wRoot <- osgeo4wEnv[varNames == "OSGEO4W_ROOT"][1L]
	stopifnot("OSGEO4W_ROOT was not set by o4w_env.bat" = !is.na(osgeo4wRoot))

	# GISBASE is set by .startGRASS(). R_USER is set by the GRASS env.bat for sessions of R started from the shell and must not change inside a running R session.
	vars <- osgeo4wEnv[!(varNames %in% c("PATH", "GISBASE", "R_USER"))]
	if (length(vars) > 0L) do.call(Sys.setenv, as.list(vars))

	path <- osgeo4wEnv[varNames == "PATH"][1L]
	if (!is.na(path)) {

		entries <- strsplit(path, ";", fixed = TRUE)[[1L]]
		insideRoot <- startsWith(
			toupper(entries),
			toupper(paste0(sub("[\\/]+$", "", osgeo4wRoot), "\\"))
		)

		# prepend in reverse so the entries keep their OSGeo4W order
		for (entry in rev(entries[insideRoot])) .prependPath("PATH", entry)

	}

	invisible(unname(osgeo4wRoot))

}

#' Create folders for a "GRASS" session
#'
#' @param gisDbase Character or `NULL`: Path to the **GRASS** database.
#' @param location,mapset Character or `NULL`: Names of the **GRASS** location and mapset.
#' @param tempdir Character: Folder used for default paths and names.
#'
#' @returns A list with `gisDbase`, `location`, `mapset`, and `locationPath`.
#'
#' @noRd
.createSessionDirs <- function(gisDbase = NULL, location = NULL, mapset = NULL, tempdir = base::tempdir()) {

	if (is.null(gisDbase)) gisDbase <- tempdir
	if (is.null(location)) location <- basename(tempfile(tmpdir = tempdir))
	if (is.null(mapset)) mapset <- basename(tempfile(tmpdir = tempdir))

	locationPath <- file.path(gisDbase, location)
	for (path in file.path(locationPath, c("PERMANENT", mapset))) {
		if (!dir.exists(path)) dir.create(path, recursive = TRUE)
	}

	list(
		gisDbase = gisDbase,
		location = location,
		mapset = mapset,
		locationPath = locationPath
	)

}

#' Unlock the active mapset if it was locked by this R process
#'
#' @description The **GRASS** tool `g.mapset` locks the mapset it opens and unlocks the one it leaves. Starting **GRASS** again does not unlock the mapset that was active, so the session could not return to it. Locks made by other processes (e.g., a **GRASS** shell from which **R** was started) are kept.
#'
#' @returns `TRUE` (invisibly) if a lock was removed and `FALSE` if not.
#'
#' @noRd
.unlockMapset <- function() {

	# rgrass::unlink_.gislock() finds the mapset using environment variables, which g.mapset does not update, so use the GISRC file
	gisrc <- Sys.getenv("GISRC")
	if (!file.exists(gisrc)) return(invisible(FALSE))

	session <- readLines(gisrc, warn = FALSE)
	keys <- c("GISDBASE", "LOCATION_NAME", "MAPSET")
	values <- sub("^[^:]*: *", "", session[match(keys, sub(":.*$", "", session))])
	if (anyNA(values)) return(invisible(FALSE))

	lockFile <- file.path(values[1L], values[2L], values[3L], ".gislock")
	if (!file.exists(lockFile)) return(invisible(FALSE))

	lockPid <- readBin(lockFile, what = "integer", n = 1L)
	if (!identical(lockPid, Sys.getpid())) return(invisible(FALSE))

	invisible(unlink(lockFile) == 0L)

}

#' Write the "GRASS" session configuration ("GISRC") file
#'
#' @param gisDbase Character: Path to the **GRASS** database.
#' @param location,mapset Character: Names of the **GRASS** location and mapset.
#' @param home Character: Folder in which to create the file.
#' @param installedVersion List returned by `.installedGrassVersion()`.
#' @param platform Character: Either `"unix"` or `"WinNat"`.
#' @param override Logical: If `TRUE`, an existing file can be overwritten.
#' @param missingOverride Logical: `TRUE` if `override` was not defined in the call to `.startGRASS()`.
#' @param use_g.dirseps.exe Logical: If `TRUE`, normalize Windows paths.
#' @param tempdir Character: Folder for the file if the working directory is not writable on Windows.
#'
#' @returns The path to the file (invisibly).
#'
#' @noRd
.writeGisrc <- function(
	gisDbase,
	location,
	mapset,
	home,
	installedVersion,
	platform,
	override = FALSE,
	missingOverride = FALSE,
	use_g.dirseps.exe = TRUE,
	tempdir = base::tempdir()
) {

	gisrc <- file.path(home, paste0(".grassrc", installedVersion$major))
	if (platform == "WinNat" && use_g.dirseps.exe) {
		gisrc <- normalizePath(gisrc, winslash = "/", mustWork = FALSE)
	}

	if (file.exists(gisrc) && !override) {
		.askOverride(
			paste("A GISRC file", gisrc, "already exists"),
			missingOverride = missingOverride,
			envir = parent.frame()
		)
	}

	if (platform == "WinNat" && file.access(".", 2L) != 0L) {
		warning("Working directory is not writable. Using a temporary file for GISRC.")
		gisrc <- paste(tempfile(tmpdir = tempdir), "junk", sep = "_")
	}

	writeLines(
		c(
			paste("GISDBASE:", gisDbase),
			paste("LOCATION_NAME:", location),
			paste("MAPSET:", mapset),
			"GRASS_GUI: text"
		),
		con = gisrc
	)

	Sys.setenv(GISRC = gisrc)
	invisible(gisrc)

}

#' Set the version of Python used by "GRASS"
#'
#' @description Keeps the value of the `GRASS_PYTHON` environment variable if it is already defined. Otherwise, it is set to the version of Python shipped with OSGeo4W or to a version that can be used by the version of **GRASS** that is running.
#'
#' @param osgeo4wRoot Character: Path to an OSGeo4W installation or an empty string.
#'
#' @returns The value of `GRASS_PYTHON` (invisibly).
#'
#' @noRd
.setGrassPython <- function(osgeo4wRoot) {

	grassPython <- Sys.getenv("GRASS_PYTHON")
	if (nzchar(grassPython)) return(invisible(grassPython))

	if (nzchar(osgeo4wRoot)) {

		grassPython <- file.path(osgeo4wRoot, "bin", "python3.exe")
		if (!file.exists(grassPython)) grassPython <- file.path(osgeo4wRoot, "bin", "python.exe")

	} else {

		extension <- get("addEXE", envir = .rgrassCache())
		version <- system(paste0("g.version", extension, " -g"), intern = TRUE)
		version <- sub("^[^=]*=", "", version[1L])
		python <- if (utils::compareVersion(version, "7.6.1") > 0) "python3" else "python"
		grassPython <- paste0(python, extension)

	}

	Sys.setenv(GRASS_PYTHON = grassPython)
	invisible(grassPython)

}

#' Set the "GRASS" resource folder environment variables
#'
#' @description **GRASS** 8.6 and later find their resource folders (for example, `GRASS_ETCDIR` and `GRASS_COLORSDIR`) using environment variables and stop with "Incomplete GRASS session" if they are missing. The `grass` launcher sets them using the Python class `grass.app.runtime.RuntimePaths`, which knows the folder layout of each build, so the same class is used here. Versions without this class do not need these variables.
#'
#' @param gisBase Character: Path to the **GRASS** installation.
#'
#' @returns A named character vector of the variables that were set (invisibly).
#'
#' @noRd
.setGrassResourceDirs <- function(gisBase) {

	runtimeModule <- file.path(gisBase, "etc", "python", "grass", "app", "runtime.py")
	if (!file.exists(runtimeModule)) return(invisible(character()))

	script <- tempfile("fasterRaster-runtime-paths-", fileext = ".py")
	on.exit(unlink(script), add = TRUE)
	writeLines(
		c(
			"import sys",
			"from grass.app.runtime import RuntimePaths",
			"env = {}",
			"RuntimePaths(env=env, prefix=sys.argv[1], set_env_variables=True)",
			"for name, value in env.items():",
			"    print(f'{name}={value}')"
		),
		script
	)

	output <- suppressWarnings(
		system2(
			Sys.getenv("GRASS_PYTHON"),
			shQuote(c(script, gisBase)),
			stdout = TRUE,
			stderr = TRUE
		)
	)

	status <- attr(output, "status")
	if (!is.null(status) && status != 0L) {
		warning("Could not get the GRASS resource directories from grass.app.runtime.RuntimePaths:\n", paste(output, collapse = "\n"), call. = FALSE)
		return(invisible(character()))
	}

	vars <- .parseSetOutput(output[grepl("^[A-Z_]+=", output)])

	# GISBASE is set from the `gisBase` argument, which the user chose
	vars <- vars[names(vars) != "GISBASE"]
	if (length(vars) > 0L) do.call(Sys.setenv, as.list(vars))

	invisible(vars)

}

#' Create "GRASS" region files and define the coordinate reference system
#'
#' @description Creates the `DEFAULT_WIND` and `WIND` files if they do not exist, saves the region as "input", and applies the coordinate reference system of `SG` to a new location.
#'
#' @param locationPath Character: Path to the **GRASS** location.
#' @param mapset Character: Name of the active mapset.
#' @param SG A `SpatRaster` or `NULL`: Defines the region and coordinate reference system.
#' @param ignore.stderr Logical: If `TRUE`, ignore standard error of **GRASS** tools.
#'
#' @returns `NULL` (invisibly).
#'
#' @noRd
.writeWind <- function(locationPath, mapset, SG = NULL, ignore.stderr) {

	defaultWind <- file.path(locationPath, "PERMANENT", "DEFAULT_WIND")
	useSG <- !file.exists(defaultWind) && !is.null(SG)

	if (!file.exists(defaultWind)) {

		# region of a single cell, used if there is no raster from which to define the region
		isLonLat <- FALSE
		extent <- c(xmin = 0, xmax = 1, ymin = 0, ymax = 1)
		resolution <- c(1, 1)
		dims <- c(rows = 1, cols = 1)

		if (useSG) {
			if (!inherits(SG, "SpatRaster")) stop("Argument `SG` must be a SpatRaster.")
			isLonLat <- isTRUE(terra::is.lonlat(SG))
			extent <- as.vector(terra::ext(SG))
			resolution <- terra::res(SG)
			dims <- c(rows = terra::nrow(SG), cols = terra::ncol(SG))
		}

		writeLines(
			c(
				paste("proj:      ", if (isLonLat) 3 else 99),
				"zone:       0",
				paste0("north:      ", extent[["ymax"]]),
				paste0("south:      ", extent[["ymin"]]),
				paste0("east:       ", extent[["xmax"]]),
				paste0("west:       ", extent[["xmin"]]),
				paste0("cols:       ", dims[["cols"]]),
				paste0("rows:       ", dims[["rows"]]),
				paste0("e-w resol:  ", resolution[1L]),
				paste0("n-s resol:  ", resolution[2L]),
				"top:        1",
				"bottom:     0",
				paste0("cols3:      ", dims[["cols"]]),
				paste0("rows3:      ", dims[["rows"]]),
				"depths:     1",
				paste0("e-w resol3: ", resolution[1L]),
				paste0("n-s resol3: ", resolution[2L]),
				"t-b resol:  1"
			),
			con = defaultWind
		)

	}

	for (wind in file.path(locationPath, c("PERMANENT", mapset), "WIND")) {
		if (!file.exists(wind)) file.copy(defaultWind, wind)
	}

	rgrass::execGRASS("g.region", save = "input", flags = "overwrite", ignore.stderr = ignore.stderr)

	wkt <- if (useSG) terra::crs(SG) else ""
	if (nzchar(wkt)) {

		wktFile <- tempfile(tmpdir = Sys.getenv("RGRASS_TEMPDIR"))
		on.exit(unlink(wktFile), add = TRUE)
		writeLines(wkt, con = wktFile)

		# the coordinate reference system can only be changed from the PERMANENT mapset
		currentMapset <- rgrass::execGRASS("g.mapset", flags = "p", intern = TRUE, ignore.stderr = ignore.stderr)
		if (currentMapset != "PERMANENT") {
			rgrass::execGRASS("g.mapset", mapset = "PERMANENT", flags = "quiet", ignore.stderr = ignore.stderr)
		}

		rgrass::execGRASS("g.proj", flags = "c", wkt = wktFile, ignore.stderr = ignore.stderr, intern = TRUE)

		# "g.proj" writes the codes for the projection and UTM zone to DEFAULT_WIND. The saved region was made before they were known, so it needs updated. Otherwise, restoring it makes tools like v.in.ogr conclude that data in the same UTM zone have a different coordinate reference system.
		savedWind <- file.path(locationPath, mapset, "windows", "input")
		savedLines <- readLines(savedWind)
		projLines <- grep("^(proj|zone):", readLines(defaultWind), value = TRUE)
		writeLines(c(projLines, grep("^(proj|zone):", savedLines, value = TRUE, invert = TRUE)), con = savedWind)

		rgrass::execGRASS("g.region", flags = "s", region = paste0("input@", mapset), ignore.stderr = ignore.stderr)
		rgrass::execGRASS("g.region", flags = "d", ignore.stderr = ignore.stderr)

		if (currentMapset != "PERMANENT") {
			rgrass::execGRASS("g.mapset", mapset = mapset, flags = "quiet", ignore.stderr = ignore.stderr)
		}

	}

	invisible(NULL)

}
