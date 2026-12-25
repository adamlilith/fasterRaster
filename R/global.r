#' Summary statistics for GRasters
#'
#' @description `global()` calculates a summary statistic across all the cells of a `GRaster`. It returns a single value for each layer of the raster.
#'
#' @param x A `GRaster` or missing.  If missing, then a vector of all of the accepted function names is returned.
#'
#' @param fun Character vector: The name of the function(s):
#' * `"*"`: All of the functions below.
#' * `"cv"`: Sample coefficient of variation (expressed as a proportion of the mean).
#' * `"cvpop"`: Population coefficient of variation (expressed as a proportion of the mean).
#' * `"max"` and `"min"`: Highest and lowest values across non-`NA` cells. NB: [minmax()] is faster.
#' * `"mean"` (default): Average.
#' * `"meanAbs"`: Mean of absolute values.
#' * `"median"`: Median.
#' * `"quantile"`: Quantile (see also argument `probs`).
#' * `"range"`: Range. Note that following [terra::global()], the minimum and maximum are reported, not the actual range.
#' * `"sd"`: Sample standard deviation (same as [stats::sd()]).
#' * `"sdpop"`: Population standard deviation.
#' * `"sum"`: Sum.
#' * `"var"`: Sample variance (same as [stats::var()]).
#' * `"varpop"`: Population variance.
#'
#' @param probs Numeric within the range from 0 to 1: Quantile(s) at which to calculate `quantile`.
#'
#' @param ... Other arguments (unused).
#'
#' @returns If `x` is missing, the function returns a character vector of all accepted function names. If `x` is a `GRaster`, a data frame with the specified statistics is returned.
#'
#' @seealso [terra::global()] and **GRASS** tool `r.univar`
#'
#' @example man/examples/ex_global.r
#'
#' @aliases global
#' @rdname global
#' @exportMethod global
methods::setMethod(
	f = "global",
	signature = c(x = "GRaster"),
	definition = function(
		x,
		fun = "mean",
		probs = seq(0, 1, 0.25),
		...
	) {

	.global(x = x, fun = fun, probs = probs)

	} # EOF
)

# x 		A `GRaster` or the [sources()] name of one
# fun 		character
# probs		numeric in [0, 1]
#' @noRd
.global <- function(x, fun, probs = seq(0, 1, 0.25)) {

	if (inherits(x, "GRaster")) {
		.locationRestore(x)
		.region(x)
		src <- sources(x)
	} else {
		src <- x
	}

	if (any(fun == "*")) fun <- global()
	funs <- global()
	fun <- omnibus::pmatchSafe(fun, funs, useFirst = TRUE, error = TRUE)

	if (any(fun == "range")) {
		if (length(fun) == 1L) {
			fun <- c("min", "max")
		} else {
			where <- which(fun == "range")
			lf <- length(fun)
			if (where == 1L) {
				fun <- c("min", "max", fun[2L:lf])
			} else if (where == lf) {
				fun <- c(fun[1L:(lf - 1L)], "min", "max")
			} else {
				fun <- c(fun[1L:(where - 1L)], "min", "max", fun[(where + 1L):lf])
			}
		}
	}

	fun <- unique(fun)
	if (any(fun == "quantile") && any(probs < 0) | any(probs > 1)) stop("The value for `probs` must be in the range [0, 1].")
	
	# large values in integer rasters cause overflow when calculating these statistics
	if (any(fun %in% c("cv", "cvpop", "sd", "sdpop", "var", "varpop"))) {

		srcIn <- src
		src <- .doubleIfLarge(srcIn)
		srcDoubles <- setdiff(src, srcIn)
		if (length(srcDoubles) > 0L) on.exit(.rm(srcDoubles, type = "raster", warn = FALSE), add = TRUE)

	}

	versionNumber <- grassInfo("versionNumber")

	out <- data.frame()
	nLayers <- length(src)

	### for each layer
	for (i in seq_len(nLayers)) {

		args <- list(
			cmd = "r.univar",
			map = src[i],
			flags = c(.quiet(), "r", "g"), # "g" ==> report values with full precision
			Sys_show.output.on.console = FALSE,
			echoCmd = FALSE,
			intern = TRUE
		)

		if (versionNumber >= 8.4) args$nprocs <- faster("cores")
		if (any(fun == "median")) args$flags <- c(args$flags, "e")

		info <- do.call(rgrass::execGRASS, args)

		# GRASS reports 0, -Inf, or NaN for statistics of a raster with only NA cells, so these are left as NA
		allNA <- .univarStat(info, "n") == 0

		if (any(fun == "quantile") && !allNA) {

			# NB using r.quantile() can be **much** faster than using "r.univar" to get quantiles!!! (minutes vs weeks)

			percents <- 100 * probs
			
			quantInfo <- rgrass::execGRASS(
				cmd = 'r.quantile',
				input = src[i],
				percentiles = percents,
				flags = c(.quiet(), "overwrite"),
				Sys_show.output.on.console = FALSE,
				echoCmd = FALSE,
				intern = TRUE
			)

		}
			
		# values for this layer
		nc <- length(fun)
		if (any(fun == "quantile")) nc <- nc + length(probs) - 1
		thisOut <- data.frame(
			matrix(NA_real_,
				ncol = nc,
				nrow = 1L
			),
			row.names = src[i]
		)
		
		if (any(fun == "quantile")) {
			
			colNames <- fun
			isQuant <- which(colNames == "quantile")
			quantNames <- paste0("quantile_", probs)
			nCols <- length(colNames)
			if (length(fun) == 1L & fun[1L] == "quantile") {
				colNames <- quantNames
			} else if (colNames[1L] == "quantile") {
				colNames <- c(quantNames, colNames[2L:nCols])
			} else if (colNames[nCols] == "quantile") {
				colNames <- c(colNames[1L:(nCols - 1L)], quantNames)
			} else {
				colNames <- c(colNames[(1L:(isQuant) - 1L)], quantNames, colNames[(isQuant + 1L):nCols])
			}
			names(thisOut) <- colNames
			
		} else {
			names(thisOut) <- fun
		}
			
		### for each function
		if (allNA) {
			funsToDo <- integer()
		} else {
			funsToDo <- seq_along(fun)
		}

		for (countFun in funsToDo) {

			thisFun <- fun[countFun]

			# name of the statistic in output from r.univar
			grassStat <- if (thisFun == "meanAbs") {
				"mean_of_abs"
			} else if (thisFun == "sdpop") {
				"stddev"
			} else if (thisFun == "varpop") {
				"variance"
			} else if (thisFun %in% c("mean", "min", "median", "sum")) {
				thisFun
			} else { 
				NA
			}
			
			if (!is.na(grassStat)) {
			
				this <- .univarStat(info, grassStat)

			} else {
			
				if (thisFun == "max") {
				
					this <- .univarStat(info, "max")

					# before GRASS 8.4, r.univar returns "nan" if no values are positive, so use the minimum of the negated values
					if (is.nan(this)) {

						srcNeg <- .makeSourceName("r_mapcalc", "raster")
						.r.mapcalc(ex = paste0(srcNeg, " = -", src[i]))
						on.exit(.rm(srcNeg, type = "raster", warn = FALSE), add = TRUE)

						this <- -.global(srcNeg, "min")[["min"]]

					}
					
				} else if (thisFun == "quantile") {
				
					# pattern <- "percentile: "
					# this <- info[grepl(info, pattern=pattern)]
					# this <- strsplit(this, split=":")[[1L]][2L]
					# this <- as.numeric(this)

					quantInfo <- quantInfo[seq_along(probs)]
					this <- strsplit(quantInfo, split = ":")
					this <- lapply(this, as.numeric)
					this <- do.call(rbind, this)
					this <- this[ , 3L, drop = TRUE]
					
				} else if (thisFun == "cvpop") {
				
					this <- .univarStat(info, "coeff_var") / 100 # GRASS reports a percentage
					
				} else if (thisFun == "cv") {
				
					mean. <- .univarStat(info, "mean")

					srcSS <- .makeSourceName("r_mapcalc", "rast")
					ex <- paste0(srcSS, " = (", src[i], " - ", mean., ")^2")
					
					.r.mapcalc(ex = ex)
				
					args <- list(
						cmd = "r.univar",
						flags = c("r", "g", .quiet()),
						map = srcSS,
						nprocs = faster("cores"),
						Sys_show.output.on.console = FALSE,
						echoCmd = FALSE,
						intern = TRUE
					)

					if (versionNumber >= 8.4) args$nprocs <- faster("cores")

					thisInfo <- do.call(rgrass::execGRASS, args = args)
					on.exit(.rm(srcSS, type = "raster", warn = FALSE), add = TRUE)

					ss <- .univarStat(thisInfo, "sum")

					n <- .univarStat(thisInfo, "n")
					stdev <- sqrt(ss / (n - 1))
					this <- stdev / mean.

				} else if (thisFun %in% c("var", "sd")) {
	
					mean. <- .univarStat(info, "mean")

					srcSS <- .makeSourceName("r_mapcalc", "raster")
					
					ex <- paste0(srcSS, " = (", src[i], " - ", mean., ")^2")
					.r.mapcalc(ex = ex)

					args <- list(
						cmd = "r.univar",
						flags = c("r", "g", .quiet()),
						map = srcSS,
						nprocs = faster("cores"),
						Sys_show.output.on.console = FALSE,
						echoCmd = FALSE,
						intern = TRUE
					)

					if (grassInfo("versionNumber") >= 8.4) args$nprocs <- faster("cores")

					thisInfo <- do.call(rgrass::execGRASS, args = args)
					on.exit(.rm(srcSS, type = "raster", warn = FALSE), add = TRUE)

					ss <- .univarStat(thisInfo, "sum")

					n <- .univarStat(thisInfo, "n")
					this <- ss / (n - 1)
					if (thisFun == "sd") this <- sqrt(this)

				} # custom function
				
			} # match function
			
			if (fun[countFun] != "quantile") {
				thisOut[1L, fun[countFun]] <- this
			} else {
				thisOut[1L, match(paste0("quantile_", probs), colnames(thisOut))] <- this
			}
				
		} # next function

		out <- rbind(out, thisOut)

	} # next layer

	rownames(out) <- names(x)
	out

}

#' Get a statistic from output of r.univar when using the "g" flag
#'
#' @param info Character vector: Output from `r.univar`.
#' @param stat Character: Name of the statistic in the output.
#'
#' @returns Numeric.
#'
#' @noRd
.univarStat <- function(info, stat) {

	pattern <- paste0("^", stat, "=")
	out <- info[grepl(info, pattern = pattern)]
	as.numeric(sub(out, pattern = pattern, replacement = ""))

}

#' @aliases global
#' @rdname global
#' @exportMethod global
methods::setMethod(
	f = "global",
	signature = c(x = "missing"),
	definition = function(x, ...) {
	
	c(
		# "countNA",
		# "countNonNA",
		"cv",
		"cvpop",
		"mean",
		"meanAbs",
		"median",
		"min",
		"max",
		"range",
		"sd",
		"sdpop",
		"sum",
		"var",
		"varpop",
		"quantile"
	)

	} # EOF
)
