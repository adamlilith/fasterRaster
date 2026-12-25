#' Aggregate raster cells into larger cells or combine geometries of a vector
#'
#' @description When applied to a `GRaster`, `aggregate()` creates a new raster with cells that are a multiple of the size of the cells of the original raster. The new cells can be larger or smaller than the original cells (this function thus emulates both the `terra::aggregate()` and [terra::disagg()] functions.)
#' 
#' When applied to a `GVector`, all geometries are combined into a "multipart" geometry, in which geometries are treated as if they were a single unit. Borders between aggregated geometries can be dissolved if the `dissolve` argument is `TRUE`. If the `GVector` has a data table associated with it, the output will also have a data table as long as there is at least one column with values that are all the same. Values of columns that do not have duplicated values will be converted to `NA`.
#'
#' @param x A `GRaster` or `GVector`.
#'
#' @param fact Numeric vector (rasters only): One, two, or three positive values. These reflect the size of the new cells as multiples of the size of the old cells. If just one value is supplied, this is used for all two or three dimensions. If two values are supplied, the first is multiplied by the east-west size of cells, and the second north-south size of cells (the raster must be 2D). If three values are supplied, the third value is used as the multiplier of the vertical dimension of cells. Values are calculated using all cells that have their centers contained by the target cell.
#'
#' Note that unlike `terra::aggregate()` and [terra::disagg()], these values need not be integers.
#'
#' @param fun Character (rasters only): Name of the function used to aggregate. For `GRaster`s, this is the function that summarizes across cells. For `GVector`s, this function will be used to calculate new values of numeric or integer cells.
#' * `mean`: Average (default)
#' * `median`: Median
#' * `mode`: Most common value
#' * `min`: Minimum
#' * `max`: Maximum
#' * `range`: Difference between maximum and minimum
#' * `sum`: Sum
#' * `varpop`: Population variance
#' * `sdpop`: Population standard deviation
#' * `quantile`: Quantile (see argument `prob`)
#' * `count`: Number of non-`NA` cell
#' * `diversity`: Number of unique values
#'
#' @param prob Numeric (rasters only): Quantile at which to calculate `quantile`, in the range \[0, 1\]. Quantiles are interpolated in the same way as the default of [stats::quantile()] when `weight` is `FALSE`. In versions of **GRASS** before 8.6, values other than 0, 0.25, 0.5, 0.75, 0.9, and 1 take longer to calculate and cannot be used if `weight` is `TRUE`.
#'
#' @param na.rm Logical (rasters only): If `FALSE` (default), propagate `NA` cells or `NA` values.
#'
#' @param weight Logical (rasters only): If `FALSE`, each source cell that has its center in the destination cell will be counted equally. If `TRUE`, the value of each source will be weighted the proportion of the destination cell the source cell covers.
#' 
#' @returns A `GRaster` or `GVector`.
#' 
#' @seealso [stats::aggregate()], [terra::aggregate()], [disagg()], [terra::disagg()]
#'
#' @example man/examples/ex_aggregate_disagg.r
#'
#' @aliases aggregate
#' @rdname aggregate
#' @exportMethod aggregate
methods::setMethod(
	f = "aggregate",
	signature = c(x = "GRaster"),
	definition = function(
		x,
		fact = 2,
		fun = "mean",
		weight = FALSE,
		prob = NULL,
		na.rm = FALSE
	) {

	if (any(fact <= 0)) stop("Values of `fact` must be > 0.")

	funs <- c("mean", "median", "mode", "min", "maximum", "range", "quantile", "sum", "varpop", "sdpop", "count", "diversity")
	fun <- omnibus::pmatchSafe(tolower(fun), funs)
	
	if (fun == "mean") {
		fun <- "average"
	} else if (fun == "min") {
		fun <- "minimum"
	} else if (fun == "max") {
		fun <- "maximum"
	} else if (fun == "varpop") {
		fun <- "variance"
	} else if (fun == "sdpop") {
		fun <- "stddev"
	} else if (fun == "quantile") {
		
		if (is.null(prob)) stop("A value must be specified for `prob` if the aggregating function is `quantile`.")
		
		if (prob < 0 | prob > 1) stop("Argument `prob` must be in the range [0, 1].")

	}

	# r.resamp.stats in GRASS < 8.6 truncates `quantile` to an integer, so always returns the minimum or maximum. These quantiles have their own method.
	method <- fun
	slowQuantile <- FALSE
	if (fun == "quantile" && grassInfo("versionNumber") < 8.6) {

		probs <- c(0, 0.25, 0.5, 0.75, 0.9, 1)
		methods <- c("minimum", "quart1", "median", "quart3", "perc90", "maximum")

		if (prob %in% probs) {
			method <- methods[match(prob, probs)]
		} else if (weight) {
			stop("Weighted quantiles other than 0, 0.25, 0.5, 0.75, 0.9, and 1 require GRASS 8.6 or later.")
		} else {
			slowQuantile <- TRUE
		}

	}
	
	.locationRestore(x)
	.region(x)

	if (is.2d(x)) {
		
		if (length(fact) == 1L) fact <- rep(fact, 2L)
		if (length(fact) == 3L) stop("This is a 2D raster. Only 1 or 2 values are allowed for `resol`.")
	
		resol <- res(x)
		resol <- resol * fact
		.regionRes(resol, respect = "extent")
	
	} else if (is.3d(x)) {
	
		if (length(fact) == 1L) fact <- rep(fact, 3L)
		if (length(fact) == 2L) {
			warning("This is a 3D raster, but `resol` has only 2 values.\n  Assuming third dimension will not be aggregated.")
			fact[3L] <- 1
		}
	
		resol <- res3d()
		resol <- resol * fact
		.regionRes(resol)

	}

	args <- list(
		cmd = "r.resamp.stats",
		input = NA_character_,
		output = NA_character_,
		method = method,
		flags = c(.quiet(), "overwrite")
	)
	
	if (weight) args$flags <- c(args$flags, "w")
	if (!na.rm) args$flags <- c(args$flags, "n")
	if (method == "quantile") args <- c(args, quantile = prob)
	
	nLayers <- nlyr(x)
	srcs <- .makeSourceName("aggregate", "raster", n = nLayers)
	for (i in seq_len(nLayers)) {
		
		args$input <- sources(x)[i]
		args$output <- srcs[i]
		
		if (slowQuantile) {

			.region(x)
			srcQuantile <- .zoneQuantile(src = sources(x)[i], dims = dim(x)[1L:2L], fact = fact, prob = prob)
			.region(x)
			.regionRes(resol, respect = "extent")

			# any other method shows which cells should be NA
			args$output <- .makeSourceName("aggregate_mask", "raster")
			args$method <- "minimum"
			do.call(rgrass::execGRASS, args = args)

			# r.mapcalc uses the value at the center of each aggregated cell, and all cells of a zone have the same value
			ex <- paste0(srcs[i], " = if(isnull(", args$output, "), null(), ", srcQuantile, ")")
			.r.mapcalc(ex)
			.rm(c(args$output, srcQuantile), type = "raster", warn = FALSE)

		} else {
			do.call(rgrass::execGRASS, args = args)
		}
		
		if (datatype(x, type = "GRASS")[i] == "CELL" & fun %in% c("mode", "minimum", "maximum")) {
			
			srcIn <- srcs[i]
			srcs[i] <- .makeSourceName("aggregate_int", "raster")
			ex <- paste0(srcs[i], " = int(", srcIn, ")")
			.r.mapcalc(ex)
			
		}

		if (fun %in% c("median", "mode", "min", "max")) {
			levs <- cats(x)[[i]]
		} else {
			levs <- NULL
		}

		this <- makeGRaster(srcs[i], names = names(x)[i], levels = levs)
		if (i == 1L) {
			out <- this
		} else {
			out <- c(out, this)
		}
		
	}
	out

	} # EOF
)

#' Quantile of the cells that will be aggregated into the same cell
#'
#' @description This function is used by [aggregate()] in versions of **GRASS** in which `r.resamp.stats` cannot calculate most quantiles. The region must be set to that of the raster. The raster is processed in blocks of rows because `r.stats.quantile` holds all values in memory.
#'
#' @param src Character: [sources()] name of a raster.
#' @param dims Numeric vector: Number of rows and columns of the raster.
#' @param fact Numeric vector: Number of columns and number of rows to aggregate (in this order).
#' @param prob Numeric: Quantile.
#' @param maxCells Numeric: Approximate number of cells to process at a time.
#'
#' @returns Character: [sources()] name of a raster with the same resolution as `src`, extended to the south and east. Cells have the quantile of the aggregated cell in which their center falls (ignoring `NA`s).
#'
#' @noRd
.zoneQuantile <- function(src, dims, fact, prob, maxCells = 1E7) {

	# use the same values in R and in r.mapcalc
	factText <- as.character(fact)
	fact <- as.numeric(factText)

	region <- .region()
	north <- N(region)
	west <- W(region)
	ewres <- (E(region) - west) / dims[2L]
	nsres <- (north - S(region)) / dims[1L]

	# add rows and columns so aggregated cells that extend past the south and east edges are filled... rounding removes floating-point error
	extendDim <- function(n, by) max(n, ceiling(round(by * ceiling(round(n / by, 6L)), 6L)))
	nRows <- extendDim(dims[1L], fact[2L])
	nCols <- extendDim(dims[2L], fact[1L])

	# row of the aggregated raster in which each row falls... like r.resamp.stats, a center on a border belongs to the cell to the west or north
	aggRows <- ceiling((seq_len(nRows) - 0.5) / fact[2L])
	nAggCols <- ceiling((nCols - 0.5) / fact[1L])

	aggRowsPerBlock <- max(1, floor(maxCells / (nCols * fact[2L])))
	blocks <- split(seq_len(nRows), (aggRows - 1) %/% aggRowsPerBlock)

	setRegion <- function(rows) {
		rgrass::execGRASS(
			cmd = "g.region",
			n = as.character(north - (rows[1L] - 1) * nsres),
			s = as.character(north - rows[length(rows)] * nsres),
			w = as.character(west),
			e = as.character(west + nCols * ewres),
			rows = length(rows),
			cols = nCols,
			flags = .quiet()
		)
	}

	# r.stats.quantile otherwise writes float-type values
	oldDouble <- Sys.getenv("GRASS_FP_DOUBLE", unset = NA)
	Sys.setenv(GRASS_FP_DOUBLE = "TRUE")
	on.exit(if (is.na(oldDouble)) Sys.unsetenv("GRASS_FP_DOUBLE") else Sys.setenv(GRASS_FP_DOUBLE = oldDouble))

	srcZones <- .makeSourceName("aggregate_zones", "raster")
	srcBlocks <- character()

	for (block in blocks) {

		setRegion(block)

		# unique integer for each aggregated cell in this block
		rowsBefore <- block[1L] - 1
		aggRowsBefore <- aggRows[block[1L]] - 1
		aggRow <- paste0("ceil((row() + ", rowsBefore, " - 0.5) / ", factText[2L], ")")
		aggCol <- paste0("ceil((col() - 0.5) / ", factText[1L], ")")
		ex <- paste0(srcZones, " = int((", aggRow, " - 1 - ", aggRowsBefore, ") * ", nAggCols, " + ", aggCol, ")")
		.r.mapcalc(ex)

		# r.stats.quantile fails if all cells are NA
		stats <- rgrass::execGRASS(
			cmd = "r.univar",
			map = src,
			flags = c(.quiet(), "g"),
			intern = TRUE
		)

		if (!any(stats == "n=0")) {

			srcBlock <- .makeSourceName("aggregate_quantile", "raster")
			rgrass::execGRASS(
				cmd = "r.stats.quantile",
				base = srcZones,
				cover = src,
				percentiles = 100 * prob,
				output = srcBlock,
				flags = c(.quiet(), "overwrite")
			)
			srcBlocks <- c(srcBlocks, srcBlock)

		}

	} # next block

	if (length(srcBlocks) == 1L) {
		# cells outside of a raster are NA, so it does not matter if other blocks were skipped
		out <- srcBlocks
	} else {

		setRegion(seq_len(nRows))
		out <- .makeSourceName("aggregate_quantile", "raster")
		if (length(srcBlocks) == 0L) {
			.r.mapcalc(paste0(out, " = double(null())"))
		} else {
			rgrass::execGRASS(
				cmd = "r.patch",
				input = srcBlocks,
				output = out,
				flags = c(.quiet(), "overwrite")
			)
			.rm(srcBlocks, type = "raster", warn = FALSE)
		}

	}
	.rm(srcZones, type = "raster", warn = FALSE)
	out

}

#' @aliases aggregate
#' @rdname aggregate
#' @exportMethod aggregate
methods::setMethod(
	f = "aggregate",
	signature = c(x = "GVector"),
	function(x) {

	.locationRestore(x)
	gtype <- geomtype(x)
	# src <- .aggregate(x, dissolve = dissolve, gtype = gtype, copy = TRUE)
	src <- .aggregate(x, dissolve = TRUE, gtype = gtype, copy = TRUE)

	# aggregate data table
	if (nrow(x) == 0L) {
		aggTable <- NULL
	} else {

		table <- as.data.table(x)
			
		if (nrow(x) == 1L) {
			aggTable <- table
		} else {

			dups <- rep(FALSE, ncol(table))
			rowsMinus1 <- nrow(table) - 1L
			
			for (i in 1L:ncol(table)) {
				if (sum(duplicated(table[ , ..i])) == rowsMinus1) dups[i] <- TRUE
			}

			if (!any(dups)) {
				aggTable <- NULL
			} else {

				aggTable <- table[1L, ]
				classes <- sapply(table, class)
				
				for (i in 1L:ncol(table)) {

					if (!dups[i]) {
						
						if (classes[i] == "character") {
							assign <- NA_character_
						} else if (classes[i] == "integer") {
							assign <- NA_integer_
						} else if (classes[i] == "numeric") {
							assign <- NA_real_
						} else {
							assign <- NA
						}
						aggTable[1L, i] <- assign
					}
				} # for each data table column

			} # if there is at least one entirely-duplicated row

		} # if table has >= 1 row

	} # if data table has >= 2 rows

	makeGVector(src, table = aggTable)

	} # EOF
)

#' @param x `GVector` or [sources()] name
#' @param gtype geomtype (fasterRaster)
#' @param dissolve Logical
#' @param copy Logical: If TRUE, make copy of vector before operations
#' @noRd
.aggregate <- function(x, dissolve, gtype, copy) {

	if (inherits(x, "GVector")) {
		.locationRestore(x)
		src <- sources(x)
	} else {
		src <- x
	}
	
	if (copy) src <- .copyGVector(src)
	
	oldcats <- .vCats(src, db = FALSE)
	if (length(oldcats) > 1L) {

		table <- data.table::data.table(fr = rep(1L, length(oldcats)))
		.vAttachDatabase(src, table = table, replace = TRUE, cats = oldcats)

		# newcats <- data.frame(oldfr = oldcats, fr = rep(1L, length(oldcats)))
		
		# tf <- tempfile(fileext = ".csv")
		# tft <- paste0(tf, "t")
		# utils::write.csv(newcats, tf, row.names = FALSE)
		# # tableType <- '"Integer","Integer"'
		# tableType <- '"Integer"'
		# write(tableType, tft)

		# # import table with new categories
		# srcTable <- .makeSourceName("db_in_ogr", "table")
		
		# rgrass::execGRASS(
			# cmd = "db.in.ogr",
			# input = tf,
			# output = srcTable,
			# flags = c(.quiet(), "overwrite")
		# )

		# # connect table to copy of vector
		# srcIn <- .copyGVector(src)

		# rgrass::execGRASS(
			# cmd = "v.db.join",
			# map = srcIn,
			# other_table = srcTable,
			# other_column = "oldfr",
			# column = "fr",
			# flags = .quiet()
		# )

		srcIn <- src
		src <- .makeSourceName("aggregate_v_reclass", "vector")
		
		rgrass::execGRASS(
			"v.reclass",
			input = srcIn,
			output = src,
			column = "fr",
			flags = c(.quiet(), "overwrite")
		)

		if (dissolve & gtype == "polygons") {
					
			table <- data.table::data.table(fr = rep(1L, length(oldcats)))

			src <- .copyGSpatial(x)
			.vAttachDatabase(src, table = table, replace = TRUE)

			srcIn <- src
			src <- .makeSourceName("v_extract", "vector")

			rgrass::execGRASS(
				cmd = "v.extract",
				input = srcIn,
				output = src,
				new = 1L,
				flags = c(.quiet(), "overwrite", "d", "t")
			)
		
		}

	} # if >1 geometry

	src

} # EOF
