#' Combine one or more GVectors
#'
#' @description `rbind()` combines two or more `GVector`s of the same type (points, lines, or polygons) and same coordinate reference system. You can speed operations by putting the vector that is largest in memory first in `rbind(...)`. If the `GVector`s have data tables, these will also be combined using `rbind()` if their column names and data types match.
#'
#' Polygon `GVector`s that share borders can be combined, but those that overlap cannot because **GRASS** vectors cannot represent overlapping polygons. In this case, the function stops with an error. Use [union()] to split polygons where they overlap, or keep the `GVector`s in a `list`.
#'
#' @param ... One or more `GVector`s.
#' @param deparse.level See [rbind()].
#'
#' @returns A `GVector`.
#'
#' @example man/examples/ex_cbind_rbind_addTable_dropTable.r
#'
#' @seealso [colbind()], \code{\link[fasterRaster]{addTable<-}}, [dropTable()]
#'
#' @aliases rbind
#' @rdname rbind
#' @exportMethod rbind
methods::setMethod(
	f = "rbind",
	signature = "GVector",
	function(...) {
	
	dots <- list(...)
	.locationRestore(dots[[1L]])

	# unlist any lists
	dots <- omnibus::unlistRecursive(dots)

	# comparable?
	nDots <- length(dots)
	if (nDots == 1L) {
		return(dots[[1L]])
	} else if (nDots > 1L) {
		for (i in 2L:nDots) compareGeom(dots[[1L]], dots[[i]], geometry = TRUE, topo = TRUE)
	}

	if (geomtype(dots[[1L]]) == "polygons") .stopIfOverlap(dots)

	### recat everything
	# v.patch does not increment cat numbers, so different geometries will have the same cat.
	# This step increases cat numbers in each subsequent vector so conflicts do not happen.

	srcs <- sapply(dots, sources)
	src <- .rbind(srcs)

	# x <- dots[[1L]]
	# src <- sources(x)
	# srcs <- sapply(dots, sources)

	# cats <- .vCats(src, db = FALSE)
	# topCat <- max(cats)
	
	# for (i in 2L:nDots) {

	# 	srcs[i] <- .vIncrementCats(srcs[i], add = topCat)
	# 	cats <- .vCats(srcs[i], db = FALSE)
	# 	topCat <- max(cats)
	
	# }

	# ### combine vectors
	# # seems like we can combine at least 11 vectors at a time, but not a lot at a time
	# srcsAtATime <- 10L # number of sources to combine at a time (plus the running `x` source)

	# nSrcs <- length(srcs)
	# sets <- ceiling(nSrcs / srcsAtATime)
	
	# for (set in seq_len(sets)) {

	# 	index <- (1L + srcsAtATime * (set - 1L)) : min(nSrcs, set * srcsAtATime)
	# 	srcIn <- srcs[index]
	# 	input <- paste(srcIn, collapse = ",")
	# 	input <- paste0(src, ",", input)
	
	# 	src <- .makeSourceName("v_patch", "vector")

	# 	rgrass::execGRASS(
	# 		cmd = "v.patch",
	# 		input = input,
	# 		output = src,
	# 		flags = c(.quiet(), "overwrite")
	# 	)
		
	# }

	### combine data tables if possible
	tables <- lapply(dots, as.data.frame)
	tables <- lapply(tables, data.table::as.data.table)
	
	nRows <- sapply(tables, nrow)
	nGeoms <- sapply(dots, ngeom)
	if (all(nRows == nGeoms)) {
		table <- tryCatch(
			do.call(rbind, tables),
			error = function(cond) FALSE
		)
	} else {
		table <- FALSE
	}

	if (is.logical(table)) {

		warning("Data tables cannot be combined so will be dropped from the output vector.")
		table <- NULL

	}

	makeGVector(src, table = table)
	
	} # EOF
)

#' Stop if polygons in different GVectors overlap
#'
#' @description **GRASS** cannot represent overlapping polygons in one vector. Combining them does not cause an error in **GRASS**, but the area of overlap is lost from all but one of the polygons.
#'
#' @param x A list of two or more "polygons" `GVector`s in the active location.
#'
#' @returns `TRUE` (invisibly) if no polygons overlap. Otherwise, the function stops with an error.
#'
#' @noRd
.stopIfOverlap <- function(x) {

	extents <- lapply(x, ext, vector = TRUE)

	for (i in 2L:length(x)) {
		for (j in seq_len(i - 1L)) {

			# comparing extents is much faster than overlaying vectors
			a <- extents[[j]]
			b <- extents[[i]]
			extentsOverlap <- a[["xmin"]] < b[["xmax"]] && b[["xmin"]] < a[["xmax"]] && a[["ymin"]] < b[["ymax"]] && b[["ymin"]] < a[["ymax"]]

			if (extentsOverlap) {

				src <- .makeSourceName("v_overlay", "vector")
				rgrass::execGRASS(
					cmd = "v.overlay",
					ainput = sources(x[[j]]),
					binput = sources(x[[i]]),
					output = src,
					operator = "and",
					flags = c(.quiet(), "overwrite", "t")
				)
				
				info <- rgrass::execGRASS("v.info", map = src, flags = "t", intern = TRUE)
				.rm(src, type = "vector", warn = FALSE, verify = FALSE)

				if (!("areas=0" %in% info)) stop("Polygons in vectors ", j, " and ", i, " overlap, so they cannot be combined with rbind(). Use union() to split polygons where they overlap, or keep the vectors in a list.")

			}

		}
	}
	invisible(TRUE)

}

#' Merge vectors in GRASS
#'
#' This function combines vectors with the same geometry in **GRASS**.
#'
#' @param srcs Character vector: The [sources()] names of vectors to combine. They must have the same [geomtype()].
#' @returns Character: [sources()] name of the combined vector in **GRASS**.
#'
#' @noRd
.rbind <- function(srcs) {

	thisCats <- .vCats(srcs[1L], db = FALSE)
	topCat <- max(thisCats)
	
	nSrcs <- length(srcs)
	for (i in 2L:nSrcs) {

		srcs[i] <- .vIncrementCats(srcs[i], add = topCat)
		thisCats <- .vCats(srcs[i], db = FALSE)
		topCat <- max(thisCats)
	
	}

	### combine vectors
	# seems like we can combine at least 11 vectors at a time, but not a lot at a time
	srcsAtATime <- 10L # number of sources to combine at a time (plus the running `x` source)

	src <- srcs[1L]
	srcs <- srcs[-1L] # already in `src`, so adding it again would duplicate its geometries
	nSrcs <- length(srcs)
	sets <- ceiling(nSrcs / srcsAtATime)
	
	for (set in seq_len(sets)) {

		index <- (1L + srcsAtATime * (set - 1L)) : min(nSrcs, set * srcsAtATime)
		srcIn <- srcs[index]
		input <- paste(srcIn, collapse = ",")
		input <- paste0(src, ",", input)
	
		src <- .makeSourceName("v_patch", "vector")

		rgrass::execGRASS(
			cmd = "v.patch",
			input = input,
			output = src,
			flags = c(.quiet(), "overwrite")
		)
		
	}
	src

}

# rbind <- function(...) UseMethod("rbind")
