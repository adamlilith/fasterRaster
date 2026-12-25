# fasterRaster 8.5.2.0 (2026-12-25)
o **fasterRaster** now states that it needs **GRASS** 8.3 or higher. Previously, the package description said 8.0.  
o Now works with **GRASS** installed with the OSGeo4W installer *or* the standalone installer.  
o Hidden function `.startGRASS()`, adapted from `initGRASS()` in the **rgrass** package, starts **GRASS**. On Windows, it can use OSGeo4W and QGIS installations of **GRASS** from any **R** session. It also defines the resource folders needed by upcoming versions of **GRASS**.  
o Raster calculations can use more than one core (see `faster("cores")`) with **GRASS** 8.5 and later.  
o On macOS, addons installed with **GRASS** 8.5 and later are found in their new default folder (e.g., `~/Library/GRASS/GRASS8/Addons8.5`).  
o On Linux and macOS, addons already in the default **GRASS** addons folder are found when **fasterRaster** starts **GRASS**. Previously, this folder was sought inside the working folder.  
o On Linux and macOS, the first addon installed goes into the default **GRASS** addons folder, which is created if it does not exist. Previously, it went into the working folder and was not found. Newly-installed addons can also be used without restarting **R**.  
o `removeAddon()` now removes addons, and `installAddon()` can re-install an addon that is already installed. Previously, both failed.  
o On Windows, `addons()`, `installAddon()`, and `removeAddon()` no longer fail with "'g.extension.exe' not found" if a **GRASS** tool was called before **GRASS** was started. If **GRASS** has not been started, these functions now say so.  
o `addons()` now reports the addons that have a program in the addons folder. Previously, it relied on a list kept by **GRASS**, which can be out of date. `removeAddon()` now deletes programs on Windows that **GRASS** has no record of installing.  
o On Windows, `installAddon()` now works with **GRASS** 8.5.0. The **GRASS** tool `g.extension` seeks addons for this version on a server that does not have them, so they are now downloaded from the **GRASS** website if this fails. The addons folder is created if it does not exist.  
o On Windows, functions that use compiled addons, like `centroids()`, no longer fail with "not parsed" if the addon warns that it was built against a different version of **GRASS**.  
o `installAddon()` now shows the messages from **GRASS** if an addon cannot be installed.  
o `centroids()` now reports the correct y-coordinates in the table of the output when the input is a `GRaster`. Previously, the `y` column held the volume of each clump.  
o `centroids()` for a `GVector` no longer fails with "Vector map not found" if a raster or vector with a different coordinate reference system was loaded or used after the `GVector` was made.  
o `convHull()`, `delaunay()`, `droplevels()`, `extend()`, `neighborhoodMatrix()`, `nonnacell()`, and `update()` no longer fail if a raster or vector with a different coordinate reference system was loaded or used after the input was made.  
o `nonnacell()` and `droplevels()` now always use the entire raster. Previously, if a smaller raster had just been used, `nonnacell()` could count too few cells, and `droplevels()` could drop levels that were in the raster.  
o On Linux and macOS, returning to a raster or vector with a different coordinate reference system no longer sometimes fails with "There appears to be an active GRASS session in selected mapset". `.startGRASS()` now uses the ID of the **R** process instead of a random number to lock **GRASS** mapsets, and unlocks the mapset it leaves.  
o `convHull()` with `by` now names each hull in the output list by its group and warns if a group is skipped because it has too few locations. The help file now says that the output is a list.  
o `rbind()` now stops with an error if polygons in different `GVector`s overlap. Previously, the area of overlap could be lost without an error.  
o `rbind()` no longer duplicates the geometries of the first `GVector`. Previously, this could give, for example, too many points or lines that were too long.  
o `crds()` and `st_coordinates()` now return one row per point for "points" `GVector`s. Previously, points that shared a geometry ("multipart" points) were dropped or caused an error. This may affect code that expects one row per geometry.  
o `aggregate()` for a `GVector` no longer fails with "Column <fr> not found".  
o `smoothGeom()` no longer fails if `dist` is not specified.  
o `extract()` with a "points" `GVector` returns one row per point, in the order of the geometries, so values always match the coordinates when `xy = TRUE`.  
o `[` for a `GVector` now always returns the geometries that match the rows of the data table. Previously, if **GRASS** stored geometries in a different order from the table, it could return the wrong geometries with no error, so **results from subsetting a "polygons" or "lines" `GVector` may differ from previous versions**.  
o `extract()` from a `GRaster` with a "lines" or "polygons" `GVector` no longer fails when `overlap = TRUE` (the default), and returns one row per geometry. Previously, `overlap = FALSE` returned one row per subgeometry.  
o `extract()` from a `GRaster` with a "lines" or "polygons" `GVector` now works for `fun = "sd"`, `"var"`, and `"cv"`. Columns are in the order of `fun`.  
o `extract()` from a `GRaster` now uses the entire raster, even if a smaller raster was used beforehand.  
o `global()`, `zonal()`, `extract()`, `scale()`, `scalepop()`, and `princomp()` now calculate the correct standard deviation, variance, and coefficient of variation for integer rasters with values >46340 or <-46340. Previously, these could be wrong (often 0) with no error, because of integer overflow in **GRASS**.  
o `fast()` no longer turns `NA`s into -1 when a `SpatRaster` held in memory has only positive, whole numbers, or when loading a file with an unsigned 32-bit integer data type (`INT4U`). Files with signed 8-bit (`INT1S`) and 64-bit (`INT8S` and `INT8U`) integer data types are now also loaded correctly.  
o Arithmetic between a `GRaster` and a number now uses up to 15 significant digits of the number. Previously, numbers were rounded to four decimal places with no error (e.g., `x * 0.00001` was 0), so **output from arithmetic may differ from previous versions**.  
o Large, round numbers and very small numbers no longer cause errors when used with `GRaster`s (e.g., `x > 100000` or `stretch(x, smax = 200000)`).  
o `aggregate()` for a `GRaster` now works when `fun = "sdpop"`.  
o `global()` and `zonal()` no longer round values to six significant digits.  
o `aggregate()` for a `GRaster` with `fun = "quantile"` now returns the requested quantile. Previously, it returned the minimum for any `prob` less than 1 with no error (a bug in **GRASS** before version 8.6), so **results may differ from previous versions**. In these versions of **GRASS**, `prob` values other than 0, 0.25, 0.5, 0.75, 0.9, and 1 are slower and cannot be used with `weight = TRUE`.  
o Arithmetic on integer `GRaster`s and `prod()` no longer return wrong values with no error if the result is larger than 2147483647 or smaller than -2147483647. If this could happen, the output is now a "double" raster. Otherwise, it is still an integer raster.  
o Raising an integer `GRaster` to a negative power no longer returns only `NA`s.  
o `rast()` no longer fails for categorical `GRaster`s.  
o `writeRaster()` and `rast()` no longer fail for integer rasters with values less than -32768. Integer rasters that do not fit in smaller types are now saved as 32-bit integers, not as 64-bit floating-point values.  
o `datatype()` with `type = "terra"` or `"GDAL"` now reports `INT2S` or `Int16` for integer rasters with negative values that fit in this type, instead of `INT4S` or `Int32`.  
o `focal()` with a weights matrix no longer fails on Linux and macOS. Weights are now used to 15 significant digits instead of 7, and large matrices are written correctly.  
o `aggregate()` for a `GRaster` no longer adds an empty row or column when the size of cells cannot be represented exactly.  
o `writeRaster()` and `rast()` no longer fail for integer rasters that have a maximum of 255 and `NA` cells. These are saved as `INT2U` (`UInt16`).  
o `writeRaster()` now uses specific integer types in `datatype` (e.g., `INT4S`). Previously, it saved 64-bit floating-point values. As a result, the function now fails if values do not fit in the type or if the raster is not an integer raster.  
o `activeCat()<-` no longer fails if a layer that is not being changed is not categorical, and can now set the active column by name.  
o `writeRaster()` no longer fails when saving to ASCII (`.asc`) files. Files are saved in the ESRI ASCII grid format, along with a `.prj` file with the coordinate reference system.  
o `writeRaster()` and `rast()` no longer fail for integer rasters that have only `NA` cells.  
o `activeCats()` with `names = TRUE` now returns the name of the active column. Previously, it returned the name of the column before it.  
o `writeRaster()` can now save Erdas Imagine (`.img`) and R raster (`.grd`) files. Previously, every format except GeoTIFF failed. The function now stops with an informative error if the format is not supported, and `writeRaster()` with no arguments lists only the formats that can be used.  
o `writeRaster()` now accepts `createopt`, which passes options for creating a file to **GDAL**. Previously, using it caused an error.  
o `extract()` from a `GVector` at more than 900 points now numbers `id.y` across all points. Previously, numbering restarted every 900 points.  
o `as.points()` no longer returns points along holes in polygons that do not belong to any geometry.  
o `fast()` now keeps every point of "multipoint" vectors. Previously, only the first point of each geometry was kept.  
o `fast()` now loads "points" and "lines" vectors, and any vector for which `snap` or `area` is specified, when they are in a UTM coordinate reference system. Previously, **GRASS** refused to load them because "Coordinate reference system of dataset does not appear to match current project". On Windows, the error was "argument is of length zero".  
o `fast()` now stops with the messages from **GRASS** if a vector cannot be loaded on Windows.  
o `spatSample()` for a `GVector` no longer adds a column named `xy` when `xy = TRUE` and `values = TRUE`, and now works when `zlim` is specified.  
o `kernel()` now uses Silverman's rule to select the bandwidth when using the (default) Epanechnikov kernel with `optimize = TRUE` and `h = NULL`, as documented. Previously, it used 1/5th of the shorter side of the extent, so **output from default settings will differ from previous versions**.  
o Removed the `addonsDir` option from `faster()`. It had no effect, because **fasterRaster** uses the default **GRASS** addons folder. Code that sets this option will still run, but will show a warning.  
o Updates to run with **GRASS** 8.5 and 8.6.  
o `longlat()` now reports the coordinates of cell centers with **GRASS** 8.3 and 8.4. Previously, they were off by half a cell with these versions. It also works with `degrees = FALSE`, which caused an error with any version.  
o `global()`, `zonal()`, and `extract()` (with lines or polygons) now report the correct maximum and range with **GRASS** 8.3 if no values are positive. Previously, the maximum was the minimum or missing (a bug in **GRASS** before version 8.4).  
o `global()` now returns `NA` for rasters with only `NA` cells. Previously, it failed or returned 0, `-Inf`, or `NaN`, depending on the statistic. `datatype()` no longer fails on these rasters.  
o `vect()` and `st_as_sf()` now return polygons in the same order as in the `GVector` with **GRASS** 8.3 and 8.4.  
o `st_as_sf()` no longer needs the **tibble** package, so its output is now a plain `sf` data frame.  
o `vect()`, `st_as_sf()`, and `writeVector()` no longer include a data table that was removed with `dropTable()`, or that was saved earlier if `attachTable = FALSE`.  
o `writeVector()` now stops with an informative error if the installation of **GRASS** cannot save netCDF files. It also recognizes the extension `.nc`. `format = "GeoJSON"` no longer fails.  
o `extract()` now returns `NA` instead of `-Inf` for the maximum of lines or polygons that have only `NA` cells with **GRASS** 8.4 and later.  
o `fillNAs()` now uses the value of `lambda`, which was ignored. If `lambda` is `NULL`, it uses the default value in **GRASS** (0.01), as it did before. The help incorrectly said that it used cross-validation. It also no longer warns that `max` is less than the actual maximum when it is not, and does so when it is.  
o Examples for `fillNAs()` and `interpSplines()` now use coarser rasters.  

# fasterRaster 8.4.1.4 (2026-11-24)
o Small update to `import` to fix issue on some Linux systems.  

# fasterRaster 8.4.1.3 (2026-11-16)

### New functions and functionality
o `as.data.frame()` and `as.data.table()` now work on `GRaster`s.  
o `crop()` can now crop rasters or vectors by an extent supplied as a numeric vector or a `SpatExtent` object.  
o `crossFreq()` tabulates a table of joint frequencies of cells across two or more `GRaster`s.  
o `layerCor()` can now compare `GRaster`s using a chi-squared test and Kramer's *V*, or the Kruskal-Wallis *H*, or an "`auto`" option that selects the appropriate test based on raster data types.  
o `maskNA()` can now also create a mask across layers (versus layer-by-layer).  
o `na.omit()` assigns `NA` to a cell if any cell in a stack of `GRaster`s has an `NA`.  
o `prod()` calculates the product across cells of a stack of `GRaster`s.  
o `writeRaster()` now allows users to forgo appending the raster name to the file name when `byLayer` is `TRUE` if the raster has only a single layer.  

### Potentially code-breaking changes
o Arithmetical operators (e.g., `log()`, `round()`, etc.) return `GRaster`s with the same name as the input (previously, they had returned rasters with the name of the function that was applied).  

### Bug fixes and issues
o `[` for `GVector`s now selects the proper geometries.  
o Hidden function `.copyGRaster()` uses **GRASS** tool `g.copy` to make functions like `mask()` more reliable.  
o `droplevels()` uses syntax for new version of `data.table` package.  
o `freq()` tries to self-correct for negative cell counts when integer overflow happens on Windows system (a hack for a **GRASS** bug).  
o `levels<-` correctly assign levels when the object to the right of `<-` is a `list`.  
o `simplifyGeom()` does nothing to a points vector (i.e., returns the input).  
o New versions of example data objects that had been in Madagascar-specific coordinate reference system now in Africa Lambert: `madCoast0`, `madCoast4`, `madRivers`, `madDypsis`, `madPpt`, `madTmax`, and `madTmin`.  

# fasterRaster 8.4.1.2 (2026-04-17)
### New functions and functionality
o `makeGRaster()` and `makeGVector()` are now public and allow users to create `G`-objects from files in **GRASS**. (feature request https://github.com/adamlilith/fasterRaster/issues/137 -- thank you, @JacobusS!)  
o Updated citation to peer-reviewed journal article  

### Bug fixes
o `app()` is more robust. Previously, short raster could have caused improper function. (issue https://github.com/adamlilith/fasterRaster/issues/138 -- thank you, @laurapoggio-sptools!)  
o `bioclims()` properly calculates progress bar width so you know how long you have to go get a coffee.  
o `resample()` correctly calculates number of rows in output raster.  

# fasterRaster 8.4.1.1 (2025-11-18)
### New functions and functionality
o `+` can now combine any two `GVector`s with the same geometry type (points, lines, polygons).  
o `installAddon()` checks to see if addon is already installed, and if so, uninstalls it before re-installing.  
o Minor documentation updates.  

### Bug fixes
o `fast()` correctly adds names to `GRaster`s loaded from disk when a `_names.csv` file exists.  
o `geomorphons()` now works when `mode = '2'`.  
o `rbind()` combines `GVector` data tables when each vecto has the same number of rows in its table as geometries.  
o `scale()` and `scalepop()` work when `center` and/or `scale` are numeric.  
o `sf` example data objects (`madCoast0`, `madCoast4`, and `madRivers`) have had their CRSs harmonized with the example raster objects. This had caused some of the examples not to work.  

### Other
o Added error checking in `fragmentation()` related to limits on size of window `w` for calculation of fragmentation indices.  

# fasterRaster 8.4.1.0 (2025-06-17)

### Code-breaking changes
o `rnormRast()` is now `rNormRast()`.  
o `runifRast()` is now `rUnifRast()`.  

### New functions and functionality
o `addons()` now reports the names of all installed addons or whether a given addon is installed.  
o `installAddon()` installs an addon.  
o `removeAddon()` deletes an addon.  
o `centroids()` now calculates centroids of clumps in a `GRaster`.  
o `multivarEnvSim()` calculates multivariate environmental similarity (MESS).  
o `neighborhoodMatrix()` generates a neighborhood matrix from a polygons `GVector`.  
o `rWalkRast()` creates a raster with the path of random walkers.  
o `ruggedness()` now allows for calculation of the terrain ruggedness index across user-defined windows with distance-based weighting.  

### Minor fixes
o Rebranding as per **GRASS** re-brand (haromonized logo with **GRASS** April 2025 branding guidelines, "GRASS GIS" --> just "GRASS", "modules" --> "tools).  

# fasterRaster 8.4.0.7 (2025-04-24)
o Removed dependency on **rpanel** because its dependency on **tclk** did not work with **Docker** images. Replaced with version dependency on **omnibus**'s `screenRes()` function.  

# fasterRaster 8.4.0.6 (2025-03-26)
o `faster(debug = TRUE)` displays the **GRASS** command for each **GRASS** tool called in a **fasterRaster** function.  
o `GVector[i]` works for cases with long `i`s.  
o Fixes to help pages.  

# fasterRaster 8.4.0.5 (2025-02-25)
o Added vignette "3-dimensional objects".  
o `[` is faster.  
o `%in%` and `match()` work when `faster(useDataTable = FALSE)` and `table` argument is a character.  
o `extract()` is faster.  
o `fast()` has better error catching for vectors.  
o `spatSample()` is faster when `values` or `cats` is `TRUE`.  
o Fixes issues when linking to `rgrass` and `terra` documentation noted by R Bivand and R Hijmans.  

# fasterRaster 8.4.0.3 (2024-12-15)

### Bug and issue fixes
o Many minor fixes for CRAN submission!  
o Comparison between a string and a categorical `GRaster` using logical operators like `<` or `==` returns a categorical raster.  
o `as.factor()` is now properly exported.  
o `centroids()` has the option to exit gracefully if the `addons` check fails.  
o `crds()` now works for `GVector`s that lacked an internal **GRASS** database. Hidden function `.crds()` accepts a `cats` argument, making it potentially faster.   
o `fast()` correctly defines region on import of raster.  
o `mow()` example works.  
o `spatSample()` works when sampling by `stratum`.  
o `.rbind()` is a hidden function which accepts a `cats` argument that concatenates vectors faster than `rbind()`.   
o Issues with some examples were fixed.  

# fasterRaster 8.4.0.2 (2024-12-09)
o Fixed issues from CRAN R CMD precheck.  

# fasterRaster 8.4.0.0 (2024-11-20)

### Potentially code-breaking changes
o By default, **fasterRaster** now uses `data.frames`, not `data.table`s from the `data.table` package (see `?faster`).  
o Removed option `clean` from `faster()`. Files are now removed from the **GRASS** cache as needed.  
o `mow()` can delete a single `GRaster` or `GVector`, a list of rasters and/or vectors, or all objects in a particular environment.  

### Enhanced functionality and new functions
o `centroids()` locates the center of `GVector`s.  
o `coordRef()` returns information about an object's coordinate reference system.  
o `project()` is now much faster when projecting a `GRaster` using the `terra` or `fallback` values for `res`.  
o `spatSample()` is faster.  
o Support for **GRASS** addons and methods based on them!!!  

### Bug and issue fixes
o `GVector[i]` does not fail when all geometries are selected.  
o Comparison with categorical `GRaster`s (e.g., `<`, `==`, etc.) does not fail when `faster('useDataTable')` is `FALSE`.  
o `droplevels()` does not fail when `faster('useDataTable')` is `FALSE`.  
o `levels()` does not fail when `faster('useDataTable')` is `FALSE`.  
o `segregate()` works when setting `useDataTable` is `FALSE`.  
o `subset()` no longer fails.  
o `subst()` does not fail when `faster('useDataTable')` is `FALSE`.  

# fasterRaster 8.4.0.7028 (2024-10-24)

### Enhanced functionality and new functions
o `grassHelp()` can show the **GRASS** manual "table of contents" (argument `"toc"`).  
o `longlat()` can now return rasters with cell values equal to their coordinates in map units (previously, only coordinates in degrees were returned).  
o For functions that are complicated or have extended references, added a note to the `@seealso` tag to see the respective **GRASS** manual page using `grassHelp()`.  

### Bug and issue fixes
o `project()` correctly restores the user's "location" to that of the newly projected `GRaster`.  

# fasterRaster 8.4.0.7027 (2024-10-15)

### Main task for this version
o Test examples with **GRASS 8.4** and update functions as needed. Upgrade to **fasterRaster** 8.4.X.X.  

### Updates for **GRASS 8.4**
o `addLocationProject()` adds either a `project` or `location` argument to a `list` to be passed to `rgrass::execGRASS()`.  
o `project()` work with **GRASS** 8.4.  
o `.vAttachDatabase()` no longer has the `"o"` flag when calling `v.db.connect` when running **GRASS** >=8.4.  

### Potentially code-breaking changes
o `aggregate()` no longer has the `dissolve` argument for `GVector`s (polygons will always be dissolved).  
o `combineCats()` has been renamed `concats()` to align with **terra**.  
o `intercept()`, `slope()`, `r2()`, and `tvalue()` have been replaced by the single function `regress()` to align with **terra**.  
o `pca()` has been renamed `princomp()`.  

### Enhanced functionality and new functions
o `extract()` now automatically projects a `GVector` to match the CRS of a `GRaster` from which extraction is being made.  
o `grassGUI()` allows users to start the **GRASS** GUI.  
o `grassHelp()` shows the manual page for a **GRASS** tool.  
o `layerIndex()` allows a `negate` argument to get the "opposite" indices of a `GRaster`.  
o `init()` assigns to `GRaster` cells the value of their coordinates, rows, columns, or values in a regular or chessboard-like pattern.  
o `regress()` replaces individual functions `intercept()`, `slope()`, `r2()`, and `tvalue()`.  
o `subset()` subsets layers of a `GRaster` or rows/geometries of a `GVector`.  
o `segregate()` creates one layer per unique value in an input `GRaster`, with values in the output coded 1 or 0 depending on whether cells in the input had the unique value or not.  

### Bug and issue fixes
o `appFuns()` succeeds in opening a **shiny** table with `app()` functions.  
o `categories()` correctly assigns active category column.  
o `crds()` correctly returns coordinates from a "points" `GVector`.  
o `distance()` correctly parses distance matrix.  
o `simplifyGeom()` works for 2-dimensional `GVector`s.  
o `flow()` creates a scratch folder when none is provided.  
o `global()` does not fail when multiple values of `fun` and `probs` are used and `fun` includes `quantile`.  
o `rasterize()` works when `by` is not `NULL`.  
o `.layerIndex()` (called by `categories()` and other functions related to categorical `GRaster`s) does not fail.  
o `.vHasDatabase()` correctly detects if a vector has a database attached to it.  
o Removed all instances of `sQuote()`.  

# fasterRaster 8.3.0.7026 (2024-09-22)

o Recompile `pkgdown`  

# fasterRaster 8.3.0.7025 (2024-09-19)

o Main task: Port tutorials to vignettes

### Bug fixes
o `bioclims()` calculates BIO55-60.  

### Other changes:
o `bioclims()` displays progress more satisfyingly.  

# fasterRaster 8.3.0.7024 (2024-09-17)

o Added `pkgdown` site!!! (Experimental...)

### Bug fixes
o `bioclims()` calculates BIO07 even when BIO05 and BIO06 were not explicitly called.  
o `faster()` accepts a names list as an argument.  

# fasterRaster 8.3.0.7023 (2024-09-15)

### Main task of this pre-release
o Fix all issues arising from `check()`.  

# fasterRaster 8.3.0.7022 (2024-09-07)

### Main task of this pre-release
o Examples in all help files have been checked and, if needed, either they or the calling function(s) have been fixed. See "Bug fixes and speed-ups" below.

### New functions and functionality
o `dim3d()` returns the "region's" dimensions when called with no arguments.  
o `global()` calculates quantiles much faster (minutes vs. weeks) for very large rasters.  
o `layerCor()` by default calculates inter-`GRaster` correlation.  
o `reorient()` converts facing angles between north and east orientations.  
o `terrain()` can return slope and aspect in radians, and allows a custom value to be set for undefined aspects.  
o Default value of `memory` in `faster()` is now 2 GB.

### Potentially co-breaking changes
o `global()` argument `prob` changed to `probs` because it can accommodate more than one value.  
o `horizonHeight()` function now uses argument `step` instead of `directions`.
o Removed `sd()` and `sdpop()` and replaced with `stdev()`.  

### Bug fixes and speed-ups
o `atan2()` works!  
o `extract()` extracts!    
o `fast()` can convert a `SpatRaster` with one or more layers that are a subset of a larger `SpatRaster` into a `GRaster` without error.  
o `fractalRast()` is faster.  
o `freq()` work when the input is a categorical `GRaster`.  
p `interpSplines()` bug causing lambda values to not be returned fixed.  
o `horizonHeight()` returns `GRaster`s that can be used directly in `sun()`.  
o `plotRGB()` is no longer stuck in an infinite loop an infinite loop an infinite loop an infinite loop an infinite loop an infinite loop an infinite loop.  
o `rSpatialDepRast()` is faster.  
o `replace_double_square_brackets` works!  
o `simplifyGeom()` works when using the "dp" or "dpr" methods.  
o `spatSample()` works when `byStratum = TRUE`.  
o `subset_dollar` bug fixed related to rationalization of `dim()` and `res()`.  
o `subset_double_square_brackets` works for `i = missing` and `j = ` not missing.  
o `subset_single_bracket` works for `x[i, j]` when neither `i` nor `j` are missing.  
o `sun()` works with `GRaster`s from `horizonHeight()`.  
o `terrain()` works when all methods (`v = '*'`) are called.  
o `update()` retains a `GVector`'s data table.  
o `vegIndex()` fixed bug parsing `index`.  
o `zonal()` works when zones are set by a `GVector`.  

# fasterRaster 8.3.0.7021 (2024-08-03)

### Potentially co-breaking changes
o Renamed `terrainRuggednessIndex()` to `ruggedness()`.  
o Renamed `topoWetnessIndex()` to `wetness()`.

### New functions and functionality
o `[` (`subset_single_bracket`) can use a `GRaster` inside the `[]` to specify what cells in a `GRaster` to subset.  
o `[<-` (`replace_single_square_bracket`) can use a `GRaster` inside the `[]` to specify what cells in a `GRaster` are re-assigned.  
o `bioclims()` is a new function that calculates the "classic" and "extended" set of BIOCLIM rasters. It works on `GRaster`s and `SpatRaster`s!  
o `faster()` now has option `clean`, which enables automatic deletion of temporary files created by functions.  
o `mow()` is a new function that removes unused raster and vector files from the **GRASS** cache.  
o `project()` now has a `verbose` argument for displaying progress.  
o `sineRast()` now accepts arguments for amplitude.  
o `tiles()` is a new function that creates spatially exclusive subsets from `GRaster`s.  

### Issues and bug fixes
o `spatSample()` now works when `values = TRUE`.

# fasterRaster 8.3.0.7020 (2024-07-05)
**+**: Denotes potentially code-breaking changes

### New functions and functionality
o `sineRast()`: Creates sine wave rasters.

### Changes in functionality
o `distance()` now works for calculation of distances between two `GVector`s or a `GVector` and itself.  
o **+** `extract()` and **+** `spatSample()`: Changed default value of `cats` argument to `TRUE`.  
o `fragmentation()` is *much* faster for `SpatRaster`s and for both `SpatRaster`s and `GRaster`s, can display progress.  
o **+** `plot()` is faster for very large rasters. Replaced argument `maxcell` with `simplify`.  
o `show()` displays long raster names properly.

# fasterRaster 8.3.0.7019 (2024-06-08)

### Bug fixes
o `not.na()`: Fixed bug causing incorrect answer.

# fasterRaster 8.3.0.7018 (2024-06-07)
**+**: Denotes potentially code-breaking changes

### New functions and functionality
o **+** `spatSample()`: *Much* faster (though not actually fast...) for large samples taken from `GRaster`s. Removed argument `seed` for `GRaster` signature, and added argument `verbose` to give you something to watch.  
o `freq()`: Added `function-specific example.

### Bug fixes
o `global()`: Fixed bug arising when called by other functions and main argument was a `sources()` name.

# fasterRaster 8.3.0.7017 (2024-06-02)
**+**: Denotes potentially code-breaking changes

### New functions and functionality
o `rast()`: Attaches the `GRaster`'s levels table to the `SpatRaster` output.  
o **+** `rasterize()`: Rewritten to perform (nearly) the same as `terra::rasterize()`.  
o `predict()`: Can accommodate models with two-way interactions between categorical rasters and between a categorical predictor and a scalar.  
o `scalepop()`: Scales `GRaster`s by population standard deviation.  
o Stops with a somewhat informative error when a `GRaster` fails to be created (in hidden function `makeGRaster()`)

### Issues
o `writeRaster()`: Correctly assign `datatype` to `CELL` rasters.  
O **+** `cor()` and `cov()` removed and incorporated into `layerCor()`

### Bug fixes
o `activeCat()` and `activeCats()`: Fixed bug introduced by previous fix.  
o `activeCat()`: Correct output when `names = TRUE`.  
o `expanse()`: Expanded list of units; correct assignation of units to **GRASS** unit format.  
o `extract()`: Extracting from a `GRaster` to a `lines` or `polygons` `GVector` works.  
o `fast()`: Fixed bug arising when reading vector saved by `writeRaster()`.  
o + `global()`: Removed functions `"countNA"` and `"countNonNA"` from `global()` since **GRASS** tool `r.report` can be mistaken.  
o `nacell()` and `nonnacell()`: Correct (but slow~~~) reporting of `NA` and non-`NA` cells (workaround of error in **GRASS**'s `r.report` tool).

# fasterRaster 8.3.0.7016 (2024-05-27)

### Functionality
o Added `streams()` for calculating location of stream channels from a DEM.  
o Added `terrainRuggednessIndex()` for calculating the terrain ruggedness index.  
o `unscale()` can skip unscaling of rasters by supplying `NA` in the `center` and/or `scale` vectors.  
o `writeRaster()` will now automatically choose the "least-lossy" `datatype` for a stack of rasters.  
o More robust checking of whether a vector is topologically valid or not when using `fast()`, and added option to aggregate or disaggregate polygons to overcome the issue.

### Bug fixes
o `crop()` correctly sets westernmost coordinate (was inappropriately too far west, in some cases).  
o `extend()` works when the "extension" factor is a integer.  
o `GRaster`s can now be multiplied by, divide by, added to, or subtracted from `numeric`s in scientific notation format.  
o `hist()` now works with `factor` `GRaster`s.  
o `plot()` relies on `writeRaster()` for `datatype` (which is better).  
o `writeRaster()` saves all-`NA` rows and columns.

# fasterRaster 8.3.0.7015 (2024-05-21)

### Bug fixes
o `[` now works for large `GVector`s (i.e., >1M geometries).  
o Fixed behind-scenes issue arising when a CRS string couldn't be parsed to a shorter version (`.locationCreate()` and related).

# fasterRaster 8.3.0.7014 (2024-05-17)

### Functionality
o Added function `flow()` for calculating flow of water across a landscape.  
o Added function `flowPath()` for calculating flow of water from specific points on a landscape.  
o `freq()` inserts category labels into results for for categorical `GRaster`s.  
o Added function `geomorphons()` for identifying geomorphological features.  
o Added function `maskNA()` for converting non-`NA` cells or `NA` cells to a user-defined value.  
o `plot()` displays of levels of categorical rasters.  
o Can save layer-by-layer with `writeRaster()`.  
o Added ability to create `points` `GVector`s from numeric, matrices, or data frames using `fast()`.  
o Improved auto-assessment of raster `datatype` in `writeRaster()`.  
o Updated `README` for 8.3.0.7013!

### Bug fixes
o `[` works consistently for `GVector`s!!!!!  
o Hidden function `makeGVector()` now catches cases with zero extent for polygons.  
o Fixed installation issue related to `activeCat()<-` and `addCats()<-` (thank you, `@kbondo1`!)  
o Fixed bug in `arithmetic` when determining data type of an input raster.  
o `crds()` works when the **GRASS** vector has an attribute table.  
o `extract()` extracts values from `GVector`s for large numbers of points without crashing.  
o `plot()` works! (Previous issue arose from changing output of `writeRaster()` to `GRaster`).  
o `rast()` correctly returns a `SpatRaster`.  
o `vect()` correctly returns a `SpatVector`.

### Issues
o Removed `rasterPrecision` option and now use internal function `.getPrec()` to ascertain the proper precision of rasters.  
o Option to fail in creation of `GRaster` or a `polygons` `GVector` if it would have a zero extent.

### Changes
o `complete.cases()` and `missing.cases()` return logical vectors for vectors with no data tables (was integer vectors).

# fasterRaster 8.3.0.7007 (2024-05-01)

### Functionality
o Added function `classify()`.  
o Added function `subst()`.  
o Added function `combineLevels()`.  
o Added hidden function `.plot()`.  
o For functions and cases where it is appropriate, the "levels" table of an input `GRaster` is passed to the output.  
o `fragmentation()` works for windows sizes > 3 and for `GRaster`s.

### Bug fixes
o `writeRaster()` correctly assigns levels to categorical rasters with >1 layer.  
o Fixed bug in `[[<-` that passed incorrect dimensions (then failed).

### Issues
o `[` selects geometries from a `GRaster`, overcoming mis-selection by **GRASS**  
o Removed `datatype()` method for signature `SpatRaster`

# fasterRaster 8.3.0.7003 (2024-03-15)

### Functionality
`rbind()` and `cbind()` work for `GVector`s.

### Bug fixes
o Fix bug setting extent for new raster in `crop()`

# fasterRaster 8.3.0.7001 (2024-03-15)
Alpha release of new, intuitive **fasterRaster** emulating and interoperable with **terra**!!!

### Breaking changes
Nearly nothing is the same in the new version of **fasterRaster** compared to version 0.7 and lower. All of the functions in previous versions have been removed.

### New features
**fasterRaster** is now compatible with **terra** and **sf** and shares functions with the same names that do (almost always) the same things (esp. with **terra**, less so with **sf**).

# fasterRaster 0.7.1 (2022-08-05a)
* Changed uses of class() t* inherits()... fixes bug in fasterFocal() (and elsewhere?)

# fasterRaster 0.7.0 (2022-06-07)
* fasterRaster can now use objects from terra and sf packages! Thanks for the suggestion, Miika!

# fasterRaster 0.6.6 (2021-11-30)
* Fixed bug in fasterHorizon(). Thanks, Forest!

# fasterRaster 0.6.5 (2021-10-13)
* Fixed bug in fasterTerrain(). Thanks, ankitsagar1!

# fasterRaster 0.6.4 (2021-06-04)
* Added path t* GRASS directory for Mac in examples

# fasterRaster 0.6.3 (2021-03-17)
* Updated documentation of example data sets

# fasterRaster 0.6.2 (2021-01-08)
* Fix bug with workers not stopping when using fasterFocal() on a Mac

# fasterRaster 0.6.0 (2020-09-04)
* Add generic function faster() that call most GRASS modules easily
* Add fasterContour(): Contours from rasters
* Add fasterConvertDegree(): Convert degrees
* Add fasterMapcalc(): Raster calculation
* Add fasterSun(): Solar irradiation and radiation
* Add fasterSurfFractal(): Fractal raster
* Add fasterTopoidx(): Topographic wetness index
* Revealed initGrass(): Now you can use it, too!
* User can provide names of objects created by GRASS in most functions
* Update PROJ4 strings in data objects
* Update help a lot

# fasterRaster 0.5.1 (2020-09-02)
* Add fasterContour()

# fasterRaster 0.5.0 (2020-09-01)
* Updated for GRASS 7.8.

# fasterRaster 0.4.x (before 2020-09)
* Worked for Open Source Geospatial (OSGeo) GRASS 7.4
