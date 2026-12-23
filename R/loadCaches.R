#' Loads pre-made caches
#'
#' This function just takes a list of caches, and loads them. It's designed
#' for stuff you already cached previously, so it won't build any caches.
#'
#' @param cacheNames Vector of caches to load.
#' @param loadEnvir Environment into which to load each cache.
#' @param cacheDir Character vector specifying the directory where caches are
#'   loaded from. Defaults to \code{\link[=getCacheDir]{getCacheDir()}}.
#' @param cacheSubDir Character vector specifying a subdirectory within
#'   \code{cacheDir}. Defaults to \code{NULL}.
#' @param ... Additional parameters passed to simpleCache.
#' @export
#' @example
#' R/examples/example.R
loadCaches = function(cacheNames, loadEnvir=NULL, cacheDir=getCacheDir(),
	cacheSubDir=NULL, ...) {
	if (!is.character(cacheNames)) {
		stop("loadCaches expects the cacheNames variable to be a character vector.")
	}
	if (length(cacheNames) == 0) {
		return(invisible(NULL))
	}
	if (is.null(loadEnvir)) { loadEnvir = parent.frame(n=2) }

	cacheFiles = vapply(
		cacheNames,
		.cacheFilePath,
		character(1),
		cacheDir=cacheDir,
		cacheSubDir=cacheSubDir
	)
	missing = cacheFiles[!file.exists(cacheFiles)]
	if (length(missing) > 0) {
		stop(
			"Cannot load missing cache file(s): ",
			paste(missing, collapse=", ")
		)
	}

	for (cacheName in cacheNames) {
		# By default, load these caches into the environment that
		# calls loadCaches (which is the grandparent, n=2, of the call to	
		# simpleCache.
		simpleCache(cacheName, loadEnvir=loadEnvir, cacheDir=cacheDir,
			cacheSubDir=cacheSubDir, ...)
	}
}
