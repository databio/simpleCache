################################################################################
# UTILITY FUNCTIONS
################################################################################
# These are functions copied over from my repository of utilities used
# by this package. They are repeated here simply for portability, so this
# package can be deployed on systems without access to my utilities.
# Any changes should probably be backported to the primary functions rather
# than in these convenience duplications.
#
# These functions should probably remain interior to the package (not exported)
#

#' Get the active serialization backend.
#'
#' Returns a list with \code{save}, \code{load}, and \code{ext} elements.
#' When \code{getOption("RCACHE.BACKEND")} is NULL (the default), uses
#' base R \code{save}/\code{load} with \code{.RData} extension.
#' Users can set a custom backend via
#' \code{options(RCACHE.BACKEND = list(save=..., load=..., ext=...))}.
#' @return A list with \code{save} (function(obj, file)),
#'   \code{load} (function(file)), and \code{ext} (character).
.getBackend = function() {
	backend = getOption("RCACHE.BACKEND")
	if (is.null(backend)) {
		backend = list(
			save = function(obj, file) { ret = obj; base::save(ret, file=file) },
			load = function(file) { e = new.env(); base::load(file, envir=e); e$ret },
			ext  = ".RData"
		)
	} else {
		if (!all(c("save", "load", "ext") %in% names(backend)))
			stop("RCACHE.BACKEND must contain 'save', 'load', and 'ext'")
		if (!is.function(backend$save) || !is.function(backend$load))
			stop("RCACHE.BACKEND 'save' and 'load' must be functions")
		if (!startsWith(backend$ext, "."))
			backend$ext = paste0(".", backend$ext)
	}
	backend
}

#' Resolve the cache directory path, optionally including a subdirectory.
#'
#' @param cacheDir Base directory for caches. Defaults to \code{getCacheDir()}.
#' @param cacheSubDir Optional subdirectory within \code{cacheDir}.
#' @param warnDefault Logical indicating whether to emit a message when
#'   \code{cacheDir} is \code{NULL} and falls back to \code{tempdir()}.
#' @return Character path to the resolved cache directory.
.resolveCacheDir = function(cacheDir=getCacheDir(), cacheSubDir=NULL,
	warnDefault=FALSE) {
	if (is.null(cacheDir)) {
		if (warnDefault) {
			message(strwrap("No cacheDir specified. You should set global option
			RCACHE.DIR with setCacheDir(), or specify a cacheDir parameter directly
			to simpleCache(). With no other option, simpleCache will use tempdir():
			", initial="", prefix=" "), tempdir())
		}
		cacheDir = tempdir()
	}
	if (!is.null(cacheSubDir)) {
		cacheDir = file.path(cacheDir, cacheSubDir)
	}
	cacheDir
}

#' Build the full file path for a cache file.
#'
#' @param cacheName Character name of the cache.
#' @param cacheDir Base directory for caches. Defaults to \code{getCacheDir()}.
#' @param cacheSubDir Optional subdirectory within \code{cacheDir}.
#' @param ext File extension including leading dot. Defaults to the active
#'   backend's extension.
#' @param warnDefault Logical passed to \code{.resolveCacheDir}.
#' @return Character path to the cache file.
.cacheFilePath = function(cacheName, cacheDir=getCacheDir(), cacheSubDir=NULL,
	ext=.getBackend()$ext, warnDefault=FALSE) {
	cacheDir = .resolveCacheDir(cacheDir=cacheDir, cacheSubDir=cacheSubDir,
		warnDefault=warnDefault)
	file.path(cacheDir, paste0(cacheName, ext))
}

#' Determine if a cache file is sufficiently old to warrant refresh.
#' 
#' \code{.tooOld} accepts a maximum cache age and checks for an option with 
#' that setting under \code{MAX.CACHE.AGE} if such an argument isn't passed.
#' If the indicated file exists and is older than the threshold passed or 
#' set as an option, the file is deemed "stale." If an age threshold is 
#' provided, no check for an option is performed. If the file does not 
#' exist or there's not an age threshold directly passed or set as an option, 
#' the result is \code{FALSE}.
#' 
#' @param pathCacheFile Path to file to ask about staleness.
#' @param lifespan Maximum file age before it's "stale."
#' @return \code{TRUE} if the file exists and its age exceeds 
#'         \code{lifespan} if given or 
#'         \code{getOption("MAX.CACHE.AGE")} if no age threshold is passed 
#'         and that option exists; \code{FALSE} otherwise.
.tooOld = function(pathCacheFile, lifespan=NULL) {
	if (!utils::file_test("-f", pathCacheFile)) { return(FALSE) }
	if (is.null(lifespan)) { lifespan = getOption("MAX.CACHE.AGE") }
	if (is.null(lifespan)) { return(FALSE) }
	cacheTime = file.info(pathCacheFile)$mtime
	cacheAge = difftime(Sys.time(), cacheTime, units="days")
	as.numeric(cacheAge) > as.numeric(lifespan)
}


# MATLAB-style timing functions to start/stop timer.
# These functions were based on an idea by some helpful soul on
# Stackoverflow that I can no longer recall...

#' This function takes a time in seconds and converts it to a more
#' human-readable format, showing hours, minutes, or seconds, depending
#' on how long the time is. Used by my implementation of tic()/toc().
#' @param timeInSec	numeric value of time measured in seconds.
secToTime = function(timeInSec) {
	hr = timeInSec %/% 3600 #hours
	min = timeInSec %% 3600 %/% 60 #minutes
	sec = timeInSec %% 60 #seconds
	return(paste0(sprintf("%02d", hr), "h ", sprintf("%02d", min), "m ",
	sprintf("%02.01f", signif(sec, 3)), "s"))
}

ticTocEnv = new.env()

#' Start a timer
#' @param gcFirst Garbage Collect before starting the timer?
#' @param type Type of time to return, 
#' can be 'elapsed', 'user.self', or 'sys.self'
tic = function(gcFirst = TRUE, type=c("elapsed", "user.self", "sys.self")) {
	type <- match.arg(type)
	assign(".type_simpleCache", type, envir=ticTocEnv)
	if(gcFirst) gc(FALSE)
	tic <- proc.time()[type]         
	assign(".tic_simpleCache", tic, envir=ticTocEnv)
	invisible(tic)
}

#' Check the time since the current timer was started with tic()
toc = function() {
	type <- get(".type_simpleCache", envir=ticTocEnv)
	toc <- proc.time()[type]
	tic <- get(".tic_simpleCache", envir=ticTocEnv)
	timeInSec = as.numeric(toc-tic);
	message("<", secToTime(timeInSec), ">", appendLF=FALSE)
	invisible(toc)
}
