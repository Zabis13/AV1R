# Internal utility functions

# Check that ffmpeg binary is available (not -dev packages)
check_ffmpeg <- function() {
  ffmpeg <- Sys.which("ffmpeg")
  if (nchar(ffmpeg) == 0L) {
    stop("ffmpeg not found in PATH.\n",
         "  Ubuntu/Debian: sudo apt install ffmpeg\n",
         "  Fedora:        sudo dnf install ffmpeg\n",
         "  macOS:         brew install ffmpeg\n",
         "  No -dev packages required.")
  }
  invisible(ffmpeg)
}

# Format bytes to human-readable string
fmt_bytes <- function(x) {
  units <- c("B", "KB", "MB", "GB", "TB")
  i <- 1L
  while (x >= 1024 && i < length(units)) { x <- x / 1024; i <- i + 1L }
  sprintf("%.1f %s", x, units[i])
}

# libtiff warns on every page about private tags it does not know, such as
# ImageJ's 50838/50839. They do not affect pixel data, so drop just those.
.quiet_tiff <- function(expr) {
  withCallingHandlers(expr, warning = function(w) {
    if (startsWith(conditionMessage(w), "TIFFReadDirectory: Unknown field with tag"))
      invokeRestart("muffleWarning")
  })
}

# ffmpeg option for "one output frame per input frame". -vsync was deprecated
# in FFmpeg 5.1 in favour of -fps_mode and removed in later builds, so pick
# whichever the installed ffmpeg knows. Cached per ffmpeg path.
.ffmpeg_cache <- new.env(parent = emptyenv())

.ffmpeg_passthrough_args <- function(ffmpeg = Sys.which("ffmpeg")) {
  key <- paste0("fps_mode:", ffmpeg)
  if (is.null(.ffmpeg_cache[[key]])) {
    help <- tryCatch(
      suppressWarnings(system2(ffmpeg, c("-hide_banner", "-h", "full"),
                               stdout = TRUE, stderr = TRUE)),
      error = function(e) character(0))
    .ffmpeg_cache[[key]] <- any(grepl("^\\s*-fps_mode\\b", help, perl = TRUE))
  }
  if (.ffmpeg_cache[[key]]) c("-fps_mode", "passthrough")
  else c("-vsync", "passthrough")
}
