# Keep `remotes` from ever stopping at an interactive "update these packages?"
# prompt when the import tests run locally.
Sys.setenv(R_REMOTES_UPGRADE = "never")

# Wall-clock ceiling for a single potentially-blocking call, so a wedged run on a
# developer machine fails instead of hanging forever.
with_timeout <- function(expr, seconds = 180) {
  setTimeLimit(elapsed = seconds, transient = TRUE)
  on.exit(setTimeLimit(), add = TRUE)
  expr
}
