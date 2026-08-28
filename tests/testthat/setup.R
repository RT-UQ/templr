# The integration tests (`test-algorithm-*`, `test-asktell*`, `test-import`) run
# real `future` workers that talk to the main session through files, and they pull
# packages with `remotes`. Two headless-CI hazards to neutralise:
#
#  * `remotes` must never stop at an interactive "update these packages?" prompt.
#  * A wedged future / ask-tell handshake must fail in minutes, not hang the runner
#    for hours -- asktell's own default timeout is ~10 h.

Sys.setenv(R_REMOTES_UPGRADE = "never")

# The `inst/*.R` templates call `plan("multisession")` on every run. Establishing
# the plan once here makes those calls cheap no-ops instead of repeatedly tearing
# down and rebuilding the worker pool, which is what was intermittently
# deadlocking CI.
if (requireNamespace("future", quietly = TRUE)) {
  future::plan("multisession")
}

# Wall-clock ceiling for a single potentially-blocking call. setTimeLimit()
# interrupts the pure-R polling loops in asktell, turning a deadlock into an
# ordinary test failure.
with_timeout <- function(expr, seconds = 180) {
  setTimeLimit(elapsed = seconds, transient = TRUE)
  on.exit(setTimeLimit(), add = TRUE)
  expr
}
