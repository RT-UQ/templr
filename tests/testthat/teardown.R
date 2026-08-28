# The BFGS.R and ask/tell tests rendezvous through <tempdir>/../asktell.tmp.
# Remove it so `R CMD check` doesn't report it as leftover detritus.
unlink(file.path(tempdir(), "..", "asktell.tmp"), recursive = TRUE, force = TRUE)
